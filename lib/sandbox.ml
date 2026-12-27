(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Optional bubblewrap sandbox for tool execution. When active, shell commands and background
   tasks run with most of the filesystem inaccessible except the session working directory, so the
   agent cannot read or write outside the directory it was started in. Only a small default set of
   system directories (/usr, /bin, /lib, /lib64, /sbin, /etc) is exposed read-only; everything
   else, including /home, is invisible unless listed in [sandbox.unveil]. The daemon itself, its
   provider connections, and the client/daemon Unix sockets stay outside the sandbox, keeping
   model requests and client and daemon-to-daemon communication working. The native write and
   edit tools also refuse paths outside the session directory, including symlinked parents; the
   Git metadata of a linked worktree rooted at the session directory is bound writable so Git
   commands work there.

   Controlled by [sandbox] (AGENTD_SANDBOX): auto enables the sandbox when bwrap is found, on
   requires it (the bash tool reports an error when it is missing), and off disables it;
   [sandbox.bwrap] (AGENTD_SANDBOX_BWRAP) names the binary; [sandbox.unveil]
   (AGENTD_SANDBOX_UNVEIL) lists colon-separated additional directories exposed read-only inside
   the sandbox. The daemon resolves the setting, so restart a daemon for environment-variable
   changes to take effect; a config.sh change is picked up on the next run. *)

type mode = Auto | On | Off

let mode_name = function Auto -> "auto" | On -> "on" | Off -> "off"

let mode_of_string value =
  match String.lowercase_ascii (String.trim value) with
  | "off" | "false" | "0" | "no" | "disabled" -> Off
  | "on" | "true" | "1" | "yes" | "enabled" | "required" -> On
  | _ -> Auto

let mode cfg = mode_of_string (Config.string cfg "sandbox")

let executable path =
  Sys.file_exists path && (not (Sys.is_directory path))
  && (try
        Unix.access path [ Unix.X_OK ];
        true
      with Unix.Unix_error _ -> false)

(* Locate the bubblewrap binary: an explicit [sandbox.bwrap] path wins over PATH lookup. *)
let bwrap_path cfg =
  match Config.string_opt cfg "sandbox.bwrap" with
  | Some raw when String.trim raw <> "" ->
      let path = Paths.expand_home (String.trim raw) in
      if executable path then Some path else None
  | _ -> ( match Paths.which "bwrap" with Some path when executable path -> Some path | _ -> None)

(* True when tool writes should be confined to the session directory. [on] requests confinement
   even if bwrap is missing; [auto] only enables it when bwrap is available. *)
let enabled cfg =
  match mode cfg with
  | Off -> false
  | On -> true
  | Auto -> bwrap_path cfg <> None

(* A directory worth binding inside the sandbox: an existing directory that is not the root
   (binding / writable would undo the read-only mount). [canonical] resolves symlinks so a
   configured writable directory is mounted at its real location; read-only bindings keep the
   path as named, because on merged-/usr systems /bin, /lib, /lib64, and /sbin are symlinks to
   /usr and canonicalizing them would leave those names absent from the sandbox. *)
let bindable_dir ?(canonical = true) raw =
  let expanded = Paths.expand_home (String.trim raw) in
  let absolute =
    if Filename.is_relative expanded then Filename.concat (Sys.getcwd ()) expanded else expanded
  in
  let dir = if canonical then Paths.canonical absolute else Paths.normalize absolute in
  if String.length dir > 1 && Sys.file_exists dir && Sys.is_directory dir then Some dir else None

let rec dedup acc = function
  | [] -> List.rev acc
  | dir :: rest -> dedup (if List.mem dir acc then acc else dir :: acc) rest

(* Directories kept writable inside the sandbox besides [cwd]. /tmp is always included because
   many programs (git, shells, compilers) need a writable temporary directory; [sandbox.writable]
   (a colon-separated list) adds more. *)
let writable_dirs cfg =
  let configured =
    String.split_on_char ':' (Config.string cfg "sandbox.writable")
    |> List.filter_map bindable_dir
  in
  let always_tmp = match bindable_dir "/tmp" with Some dir -> [ dir ] | None -> [] in
  dedup [] (always_tmp @ configured)

(* Git metadata directories for a linked worktree rooted at [cwd]. A linked worktree's [.git] is
   a file naming the repository's per-worktree directory, which names the common directory (the
   main repository's [.git], holding refs and objects) through [commondir]. Both are outside
   [cwd], so they must be bound writable for Git commands run in the sandbox to work. *)
let git_worktree_dirs ~cwd =
  let read_trim path = match Paths.read_file_opt path with Some s -> Some (String.trim s) | None -> None in
  let resolve ~base path =
    let path = if Filename.is_relative path then Filename.concat base path else path in
    Paths.canonical path
  in
  let prefix = "gitdir:" in
  let git_file = Filename.concat cwd ".git" in
  let gitdir =
    if Sys.file_exists git_file && not (Sys.is_directory git_file) then
      match read_trim git_file with
      | Some line when String.starts_with ~prefix line ->
          let raw =
            String.trim
              (String.sub line (String.length prefix) (String.length line - String.length prefix))
          in
          if raw = "" then None else bindable_dir (resolve ~base:cwd raw)
      | _ -> None
    else None
  in
  match gitdir with
  | None -> []
  | Some gitdir ->
      let common =
        match read_trim (Filename.concat gitdir "commondir") with
        | Some raw when raw <> "" -> bindable_dir (resolve ~base:gitdir raw)
        | _ -> None
      in
      dedup [] (gitdir :: Option.to_list common)

(* Directories exposed read-only inside the sandbox by default. These are the system directories
   programs typically need to run (shell, dynamic loader, C library, configuration), the agentd
   runtime directory so commands can reach the daemon socket, and the directory of the agentd
   binary itself so sandboxed children can re-exec it for signal disposition restoration.
   Everything else, including /home, is invisible unless listed in [sandbox.unveil]. *)
let default_read_only_dirs () =
  [
    "/usr";
    "/bin";
    "/lib";
    "/lib64";
    "/sbin";
    "/etc";
    Paths.runtime_dir ();
    Filename.dirname Sys.executable_name;
  ]
  |> List.filter_map (bindable_dir ~canonical:false)

(* Directories exposed read-only inside the sandbox beyond the default set: [sandbox.unveil]
   (a colon-separated list) adds more, for example project data the agent needs to read. *)
let unveil_dirs cfg =
  String.split_on_char ':' (Config.string cfg "sandbox.unveil")
  |> List.filter_map (bindable_dir ~canonical:false)

(* Build the executable and argv for one shell command. Only a small default set of system
   directories (/usr, /bin, /lib, /lib64, /sbin, /etc), the agentd runtime and executable
   directories, and any directories in [sandbox.unveil] are exposed read-only, and the session
   directory and writable directories are bound writable; Unix socket connections keep working
   because the runtime directory and the system libraries are available, and everything else is
   inaccessible. *)
let command cfg ~cwd ~shell ~argv =
  match mode cfg with
  | Off -> Ok (shell, argv)
  | mode -> (
      match bwrap_path cfg with
      | Some bwrap ->
          let cwd = Paths.canonical cwd in
          let read_only =
            List.concat_map (fun dir -> [ "--ro-bind"; dir; dir ])
              (default_read_only_dirs () @ unveil_dirs cfg)
          in
          let bindings =
            List.concat_map (fun dir -> [ "--bind"; dir; dir ])
              (dedup [] (writable_dirs cfg @ git_worktree_dirs ~cwd))
          in
          let args =
            [
              bwrap;
              "--dev";
              "/dev";
              "--proc";
              "/proc";
            ]
            @ read_only
            @ [ "--bind"; cwd; cwd ]
            @ bindings
            (* bwrap starts with a writable tmpfs root; remount the root read-only without
               recursion after the writable bindings so they keep their own permissions. Doing
               this after the bindings lets bwrap create their mount points first. *)
            @ [ "--remount-ro"; "/" ]
            @ [
                "--chdir";
                cwd;
                "--die-with-parent";
                "--";
              ]
            @ argv
          in
          Ok (bwrap, args)
      | None ->
          if mode = On then
            Error
              "sandbox is enabled but bwrap was not found; install bubblewrap, set \
               sandbox.bwrap, or disable the sandbox with sandbox=off"
          else Ok (shell, argv))

let rec real_path path =
  if Sys.file_exists path then
    match (try Some (Unix.realpath path) with Unix.Unix_error _ -> None) with
    | Some real -> real
    | None -> path
  else
    let parent = Filename.dirname path in
    if parent = path then path
    else Filename.concat (real_path parent) (Filename.basename path)

(* Resolve [path] for a write under [cwd], following symlinks in the existing parent chain. The
   final component is not resolved because atomic writes replace a symlink rather than follow
   it. *)
let resolved_write_target ~cwd path =
  let path = Paths.resolve ~cwd path in
  let parent = Filename.dirname path in
  Filename.concat (real_path parent) (Filename.basename path)

let write_allowed cfg ~cwd path =
  if not (enabled cfg) then true
  else
    let root = Paths.canonical cwd in
    Paths.is_subpath ~root (resolved_write_target ~cwd path)
