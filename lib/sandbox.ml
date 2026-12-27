(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Optional filesystem sandbox for tool execution. When active, shell commands and background
   tasks run with most of the filesystem inaccessible except the session working directory, so
   the agent cannot read or write outside the directory it was started in. Only a small default
   set of system directories is exposed read-only; everything else, including /home, is
   inaccessible unless listed in [sandbox.unveil]. The daemon itself, its provider connections,
   and the client/daemon Unix sockets stay outside the sandbox, keeping model requests and client
   and daemon-to-daemon communication working. The native write and edit tools also refuse paths
   outside the session directory, including symlinked parents; the Git metadata of a linked
   worktree rooted at the session directory is kept writable so Git commands work there.

   Two mechanisms are supported, selected by [sandbox.mechanism] (AGENTD_SANDBOX_MECHANISM):
   bwrap (bubblewrap) on Linux and seatbelt (sandbox-exec) on macOS. auto, the default, picks the
   first mechanism whose program is found. [sandbox] (AGENTD_SANDBOX) controls whether
   confinement is wanted: auto enables it when a mechanism is available, on requires one (the
   bash tool reports an error when none is), and off disables it. [sandbox.bwrap]
   (AGENTD_SANDBOX_BWRAP) and [sandbox.seatbelt] (AGENTD_SANDBOX_SEATBELT) name the binaries;
   [sandbox.unveil] (AGENTD_SANDBOX_UNVEIL) lists colon-separated additional directories exposed
   read-only inside the sandbox. The daemon resolves the setting, so restart a daemon for
   environment-variable changes to take effect; a config.sh change is picked up on the next
   run. *)

type mode = Auto | On | Off

let mode_name = function Auto -> "auto" | On -> "on" | Off -> "off"

let mode_of_string value =
  match String.lowercase_ascii (String.trim value) with
  | "off" | "false" | "0" | "no" | "disabled" -> Off
  | "on" | "true" | "1" | "yes" | "enabled" | "required" -> On
  | _ -> Auto

type mechanism = Bwrap | Seatbelt

let mechanism_name = function Bwrap -> "bwrap" | Seatbelt -> "seatbelt"

let mechanism_of_string value =
  match String.lowercase_ascii (String.trim value) with
  | "bwrap" | "bubblewrap" -> Some Bwrap
  | "seatbelt" | "sandbox-exec" | "sandbox_exec" -> Some Seatbelt
  | _ -> None

(* Mechanisms in the order [sandbox.mechanism=auto] tries them. *)
let mechanisms = [ Bwrap; Seatbelt ]

(* The setting naming the program for a mechanism, and the program looked up on PATH. *)
let program_setting = function Bwrap -> "sandbox.bwrap" | Seatbelt -> "sandbox.seatbelt"
let program_name = function Bwrap -> "bwrap" | Seatbelt -> "sandbox-exec"

let mode cfg = mode_of_string (Config.string cfg "sandbox")

let executable path =
  Sys.file_exists path && (not (Sys.is_directory path))
  && (try
        Unix.access path [ Unix.X_OK ];
        true
      with Unix.Unix_error _ -> false)

(* Locate the program for [mechanism]: an explicit [sandbox.bwrap] or [sandbox.seatbelt] path
   wins over a PATH lookup. *)
let program_path cfg mechanism =
  match Config.string_opt cfg (program_setting mechanism) with
  | Some raw when String.trim raw <> "" ->
      let path = Paths.expand_home (String.trim raw) in
      if executable path then Some path else None
  | _ -> (
      match Paths.which (program_name mechanism) with
      | Some path when executable path -> Some path
      | _ -> None)

(* The mechanism requested by [sandbox.mechanism]; [None] means auto, and an unrecognized value
   falls back to auto like an unknown [sandbox] mode does. *)
let requested_mechanism cfg = mechanism_of_string (Config.string cfg "sandbox.mechanism")

(* The mechanism and program chosen for the current configuration. *)
let resolve cfg =
  match requested_mechanism cfg with
  | Some mechanism -> Option.map (fun program -> (mechanism, program)) (program_path cfg mechanism)
  | None ->
      List.find_map
        (fun mechanism ->
          Option.map (fun program -> (mechanism, program)) (program_path cfg mechanism))
        mechanisms

(* True when tool reads and writes should be confined to the session directory. [on] requests
   confinement even if the mechanism's program is missing; [auto] only enables it when one is
   available. *)
let enabled cfg =
  match mode cfg with
  | Off -> false
  | On -> true
  | Auto -> resolve cfg <> None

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
   [cwd], so they must be writable for Git commands run in the sandbox to work. *)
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
   Everything else, including /home, is inaccessible unless listed in [sandbox.unveil]. bwrap
   mounts a fresh root, so its system directories keep the names they have on the host; the
   Seatbelt profile matches resolved paths, so its directories are canonicalized. *)
let default_read_only_dirs mechanism =
  let system =
    match mechanism with
    | Bwrap -> [ "/usr"; "/bin"; "/lib"; "/lib64"; "/sbin"; "/etc" ]
    | Seatbelt -> [ "/usr"; "/bin"; "/sbin"; "/etc"; "/System"; "/Library"; "/dev" ]
  in
  let canonical = mechanism = Seatbelt in
  (system @ [ Paths.runtime_dir (); Filename.dirname Sys.executable_name ])
  |> List.filter_map (bindable_dir ~canonical)

(* Directories exposed read-only inside the sandbox beyond the default set: [sandbox.unveil]
   (a colon-separated list) adds more, for example project data the agent needs to read. *)
let unveil_dirs cfg ~canonical =
  String.split_on_char ':' (Config.string cfg "sandbox.unveil")
  |> List.filter_map (bindable_dir ~canonical)

(* macOS places per-user temporary directories outside /tmp and passes them to programs in
   TMPDIR; they have to stay writable for programs that honour it. *)
let temp_dirs mechanism =
  match mechanism with
  | Bwrap -> []
  | Seatbelt -> (
      match Paths.getenv_nonempty "TMPDIR" with
      | Some raw -> Option.to_list (bindable_dir raw)
      | None -> [])

(* Build the executable and argv for one shell command under bubblewrap. Only the default and
   unveiled directories are exposed read-only, and the session directory and writable directories
   are bound writable; Unix socket connections keep working because the runtime directory and the
   system libraries are available, and everything else is inaccessible. bwrap starts with a
   writable tmpfs root; remount the root read-only without recursion after the writable bindings
   so they keep their own permissions. Doing this after the bindings lets bwrap create their
   mount points first. *)
let bwrap_command program ~cwd ~read_only ~writable ~argv =
  let read_only_args = List.concat_map (fun dir -> [ "--ro-bind"; dir; dir ]) read_only in
  let writable_args = List.concat_map (fun dir -> [ "--bind"; dir; dir ]) writable in
  let args =
    [ program; "--dev"; "/dev"; "--proc"; "/proc" ]
    @ read_only_args
    @ [ "--bind"; cwd; cwd ]
    @ writable_args
    @ [ "--remount-ro"; "/" ]
    @ [ "--chdir"; cwd; "--die-with-parent"; "--" ]
    @ argv
  in
  (program, args)

(* Quote a path as an SBPL string literal. *)
let sbpl_literal path =
  let buffer = Buffer.create (String.length path + 2) in
  Buffer.add_char buffer '"';
  String.iter
    (fun c ->
      if c = '"' || c = '\\' then Buffer.add_char buffer '\\';
      Buffer.add_char buffer c)
    path;
  Buffer.add_char buffer '"';
  Buffer.contents buffer

(* The Seatbelt profile confines reads and writes to the listed directories by denying them
   globally and then reopening the allowed subpaths: rules are matched last first, so the later
   allowances win. Everything else stays allowed, keeping processes, Mach lookups, and network
   sockets working as they do under bwrap. Metadata checks are allowed unconditionally so that
   testing whether a path exists does not fail with a permission error; reading file contents
   outside the listed directories is still denied. *)
let seatbelt_profile ~read_only ~writable =
  let subpaths dirs =
    List.map (fun dir -> Printf.sprintf "  (subpath %s)" (sbpl_literal dir)) dirs
  in
  let rule head filters =
    match filters with
    | [] -> []
    | _ -> [ head ^ "\n" ^ String.concat "\n" filters ^ ")" ]
  in
  let dev_writes =
    [
      "  (literal \"/dev/null\")";
      "  (literal \"/dev/zero\")";
      "  (literal \"/dev/tty\")";
      "  (literal \"/dev/stdout\")";
      "  (literal \"/dev/stderr\")";
      "  (subpath \"/dev/fd\")";
    ]
  in
  let lines =
    [ "(version 1)"; "(allow default)"; "(deny file-read*)"; "(deny file-write*)"; "(allow file-read-metadata)" ]
    @ rule "(allow file-read*" (subpaths read_only)
    @ rule "(allow file-write*" (subpaths writable @ dev_writes)
  in
  String.concat "\n" lines ^ "\n"

(* Build the executable and argv for one shell command under the macOS Seatbelt sandbox. The
   profile is passed inline to sandbox-exec, which then runs the shell unchanged. *)
let seatbelt_command program ~cwd ~read_only ~writable ~argv =
  let profile =
    seatbelt_profile ~read_only:(dedup [] (cwd :: read_only))
      ~writable:(dedup [] (cwd :: writable))
  in
  (program, [ program; "-p"; profile ] @ argv)

(* Build the executable and argv for one shell command with the chosen mechanism. *)
let build mechanism program cfg ~cwd ~argv =
  let cwd = Paths.canonical cwd in
  let canonical = mechanism = Seatbelt in
  let read_only = dedup [] (default_read_only_dirs mechanism @ unveil_dirs cfg ~canonical) in
  let writable = dedup [] (writable_dirs cfg @ git_worktree_dirs ~cwd @ temp_dirs mechanism) in
  match mechanism with
  | Bwrap -> bwrap_command program ~cwd ~read_only ~writable ~argv
  | Seatbelt -> seatbelt_command program ~cwd ~read_only ~writable ~argv

let missing_message cfg =
  match requested_mechanism cfg with
  | Some Bwrap ->
      "sandbox is enabled but bwrap was not found; install bubblewrap, set sandbox.bwrap, or \
       disable the sandbox with sandbox=off"
  | Some Seatbelt ->
      "sandbox is enabled but sandbox-exec was not found; it is part of macOS, set \
       sandbox.seatbelt, or disable the sandbox with sandbox=off"
  | None ->
      "sandbox is enabled but neither bwrap nor sandbox-exec was found; install bubblewrap, set \
       sandbox.mechanism, or disable the sandbox with sandbox=off"

(* Build the executable and argv for one shell command, wrapping it in the configured sandbox
   when a mechanism is available. *)
let command cfg ~cwd ~shell ~argv =
  match mode cfg with
  | Off -> Ok (shell, argv)
  | mode -> (
      match resolve cfg with
      | Some (mechanism, program) -> Ok (build mechanism program cfg ~cwd ~argv)
      | None -> if mode = On then Error (missing_message cfg) else Ok (shell, argv))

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
