(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Optional filesystem sandbox for tool execution. When active, shell commands and background
   tasks run with most of the filesystem inaccessible except the directory inhabited by the
   daemon serving the run, so the agent cannot read or write outside that directory tree even
   when the session working directory is a subdirectory of it. Only a small default
   set of system directories and the user's Git configuration files are exposed read-only;
   everything else, including /home, is inaccessible unless listed in [sandbox.unveil]. The
   daemon itself, its provider connections,
   and the client/daemon Unix sockets stay outside the sandbox, keeping model requests and client
   and daemon-to-daemon communication working. The native write and edit tools also refuse paths
   outside the session directory, including symlinked parents; the Git metadata of a linked
   worktree rooted at the session directory is kept writable so Git commands work there.

   [no_network] (AGENTD_NO_NETWORK) additionally denies shell commands and background tasks
   network access through the same mechanism: bwrap gets a private network namespace and
   Seatbelt denies every network operation. It applies even when [sandbox] is off, in which case
   only the network is restricted. If it is set and no mechanism is available, the command fails
   instead of silently keeping network access.

   A confinement mechanism implements [MECHANISM]: its program, the settings naming it, the
   directories it exposes by default, and how it wraps one shell command. [bwrap] (bubblewrap) and
   [seatbelt] (sandbox-exec) are the supported mechanisms, selected by [sandbox.mechanism]
   (AGENTD_SANDBOX_MECHANISM). auto, the default, picks the first mechanism whose program is found
   in table order. [sandbox] (AGENTD_SANDBOX) controls whether confinement is wanted: auto enables
   it when a mechanism is available, on requires one (the bash tool reports an error when none
   is), and off disables it. [sandbox.bwrap] (AGENTD_SANDBOX_BWRAP) and [sandbox.seatbelt]
   (AGENTD_SANDBOX_SEATBELT) name the binaries; [sandbox.unveil] (AGENTD_SANDBOX_UNVEIL) lists
   colon-separated additional directories exposed read-only inside the sandbox. The daemon
   resolves the setting, so restart a daemon for environment-variable changes to take effect; a
   config.sh change is picked up on the next run. *)

type mode = Auto | On | Off

let mode_of_string value =
  match String.lowercase_ascii (String.trim value) with
  | "off" | "false" | "0" | "no" | "disabled" -> Off
  | "on" | "true" | "1" | "yes" | "enabled" | "required" -> On
  | _ -> Auto

let mode cfg = mode_of_string (Config.string cfg "sandbox")

type mechanism = Bwrap | Seatbelt

module type MECHANISM = sig
  val name : string
  val aliases : string list
  val program_name : string
  val program_setting : string
  val missing : string
  val canonical_paths : bool
  val system_read_only_dirs : string list
  val extra_writable_dirs : unit -> string list

  val command :
    program:string ->
    cwd:string ->
    root:string ->
    deny_network:bool ->
    confine_files:bool ->
    read_only:string list ->
    read_only_files:(string * string) list ->
    writable:string list ->
    argv:string list ->
    string * string list
end

let executable path =
  Sys.file_exists path && (not (Sys.is_directory path))
  && (try
        Unix.access path [ Unix.X_OK ];
        true
      with Unix.Unix_error _ -> false)

(* A directory worth binding inside the sandbox: an existing directory that is not the root
   (binding / writable would undo the read-only mount). [canonical] resolves symlinks so a
   configured writable directory is mounted at its real location; read-only bindings to a
   mechanism with [canonical_paths = false] keep the path as named, because on merged-/usr systems
   /bin, /lib, /lib64, and /sbin are symlinks to /usr and canonicalizing them would leave those
   names absent from the sandbox. *)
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

(* Linux bubblewrap: a fresh mount namespace with a writable tmpfs root. *)
module Bwrap : MECHANISM = struct
  let name = "bwrap"
  let aliases = [ "bwrap"; "bubblewrap" ]
  let program_name = "bwrap"
  let program_setting = "sandbox.bwrap"

  let missing =
    "sandbox is enabled but bwrap was not found; install bubblewrap, set sandbox.bwrap, or \
     disable the sandbox with sandbox=off"

  (* bwrap mounts a fresh root, so its system directories keep the names they have on the host. *)
  let canonical_paths = false
  let system_read_only_dirs = [ "/usr"; "/bin"; "/lib"; "/lib64"; "/sbin"; "/etc" ]
  let extra_writable_dirs () = []

  (* Only the default and unveiled directories are exposed read-only, and the daemon root, the
     session working directory, and writable directories are bound writable; Unix socket
     connections keep working because the runtime directory and the system libraries are
     available, and everything else is inaccessible. bwrap starts with a writable tmpfs root;
     remount the root read-only without recursion after the writable bindings so they keep their
     own permissions. Doing this after the bindings lets bwrap create their mount points first.
     [--unshare-net] puts the command in its own network namespace when network access is denied.
     When only the network is restricted, the host root is bound writable and no filesystem
     confinement is applied. *)
  let command ~program ~cwd ~root ~deny_network ~confine_files ~read_only ~read_only_files
      ~writable ~argv =
    let network_args = if deny_network then [ "--unshare-net" ] else [] in
    if not confine_files then
      let args =
        [ program; "--bind"; "/"; "/"; "--dev"; "/dev"; "--proc"; "/proc" ]
        @ network_args
        @ [ "--chdir"; cwd; "--die-with-parent"; "--" ] @ argv
      in
      (program, args)
    else
      let read_only_args =
        List.concat_map (fun dir -> [ "--ro-bind"; dir; dir ]) read_only
        @ List.concat_map
            (fun (source, target) -> [ "--ro-bind"; source; target ])
            read_only_files
      in
      let writable_args = List.concat_map (fun dir -> [ "--bind"; dir; dir ]) writable in
      let session_args =
        if root = cwd then [ "--bind"; cwd; cwd ]
        else [ "--bind"; root; root; "--bind"; cwd; cwd ]
      in
      let args =
        ([ program ] @ network_args @ [ "--dev"; "/dev"; "--proc"; "/proc" ])
        @ read_only_args
        @ session_args
        @ writable_args
        @ [ "--remount-ro"; "/" ]
        @ [ "--chdir"; cwd; "--die-with-parent"; "--" ]
        @ argv
      in
      (program, args)
end

(* macOS Seatbelt: sandbox-exec with an inline SBPL profile. *)
module Seatbelt : sig
  include MECHANISM

  val sbpl_literal : string -> string
end = struct
  let name = "seatbelt"
  let aliases = [ "seatbelt"; "sandbox-exec"; "sandbox_exec" ]
  let program_name = "sandbox-exec"
  let program_setting = "sandbox.seatbelt"

  let missing =
    "sandbox is enabled but sandbox-exec was not found; it is part of macOS, set \
     sandbox.seatbelt, or disable the sandbox with sandbox=off"

  (* The profile matches resolved paths, so its directories are canonicalized. *)
  let canonical_paths = true
  let system_read_only_dirs = [ "/usr"; "/bin"; "/sbin"; "/etc"; "/System"; "/Library"; "/dev" ]

  (* macOS places per-user temporary directories outside /tmp and passes them to programs in
     TMPDIR; they have to stay writable for programs that honour it. *)
  let extra_writable_dirs () =
    match Paths.getenv_nonempty "TMPDIR" with
    | Some raw -> Option.to_list (bindable_dir raw)
    | None -> []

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
     allowances win. Everything else stays allowed, keeping processes and Mach lookups working
     as they do under bwrap; network sockets are denied when [deny_network] is set. Metadata
     checks are allowed unconditionally so that testing whether a path exists does not fail with
     a permission error; reading file contents outside the listed directories is still denied.
     When only the network is restricted, the profile allows everything else. *)
  let seatbelt_profile ~deny_network ~confine_files ~read_only ~read_only_files ~writable =
    let network_line = if deny_network then [ "(deny network*)" ] else [] in
    if not confine_files then
      String.concat "\n" ([ "(version 1)"; "(allow default)" ] @ network_line) ^ "\n"
    else
      let subpaths dirs =
        List.map (fun dir -> Printf.sprintf "  (subpath %s)" (sbpl_literal dir)) dirs
      in
      let literals paths =
        List.map (fun path -> Printf.sprintf "  (literal %s)" (sbpl_literal path)) paths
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
        [
          "(version 1)";
          "(allow default)";
          "(deny file-read*)";
          "(deny file-write*)";
        ]
        @ network_line
        @ [ "(allow file-read-metadata)" ]
        @ rule "(allow file-read*"
            (subpaths read_only
            @ literals
                (List.concat_map
                   (fun (source, target) ->
                     if source = target then [ source ] else [ source; target ])
                   read_only_files |> dedup []))
        @ rule "(allow file-write*" (subpaths writable @ dev_writes)
      in
      String.concat "\n" lines ^ "\n"

  (* The profile is passed inline to sandbox-exec, which then runs the shell unchanged. *)
  let command ~program ~cwd ~root ~deny_network ~confine_files ~read_only ~read_only_files
      ~writable ~argv =
    let profile =
      if confine_files then
        seatbelt_profile ~deny_network ~confine_files:true
          ~read_only:(dedup [] (root :: cwd :: read_only))
          ~read_only_files
          ~writable:(dedup [] (root :: cwd :: writable))
      else
        seatbelt_profile ~deny_network ~confine_files:false ~read_only:[] ~read_only_files:[]
          ~writable:[]
    in
    (program, [ program; "-p"; profile ] @ argv)
end

(* Mechanisms in the order [sandbox.mechanism=auto] tries them, paired with the module that
   implements each one. *)
let mechanisms : (mechanism * (module MECHANISM)) list =
  [ (Bwrap, (module Bwrap : MECHANISM)); (Seatbelt, (module Seatbelt : MECHANISM)) ]

let spec mechanism = List.assoc mechanism mechanisms

let mechanism_name mechanism =
  let (module M) = spec mechanism in
  M.name

let mechanism_of_string value =
  let value = String.lowercase_ascii (String.trim value) in
  List.find_map
    (fun (mechanism, (module M : MECHANISM)) ->
      if List.mem value M.aliases then Some mechanism else None)
    mechanisms

(* Locate the program for [mechanism]: an explicit [sandbox.bwrap] or [sandbox.seatbelt] path wins
   over a PATH lookup. *)
let program_path cfg mechanism =
  let (module M) = spec mechanism in
  match Config.string_opt cfg M.program_setting with
  | Some raw when String.trim raw <> "" ->
      let path = Paths.expand_home (String.trim raw) in
      if executable path then Some path else None
  | _ -> (
      match Paths.which M.program_name with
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
        (fun (mechanism, _) ->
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

(* True when shell commands and background tasks must not access the network. *)
let network_disabled cfg = Config.bool cfg "no_network"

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
   Everything else, including /home, is inaccessible unless listed in [sandbox.unveil]. *)
let default_read_only_dirs mechanism =
  let (module M) = spec mechanism in
  (M.system_read_only_dirs @ [ Paths.runtime_dir (); Filename.dirname Sys.executable_name ])
  |> List.filter_map (bindable_dir ~canonical:M.canonical_paths)

(* Directories the mechanism needs writable beyond the generic ones. *)
let extra_writable_dirs mechanism =
  let (module M) = spec mechanism in
  M.extra_writable_dirs ()

(* Directories exposed read-only inside the sandbox beyond the default set: [sandbox.unveil]
   (a colon-separated list) adds more, for example project data the agent needs to read. *)
let unveil_dirs cfg ~canonical =
  String.split_on_char ':' (Config.string cfg "sandbox.unveil")
  |> List.filter_map (bindable_dir ~canonical)

(* The user's Git configuration files, exposed read-only so sandboxed Git commands resolve the
   configured identity instead of falling back to the account database. Git reads the file named
   by [GIT_CONFIG_GLOBAL] instead of its default global files, which are
   [$XDG_CONFIG_HOME/git/config] and [$HOME/.gitconfig]. Each entry pairs the resolved source
   path with the path Git looks for inside the sandbox, so a symlinked configuration still
   appears under its configured name. *)
let git_config_files () =
  let normalize raw =
    let expanded = Paths.expand_home (String.trim raw) in
    let absolute =
      if Filename.is_relative expanded then Filename.concat (Sys.getcwd ()) expanded else expanded
    in
    Paths.normalize absolute
  in
  let add acc raw =
    let target = normalize raw in
    match (try Some (Unix.stat target) with Unix.Unix_error _ -> None) with
    | Some st when st.Unix.st_kind = Unix.S_REG ->
        if List.exists (fun (_, seen) -> seen = target) acc then acc
        else (Paths.canonical target, target) :: acc
    | _ -> acc
  in
  let candidates =
    match Sys.getenv_opt "GIT_CONFIG_GLOBAL" with
    | Some value ->
        let value = String.trim value in
        if value = "" then [] else [ value ]
    | None ->
        let home = Paths.home () in
        let xdg =
          match Paths.getenv_nonempty "XDG_CONFIG_HOME" with
          | Some dir -> dir
          | None -> Filename.concat home ".config"
        in
        [ Filename.concat xdg "git/config"; Filename.concat home ".gitconfig" ]
  in
  List.rev (List.fold_left add [] candidates)

(* Build the executable and argv for one shell command with the chosen mechanism. [root] is the
   directory the sandbox confines it to (the daemon's inhabited root); [cwd] is the directory the
   command starts in. *)
let build mechanism program cfg ~cwd ~root ~deny_network ~confine_files ~argv =
  let (module M) = spec mechanism in
  let cwd = Paths.canonical cwd in
  let root = Paths.canonical root in
  let read_only =
    dedup [] (default_read_only_dirs mechanism @ unveil_dirs cfg ~canonical:M.canonical_paths)
  in
  let read_only_files = if confine_files then git_config_files () else [] in
  let writable =
    dedup [] (writable_dirs cfg @ git_worktree_dirs ~cwd:root @ extra_writable_dirs mechanism)
  in
  M.command ~program ~cwd ~root ~deny_network ~confine_files ~read_only ~read_only_files
    ~writable ~argv

(* The error reported when a mechanism is required but its program is missing; [network_only]
   says the requirement comes from [no_network] without filesystem confinement. *)
let missing_message cfg ~network_only =
  match requested_mechanism cfg with
  | Some mechanism ->
      let (module M) = spec mechanism in
      if network_only then
        Printf.sprintf
          "no_network is enabled but %s was not found; install it, set %s, or turn no_network off"
          M.program_name M.program_setting
      else M.missing
  | None ->
      if network_only then
        "no_network is enabled but neither bwrap nor sandbox-exec were found; install bubblewrap, \
         set sandbox.mechanism, or turn no_network off"
      else
        "sandbox is enabled but neither bwrap nor sandbox-exec were found; install bubblewrap, set \
         sandbox.mechanism, or disable the sandbox with sandbox=off"

(* Build the executable and argv for one shell command, wrapping it in the configured sandbox
   when a mechanism is available. [root] defaults to [cwd] and names the directory whose tree
   stays accessible inside the sandbox. When only network access is denied, the mechanism wraps
   the command without confining the filesystem. *)
let command ?root cfg ~cwd ~shell ~argv =
  let root = Option.value root ~default:cwd in
  let deny_network = network_disabled cfg in
  let confine_files = enabled cfg in
  if (not confine_files) && not deny_network then Ok (shell, argv)
  else
    match resolve cfg with
    | Some (mechanism, program) ->
        Ok
          (build mechanism program cfg ~cwd ~root ~deny_network ~confine_files ~argv)
    | None -> Error (missing_message cfg ~network_only:(not confine_files))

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

let write_allowed ?root cfg ~cwd path =
  if not (enabled cfg) then true
  else
    let root = Paths.canonical (Option.value root ~default:cwd) in
    Paths.is_subpath ~root (resolved_write_target ~cwd path)
