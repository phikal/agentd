(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Optional bubblewrap sandbox for tool execution. When active, shell commands and background
   tasks run with the whole filesystem read-only except the session working directory, so the
   agent cannot write outside the directory it was started in. The daemon itself, its provider
   connections, executable hooks, and the client/daemon Unix sockets stay outside the sandbox,
   keeping model requests, hooks, and client and daemon-to-daemon communication working, and
   reads remain unrestricted. The native write and edit tools also refuse paths outside the
   session directory, including symlinked parents.

   Controlled by [sandbox] (AGENTD_SANDBOX): auto enables the sandbox when bwrap is found, on
   requires it (the bash tool reports an error when it is missing), and off disables it;
   [sandbox.bwrap] (AGENTD_SANDBOX_BWRAP) names the binary. The daemon resolves the setting, so
   restart a daemon for environment-variable changes to take effect; a config.json change is
   picked up on the next run. *)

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

(* A directory worth binding writable inside the sandbox: an existing directory that is not
   the root (binding / writable would undo the read-only mount). *)
let bindable_dir raw =
  let dir = Paths.canonical (Paths.expand_home (String.trim raw)) in
  if String.length dir > 1 && Sys.file_exists dir && Sys.is_directory dir then Some dir else None

(* Directories kept writable inside the sandbox besides [cwd]. /tmp is always included because
   many programs (git, shells, compilers) need a writable temporary directory; [sandbox.writable]
   (a colon-separated list) adds more. *)
let writable_dirs cfg =
  let configured =
    String.split_on_char ':' (Config.string cfg "sandbox.writable")
    |> List.filter_map bindable_dir
  in
  let rec dedup acc = function
    | [] -> List.rev acc
    | dir :: rest -> dedup (if List.mem dir acc then acc else dir :: acc) rest
  in
  let always_tmp = match bindable_dir "/tmp" with Some dir -> [ dir ] | None -> [] in
  dedup [] (always_tmp @ configured)

(* Build the executable and argv for one shell command. The sandbox keeps reading and Unix
   socket connections working (the root filesystem is only remounted read-only), so commands
   that talk to other processes or the daemon keep working; only filesystem writes outside
   [cwd] and the writable directories are denied. *)
let command cfg ~cwd ~shell ~argv =
  match mode cfg with
  | Off -> Ok (shell, argv)
  | mode -> (
      match bwrap_path cfg with
      | Some bwrap ->
          let cwd = Paths.canonical cwd in
          let bindings =
            List.concat_map (fun dir -> [ "--bind"; dir; dir ]) (writable_dirs cfg)
          in
          let args =
            [
              bwrap;
              "--ro-bind";
              "/";
              "/";
              "--dev";
              "/dev";
              "--proc";
              "/proc";
              "--bind";
              cwd;
              cwd;
            ]
            @ bindings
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
