(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Filesystem paths, XDG directories, and small file helpers. *)

let getenv name = Sys.getenv_opt name
let getenv_nonempty name = match Sys.getenv_opt name with Some "" | None -> None | Some v -> Some v

let home () =
  match getenv_nonempty "HOME" with
  | Some h -> h
  | None -> (try (Unix.getpwuid (Unix.getuid ())).Unix.pw_dir with _ -> "/")

let xdg ~var ~fallback =
  match getenv_nonempty var with Some v -> v | None -> Filename.concat (home ()) fallback

let config_dir () = Filename.concat (xdg ~var:"XDG_CONFIG_HOME" ~fallback:".config") "agentd"
let cache_dir () = Filename.concat (xdg ~var:"XDG_CACHE_HOME" ~fallback:".cache") "agentd"
let state_dir () = Filename.concat (xdg ~var:"XDG_STATE_HOME" ~fallback:".local/state") "agentd"

(* Shared documentation cache, holding reference material fetched from the network so every
   local agentd agent can reuse it instead of fetching it again. *)
let docs_cache_dir () = Filename.concat (cache_dir ()) "docs"

let runtime_dir () =
  match getenv_nonempty "XDG_RUNTIME_DIR" with
  | Some dir -> Filename.concat dir "agentd"
  | None -> Filename.concat (state_dir ()) "run"

let config_script () = Filename.concat (config_dir ()) "config.sh"

(* Paths are private by default. [shared] leaves the permissions of files and directories
   created in the user's workspace to the umask. *)
let rec mkdir_p ?(shared = false) path =
  if path = "" || path = "/" then ()
  else if Sys.file_exists path then ()
  else begin
    mkdir_p ~shared (Filename.dirname path);
    try
      Unix.mkdir path (if shared then 0o777 else 0o700);
      if not shared then Unix.chmod path 0o700
    with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
  end

(* Create a private directory, but never silently repair an existing one: its owner and mode
   are security boundaries for the sockets and registry files it contains. *)
let ensure_private_dir path =
  try
    mkdir_p path;
    let stat = Unix.lstat path in
    if stat.Unix.st_kind <> Unix.S_DIR then
      Error (Printf.sprintf "%s is not a directory" path)
    else if stat.Unix.st_uid <> Unix.geteuid () then
      Error (Printf.sprintf "%s is not owned by the current user" path)
    else if stat.Unix.st_perm <> 0o700 then
      Error (Printf.sprintf "%s has mode %04o; expected 0700" path stat.Unix.st_perm)
    else Ok ()
  with Unix.Unix_error (error, _, _) ->
    Error (Printf.sprintf "cannot use %s: %s" path (Unix.error_message error))

(* Create the shared documentation cache when it is missing and return its path. Directories
   follow the umask rather than being private, so a cache pointed at a system-wide location with
   XDG_CACHE_HOME stays usable by every agent on the machine. *)
let ensure_docs_cache_dir () =
  let dir = docs_cache_dir () in
  try
    mkdir_p ~shared:true dir;
    if Sys.is_directory dir then Some dir else None
  with Sys_error _ | Unix.Unix_error _ -> None

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () ->
      let len = in_channel_length ic in
      really_input_string ic len)

let read_file_opt path = try Some (read_file path) with Sys_error _ | Unix.Unix_error _ -> None

let write_file path content =
  let fd, created =
    try
      (Unix.openfile path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL ] 0o600, true)
    with Unix.Unix_error (Unix.EEXIST, _, _) ->
      (Unix.openfile path [ Unix.O_WRONLY; Unix.O_TRUNC ] 0, false)
  in
  Fun.protect
    ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
    (fun () ->
      if created then Unix.fchmod fd 0o600;
      let oc = Unix.out_channel_of_descr fd in
      set_binary_mode_out oc true;
      output_string oc content;
      flush oc;
      close_out oc)

let write_file_atomic ?(shared = false) path content =
  let dir = Filename.dirname path in
  mkdir_p ~shared dir;
  (* [None] keeps whatever the umask gives a new file. *)
  let mode =
    match Unix.stat path with
    | stat -> Some stat.Unix.st_perm
    | exception Unix.Unix_error _ -> if shared then None else Some 0o600
  in
  let create_mode = if mode = None then 0o666 else 0o600 in
  (* Exclusive creation avoids following a temporary-file symlink planted by another process. *)
  let rec temporary attempt =
    let tmp = Printf.sprintf "%s.tmp.%d.%s" path (Unix.getpid ()) (Ids.uuid ()) in
    try
      let fd = Unix.openfile tmp [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL ] create_mode in
      Option.iter (Unix.fchmod fd) mode;
      (tmp, fd)
    with Unix.Unix_error (Unix.EEXIST, _, _) when attempt < 100 -> temporary (attempt + 1)
  in
  let tmp, fd = temporary 0 in
  Fun.protect
    ~finally:(fun () ->
      (try Unix.close fd with Unix.Unix_error _ -> ());
      if Sys.file_exists tmp then try Sys.remove tmp with Sys_error _ -> ())
    (fun () ->
      let oc = Unix.out_channel_of_descr fd in
      set_binary_mode_out oc true;
      output_string oc content;
      flush oc;
      close_out oc;
      Unix.rename tmp path)

(* Resolve symlinks when possible, and normalize lexically otherwise. *)
let canonical path =
  let expanded = if Filename.is_relative path then Filename.concat (Sys.getcwd ()) path else path in
  try Unix.realpath expanded with Unix.Unix_error _ -> expanded

let normalize path =
  let absolute = if Filename.is_relative path then Filename.concat (Sys.getcwd ()) path else path in
  let parts = String.split_on_char '/' absolute in
  let rec fold acc = function
    | [] -> List.rev acc
    | "" :: rest | "." :: rest -> fold acc rest
    | ".." :: rest -> fold (match acc with [] -> [] | _ :: t -> t) rest
    | part :: rest -> fold (part :: acc) rest
  in
  "/" ^ String.concat "/" (fold [] parts)

let is_subpath ~root path =
  let root = if String.length root > 1 && root.[String.length root - 1] = '/' then String.sub root 0 (String.length root - 1) else root in
  path = root
  || (String.length path > String.length root
      && String.sub path 0 (String.length root) = root
      && path.[String.length root] = '/')

(* Whether [path] is an editor sidecar or has one belonging to it. *)
let editor_lock path =
  let dir = Filename.dirname path in
  let name = Filename.basename path in
  let vim_extension extension =
    String.length extension = 3 && extension.[0] = 's'
    &&
    let second = extension.[1] and last = extension.[2] in
    second >= 'a' && second <= 'w' && last >= 'a' && last <= 'z'
    && (second < 'w' || last <= 'p')
  in
  let vim_name file_name =
    match String.rindex_opt file_name '.' with
    | Some dot when dot > 0 && String.length file_name - dot = 4 ->
        vim_extension (String.sub file_name (dot + 1) 3)
    | _ -> false
  in
  let emacs_name file_name =
    let file_length = String.length file_name in
    (file_length >= 3 && file_name.[0] = '.' && file_name.[1] = '#')
    || (file_length >= 3 && file_name.[0] = '#' && file_name.[file_length - 1] = '#')
    || String.ends_with ~suffix:"~" file_name
  in
  let emacs_version file_name =
    let prefix = name ^ ".~" in
    let prefix_length = String.length prefix in
    String.starts_with ~prefix file_name && String.ends_with ~suffix:"~" file_name
    && String.length file_name > prefix_length + 1
    &&
    let version =
      String.sub file_name prefix_length (String.length file_name - prefix_length - 1)
    in
    let version_char c =
      (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
      || (c >= '0' && c <= '9') || String.contains "-:#@^._" c
    in
    let digits string =
      String.for_all (fun c -> c >= '0' && c <= '9') string
    in
    match String.index_opt version '~' with
    | None -> String.for_all version_char version
    | Some tilde ->
        tilde > 0 && tilde + 1 < String.length version
        && String.for_all version_char (String.sub version 0 tilde)
        && digits
             (String.sub version (tilde + 1) (String.length version - tilde - 1))
  in
  let direct = emacs_name name || vim_name name in
  if direct then true
  else
    (* Directory entries include dangling symlinks, unlike [Sys.file_exists]. *)
    let entries = try Sys.readdir dir with _ -> [||] in
    let emacs_sidecar entry =
      entry = ".#" ^ name || entry = "#" ^ name ^ "#" || entry = name ^ "~"
      || emacs_version entry
    in
    let vim_sidecar entry =
      let bases = [ name; "." ^ name ] in
      List.exists
        (fun base ->
          let prefix = base ^ "." in
          String.starts_with ~prefix entry
          &&
          let extension =
            String.sub entry (String.length prefix)
              (String.length entry - String.length prefix)
          in
          vim_extension extension)
        bases
    in
    Array.exists (fun entry -> emacs_sidecar entry || vim_sidecar entry) entries

let expand_home path =
  if path = "~" then home ()
  else if String.length path >= 2 && path.[0] = '~' && path.[1] = '/' then
    Filename.concat (home ()) (String.sub path 2 (String.length path - 2))
  else path

(* Resolve a user-supplied path against a working directory. *)
let resolve ~cwd path =
  let path = expand_home path in
  if Filename.is_relative path then normalize (Filename.concat cwd path) else normalize path

let display_path path =
  let h = home () in
  if path = h then "~"
  else if String.length path > String.length h && String.sub path 0 (String.length h) = h && path.[String.length h] = '/'
  then "~" ^ String.sub path (String.length h) (String.length path - String.length h)
  else path

let md5_hex s = Digest.to_hex (Digest.string s)

let slug_of_path path =
  let buf = Buffer.create (String.length path) in
  String.iter
    (fun c ->
      if (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '.'
         || c = '_' || c = '-'
      then Buffer.add_char buf c
      else Buffer.add_char buf '-')
    path;
  let slug = Buffer.contents buf in
  let slug = String.trim slug in
  let slug = if String.length slug > 60 then String.sub slug 0 60 else slug in
  let slug = if slug = "" then "root" else slug in
  Printf.sprintf "%s-%s" slug (String.sub (md5_hex path) 0 8)

let sessions_dir ~cwd = Filename.concat (Filename.concat (state_dir ()) "sessions") (slug_of_path cwd)

let prune_old_files ~days dir =
  let cutoff = Unix.gettimeofday () -. (float_of_int days *. 86400.) in
  match (try Some (Sys.readdir dir) with Sys_error _ -> None) with
  | None -> ()
  | Some entries ->
      Array.iter
        (fun name ->
          let path = Filename.concat dir name in
          match (try Some (Unix.stat path) with Unix.Unix_error _ -> None) with
          | Some st when st.Unix.st_mtime < cutoff -> (try Sys.remove path with _ -> ())
          | _ -> ())
        entries

let which name =
  let path = Option.value (getenv "PATH") ~default:"/usr/local/bin:/usr/bin:/bin" in
  let rec search = function
    | [] -> None
    | dir :: rest ->
        let candidate = Filename.concat dir name in
        if Sys.file_exists candidate && not (Sys.is_directory candidate) then Some candidate
        else search rest
  in
  search (String.split_on_char ':' path)

let shell () =
  if Sys.file_exists "/bin/bash" then "/bin/bash"
  else match which "sh" with Some p -> p | None -> "/bin/sh"
