(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Daemon registry: which directory each agentd inhabits, where its socket lives, and how
   requests resolve to the closest inhabiting daemon. Residence is determined by the longest
   matching directory root; roots may nest, and duplicate roots are refused. Nested daemons form
   a group rooted at the topmost ancestor; each daemon carries an optional agent name used to
   address it in group messages. *)

type daemon = {
  id : string;
  root : string;
  socket : string;
  pid : int;
  started : float;
  name : string option;
}

let runtime_dir () = Paths.runtime_dir ()
let registry_dir () = Filename.concat (runtime_dir ()) "daemons"
let lock_file () = Filename.concat (runtime_dir ()) "daemons.lock"

let socket_for_root root =
  Filename.concat (runtime_dir ()) ("d-" ^ String.sub (Paths.md5_hex root) 0 16 ^ ".sock")

let entry_file_for_root root =
  Filename.concat (registry_dir ()) (String.sub (Paths.md5_hex root) 0 16 ^ ".json")

let to_json (d : daemon) : Jsonu.t =
  Jsonu.obj
    ([
       Jsonu.field "id" (`String d.id);
       Jsonu.field "root" (`String d.root);
       Jsonu.field "socket" (`String d.socket);
       Jsonu.field "pid" (`Int d.pid);
       Jsonu.field "started" (`Float d.started);
     ]
    @ [ Jsonu.f_string "name" d.name ])

let of_json json =
  match
    ( Jsonu.get_string "id" json,
      Jsonu.get_string "root" json,
      Jsonu.get_string "socket" json,
      Jsonu.get_int "pid" json )
  with
  | Some id, Some root, Some socket, Some pid ->
      Some
        {
          id;
          root;
          socket;
          pid;
          started = Option.value (Jsonu.get_float "started" json) ~default:0.;
          name = Jsonu.get_string "name" json;
        }
  | _ -> None

exception Unsafe_runtime_dir of string

let ensure_runtime_dir () = Paths.ensure_private_dir (runtime_dir ())

let with_lock f =
  (match ensure_runtime_dir () with
  | Ok () -> ()
  | Error message -> raise (Unsafe_runtime_dir message));
  let fd = Unix.openfile (lock_file ()) [ Unix.O_CREAT; Unix.O_RDWR ] 0o600 in
  (try Unix.fchmod fd 0o600 with Unix.Unix_error _ -> ());
  Fun.protect
    ~finally:(fun () -> Unix.close fd)
    (fun () ->
      Unix.lockf fd Unix.F_LOCK 0;
      Fun.protect
        ~finally:(fun () -> try Unix.lockf fd Unix.F_ULOCK 0 with Unix.Unix_error _ -> ())
        f)

(* Read-only lock acquisition for callers that may run inside a filesystem sandbox where the
   runtime directory is read-only. Writes still go through [with_lock]. *)
let with_read_lock f =
  let lock = lock_file () in
  match (try Some (Unix.openfile lock [ Unix.O_RDONLY ] 0) with Unix.Unix_error _ -> None) with
  | Some fd ->
      Fun.protect
        ~finally:(fun () -> Unix.close fd)
        (fun () ->
          (try Unix.lockf fd Unix.F_RLOCK 0 with Unix.Unix_error _ -> ());
          Fun.protect
            ~finally:(fun () -> try Unix.lockf fd Unix.F_ULOCK 0 with Unix.Unix_error _ -> ())
            f)
  | None -> f ()

let pid_alive pid =
  try
    Unix.kill pid 0;
    true
  with
  | Unix.Unix_error (Unix.ESRCH, _, _) -> false
  | Unix.Unix_error (Unix.EPERM, _, _) -> true
  | _ -> false

let alive (d : daemon) = pid_alive d.pid && Sys.file_exists d.socket

let read_entries () =
  let dir = registry_dir () in
  match (try Some (Sys.readdir dir) with Sys_error _ -> None) with
  | None -> []
  | Some names ->
      Array.to_list names
      |> List.filter (fun name -> Filename.check_suffix name ".json")
      |> List.filter_map (fun name ->
             match Paths.read_file_opt (Filename.concat dir name) with
             | Some text -> Option.bind (Jsonu.parse_opt text) of_json
             | None -> None)

(* Remove entries whose process is gone or whose socket vanished. *)
let clean_locked () =
  let dir = registry_dir () in
  read_entries ()
  |> List.iter (fun d ->
         if not (alive d) then begin
           (try Sys.remove (Filename.concat dir (String.sub (Paths.md5_hex d.root) 0 16 ^ ".json"))
            with Sys_error _ -> ());
           (try Sys.remove d.socket with Sys_error _ -> ())
         end)

let list () = with_read_lock (fun () -> clean_locked (); read_entries ())

(* Write an entry while the caller holds the registry lock. *)
let write_entry_locked (d : daemon) =
  Paths.mkdir_p (registry_dir ());
  (try Unix.chmod (registry_dir ()) 0o700 with Unix.Unix_error _ -> ());
  Paths.write_file_atomic (entry_file_for_root d.root) (Jsonu.to_string (to_json d));
  (try Unix.chmod (entry_file_for_root d.root) 0o600 with Unix.Unix_error _ -> ())

let register (d : daemon) =
  with_lock (fun () ->
      clean_locked ();
      let existing = read_entries () in
      match List.find_opt (fun e -> e.root = d.root) existing with
      | Some e ->
          Error (Printf.sprintf "a daemon already inhabits %s (pid %d)" e.root e.pid)
      | None ->
          write_entry_locked d;
          Ok ())

let unregister (d : daemon) =
  with_lock (fun () ->
      (try Sys.remove (entry_file_for_root d.root) with Sys_error _ -> ());
      (try
         if Sys.file_exists d.socket then begin
           (* Only remove the socket if it still belongs to this daemon's path. *)
           Unix.unlink d.socket
         end
       with Unix.Unix_error _ | Sys_error _ -> ());
      ())

let owner_of path =
  let path = Paths.normalize path in
  let best =
    List.fold_left
      (fun best (d : daemon) ->
        if Paths.is_subpath ~root:d.root path then
          match best with
          | None -> Some d
          | Some b when String.length d.root > String.length b.root -> Some d
          | _ -> best
        else best)
      None
      (list ())
  in
  best

(* The nearest ancestor daemon among [entries] for [root]. *)
let parent_of_entries entries root =
  let root = Paths.normalize root in
  let parent_path = Filename.dirname root in
  if parent_path = root then None
  else
    List.fold_left
      (fun best (d : daemon) ->
        if d.root <> root && Paths.is_subpath ~root:d.root parent_path then
          match best with
          | None -> Some d
          | Some b when String.length d.root > String.length b.root -> Some d
          | _ -> best
        else best)
      None entries

let parent_of root = parent_of_entries (list ()) root

(* The topmost daemon of the containment tree containing [d]. *)
let rec leader_of_entries entries (d : daemon) =
  match parent_of_entries entries d.root with
  | Some parent when parent.id <> d.id -> leader_of_entries entries parent
  | _ -> d

let group_members_for entries (self : daemon) =
  let leader = leader_of_entries entries self in
  ( leader,
    List.filter (fun (d : daemon) -> (leader_of_entries entries d).id = leader.id) entries )

(* The name an agent is addressed by in its group: its configured name when it has one, else its
   directory root relative to the group leader. *)
let relative_root ~leader_root root =
  let leader_root = Paths.normalize leader_root in
  let root = Paths.normalize root in
  if root = leader_root then
    if leader_root = "/" then "/" else Filename.basename leader_root
  else
    let prefix = if leader_root = "/" then "/" else leader_root ^ "/" in
    if String.starts_with ~prefix root then
      String.sub root (String.length prefix) (String.length root - String.length prefix)
    else Filename.basename root

let agent_name ~leader (d : daemon) =
  match d.name with
  | Some name when String.trim name <> "" -> String.trim name
  | _ -> relative_root ~leader_root:leader.root d.root

let children_of root =
  let root = Paths.normalize root in
  List.filter (fun (d : daemon) -> d.root <> root && Paths.is_subpath ~root d.root) (list ())

let find_by_root root =
  let root = Paths.normalize root in
  List.find_opt (fun (d : daemon) -> d.root = root) (list ())

let find_by_id id = List.find_opt (fun (d : daemon) -> d.id = id) (list ())
