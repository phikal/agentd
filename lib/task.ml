(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Background shell tasks. Each task runs a command in its own process group and collects
   combined stdout/stderr. Tasks are owned by the daemon and bound to the session that started
   them, so another client cannot observe or kill them. *)

open Eio.Std

type status = Running | Exited of int | Signaled of int

type t = {
  id : string;
  name : string option;
  session_id : string;
  command : string;
  mutable status : status;
  mutable pid : int option;
  output : Buffer.t;
  mutable read_pos : int;
  mutable announced : bool;
  mutex : Eio.Mutex.t;
  cond : Eio.Condition.t;
}

type registry = {
  tasks : (string, t) Hashtbl.t;
  names : (string, string) Hashtbl.t;
  mutable next_id : int;
  max_running : int;
}

let create_registry ~max_running = { tasks = Hashtbl.create 8; names = Hashtbl.create 8; next_id = 1; max_running }

let status_text = function
  | Running -> "running"
  | Exited 0 -> "exited 0"
  | Exited n -> Printf.sprintf "exited %d" n
  | Signaled s -> Printf.sprintf "killed by signal %s" (Child.signal_name s)

let is_running task = Eio.Mutex.use_ro task.mutex (fun () -> task.status = Running)

let running_count registry =
  Hashtbl.fold (fun _ task acc -> if is_running task then acc + 1 else acc) registry.tasks 0

let validate_name registry name =
  if name = "" then Error "task name must not be empty"
  else if String.length name > 32 then Error "task name must be at most 32 characters"
  else if not (String.for_all (fun c -> (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '-' || c = '_') name) then
    Error "task name may contain only letters, digits, '-' and '_'"
  else if Hashtbl.mem registry.tasks name || Hashtbl.mem registry.names name then
    Error (Printf.sprintf "a task named %s already exists" name)
  else Ok ()

let lookup registry id =
  match Hashtbl.find_opt registry.tasks id with
  | Some task -> Some task
  | None -> (
      match Hashtbl.find_opt registry.names id with
      | Some real_id -> Hashtbl.find_opt registry.tasks real_id
      | None -> None)

let unregister registry task =
  Hashtbl.remove registry.tasks task.id;
  (match task.name with Some name -> Hashtbl.remove registry.names name | None -> ());
  ()

let register registry task =
  Hashtbl.add registry.tasks task.id task;
  (match task.name with Some name -> Hashtbl.add registry.names name task.id | None -> ());
  ()

let next_id registry =
  let id = Printf.sprintf "t%d" registry.next_id in
  registry.next_id <- registry.next_id + 1;
  id

(* ---- Output sink ---- *)

type sink_state = { task : t }

let output_sink task =
  let module S = struct
    type t = sink_state

    let single_write (_ : t) bufs =
      let total = List.fold_left (fun acc c -> acc + Cstruct.length c) 0 bufs in
      Eio.Mutex.use_rw ~protect:false task.mutex (fun () ->
          List.iter (fun c -> Buffer.add_string task.output (Cstruct.to_string c)) bufs);
      Eio.Condition.broadcast task.cond;
      total

    let copy (state : t) ~src = Eio.Flow.Pi.simple_copy ~single_write state ~src
  end in
  Eio.Resource.T ({ task }, Eio.Flow.Pi.sink (module S))

(* ---- Process launch ---- *)

let shell_command () =
  match Paths.getenv_nonempty "AGENTD_BASH_SHELL" with
  | Some shell -> (shell, [| shell; "-c" |])
  | None ->
      let shell = Paths.shell () in
      (shell, [| shell; "-c" |])

(* Tool commands need the user's build environment, not the daemon's provider keys. *)
let environment_with ~cfg overrides =
  let keys =
    Config.all_providers cfg |> List.filter_map (fun (d : Config.provider_def) -> d.api_key_env)
  in
  let excluded = keys @ List.map fst overrides in
  let inherited =
    Unix.environment () |> Array.to_list
    |> List.filter (fun entry ->
           match String.index_opt entry '=' with
           | Some i ->
               let name = String.sub entry 0 i in
               not (List.mem name excluded
                    || (String.starts_with ~prefix:Config.provider_env_prefix name
                        && String.ends_with ~suffix:"_HEADERS" name))
           | None -> true)
  in
  Array.of_list (inherited @ List.map (fun (k, v) -> k ^ "=" ^ v) overrides)

(* Resolve the executable and argv for a shell command, wrapping it in the configured
   filesystem sandbox when available. [root] is the sandbox boundary and defaults to [cwd]. *)
let prepare_command ~root ~(cfg : Config.t) ~cwd ~command =
  let shell, argv_prefix = shell_command () in
  let argv = Array.to_list argv_prefix @ [ command ] in
  Sandbox.command ~root cfg ~cwd ~shell ~argv

let launch ~cfg ~env_overrides ~(env : Eio_unix.Stdenv.base) ~(daemon_sw : Switch.t) ~cwd
    ~executable ~argv ~(task : t) =
  let child_env = environment_with ~cfg env_overrides in
  Fiber.fork ~sw:daemon_sw (fun () ->
      try
        Switch.run @@ fun task_sw ->
        let r, w = Eio_unix.pipe task_sw in
        let null_fd = Unix.openfile "/dev/null" [ Unix.O_RDONLY ] 0 in
        let null = Eio_unix.Fd.of_unix ~sw:task_sw ~close_unix:true null_fd in
        let w_fd = Eio_unix.Resource.fd w in
        let mgr = Eio.Stdenv.process_mgr env in
        let cwd_path = Eio.Path.( / ) (Eio.Stdenv.fs env) cwd in
        let executable, argv = Child.wrap ~executable ~argv in
        let proc =
          Eio_unix.Process.spawn_unix ~sw:task_sw mgr ~cwd:cwd_path ~pgid:0
            ~fds:
              [ (0, null, `Blocking); (1, w_fd, `Blocking); (2, w_fd, `Blocking) ]
            ~env:child_env ~executable argv
        in
        Eio.Mutex.use_rw ~protect:false task.mutex (fun () ->
            task.pid <- Some (Eio.Process.pid proc));
        Eio.Flow.close w;
        let reader_done, reader_u = Promise.create () in
        Fiber.fork ~sw:task_sw (fun () ->
            (try Eio.Flow.copy r (output_sink task) with _ -> ());
            Promise.resolve reader_u ());
        let exit_status =
          try Eio.Process.await proc
          with _ -> `Signaled Sys.sigkill
        in
        (* Give the reader a short window to drain what the child wrote before exit. *)
        (try
           Fiber.first
             (fun () ->
               Promise.await reader_done;
               ())
             (fun () -> Eio.Time.sleep (Eio.Stdenv.clock env) 0.5)
         with _ -> ());
        let status =
          match exit_status with `Exited n -> Exited n | `Signaled s -> Signaled s
        in
        Eio.Mutex.use_rw ~protect:false task.mutex (fun () -> task.status <- status);
        Eio.Condition.broadcast task.cond
      with exn ->
        (* Report the failure through the task output: the daemon itself never writes to the
           console, so the client decides what to show. *)
        Eio.Mutex.use_rw ~protect:false task.mutex (fun () ->
            Buffer.add_string task.output
              (Printf.sprintf "task %s failed: %s\n" task.id (Printexc.to_string exn));
            if task.status = Running then task.status <- Signaled 0);
        Eio.Condition.broadcast task.cond)

let create_task ~registry ~session_id ?name ~command () =
  let id = next_id registry in
  let name =
    match name with
    | Some n when n <> "" && not (Hashtbl.mem registry.names n) && not (Hashtbl.mem registry.tasks n) -> Some n
    | _ -> None
  in
  {
    id;
    name;
    session_id;
    command;
    status = Running;
    pid = None;
    output = Buffer.create 1024;
    read_pos = 0;
    announced = false;
    mutex = Eio.Mutex.create ();
    cond = Eio.Condition.create ();
  }

(* Wait until the task finishes, the deadline passes, cancellation is requested, or [stop]
   reports something else worth reacting to (new output, another finished task). *)
let wait_until ?(stop = fun () -> false) ~clock ~cancel ~deadline task =
  let rec loop () =
    Cancel.check cancel;
    if Eio.Mutex.use_ro task.mutex (fun () -> task.status <> Running) then ()
    else if stop () then ()
    else if Eio.Time.now clock >= deadline then ()
    else begin
      let remaining = deadline -. Eio.Time.now clock in
      Eio.Time.sleep clock (Float.min 0.05 (Float.max 0.001 remaining));
      loop ()
    end
  in
  loop ()

(* Whether output has arrived since the last [take_output]. *)
let has_output task =
  Eio.Mutex.use_ro task.mutex (fun () -> Buffer.length task.output > task.read_pos)

(* Whether any task of [session_id] finished without its report being delivered yet. *)
let has_pending_report ~session_id registry =
  Hashtbl.fold
    (fun _ task acc ->
      acc
      || (task.session_id = session_id
         && (not task.announced)
         && Eio.Mutex.use_ro task.mutex (fun () -> task.status <> Running)))
    registry.tasks false

let take_output task =
  Eio.Mutex.use_rw ~protect:false task.mutex (fun () ->
      let s = Buffer.contents task.output in
      let start = min task.read_pos (String.length s) in
      task.read_pos <- String.length s;
      String.sub s start (String.length s - start))

let format_report task output =
  let status = Eio.Mutex.use_ro task.mutex (fun () -> task.status) in
  let label =
    match task.name with
    | Some name -> Printf.sprintf "%s (%s)" name task.id
    | None -> task.id
  in
  let body = if output = "" then "" else "\n" ^ output in
  Printf.sprintf "%s: %s%s" label (status_text status) body

let signal_group task signum =
  match Eio.Mutex.use_ro task.mutex (fun () -> task.pid) with
  | None -> ()
  | Some pid -> ( try Unix.kill (-pid) signum with Unix.Unix_error _ -> (try Unix.kill pid signum with Unix.Unix_error _ -> ()))

let kill ~(env : Eio_unix.Stdenv.base) ~(daemon_sw : Switch.t) task =
  signal_group task Sys.sigterm;
  Fiber.fork ~sw:daemon_sw (fun () ->
      Eio.Time.sleep (Eio.Stdenv.clock env) 2.0;
      if is_running task then signal_group task Sys.sigkill)

(* Tasks that finished since the last check, formatted as model-facing notes. *)
let drain_finished ~session_id registry =
  let finished =
    Hashtbl.fold
      (fun _ task acc ->
        if task.session_id = session_id
           && (not task.announced)
           && Eio.Mutex.use_ro task.mutex (fun () -> task.status <> Running)
        then task :: acc
        else acc)
      registry.tasks []
  in
  List.filter_map
    (fun task ->
      task.announced <- true;
      let output = take_output task in
      Some (format_report task output))
    (List.sort (fun a b -> compare a.id b.id) finished)
