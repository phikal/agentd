(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Client-side connection management and RPC helpers. *)

let next_id =
  let counter = ref 0 in
  fun () ->
    incr counter;
    !counter

let shell_quote s =
  "'" ^ String.concat "'\\''" (String.split_on_char '\'' s) ^ "'"

let find_agentd_binary () =
  match Paths.getenv_nonempty "AGENTD_BIN" with
  | Some path -> path
  | None -> (
      let dir = Filename.dirname Sys.executable_name in
      let candidates = [ Filename.concat dir "agentd"; Filename.concat dir "agentd.exe" ] in
      match List.find_opt (fun p -> Sys.file_exists p && not (Sys.is_directory p)) candidates with
      | Some path -> path
      | None -> Option.value (Paths.which "agentd") ~default:"agentd")

let spawn_daemon ~(env : Eio_unix.Stdenv.base) ~root =
  let exe = find_agentd_binary () in
  (* Start the daemon in its own session and process group so terminal signals sent to the
     client (Ctrl-C's SIGINT, SIGHUP) do not stop it while a run is in flight. *)
  let detach =
    match Paths.which "setsid" with
    | Some setsid -> shell_quote setsid ^ " "
    | None -> ""
  in
  let cmd =
    Printf.sprintf "%s%s --root %s </dev/null >/dev/null 2>&1 &"
      detach (shell_quote exe) (shell_quote root)
  in
  try Eio.Process.run (Eio.Stdenv.process_mgr env) [ "/bin/sh"; "-c"; cmd ]
  with _ -> ()

(* Resolve the closest daemon for [cwd], starting one at the git root (or cwd) if none owns it.
   Returns the daemon record and the connection handle callback result. *)
let with_daemon ~(env : Eio_unix.Stdenv.base) ~cwd (f : Protocol.conn -> Registry.daemon -> 'a)
    : ('a, string) result =
  let cwd = Paths.canonical cwd in
  let clock = Eio.Stdenv.clock env in
  let net = Eio.Stdenv.net env in
  let rec try_connect attempts spawned =
    match Registry.owner_of cwd with
    | Some daemon -> (
        try
          Ok
            (Eio.Switch.run @@ fun sw ->
            let flow = Eio.Net.connect ~sw net (`Unix daemon.socket) in
            Protocol.with_connection
              (flow :> [> Eio.Flow.two_way_ty ] Eio.Resource.t)
              (fun conn -> f conn daemon))
        with Eio.Io _ | Unix.Unix_error _ | End_of_file ->
          if attempts <= 0 then Error "cannot connect to agentd"
          else begin
            Eio.Time.sleep clock 0.05;
            try_connect (attempts - 1) spawned
          end)
    | None ->
        if attempts <= 0 then Error "no agentd running for this directory"
        else if not spawned then begin
          let root =
            match Prompt.git_root cwd with Some root -> root | None -> cwd
          in
          spawn_daemon ~env ~root;
          let rec wait_ready n =
            if n <= 0 then ()
            else
              match Registry.owner_of cwd with
              | Some _ -> ()
              | None ->
                  Eio.Time.sleep clock 0.05;
                  wait_ready (n - 1)
          in
          wait_ready 80;
          try_connect (attempts - 1) true
        end
        else begin
          Eio.Time.sleep clock 0.05;
          try_connect (attempts - 1) spawned
        end
  in
  try_connect 80 false

let call conn ~method_name ~params : (Jsonu.t, string) result =
  let id = next_id () in
  Protocol.send conn (Protocol.request ~id ~method_name ~params ());
  let rec loop () =
    match Protocol.recv conn with
    | None -> Error "agentd closed the connection"
    | Some msg ->
        if Jsonu.get_int "id" msg <> Some id then loop ()
        else (
          match Jsonu.member "event" msg with
          | Some _ -> loop ()
          | None -> (
              match Jsonu.get_bool "ok" msg with
              | Some true -> Ok (Option.value (Jsonu.get_obj "result" msg) ~default:(`Assoc []))
              | Some false ->
                  Error (Option.value (Jsonu.get_string "error" msg) ~default:"request failed")
              | None -> loop ()))
  in
  loop ()

(* Outcome of a streaming request. [Disconnected] means the connection went away before the
   final response; callers use it to re-attach instead of failing the run. *)
type stream_result =
  | Completed of Jsonu.t
  | Failed of string
  | Disconnected

let stream conn ~method_name ~params ~(on_event : Jsonu.t -> unit) : stream_result =
  let id = next_id () in
  Protocol.send conn (Protocol.request ~id ~method_name ~params ());
  let rec loop () =
    match Protocol.recv conn with
    | None -> Disconnected
    | Some msg ->
        if Jsonu.get_int "id" msg <> Some id then loop ()
        else (
          match Jsonu.member "event" msg with
          | Some event ->
              on_event event;
              loop ()
          | None -> (
              match Jsonu.get_bool "ok" msg with
              | Some true -> Completed (Option.value (Jsonu.get_obj "result" msg) ~default:(`Assoc []))
              | Some false ->
                  Failed (Option.value (Jsonu.get_string "error" msg) ~default:"request failed")
              | None -> loop ()))
  in
  loop ()

let stream_call conn ~method_name ~params ~on_event : (Jsonu.t, string) result =
  match stream conn ~method_name ~params ~on_event with
  | Completed result -> Ok result
  | Failed message -> Error message
  | Disconnected -> Error "agentd closed the connection"

(* Follow [run_id] until it finishes. [first] issues the initial streaming request; if the
   connection drops before the final result, the client reconnects and attaches from the last
   event sequence number it has seen, so no output is lost and the run is never restarted. *)
let follow_run ~(env : Eio_unix.Stdenv.base) ~cwd ~run_id ~(on_event : Jsonu.t -> unit)
    ~(first : on_event:(Jsonu.t -> unit) -> stream_result) : (Jsonu.t, string) result =
  let last_seq = ref 0 in
  let track event =
    (match Jsonu.get_int "seq" event with
    | Some seq when seq > !last_seq -> last_seq := seq
    | _ -> ());
    on_event event
  in
  let attach_params () =
    Jsonu.obj
      [
        Jsonu.field "cwd" (`String cwd);
        Jsonu.field "run_id" (`String run_id);
        Jsonu.field "after" (`Int !last_seq);
      ]
  in
  let rec retry attempts =
    let clock = Eio.Stdenv.clock env in
    if attempts <= 0 then
      Error "lost connection to agentd; the run continues, re-attach with agentctl --attach"
    else begin
      Eio.Time.sleep clock 0.1;
      match
        with_daemon ~env ~cwd (fun conn _daemon ->
            stream conn ~method_name:"attach" ~params:(attach_params ()) ~on_event:track)
      with
      | Error _ -> retry (attempts - 1)
      | Ok (Completed result) -> Ok result
      | Ok (Failed message) -> Error message
      | Ok Disconnected -> retry (attempts - 1)
    end
  in
  match first ~on_event:track with
  | Completed result -> Ok result
  | Failed message -> Error message
  | Disconnected -> retry 20

let send_cancel ~(env : Eio_unix.Stdenv.base) ~socket ~run_id =
  try
    Eio.Switch.run @@ fun sw ->
    let flow = Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Unix socket) in
    Protocol.with_connection
      (flow :> [> Eio.Flow.two_way_ty ] Eio.Resource.t)
      (fun conn ->
        Protocol.send conn
          (Jsonu.obj
             [
               Jsonu.field "method" (`String "cancel");
               Jsonu.field "params"
                 (Jsonu.obj [ Jsonu.field "run_id" (`String run_id) ]);
             ]))
  with Eio.Io _ | Unix.Unix_error _ | End_of_file -> ()

(* Run [f] while translating SIGINT/SIGTERM into a cancel request for [run_id]. Returns the
   result and whether a signal was delivered. *)
let with_cancel_signal ~(env : Eio_unix.Stdenv.base) ~sw ~socket ~run_id (f : unit -> 'a) :
    'a * bool =
  let interrupted = ref false in
  let was_interrupted = ref false in
  let stopped = ref false in
  let handler _ =
    interrupted := true;
    was_interrupted := true
  in
  let prev_int = Sys.signal Sys.sigint (Sys.Signal_handle handler) in
  let prev_term = Sys.signal Sys.sigterm (Sys.Signal_handle handler) in
  Eio.Fiber.fork ~sw (fun () ->
      while not !stopped do
        if !interrupted then begin
          interrupted := false;
          send_cancel ~env ~socket ~run_id
        end;
        Eio.Time.sleep (Eio.Stdenv.clock env) 0.05
      done);
  let result =
    Fun.protect
      ~finally:(fun () ->
        stopped := true;
        (try ignore (Sys.signal Sys.sigint prev_int) with _ -> ());
        try ignore (Sys.signal Sys.sigterm prev_term) with _ -> ())
      f
  in
  (result, !was_interrupted)
