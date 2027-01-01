(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Client-side connection management and RPC helpers. *)

let next_id =
  let counter = ref 0 in
  fun () ->
    incr counter;
    !counter

let find_agentd_binary () =
  match Paths.getenv_nonempty "AGENTD_BIN" with
  | Some path -> path
  | None -> (
      let dir = Filename.dirname Sys.executable_name in
      let candidates = [ Filename.concat dir "agentd"; Filename.concat dir "agentd.exe" ] in
      match List.find_opt (fun p -> Sys.file_exists p && not (Sys.is_directory p)) candidates with
      | Some path -> path
      | None -> Option.value (Paths.which "agentd") ~default:"agentd")

(* Child-process environments: inherit the daemon environment with [overrides] replacing
   inherited values. *)
let env_with_overrides overrides =
  if List.is_empty overrides then Unix.environment ()
  else
    let overridden = List.map fst overrides in
    let inherited =
      Array.to_list (Unix.environment ())
      |> List.filter (fun entry ->
             match String.index_opt entry '=' with
             | Some i -> not (List.mem (String.sub entry 0 i) overridden)
             | None -> true)
    in
    Array.of_list (inherited @ List.map (fun (k, v) -> k ^ "=" ^ v) overrides)

let spawn_daemon ?(env_overrides = []) ~(env : Eio_unix.Stdenv.base) ~root () :
    (unit, string) result =
  let exe = find_agentd_binary () in
  if not (Sys.file_exists exe) then
    Error (Printf.sprintf "agentd executable not found: %s" exe)
  else
    (* The launcher keeps a duplicate of stderr open until its final exec. The pipe reports
       launcher errors and reaches EOF only when that exec succeeds. *)
    try
      Eio.Switch.run @@ fun sw ->
      let error_r, error_w = Eio_unix.pipe sw in
      let null_fd = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0o600 in
      let null = Eio_unix.Fd.of_unix ~sw ~blocking:true ~close_unix:true null_fd in
      let proc =
        Eio_unix.Process.spawn_unix ~sw ~pgid:0
          (Eio.Stdenv.process_mgr env)
          ~fds:
            [
              (0, null, `Blocking);
              (1, null, `Blocking);
              (2, Eio_unix.Resource.fd error_w, `Blocking);
            ]
          ~env:(env_with_overrides (("AGENTD_DAEMONIZE", "1") :: env_overrides))
          ~executable:exe [ exe; root ]
      in
      Eio.Flow.close error_w;
      let message = Eio.Buf_read.take_all (Eio.Buf_read.of_flow error_r ~max_size:65536) in
      let status = Eio.Process.await proc in
      if message <> "" then
        Error (Printf.sprintf "cannot start %s: %s" exe (String.trim message))
      else
        match status with
        | `Exited 0 -> Ok ()
        | _ -> Error (Printf.sprintf "cannot start %s: daemon launcher failed" exe)
    with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | exn -> Error (Printf.sprintf "cannot start %s: %s" exe (Printexc.to_string exn))

(* How long a request that is expected to answer promptly may take. Streaming requests are not
   bounded this way: a model turn can legitimately stay silent for minutes while it reasons or
   runs a tool, so only the handshake and the short control methods carry a limit. *)
let call_timeout = 30.0

let call ~(env : Eio_unix.Stdenv.base) ?(timeout = call_timeout) conn ~method_name ~params :
    (Jsonu.t, string) result =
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
  try Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) timeout loop with
  | Eio.Time.Timeout ->
      Error (Printf.sprintf "agentd did not answer within %.0fs" timeout)

(* What the handshake says about the daemon on the other end of [conn]. A daemon that answers
   [status] without a [protocol] field, or one built before the field existed, speaks generation
   0. [Unresponsive] means the request timed out, which is a wedged daemon rather than a
   disconnected one; [Lost] means the connection failed. *)
type probe = Protocol of int | Unresponsive | Lost

let daemon_protocol ~(env : Eio_unix.Stdenv.base) conn =
  match call ~env ~timeout:5.0 conn ~method_name:"status" ~params:(Jsonu.obj []) with
  | Ok result -> Protocol (Option.value (Jsonu.get_int "protocol" result) ~default:0)
  | Error message when String.starts_with ~prefix:"unknown method" message -> Protocol 0
  | Error message when String.starts_with ~prefix:"agentd did not answer" message -> Unresponsive
  | Error _ -> Lost

(* Send one method over a daemon's socket; returning the result on success. *)
let call_daemon ?(timeout = 5.0) ~(env : Eio_unix.Stdenv.base) (daemon : Registry.daemon) ~method_name =
  try
    Eio.Switch.run @@ fun sw ->
    let flow = Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Unix daemon.socket) in
    Protocol.with_connection
      (flow :> [> Eio.Flow.two_way_ty ] Eio.Resource.t)
      (fun conn ->
        call ~env ~timeout conn ~method_name ~params:(Jsonu.obj []) |> Result.to_option)
  with Eio.Io _ | Unix.Unix_error _ | End_of_file -> None

(* Wait up to [tries] 50ms sleeps for [daemon] to leave the registry. *)
let wait_gone ~(env : Eio_unix.Stdenv.base) (daemon : Registry.daemon) ~tries =
  let clock = Eio.Stdenv.clock env in
  let rec wait n =
    if n <= 0 then Registry.find_by_id daemon.id = None
    else
      match Registry.find_by_id daemon.id with
      | None -> true
      | Some _ ->
          Eio.Time.sleep clock 0.05;
          wait (n - 1)
  in
  wait tries

(* [daemon] and every daemon rooted below it, leaves first so children stop before their parent. *)
let shutdown_order (daemon : Registry.daemon) =
  let rec go (d : Registry.daemon) =
    List.concat_map go (Registry.children_of d.root) @ [ d ]
  in
  go daemon

(* Ask a daemon built for another protocol to stop and wait for its registry entry to disappear,
   so a daemon spawned by this binary can claim the root. *)
let stop_daemon ~(env : Eio_unix.Stdenv.base) (daemon : Registry.daemon) =
  ignore (call_daemon ~env daemon ~method_name:"shutdown");
  ignore (wait_gone ~env daemon ~tries:100)

(* Gracefully stop [daemon] and its sub-daemons, children first, letting in-flight runs finish.
   Returns each daemon in the order it was stopped together with whether it left the registry. *)
let stop_tree ~(env : Eio_unix.Stdenv.base) ~(daemon : Registry.daemon) =
  let order = shutdown_order daemon in
  List.iter (fun d -> ignore (call_daemon ~env d ~method_name:"stop")) order;
  List.map (fun d -> (d, wait_gone ~env d ~tries:100)) order

(* Forcefully stop [daemon] and its sub-daemons, children first, escalating to SIGKILL for any
   daemon that has not exited after a short grace period. Returns the same per-daemon outcome
   as [stop_tree]. *)
let kill_tree ~(env : Eio_unix.Stdenv.base) ~(daemon : Registry.daemon) =
  let order = shutdown_order daemon in
  List.iter (fun d -> ignore (call_daemon ~env d ~method_name:"kill")) order;
  List.iter (fun d -> ignore (wait_gone ~env d ~tries:20)) order;
  List.iter
    (fun (d : Registry.daemon) ->
      match Registry.find_by_id d.id with
      | Some alive -> (try Unix.kill alive.pid Sys.sigkill with Unix.Unix_error _ -> ())
      | None -> ())
    order;
  List.map (fun d -> (d, wait_gone ~env d ~tries:100)) order

(* Resolve the daemon for [cwd], starting one at the git root (or cwd) if no daemon inhabits it. When
   [new_daemon] is true, instead start (or reuse) a daemon rooted at [cwd] itself, so work runs
   under a sub-agent of the current directory rather than the closest inhabiting daemon. Returns the
   daemon record and the connection handle callback result.

   A daemon outlives the binary that spawned it, so a client that has just been rebuilt can meet
   a daemon that has never heard of the methods it needs. Such a daemon is detected by the
   protocol generation it reports from [status]: when it is older it is stopped and a daemon from
   this binary takes over its root, and when it is newer the client reports that it is the one
   out of date.

   [attempts] bounds the wait for a daemon to appear or answer, in 50ms steps. When
   [auto_spawn] is false, an absent daemon is an error and an older daemon is not replaced. *)
let with_daemon ?(new_daemon = false) ?(auto_spawn = true) ?(attempts = 80)
    ~(env : Eio_unix.Stdenv.base) ~cwd
    (f : Protocol.conn -> Registry.daemon -> 'a) : ('a, string) result =
  let cwd = Paths.canonical cwd in
  let root = if new_daemon then cwd else match Prompt.git_root cwd with Some root -> root | None -> cwd in
  let clock = Eio.Stdenv.clock env in
  let net = Eio.Stdenv.net env in
  (* [owner] is the daemon to talk to: the closest daemon inhabiting [cwd], or the daemon rooted at [cwd]
     itself when a sub-agent was requested. *)
  let owner () = if new_daemon then Registry.find_by_root root else Registry.owner_of cwd in
  let spawn_error = ref None in
  (* An unsafe runtime directory is deterministic, so do not retry spawning. *)
  let spawn () =
    match Registry.ensure_runtime_dir () with
    | Error message ->
        spawn_error := Some message;
        Error message
    | Ok () ->
        (match spawn_daemon ~env ~root () with
        | Ok () -> spawn_error := None
        | Error message -> spawn_error := Some message);
        let rec wait_ready n =
          if n <= 0 then ()
          else
            match owner () with
            | Some _ -> ()
            | None ->
                Eio.Time.sleep clock 0.05;
                wait_ready (n - 1)
        in
        wait_ready 80;
        Ok ()
  in
  let failure default = match !spawn_error with Some message -> Error message | None -> Error default in
  (* A daemon that is alive but silent is given a couple of chances before the client reports it
     instead of hanging on requests that will never be answered. *)
  let unresponsive_budget = 2 in
  (* [replaced] bounds the recovery to one restart, so a daemon that is still out of date after
     being respawned reports its protocol instead of looping. *)
  let rec try_connect attempts spawned replaced stuck =
    match owner () with
    | Some daemon -> (
        match
          try
            Ok
              (Eio.Switch.run @@ fun sw ->
              let flow = Eio.Net.connect ~sw net (`Unix daemon.socket) in
              Protocol.with_connection
                (flow :> [> Eio.Flow.two_way_ty ] Eio.Resource.t)
                (fun conn ->
                  match daemon_protocol ~env conn with
                  | Protocol protocol when protocol = Protocol.version -> `Current (f conn daemon)
                  | Protocol protocol -> `Other (daemon, protocol)
                  | Unresponsive -> `Unresponsive daemon
                  | Lost -> `Lost))
          with Eio.Io _ | Unix.Unix_error _ | End_of_file -> Error ()
        with
        | Ok (`Current result) -> Ok result
        | Ok (`Other (stale, protocol)) ->
            if protocol > Protocol.version then
              Error
                (Printf.sprintf
                   "the agentd inhabiting %s speaks protocol %d, this client speaks %d; update the agentd clients"
                   stale.Registry.root protocol Protocol.version)
            else if replaced || attempts <= 0 || not auto_spawn then
              Error
                (Printf.sprintf
                   "the agentd inhabiting %s speaks protocol %d, this client speaks %d; restart it \
                    with: agentctl stop %s"
                   stale.Registry.root protocol Protocol.version stale.Registry.root)
            else begin
              stop_daemon ~env stale;
              match owner () with
              | Some current when current.Registry.id = stale.id ->
                  Error
                    (Printf.sprintf
                       "the agentd inhabiting %s (pid %d) speaks protocol %d and did not stop; stop it \
                        with: agentctl stop %s"
                       stale.Registry.root stale.pid protocol stale.Registry.root)
              | _ ->
                  (match spawn () with
                  | Error message -> Error message
                  | Ok () -> try_connect (attempts - 1) true true stuck)
            end
        | Ok (`Unresponsive stuck_daemon) ->
            if stuck >= unresponsive_budget then
              Error
                (Printf.sprintf
                   "the agentd inhabiting %s (pid %d) is not answering; stop it with: agentctl kill %s"
                   stuck_daemon.Registry.root stuck_daemon.pid stuck_daemon.Registry.root)
            else begin
              Eio.Time.sleep clock 0.2;
              try_connect (attempts - 1) spawned replaced (stuck + 1)
            end
        | Error () | Ok `Lost ->
            if attempts <= 0 then failure (Printf.sprintf "cannot connect to agentd for %s" root)
            else begin
              Eio.Time.sleep clock 0.05;
              try_connect (attempts - 1) spawned replaced stuck
            end)
    | None ->
        if attempts <= 0 || not auto_spawn then
          failure (Printf.sprintf "no agentd running for %s" root)
        else if not spawned then
          (match spawn () with
          | Error message -> Error message
          | Ok () -> try_connect (attempts - 1) true replaced stuck)
        else begin
          Eio.Time.sleep clock 0.05;
          try_connect (attempts - 1) spawned replaced stuck
        end
  in
  try_connect attempts false false 0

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

(* Follow [run_id] until it finishes. [first] issues the initial streaming request; if the
   connection drops before the final result, the client reconnects and attaches from the last
   event sequence number it has seen, so no output is lost and the run is never restarted. *)
let follow_run ~(auto_spawn : bool) ~(env : Eio_unix.Stdenv.base) ~cwd ~run_id
    ~(on_event : Jsonu.t -> unit)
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
      Error "lost connection to agentd; the prompt continues"
    else begin
      Eio.Time.sleep clock 0.1;
      match
        with_daemon ~auto_spawn ~env ~cwd (fun conn _daemon ->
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

exception Detached

(* Run [f] while translating SIGINT/SIGTERM into a cancel request for [run_id]. With
   [allow_detach], SIGQUIT abandons [f] instead: the request's switch fails with [Detached],
   which cancels the pending read and lets the caller close the connection while the run
   continues in the daemon. Returns [`Finished (result, was_interrupted)] or [`Detached].
   The watching fiber belongs to a switch of its own so it ends with the request it serves and
   does not keep waking up after the prompt is done. *)
let with_cancel_signal ?(allow_detach = false) ~(env : Eio_unix.Stdenv.base) ~socket ~run_id
    (f : unit -> 'a) : [ `Finished of 'a * bool | `Detached ] =
  let interrupted = ref false in
  let was_interrupted = ref false in
  let detached = ref false in
  let stopped = ref false in
  let handler _ =
    interrupted := true;
    was_interrupted := true
  in
  let prev_int = Sys.signal Sys.sigint (Sys.Signal_handle handler) in
  let prev_term = Sys.signal Sys.sigterm (Sys.Signal_handle handler) in
  let prev_quit =
    if allow_detach then Some (Sys.signal Sys.sigquit (Sys.Signal_handle (fun _ -> detached := true)))
    else None
  in
  Fun.protect
    ~finally:(fun () ->
      (try ignore (Sys.signal Sys.sigint prev_int) with _ -> ());
      try ignore (Sys.signal Sys.sigterm prev_term) with _ -> ();
      match prev_quit with
      | Some prev -> (try ignore (Sys.signal Sys.sigquit prev) with _ -> ())
      | None -> ())
    (fun () ->
      try
        let result =
          Eio.Switch.run @@ fun signal_sw ->
          Eio.Fiber.fork ~sw:signal_sw (fun () ->
              while not !stopped do
                if !interrupted then begin
                  interrupted := false;
                  send_cancel ~env ~socket ~run_id
                end;
                if !detached then Eio.Switch.fail signal_sw Detached;
                Eio.Time.sleep (Eio.Stdenv.clock env) 0.05
              done);
          Fun.protect ~finally:(fun () -> stopped := true) f
        in
        `Finished (result, !was_interrupted)
      with Detached -> `Detached)
