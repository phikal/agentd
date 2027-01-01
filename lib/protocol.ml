(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Newline-delimited JSON protocol over Unix sockets, shared by client/server and
   server/server communication.

   Framing: each message is one JSON object on its own line. Requests carry a numeric [id], a
   [method], and a [params] object; responses and events echo the request [id]. A request
   streams any number of {"id":N,"event":{...}} messages before a final {"id":N,"ok":true,
   "result":{...}} or {"id":N,"ok":false,"error":"..."}. Every streamed event carries a
   monotonically increasing [seq], so a client that reconnects resumes after the last sequence
   it saw. A [cancel] message has no [id] and produces no response.

   Methods, with params and results:
     status          -                          version, protocol, daemon, children, tasks
     selection       -                          provider, model, effort
     agents          -                          leader, agents (daemon group membership)
     message         from, to, text             delivered, to (message through the group leader)
     messages        agent                      messages (drain an agent's mailbox)
     resolve         cwd, selection, resume?, api_key_env?, api_key?
                                               provider, model, effort,
                                               session_id (fails if no model resolves)
     prompt          cwd, prompt, run_id, ..., api_key_env?, api_key?
                                               streams events, then a result
     attach          cwd, run_id, after?        streams events after [after], then the result
     runs            cwd?                       run summaries for the directory or daemon
     queue_delete    cwd?, run_id               run: the deleted run summary
     tool            tool, args                 output (daemon-to-daemon tool forwarding)
     stop            -                          stopping (graceful)
     kill | shutdown -                          stopping (forceful)
     cancel          run_id?                    no response

   [resolve] accepts provider, model, effort, and resume, and returns the resolved
   selection without running a prompt. [resume] continues the newest session recorded for the
   request's directory, or starts a new one when the directory has none; sessions are never
   named by id. [resolve] and [prompt] also accept optional api_key_env and api_key fields:
   when both are nonempty, the daemon overlays that key on its environment for this request
   only. This lets a client's current credential replace a stale key in a long-lived daemon
   without persisting the key in the session or run journal. The fields travel only over the
   user-only local socket and are never included in provider traces.

   [prompt] also accepts after, provider, model, effort, and resume; a [prompt]
   whose [run_id] already exists attaches to that run instead of starting a second one. [prompt]
   and [attach] events: queued (with [ahead], the number of
   runs ahead), started (session id, resolved selection, auto-selected and resumed flags),
   text_delta, item (a session record as it is appended), and retry (a transient provider failure
   and its backoff). Their final result carries outcome, text, error, session_id, turns,
   elapsed_ms, usage, cost, context_tokens, and the resolved selection.

   Runs for the same working directory execute one at a time in submission order; a prompt for a
   busy directory waits in the queue. Closing the client connection only detaches it, leaving
   the run in the journal for [attach]. [cancel] with a [run_id] removes a queued run and
   finishes it as interrupted, or requests cancellation of an executing run; without one it
   cancels every active run.

   [queue_delete] removes a run that is still waiting in its directory queue before it starts,
   finishing it as interrupted, and answers with its summary in [run]. An id that names no
   run, or a run that is already running or finished, is an error. Queue entries are identified
   by the non-monotonic run id, not by their shifting queue position, so a delayed deletion
   cannot remove a different prompt.

   [runs] summaries carry run_id, cwd, session_id, provider, model, prompt, started,
   last_seq, state (queued, running, or finished), active, and queue_position when queued.
   Finished runs are pruned once a daemon keeps more than sixteen; live runs are never pruned.
   A deleted queued run is dropped from the registry and no longer appears in [runs].

   Protocol generation: a daemon outlives the binary that spawned it, so a client that has just
   been rebuilt can meet a daemon that has never heard of the methods it needs and answers
   "unknown method". [status] reports [protocol], the generation in [version] below,
   and a client replaces a daemon that reports another one. Bump it whenever a method, a
   parameter, or a result field changes shape.

   Discovery and residence: a daemon claims its root under a lock in $XDG_RUNTIME_DIR/agentd/
   (duplicate live owners of the same root are refused, stale entries are cleaned), and its
   socket lives in the same directory. Clients talk to the daemon with the longest root
   matching its working directory. A daemon that receives a request for a directory inhabited by a
   peer relays the request, its events, and its response; file tools aimed at a peer's path are
   forwarded the same way. Daemons exchange child_started and child_stopped notifications with
   the nearest ancestor daemon on startup and shutdown. Nested daemons form a group rooted at the
   topmost ancestor; message and messages are served by that group leader, which holds the
   mailboxes, and agents lists the group. A daemon that receives a message, messages, or agents
   request forwards it to the leader when it is not the leader itself; the same handlers serve a
   daemon's own subagent and messaging tools. *)

type conn = {
  reader : Eio.Buf_read.t;
  writer : Eio.Buf_write.t;
  write_mutex : Eio.Mutex.t;
}

(* Wire protocol generation reported by [status] and checked by every client before it sends a
   request. Daemons built before the field existed report nothing, which reads as 0. *)
let version = 14

let with_connection (flow : [> Eio.Flow.two_way_ty ] Eio.Resource.t) (f : conn -> 'a) : 'a =
  let reader = Eio.Buf_read.of_flow ~max_size:(32 * 1024 * 1024) flow in
  Eio.Buf_write.with_flow flow (fun writer ->
      let conn = { reader; writer; write_mutex = Eio.Mutex.create () } in
      f conn)

(* Send one JSON message. Write failures (the peer disconnected) are swallowed: callers only care
   that the run finished and persisted.
   A write that fails leaves the writer unusable, and a fiber that waited on the flush is woken
   with [Eio.Buf_write.Flush_aborted] when the connection's switch closes. Both must stay inside
   the critical section: an exception escaping an [Eio.Mutex.use_rw] disables the mutex for good,
   and every later [send] on that connection would then raise [Poisoned] into its caller.
   Cancellation must not be masked inside the critical section either: a fiber stuck in [flush]
   when its write buffer is full and its peer stops reading can only leave when the switch that
   owns the connection cancels it, and [Flush_aborted] is not raised before that switch is
   released, which waits for this fiber. The cancellation is therefore caught, the mutex released
   normally, and the exception re-raised afterwards. *)
let send conn json =
  let cancelled = ref None in
  Eio.Mutex.use_rw ~protect:false conn.write_mutex (fun () ->
      try
        if not (Eio.Buf_write.is_closed conn.writer) then begin
          Eio.Buf_write.string conn.writer (Jsonu.to_string json);
          Eio.Buf_write.string conn.writer "\n";
          Eio.Buf_write.flush conn.writer
        end
      with
      | Eio.Cancel.Cancelled _ as exn -> cancelled := Some exn
      | _ -> ());
  match !cancelled with Some exn -> raise exn | None -> ()

(* Reading returns [None] for a closed or broken connection so callers can distinguish a
   detached client or daemon from a protocol error. Cancellation is passed through: a fiber that
   is being torn down (a switch closing, a timeout firing) must not swallow it. *)
let rec recv conn : Jsonu.t option =
  match Eio.Buf_read.line conn.reader with
  | line -> (
      if String.trim line = "" then recv conn
      else match Jsonu.parse_opt line with Some json -> Some json | None -> recv conn)
  | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
  | exception End_of_file -> None
  | exception Eio.Io _ -> None
  | exception Unix.Unix_error _ -> None
  (* A line over the buffer limit, or any other read failure, makes the connection unusable. *)
  | exception _ -> None

let request ?id ~method_name ~params () =
  Jsonu.obj
    [
      Jsonu.f_int "id" id;
      Jsonu.field "method" (`String method_name);
      Jsonu.field "params" params;
    ]

let event ~id (event_fields : (string * Jsonu.t) list list) =
  Jsonu.obj [ Jsonu.f_int "id" id; Jsonu.field "event" (Jsonu.obj event_fields) ]

let result ~id (fields : (string * Jsonu.t) list list) =
  Jsonu.obj [ Jsonu.f_int "id" id; Jsonu.field "ok" (`Bool true); Jsonu.field "result" (Jsonu.obj fields) ]

let error ~id message =
  Jsonu.obj [ Jsonu.f_int "id" id; Jsonu.field "ok" (`Bool false); Jsonu.field "error" (`String message) ]
