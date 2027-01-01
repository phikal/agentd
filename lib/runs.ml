(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Daemon-side run journals and per-directory queues. A prompt run outlives the connection that
   started it: its events are appended with monotonically increasing sequence numbers and its
   final result is kept until the run is pruned, so a client can attach, detach, and re-attach
   without losing output. Runs for the same directory execute one at a time, in submission order,
   so overlapping prompts queue instead of interleaving in the working tree. The daemon stores
   and serves structured events only; every rendered byte is produced by the client. *)

type event = (string * Jsonu.t) list list
type result = (string * Jsonu.t) list list

type status = Queued | Running | Finished

let status_text = function Queued -> "queued" | Running -> "running" | Finished -> "finished"

type run = {
  id : string;
  cwd : string;
  mutable predecessor : run option;
  started : float;
  cancel : Cancel.t;
  mutex : Eio.Mutex.t;
  cond : Eio.Condition.t;
  mutable events_rev : (int * event) list;
  mutable next_seq : int;
  mutable session_id : string option;
  mutable provider : string option;
  mutable model : string option;
  prompt : string;
  mutable status : status;
  mutable result : result option;
}

type summary = {
  id : string;
  cwd : string;
  started : float;
  session_id : string option;
  provider : string option;
  model : string option;
  prompt : string;
  last_seq : int;
  status : status;
  queue_position : int option;
}

type registry = {
  keep : int;
  mutex : Eio.Mutex.t;
  cond : Eio.Condition.t;
  runs : (string, run) Hashtbl.t;
  mutable order : string list;
  queues : (string, string list) Hashtbl.t;
  active : (string, string) Hashtbl.t;
  workers : (string, bool) Hashtbl.t;
}

let create_registry ~keep =
  {
    keep = max 1 keep;
    mutex = Eio.Mutex.create ();
    cond = Eio.Condition.create ();
    runs = Hashtbl.create 8;
    order = [];
    queues = Hashtbl.create 8;
    active = Hashtbl.create 8;
    workers = Hashtbl.create 8;
  }

let find registry id =
  Eio.Mutex.use_ro registry.mutex (fun () -> Hashtbl.find_opt registry.runs id)

(* Drop the oldest finished runs once more than [keep] finished runs exist. Live runs are never
   pruned, so a client can always re-attach to work still in progress. *)
let prune_locked registry =
  let finished = ref 0 in
  let dropped = ref [] in
  List.iter
    (fun id ->
      match Hashtbl.find_opt registry.runs id with
      | Some run when run.result <> None ->
          incr finished;
          if !finished > registry.keep then dropped := id :: !dropped
      | _ -> ())
    registry.order;
  if !dropped <> [] then begin
    List.iter (fun id -> Hashtbl.remove registry.runs id) !dropped;
    registry.order <- List.filter (fun id -> not (List.mem id !dropped)) registry.order
  end

let create ?(prompt = "") registry ~id ~cwd =
  Eio.Mutex.use_rw ~protect:false registry.mutex (fun () ->
      prune_locked registry;
      let run =
        {
          id;
          cwd;
          predecessor = None;
          started = Unix.gettimeofday ();
          cancel = Cancel.create ();
          mutex = Eio.Mutex.create ();
          cond = Eio.Condition.create ();
          events_rev = [];
          next_seq = 1;
          session_id = None;
          provider = None;
          model = None;
          prompt;
          status = Running;
          result = None;
        }
      in
      Hashtbl.replace registry.runs id run;
      registry.order <- id :: List.filter (fun existing -> existing <> id) registry.order;
      run)

(* Place [run] at the end of the queue for its directory. Returns the number of runs already
   ahead of it and whether the caller must start a worker fiber for that directory. The
   predecessor is retained so an unrequested follow-up can inherit the session it ran in. *)
let enqueue registry (run : run) =
  Eio.Mutex.use_rw ~protect:false registry.mutex (fun () ->
      let waiting = Option.value (Hashtbl.find_opt registry.queues run.cwd) ~default:[] in
      let ahead = List.length waiting + (if Hashtbl.mem registry.active run.cwd then 1 else 0) in
      let predecessor =
        match Hashtbl.find_opt registry.active run.cwd with
        | Some id -> Hashtbl.find_opt registry.runs id
        | None -> (
            match List.rev waiting with
            | id :: _ -> Hashtbl.find_opt registry.runs id
            | [] -> None)
      in
      run.predecessor <- predecessor;
      Hashtbl.replace registry.queues run.cwd (waiting @ [ run.id ]);
      Eio.Mutex.use_rw ~protect:false run.mutex (fun () -> run.status <- Queued);
      Eio.Condition.broadcast registry.cond;
      let spawn = not (Hashtbl.mem registry.workers run.cwd) in
      if spawn then Hashtbl.replace registry.workers run.cwd true;
      (ahead, spawn))

(* Claim the next queued run for [cwd], or release the worker slot when the queue is empty.
   Claiming and releasing happen under the registry mutex so a run enqueued while the worker
   finishes cannot be stranded without a worker. *)
let next registry ~cwd : [ `Run of run | `Idle ] =
  Eio.Mutex.use_rw ~protect:false registry.mutex (fun () ->
      Hashtbl.remove registry.active cwd;
      let rec pop () =
        match Hashtbl.find_opt registry.queues cwd with
        | Some (id :: rest) -> (
            match Hashtbl.find_opt registry.runs id with
            | Some run ->
                if List.is_empty rest then Hashtbl.remove registry.queues cwd
                else Hashtbl.replace registry.queues cwd rest;
                Eio.Mutex.use_rw ~protect:false run.mutex (fun () -> run.status <- Running);
                Hashtbl.replace registry.active cwd id;
                `Run run
            | None ->
                if List.is_empty rest then Hashtbl.remove registry.queues cwd
                else Hashtbl.replace registry.queues cwd rest;
                pop ())
        | _ ->
            Hashtbl.remove registry.queues cwd;
            Hashtbl.remove registry.workers cwd;
            `Idle
      in
      pop ())

let take_queued_locked registry ~id =
  let queues =
    Hashtbl.fold
      (fun cwd ids acc -> if List.mem id ids then (cwd, ids) :: acc else acc)
      registry.queues []
  in
  match queues with
  | [] -> None
  | (cwd, ids) :: _ ->
      let remaining = List.filter (fun existing -> existing <> id) ids in
      if List.is_empty remaining then Hashtbl.remove registry.queues cwd
      else Hashtbl.replace registry.queues cwd remaining;
      Eio.Condition.broadcast registry.cond;
      Hashtbl.find_opt registry.runs id

(* Remove a still-waiting run from its queue. Returns [Some run] when it was queued and is now
   free to be finished as cancelled; [None] means it is already running or finished. *)
let take_queued registry ~id =
  Eio.Mutex.use_rw ~protect:false registry.mutex (fun () ->
      take_queued_locked registry ~id)

type deletion = Deleted of run | Missing | Not_queued

(* Delete a waiting run by its non-monotonic run id. Looking the run up and removing it from
   its queue happen under the registry lock, so a run that starts between a client's listing
   and its deletion is refused here instead of being cancelled after it has begun. Queue
   positions shift as runs start or leave, which is why callers address entries by run id. *)
let delete_queued registry ~id =
  Eio.Mutex.use_rw ~protect:false registry.mutex (fun () ->
      match Hashtbl.find_opt registry.runs id with
      | None -> Missing
      | Some _ -> (
          match take_queued_locked registry ~id with
          | Some run -> Deleted run
          | None -> Not_queued))

(* Drop a run's registry entry so a deleted queued run no longer appears in run listings. The
   run object itself stays valid for a client that is still following it to receive its
   interrupted result. *)
let forget registry ~id =
  Eio.Mutex.use_rw ~protect:false registry.mutex (fun () ->
      Hashtbl.remove registry.runs id;
      registry.order <- List.filter (fun existing -> existing <> id) registry.order)

let append (run : run) event =
  let seq =
    Eio.Mutex.use_rw ~protect:false run.mutex (fun () ->
        let seq = run.next_seq in
        run.next_seq <- seq + 1;
        run.events_rev <- (seq, event) :: run.events_rev;
        seq)
  in
  Eio.Condition.broadcast run.cond;
  seq

let set_started (run : run) ~session_id ~provider ~model =
  Eio.Mutex.use_rw ~protect:false run.mutex (fun () ->
      run.session_id <- session_id;
      run.provider <- Some provider;
      run.model <- Some model)

(* Mark the run finished. The first result wins, so a cancelled or failed teardown cannot
   overwrite a result that was already delivered. *)
let finish (run : run) result =
  Eio.Mutex.use_rw ~protect:false run.mutex (fun () ->
      match run.result with
      | Some _ -> ()
      | None ->
          run.result <- Some result;
          run.status <- Finished);
  Eio.Condition.broadcast run.cond

(* Events are stored newest first with decreasing sequence numbers, so the events after [after]
   are a prefix of [events_rev]: walk it, stopping at the first event the follower has already
   seen, and prepend each to the result to restore ascending order. A follower that polls after
   every event then pays only for the new events instead of rescanning the whole journal. *)
let events_after (run : run) after =
  Eio.Mutex.use_ro run.mutex (fun () ->
      let rec take acc = function
        | (seq, event) :: rest when seq > after -> take ((seq, event) :: acc) rest
        | _ -> acc
      in
      take [] run.events_rev)

let result_of (run : run) = Eio.Mutex.use_ro run.mutex (fun () -> run.result)

let session_id (run : run) = Eio.Mutex.use_ro run.mutex (fun () -> run.session_id)

(* Find the nearest session produced by a predecessor. Cancelled or failed runs may not have
   started, so they do not break inheritance for the runs behind them. *)
let rec inherited_session_id (run : run) =
  match run.predecessor with
  | None -> None
  | Some previous -> (
      match session_id previous with
      | Some id -> Some id
      | None -> inherited_session_id previous)

let queue_position_locked registry id =
  Hashtbl.fold
    (fun _ ids acc ->
      match acc with
      | Some _ -> acc
      | None ->
          let rec index i = function
            | [] -> None
            | existing :: rest -> if existing = id then Some i else index (i + 1) rest
          in
          index 1 ids)
    registry.queues None

let summary_locked registry (run : run) =
  Eio.Mutex.use_ro run.mutex (fun () ->
      let position =
        match run.status with
        | Queued -> queue_position_locked registry run.id
        | Running | Finished -> None
      in
      {
        id = run.id;
        cwd = run.cwd;
        started = run.started;
        session_id = run.session_id;
        provider = run.provider;
        model = run.model;
        prompt = run.prompt;
        last_seq = run.next_seq - 1;
        status = run.status;
        queue_position = position;
      })

let summary registry (run : run) =
  Eio.Mutex.use_ro registry.mutex (fun () -> summary_locked registry run)

(* Block until there are events after [after] or the run has finished. *)
let await_progress (run : run) ~after =
  Eio.Mutex.use_ro run.mutex (fun () ->
      let has_events_after () =
        match run.events_rev with (seq, _) :: _ -> seq > after | [] -> false
      in
      while (not (has_events_after ())) && run.result = None do
        Eio.Condition.await run.cond run.mutex
      done)

let list registry ?cwd () =
  Eio.Mutex.use_ro registry.mutex (fun () ->
      registry.order
      |> List.filter_map (fun id ->
             match Hashtbl.find_opt registry.runs id with
             | Some run when (match cwd with Some cwd -> run.cwd = cwd | None -> true) ->
                 Some (summary_locked registry run)
             | _ -> None))

let cancel (run : run) = Cancel.cancel run.cancel
