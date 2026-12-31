(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Temporary subagents spawned by a daemon. Each handle names a daemon rooted at a
   subdirectory, the delegated prompt, and the eventual result, so a parent model can wait on
   it or receive its completion as an agent note. The child daemon is stopped once its delegated
   prompt finishes; the handle keeps the result until it is pruned. *)

type result = {
  outcome : string;
  text : string option;
  error : string option;
  session_id : string option;
  turns : int option;
  elapsed_ms : int option;
}

type status = Running | Finished of result

type t = {
  id : string;
  name : string;
  session_id : string;
  root : string;
  child : Registry.daemon;
  run_id : string;
  prompt : string;
  started : float;
  mutex : Eio.Mutex.t;
  cond : Eio.Condition.t;
  mutable status : status;
  mutable announced : bool;
}

type registry = {
  keep : int;
  max_running : int;
  mutex : Eio.Mutex.t;
  agents : (string, t) Hashtbl.t;
  names : (string, string) Hashtbl.t;
  mutable order : string list;
  mutable next_id : int;
}

let create_registry ?(keep = 16) ~max_running () =
  {
    keep = max 1 keep;
    max_running = max 1 max_running;
    mutex = Eio.Mutex.create ();
    agents = Hashtbl.create 8;
    names = Hashtbl.create 8;
    order = [];
    next_id = 1;
  }

let status (t : t) = Eio.Mutex.use_ro t.mutex (fun () -> (t : t).status)

(* Drop the oldest finished handles once more than [keep] finished handles exist. Running
   handles are never pruned. *)
let prune_locked registry =
  let finished = ref 0 in
  let dropped = ref [] in
  (* Walk newest first so the oldest finished handles beyond [keep] are the ones dropped. *)
  List.iter
    (fun id ->
      match Hashtbl.find_opt registry.agents id with
      | Some (t : t) ->
          (match Eio.Mutex.use_ro t.mutex (fun () -> t.status) with
          | Running -> ()
          | Finished _ ->
              incr finished;
              if !finished > registry.keep then dropped := id :: !dropped)
      | None -> ())
    (List.rev registry.order);
  if !dropped <> [] then begin
    List.iter
      (fun id ->
        match Hashtbl.find_opt registry.agents id with
        | Some (t : t) ->
            Hashtbl.remove registry.agents id;
            (match Hashtbl.find_opt registry.names t.name with
            | Some mapped when mapped = id -> Hashtbl.remove registry.names t.name
            | _ -> ())
        | None -> ())
      !dropped;
    registry.order <- List.filter (fun id -> not (List.mem id !dropped)) registry.order
  end

let create registry ~name ~session_id ~root ~child ~run_id ~prompt =
  Eio.Mutex.use_rw ~protect:false registry.mutex (fun () ->
      prune_locked registry;
      let id = Printf.sprintf "a%d" registry.next_id in
      registry.next_id <- registry.next_id + 1;
      let t =
        {
          id;
          name;
          session_id;
          root;
          child;
          run_id;
          prompt;
          started = Unix.gettimeofday ();
          mutex = Eio.Mutex.create ();
          cond = Eio.Condition.create ();
          status = Running;
          announced = false;
        }
      in
      Hashtbl.replace registry.agents id t;
      Hashtbl.replace registry.names name id;
      registry.order <- registry.order @ [ id ];
      t)

let lookup registry key =
  Eio.Mutex.use_ro registry.mutex (fun () ->
      match Hashtbl.find_opt registry.agents key with
      | Some (t : t) -> Some t
      | None -> (
          match Hashtbl.find_opt registry.names key with
          | Some id -> Hashtbl.find_opt registry.agents id
          | None -> None))

let running_count registry =
  Eio.Mutex.use_ro registry.mutex (fun () ->
      Hashtbl.fold
        (fun _ (t : t) acc ->
          match Eio.Mutex.use_ro t.mutex (fun () -> t.status) with
          | Running -> acc + 1
          | Finished _ -> acc)
        registry.agents 0)

(* The first result wins, so a cancelled or forcibly stopped child cannot overwrite a result
   that was already delivered. *)
let finish (t : t) result =
  Eio.Mutex.use_rw ~protect:false t.mutex (fun () ->
      match t.status with
      | Finished _ -> ()
      | Running -> t.status <- Finished result);
  Eio.Condition.broadcast t.cond

let mark_announced (t : t) =
  Eio.Mutex.use_rw ~protect:false t.mutex (fun () -> t.announced <- true)

let format_report_of_status (t : t) status =
  let label = Printf.sprintf "%s (%s)" t.id t.name in
  match status with
  | Running -> Printf.sprintf "%s: running" label
  | Finished r ->
      let body =
        match r.text, r.error with
        | Some text, _ when text <> "" -> "\n" ^ text
        | _, Some error when error <> "" -> "\n" ^ error
        | _ -> ""
      in
      Printf.sprintf "%s: %s%s" label r.outcome body

let format_report (t : t) =
  format_report_of_status t (Eio.Mutex.use_ro t.mutex (fun () -> (t : t).status))

(* Reports for finished subagents of [session_id] that have not been announced yet, marking them
   as announced so each completion is surfaced once. *)
let drain_finished registry ~session_id =
  Eio.Mutex.use_rw ~protect:false registry.mutex (fun () ->
      registry.order
      |> List.filter_map (fun id ->
             match Hashtbl.find_opt registry.agents id with
             | Some (t : t) when t.session_id = session_id ->
                 Eio.Mutex.use_rw ~protect:false t.mutex (fun () ->
                     match t.status with
                     | Finished _ when not t.announced ->
                         t.announced <- true;
                         Some (format_report_of_status t t.status)
                     | _ -> None)
             | _ -> None))

(* Whether a subagent of [session_id] finished without its report being delivered yet. *)
let has_pending_report registry ~session_id =
  Eio.Mutex.use_ro registry.mutex (fun () ->
      List.exists
        (fun id ->
          match Hashtbl.find_opt registry.agents id with
          | Some (t : t) when t.session_id = session_id ->
              Eio.Mutex.use_ro t.mutex (fun () ->
                  (not t.announced)
                  && match t.status with Finished _ -> true | Running -> false)
          | _ -> false)
        registry.order)

(* Wait until the subagent finishes, the deadline passes, cancellation is requested, or [stop]
   reports another finishing subagent to react to. *)
let wait_until ?(stop = fun () -> false) ~clock ~cancel ~deadline (t : t) =
  let rec loop () =
    Cancel.check cancel;
    match status t with
    | Finished _ -> ()
    | Running ->
        if stop () then ()
        else
          let now = Eio.Time.now clock in
          if now >= deadline then ()
          else begin
            Eio.Time.sleep clock (min 0.05 (deadline -. now));
            loop ()
          end
  in
  loop ()
