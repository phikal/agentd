(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* The agentd server: inhabits a directory tree, serves clients over a Unix socket, executes
   prompts and tools, and forwards work across daemons when another daemon inhabits the target
   directory. *)

open Eio.Std

type state = {
  env : Eio_unix.Stdenv.base;
  sw : Switch.t;
  daemon : Registry.daemon;
  selection : Selection.t;
  sandbox : string option;
  tasks : Task.registry;
  runs : Runs.registry;
  jobs : (string, unit -> Agent.result) Hashtbl.t;
  stop_flag : bool ref;
  stopping : bool ref;
  connections : int ref;
  last_activity : float ref;
}

(* Mark the daemon as busy now, so the idle timer of [wait_for_exit] starts over. *)
let touch st = st.last_activity := Unix.gettimeofday ()

let net st = Eio.Stdenv.net st.env
let clock st = Eio.Stdenv.clock st.env

let selection_of_params params =
  Selection.normalize
    {
      provider = Jsonu.get_string "provider" params;
      model = Jsonu.get_string "model" params;
      effort = Jsonu.get_string "effort" params;
    }

(* A client's current provider key takes precedence over the daemon's startup environment for
   one request. Both fields are required so an older client, or a provider without a key, keeps
   the daemon's existing configuration unchanged. *)
let with_request_credentials ~cfg params =
  match (Jsonu.get_string "api_key_env" params, Jsonu.get_string "api_key" params) with
  | Some name, Some key when name <> "" && key <> "" ->
      { Config.env = (name, key) :: cfg.Config.env }
  | _ -> cfg

(* Environment entry overriding the setting [key] with [value]. *)
let setting_entry key value =
  match Config.env_binding key with name :: _ -> [ (name, value) ] | [] -> []

(* A selection given to the daemon on startup overrides the provider, model, and effort in its
   environment and configuration script for every request it serves; a sandbox mode given on
   startup overrides the sandbox setting the same way. *)
let cfg_with_overrides ?sandbox selection : Config.t =
  let sandbox_entries =
    match sandbox with Some mode -> setting_entry "sandbox" mode | None -> []
  in
  { Config.env = sandbox_entries @ Selection.env_entries selection @ (Config.load ()).Config.env }

let daemon_cfg st = cfg_with_overrides ?sandbox:st.sandbox st.selection

(* A prompt client's --no-sandbox turns off the sandbox for its own requests, overriding the
   daemon's configuration without persisting the choice. *)
let with_request_sandbox ~cfg params =
  match Jsonu.get_string "sandbox" params with
  | Some mode when String.trim mode <> "" ->
      { Config.env = setting_entry "sandbox" (String.trim mode) @ cfg.Config.env }
  | _ -> cfg

let config_of_params st params =
  with_request_sandbox ~cfg:(with_request_credentials ~cfg:(daemon_cfg st) params) params

let daemon_json (d : Registry.daemon) =
  Jsonu.obj
    [
      Jsonu.field "id" (`String d.id);
      Jsonu.field "root" (`String d.root);
      Jsonu.field "socket" (`String d.socket);
      Jsonu.field "pid" (`Int d.pid);
      Jsonu.field "started" (`Float d.started);
    ]

let agent_event_json = function
  | Agent.Started { session_id; provider; model; effort; auto_selected; resumed } ->
      Some
        [
          Jsonu.field "kind" (`String "started");
          Jsonu.f_string "session_id" session_id;
          Jsonu.field "provider" (`String provider);
          Jsonu.field "model" (`String model);
          Jsonu.f_string "effort" effort;
          Jsonu.field "auto_selected" (`Bool auto_selected);
          Jsonu.field "resumed" (`Bool resumed);
        ]
  | Agent.Text_delta text ->
      Some [ Jsonu.field "kind" (`String "text_delta"); Jsonu.field "text" (`String text) ]
  | Agent.Item json ->
      Some [ Jsonu.field "kind" (`String "item"); Jsonu.field "record" json ]
  | Agent.Retry { attempt; max_attempts; delay_ms; http_status; message } ->
      Some
        [
          Jsonu.field "kind" (`String "retry");
          Jsonu.field "attempt" (`Int attempt);
          Jsonu.field "max_attempts" (`Int max_attempts);
          Jsonu.field "delay_ms" (`Int delay_ms);
          Jsonu.field "http_status" (`Int http_status);
          Jsonu.field "message" (`String message);
        ]
  | Agent.Done _ -> None

let result_fields (r : Agent.result) : (string * Jsonu.t) list list =
  [
    Jsonu.field "outcome" (`String (Types.outcome_name r.Agent.outcome));
    Jsonu.f_string "text" r.text;
    Jsonu.f_string "error" r.error;
    Jsonu.f_string "session_id" r.session_id;
    Jsonu.field "turns" (`Int r.turns);
    Jsonu.field "elapsed_ms" (`Int r.elapsed_ms);
    Jsonu.field "usage" (Types.usage_to_json r.usage);
    Jsonu.f_float "cost" r.cost;
    Jsonu.f_int "context_tokens" r.context_tokens;
    Jsonu.field "provider" (`String r.provider);
    Jsonu.field "model" (`String r.model);
    Jsonu.f_string "served_model" r.served_model;
    Jsonu.f_string "effort" r.effort;
  ]

let run_summary_json (summary : Runs.summary) =
  Jsonu.obj
    [
      Jsonu.field "run_id" (`String summary.id);
      Jsonu.field "cwd" (`String summary.cwd);
      Jsonu.f_string "session_id" summary.session_id;
      Jsonu.f_string "provider" summary.provider;
      Jsonu.f_string "model" summary.model;
      Jsonu.field "prompt" (`String summary.prompt);
      Jsonu.field "held" (`Bool summary.held);
      Jsonu.field "started" (`Float summary.started);
      Jsonu.field "last_seq" (`Int summary.last_seq);
      Jsonu.field "state" (`String (Runs.status_text summary.status));
      Jsonu.f_int "queue_position" summary.queue_position;
      Jsonu.field "active" (`Bool (summary.status <> Runs.Finished));
    ]

(* ---- Daemon-to-daemon communication ---- *)

(* Send one request to the daemon at [socket] and return its result. A peer that is alive but
   silent must not block the calling daemon, so the exchange is bounded by [timeout]. *)
let call_remote ?(timeout = 5.0) ~(env : Eio_unix.Stdenv.base) ~socket ~method_name ~params () =
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env in
  try
    Eio.Time.with_timeout_exn clock timeout @@ fun () ->
    let flow = Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Unix socket) in
    Protocol.with_connection (flow :> [> Eio.Flow.two_way_ty ] Eio.Resource.t) (fun remote ->
        Protocol.send remote (Protocol.request ~id:1 ~method_name ~params ());
        let rec read () =
          match Protocol.recv remote with
          | None -> Error "daemon closed connection"
          | Some msg ->
              if Jsonu.get_int "id" msg <> Some 1 then read ()
              else (
                match Jsonu.get_bool "ok" msg with
                | Some true -> Ok (Option.value (Jsonu.get_obj "result" msg) ~default:(`Assoc []))
                | Some false ->
                    Error
                      (Option.value (Jsonu.get_string "error" msg)
                         ~default:"remote daemon error")
                | None -> read ())
        in
        read ())
  with
  | Eio.Time.Timeout -> Error (Printf.sprintf "agentd did not answer within %.0fs" timeout)
  | Eio.Io _ | Unix.Unix_error _ | End_of_file -> Error "daemon unreachable"

let notify_daemon ~(env : Eio_unix.Stdenv.base) ~socket ~method_name ~params =
  match call_remote ~env ~socket ~method_name ~params () with _ -> ()

let forward_tool (st : state) ~path ~tool ~args =
  match Registry.owner_of path with
  | Some owner when owner.Registry.id <> st.daemon.id ->
      let args' =
        match Jsonu.parse_opt args with
        | Some (`Assoc fields) ->
            Jsonu.to_string (`Assoc (("path", `String path) :: List.remove_assoc "path" fields))
        | _ -> args
      in
      let params = Jsonu.obj [ Jsonu.field "tool" (`String tool); Jsonu.field "args" (`String args') ] in
      (match
         call_remote ~env:st.env ~socket:owner.socket ~method_name:"tool" ~params ()
       with
      | Ok result -> (
          match Jsonu.get_string "output" result with
          | Some output -> Some output
          | None -> Some "tool forwarding failed: malformed response")
      | Error e -> Some (Printf.sprintf "tool forwarding failed: %s" e))
  | _ -> None

let forward_request (st : state) conn ~id ~method_name ~params ~target_socket =
  Eio.Switch.run @@ fun sw ->
  let relay_error message =
    Protocol.send conn (Protocol.error ~id message)
  in
  try
    let flow = Eio.Net.connect ~sw (net st) (`Unix target_socket) in
    Protocol.with_connection (flow :> [> Eio.Flow.two_way_ty ] Eio.Resource.t) (fun remote ->
        Protocol.send remote (Protocol.request ~id:1 ~method_name ~params ());
        let rec loop () =
          match Protocol.recv remote with
          | None -> relay_error "forwarded daemon closed connection"
          | Some msg ->
              if Jsonu.get_int "id" msg <> Some 1 then loop ()
              else begin
                let reid =
                  match msg with
                  | `Assoc fields ->
                      `Assoc
                        (("id", match id with Some i -> `Int i | None -> `Null)
                        :: List.remove_assoc "id" fields)
                  | other -> other
                in
                Protocol.send conn reid;
                if Jsonu.member "event" msg = None then () else loop ()
              end
        in
        loop ())
  with Eio.Io _ | Unix.Unix_error _ | End_of_file ->
    relay_error "daemon for this directory is unreachable"

(* ---- Request handlers ---- *)

(* Stream the journal of [run] to [conn] from sequence number [after] and keep following it
   until the final result is sent. Every event carries its sequence number so a client that
   loses the connection can re-attach exactly where it stopped. *)
let follow_run conn ~id (run : Runs.run) ~after =
  let rec loop after =
    let events = Runs.events_after run after in
    let last =
      List.fold_left
        (fun _ (seq, event) ->
          Protocol.send conn (Protocol.event ~id (Jsonu.field "seq" (`Int seq) :: event));
          seq)
        after events
    in
    match Runs.result_of run with
    | Some result -> Protocol.send conn (Protocol.result ~id result)
    | None ->
        Runs.await_progress run ~after:last;
        loop last
  in
  loop after

(* Register the agent work behind [run], enqueue it on its directory queue, and start a
   worker fiber for that directory when none is running. Events are appended to the run
   journal; attached clients render them. *)
let start_run (st : state) (run : Runs.run) ~cwd ~params =
  let cfg = config_of_params st params in
  let on_event event =
    (match event with
    | Agent.Started { session_id; provider; model; _ } ->
        Runs.set_started run ~session_id ~provider ~model
    | _ -> ());
    match agent_event_json event with
    | Some fields -> ignore (Runs.append run fields)
    | None -> ()
  in
  let explicit_resume =
    Jsonu.get_string "resume_id" params <> None
    || Option.value (Jsonu.get_bool "continue" params) ~default:false
  in
  let run_request inherited_session_id : Agent.run_request =
    {
      cwd;
      root = st.daemon.root;
      prompt = Runs.prompt run;
      selection = selection_of_params params;
      resume_id = Jsonu.get_string "resume_id" params;
      continue_session = Option.value (Jsonu.get_bool "continue" params) ~default:false;
      inherited_session_id = (if explicit_resume then None else inherited_session_id);
      on_event;
      cancel = run.cancel;
      remote = (fun ~path ~tool ~args -> forward_tool st ~path ~tool ~args);
    }
  in
  let job () =
    let req = run_request (Runs.inherited_session_id run) in
    try Agent.run ~env:st.env ~sw:st.sw ~cfg ~tasks:st.tasks req
    with exn ->
      {
        Agent.outcome = `Error;
        text = None;
        error = Some (Printexc.to_string exn);
        session_id = None;
        turns = 0;
        elapsed_ms = 0;
        usage = Types.empty_usage;
        cost = None;
        context_tokens = None;
        provider = "";
        model = "";
        served_model = None;
        effort = None;
      }
  in
  Hashtbl.replace st.jobs run.id job;
  let ahead, spawn = Runs.enqueue st.runs run in
  if ahead > 0 then
    ignore
      (Runs.append run
         [
           Jsonu.field "kind" (`String "queued");
           Jsonu.field "ahead" (`Int ahead);
         ]);
  if spawn then
    Fiber.fork ~sw:st.sw (fun () ->
        let rec loop () =
          match Runs.next st.runs ~cwd with
          | `Idle -> ()
          | `Run next ->
              let result =
                match Hashtbl.find_opt st.jobs next.Runs.id with
                | Some job ->
                    Hashtbl.remove st.jobs next.Runs.id;
                    job ()
                | None ->
                    Agent.empty_result ~provider:"" ~model:"" ~effort:None
                      ~outcome:`Interrupted ()
              in
              Runs.finish next (result_fields result);
              loop ()
        in
        loop ())

let handle_resolve (st : state) conn ~id ~params =
  let cwd =
    match Jsonu.get_string "cwd" params with
    | Some cwd -> Paths.canonical cwd
    | None -> st.daemon.root
  in
  match Registry.owner_of cwd with
  | Some owner when owner.id <> st.daemon.id ->
      forward_request st conn ~id ~method_name:"resolve" ~params ~target_socket:owner.socket
  | _ ->
      let cfg = config_of_params st params in
      let requested = selection_of_params params in
      let resume_id = Jsonu.get_string "resume_id" params in
      let continue_session =
        Option.value (Jsonu.get_bool "continue" params) ~default:false
      in
      (match
         Agent.resolve ~model_hint:(Jsonu.get_string "model_hint" params)
           ~preflight:true ~env:st.env ~cfg ~requested ~cwd ~resume_id
           ~continue_session ~inherited_session_id:None ~cancel:(Cancel.create ())
       with
      | Error message -> Protocol.send conn (Protocol.error ~id message)
      | Ok resolved ->
          Protocol.send conn
            (Protocol.result ~id
               [
                 Jsonu.field "provider"
                   (`String resolved.Agent.provider_def.Config.id);
                 Jsonu.field "model" (`String resolved.model);
                 Jsonu.f_string "effort" resolved.effort;
                 Jsonu.field "auto_selected" (`Bool resolved.auto_selected);
                 Jsonu.f_string "session_id"
                   (Option.map
                      (fun (l : Session.loaded) -> l.header.id)
                      resolved.existing);
               ]))

let handle_prompt (st : state) conn ~id ~params =
  let cwd =
    match Jsonu.get_string "cwd" params with
    | Some cwd -> Paths.canonical cwd
    | None -> st.daemon.root
  in
  match Registry.owner_of cwd with
  | Some owner when owner.id <> st.daemon.id ->
      forward_request st conn ~id ~method_name:"prompt" ~params ~target_socket:owner.socket
  | _ ->
      let run_id = Option.value (Jsonu.get_string "run_id" params) ~default:(Ids.uuid ()) in
      let after = Option.value (Jsonu.get_int "after" params) ~default:0 in
      (* Re-using a run id attaches to that run instead of starting a second one, so a client
         that retries a prompt after losing its connection cannot duplicate work. *)
      let run =
        match Runs.find st.runs run_id with
        | Some run -> run
        | None ->
            let prompt = Option.value (Jsonu.get_string "prompt" params) ~default:"" in
            let run = Runs.create st.runs ~id:run_id ~cwd ~prompt in
            start_run st run ~cwd ~params;
            run
      in
      follow_run conn ~id run ~after

let handle_attach (st : state) conn ~id ~params =
  let cwd =
    match Jsonu.get_string "cwd" params with
    | Some cwd -> Paths.canonical cwd
    | None -> st.daemon.root
  in
  match Registry.owner_of cwd with
  | Some owner when owner.id <> st.daemon.id ->
      forward_request st conn ~id ~method_name:"attach" ~params ~target_socket:owner.socket
  | _ -> (
      let run_id = Option.value (Jsonu.get_string "run_id" params) ~default:"" in
      let after = Option.value (Jsonu.get_int "after" params) ~default:0 in
      match Runs.find st.runs run_id with
      | Some run -> follow_run conn ~id run ~after
      | None -> Protocol.send conn (Protocol.error ~id ("no such run: " ^ run_id)))

let handle_run_update (st : state) conn ~id ~params =
  let run_id = Option.value (Jsonu.get_string "run_id" params) ~default:"" in
  let cwd =
    match Jsonu.get_string "cwd" params with
    | Some cwd -> Paths.canonical cwd
    | None -> st.daemon.root
  in
  match Runs.find st.runs run_id with
  | Some run -> (
      match
        Runs.update st.runs ~id:run_id
          ~prompt:(Jsonu.get_string "prompt" params)
          ~position:(Jsonu.get_int "position" params)
          ~held:(Jsonu.get_bool "held" params)
      with
      | Error message -> Protocol.send conn (Protocol.error ~id message)
      | Ok () ->
          Protocol.send conn
            (Protocol.result ~id
               [ Jsonu.field "run" (run_summary_json (Runs.summary st.runs run)) ]))
  | None -> (
      match Registry.owner_of cwd with
      | Some owner when owner.id <> st.daemon.id ->
          forward_request st conn ~id ~method_name:"run_update" ~params ~target_socket:owner.socket
      | _ -> Protocol.send conn (Protocol.error ~id ("no such run: " ^ run_id)))

let handle_runs (st : state) conn ~id ~params =
  let cwd = Jsonu.get_string "cwd" params in
  match cwd with
  | Some cwd -> (
      let cwd = Paths.canonical cwd in
      match Registry.owner_of cwd with
      | Some owner when owner.id <> st.daemon.id ->
          forward_request st conn ~id ~method_name:"runs" ~params ~target_socket:owner.socket
      | _ ->
          let runs = Runs.list st.runs ~cwd () in
          Protocol.send conn
            (Protocol.result ~id
               [ Jsonu.field "runs" (`List (List.map run_summary_json runs)) ]))
  | None ->
      let runs = Runs.list st.runs () in
      Protocol.send conn
        (Protocol.result ~id [ Jsonu.field "runs" (`List (List.map run_summary_json runs)) ])

let handle_compact (st : state) conn ~id ~params =
  let cwd =
    match Jsonu.get_string "cwd" params with
    | Some cwd -> Paths.canonical cwd
    | None -> st.daemon.root
  in
  match Registry.owner_of cwd with
  | Some owner when owner.id <> st.daemon.id ->
      forward_request st conn ~id ~method_name:"compact" ~params ~target_socket:owner.socket
  | _ -> (
      let cfg = daemon_cfg st in
      let session_id =
        match Jsonu.get_string "session_id" params with
        | Some id -> id
        | None -> ""
      in
      let selected = selection_of_params params in
      let focus = Jsonu.get_string "focus" params in
      let on_event event =
        match agent_event_json event with
        | Some fields -> Protocol.send conn (Protocol.event ~id fields)
        | None -> ()
      in
      match
        Agent.compact_session ~env:st.env ~cfg ~requested:selected ~cwd ~session_id
          ~focus ~on_event
      with
      | Ok () -> Protocol.send conn (Protocol.result ~id [ Jsonu.field "compacted" (`Bool true) ])
      | Error message -> Protocol.send conn (Protocol.error ~id message))

let handle_tool (st : state) conn ~id ~params =
  match (Jsonu.get_string "tool" params, Jsonu.get_string "args" params) with
  | Some tool, Some args ->
      let cfg = daemon_cfg st in
      let tool_ctx : Tools.ctx =
        {
          env = st.env;
          sw = st.sw;
          cwd = st.daemon.root;
          root = st.daemon.root;
          session_id = "remote-tool";
          tasks = st.tasks;
          cfg;
          model = Config.string cfg "model";
          cancel = Cancel.create ();
          remote = (fun ~path:_ ~tool:_ ~args:_ -> None);
        }
      in
      let output = Tools.run tool_ctx ~name:tool ~args in
      Protocol.send conn
        (Protocol.result ~id [ Jsonu.field "output" (`String output) ])
  | _ -> Protocol.send conn (Protocol.error ~id "missing tool or args parameter")

let handle_status (st : state) conn ~id =
  let children =
    Registry.children_of st.daemon.root
    |> List.map (fun (d : Registry.daemon) ->
           Jsonu.obj
             [
               Jsonu.field "id" (`String d.id);
               Jsonu.field "root" (`String d.root);
               Jsonu.field "socket" (`String d.socket);
               Jsonu.field "pid" (`Int d.pid);
             ])
  in
  Protocol.send conn
    (Protocol.result ~id
       [
         Jsonu.field "version" (`String Version.version);
         Jsonu.field "protocol" (`Int Protocol.version);
         Jsonu.field "daemon" (daemon_json st.daemon);
         Jsonu.field "children" (`List children);
         Jsonu.field "tasks"
           (`List
              (List.map
                 (fun (t : Task.t) ->
                   Jsonu.obj
                     [
                       Jsonu.field "id" (`String t.id);
                       Jsonu.f_string "name" t.name;
                       Jsonu.field "status"
                         (`String (Task.status_text (Eio.Mutex.use_ro t.mutex (fun () -> t.status))));
                     ])
                 (Hashtbl.fold (fun _ t acc -> t :: acc) st.tasks.tasks [])));
       ])

let handle_providers (st : state) conn ~id =
  let cfg = daemon_cfg st in
  let providers =
    Config.all_providers cfg
    |> List.map (fun (def : Config.provider_def) ->
           Jsonu.obj
             [
               Jsonu.field "id" (`String def.id);
               Jsonu.field "display_name" (`String def.display_name);
               Jsonu.field "kind" (`String (Provider.kind_name def.kind));
               Jsonu.field "available" (`Bool (Config.available cfg def));
               Jsonu.f_string "reason" (Config.unavailable_reason cfg def);
               Jsonu.f_string "default_model" def.default_model;
               Jsonu.field "internal" (`Bool def.internal);
             ])
  in
  ignore st;
  Protocol.send conn
    (Protocol.result ~id [ Jsonu.field "providers" (`List providers) ])

let session_json (loaded : Session.loaded) =
  let selection = loaded.Session.last_selection in
  let _, cost = Session.total_usage loaded.items in
  Jsonu.obj
    [
      Jsonu.field "id" (`String loaded.header.id);
      Jsonu.field "timestamp" (`String loaded.header.timestamp);
      Jsonu.f_string "provider" (Selection.nonempty selection.provider);
      Jsonu.f_string "model" (Selection.nonempty selection.model);
      Jsonu.f_string "effort" (Selection.nonempty selection.effort);
      Jsonu.field "items" (`Int (List.length loaded.items));
      Jsonu.f_float "cost" cost;
      Jsonu.field "cwd" (`String loaded.header.cwd);
    ]

let handle_sessions (st : state) conn ~id ~params =
  let cwd =
    match Jsonu.get_string "cwd" params with
    | Some cwd -> Paths.canonical cwd
    | None -> st.daemon.root
  in
  let sessions = Session.list ~cwd |> List.map session_json in
  Protocol.send conn
    (Protocol.result ~id [ Jsonu.field "sessions" (`List sessions) ])

let handle_session_info (st : state) conn ~id ~params =
  ignore st;
  let cwd =
    match Jsonu.get_string "cwd" params with
    | Some cwd -> Paths.canonical cwd
    | None -> st.daemon.root
  in
  match Jsonu.get_string "session_id" params with
  | None -> Protocol.send conn (Protocol.error ~id "missing session_id")
  | Some session_id -> (
      match Session.find ~cwd session_id with
      | None -> Protocol.send conn (Protocol.error ~id "no such session")
      | Some loaded ->
          Protocol.send conn (Protocol.result ~id [ Jsonu.field "session" (session_json loaded) ]))

let handle_tasks (st : state) conn ~id ~params =
  let session_id = Option.value (Jsonu.get_string "session_id" params) ~default:"" in
  let tasks =
    Task.list st.tasks session_id
    |> List.map (fun (t : Task.t) ->
           let status = Eio.Mutex.use_ro t.mutex (fun () -> t.status) in
           Jsonu.obj
             [
               Jsonu.field "id" (`String t.id);
               Jsonu.f_string "name" t.name;
               Jsonu.field "command" (`String t.command);
               Jsonu.field "status" (`String (Task.status_text status));
               Jsonu.field "running" (`Bool (status = Task.Running));
             ])
  in
  Protocol.send conn (Protocol.result ~id [ Jsonu.field "tasks" (`List tasks) ])

let handle_task_kill (st : state) conn ~id ~params =
  let session_id = Option.value (Jsonu.get_string "session_id" params) ~default:"" in
  let target = Option.value (Jsonu.get_string "id" params) ~default:"" in
  match Task.lookup st.tasks target with
  | Some task when task.Task.session_id = session_id ->
      Task.kill ~env:st.env ~daemon_sw:st.sw task;
      Protocol.send conn (Protocol.result ~id [ Jsonu.field "killed" (`Bool true) ])
  | Some _ -> Protocol.send conn (Protocol.error ~id "task belongs to a different session")
  | None -> Protocol.send conn (Protocol.error ~id ("no such task: " ^ target))

let handle_config (st : state) conn ~id ~params =
  let cfg = daemon_cfg st in
  match Jsonu.get_string "key" params with
  | Some key ->
      let value =
        match key with
        | "provider" | "model" | "effort" -> Config.string cfg key
        | _ -> Option.value (Config.string_opt cfg key) ~default:""
      in
      Protocol.send conn
        (Protocol.result ~id
           [
             Jsonu.field "key" (`String key);
             Jsonu.field "value" (`String value);
           ])
  | None ->
      let settings =
        Config.config_summary cfg
        |> List.map (fun (key, value) ->
               Jsonu.obj
                 [
                   Jsonu.field "key" (`String key);
                   Jsonu.field "value" (`String value);
                 ])
      in
      ignore st;
      Protocol.send conn
        (Protocol.result ~id [ Jsonu.field "settings" (`List settings) ])

(* Cancellation is explicit: closing a client connection only detaches it, so the run stays
   available for re-attachment. A run that is still waiting in its directory queue is removed
   and finished at once instead of occupying its turn later. *)
let cancel_run (st : state) run_id =
  match Runs.find st.runs run_id with
  | None -> ()
  | Some run -> (
      match Runs.take_queued st.runs ~id:run_id with
      | Some queued ->
          Hashtbl.remove st.jobs run_id;
          let result =
            Agent.empty_result ~provider:"" ~model:"" ~effort:None
              ~outcome:`Interrupted ()
          in
          Runs.finish queued (result_fields result)
      | None -> Runs.cancel run)

let handle_cancel (st : state) params =
  match Jsonu.get_string "run_id" params with
  | Some run_id -> cancel_run st run_id
  | None ->
      Runs.list st.runs ()
      |> List.iter (fun (summary : Runs.summary) ->
             match summary.status with
             | Runs.Finished -> ()
             | Runs.Queued | Runs.Running -> cancel_run st summary.id)

let has_live_runs st =
  Runs.list st.runs ()
  |> List.exists (fun (summary : Runs.summary) -> summary.status <> Runs.Finished)

let dispatch (st : state) conn ~id ~method_name ~params =
  match method_name with
  | "hello" ->
      Protocol.send conn
        (Protocol.result ~id
           [
             Jsonu.field "version" (`String Version.version);
             Jsonu.field "protocol" (`Int Protocol.version);
             Jsonu.field "daemon" (daemon_json st.daemon);
           ])
  | "ping" -> Protocol.send conn (Protocol.result ~id [ Jsonu.field "pong" (`Bool true) ])
  | "status" -> handle_status st conn ~id
  | "providers" -> handle_providers st conn ~id
  | "sessions" -> handle_sessions st conn ~id ~params
  | "session_info" -> handle_session_info st conn ~id ~params
  | "resolve" -> handle_resolve st conn ~id ~params
  | "prompt" ->
      if !(st.stopping) then
        Protocol.send conn (Protocol.error ~id "daemon is stopping")
      else handle_prompt st conn ~id ~params
  | "attach" -> handle_attach st conn ~id ~params
  | "runs" -> handle_runs st conn ~id ~params
  | "run_update" -> handle_run_update st conn ~id ~params
  | "compact" -> handle_compact st conn ~id ~params
  | "tasks" -> handle_tasks st conn ~id ~params
  | "task_kill" -> handle_task_kill st conn ~id ~params
  | "tool" -> handle_tool st conn ~id ~params
  | "config" -> handle_config st conn ~id ~params
  | "child_started" | "child_stopped" ->
      Protocol.send conn (Protocol.result ~id [ Jsonu.field "ok" (`Bool true) ])
  | "stop" ->
      (* Graceful stop: reject new prompts, cancel queued runs, and exit once the in-flight run
         finishes on its own. *)
      st.stopping := true;
      Runs.list st.runs ()
      |> List.iter (fun (summary : Runs.summary) ->
             match summary.status with
             | Runs.Queued -> cancel_run st summary.id
             | Runs.Finished | Runs.Running -> ());
      Protocol.send conn (Protocol.result ~id [ Jsonu.field "stopping" (`Bool true) ])
  | "kill" | "shutdown" ->
      (* Forceful stop: tear the switch down now, interrupting in-flight work. "shutdown" is kept
         for the stale-daemon replacement path in the client. *)
      Protocol.send conn (Protocol.result ~id [ Jsonu.field "stopping" (`Bool true) ]);
      st.stop_flag := true
  | other -> Protocol.send conn (Protocol.error ~id ("unknown method: " ^ other))

(* Serve one client connection. Requests are answered from fibers owned by the connection's own
   switch, not the daemon's: a request that fails must end with the connection it belongs to,
   never by cancelling the daemon's root switch. Closing the connection cancels its outstanding
   request fibers; the runs they started keep going in the daemon and stay available for
   [attach]. *)
let handle_connection (st : state) flow =
  touch st;
  incr st.connections;
  Fun.protect
    ~finally:(fun () -> decr st.connections)
    (fun () ->
  Protocol.with_connection (flow :> [> Eio.Flow.two_way_ty ] Eio.Resource.t) (fun conn ->
      Switch.run @@ fun conn_sw ->
      let rec loop () =
        match Protocol.recv conn with
        | None ->
            (* A detached client leaves its run in the journal; re-attaching re-renders it. *)
            ()
        | Some msg ->
            touch st;
            let id = Jsonu.get_int "id" msg in
            let method_name = Jsonu.get_string "method" msg in
            let params =
              Option.value (Jsonu.get_obj "params" msg) ~default:(`Assoc [])
            in
            (match method_name with
            | Some "cancel" -> handle_cancel st params
            | Some m ->
                Fiber.fork ~sw:conn_sw (fun () ->
                    match dispatch st conn ~id ~method_name:m ~params with
                    | () -> ()
                    | exception Cancel.Cancelled -> ()
                    | exception exn ->
                        Protocol.send conn (Protocol.error ~id (Printexc.to_string exn)))
            | None -> ());
            loop ()
      in
      loop ()))

let run ?(install_signals = true)
    ?(on_ready = fun (_ : (Registry.daemon, string) result) -> ())
    ?sandbox ~(env : Eio_unix.Stdenv.base) ~root ~selection () =
  let exception Shutdown in
  let root = Paths.canonical root in
  let ready_reported = ref false in
  let report_ready result =
    if not !ready_reported then begin
      ready_reported := true;
      on_ready result
    end
  in
  let fail_startup message =
    report_ready (Error message);
    Error message
  in
  if not (Sys.file_exists root && Sys.is_directory root) then
    fail_startup (Printf.sprintf "%s is not a directory" root)
  else begin
    match Registry.ensure_runtime_dir () with
    | Error message -> fail_startup message
    | Ok () ->
    let socket_path = Registry.socket_for_root root in
    let daemon_ref = ref None in
    let outcome =
      try
        Switch.run @@ fun sw ->
            (* Claim the root under the registry lock: refuse a duplicate live daemon, and only
               then remove a stale socket path and bind our own. *)
            let claim =
              Registry.with_lock @@ fun () ->
              Registry.clean_locked ();
              match
                List.find_opt
                  (fun (d : Registry.daemon) -> d.root = root)
                  (Registry.read_entries ())
              with
              | Some existing ->
                  Error
                    (Printf.sprintf "a daemon already inhabits %s (pid %d)" existing.Registry.root
                       existing.pid)
              | None ->
                  Registry.clear_stop_marker root;
                  (try Unix.unlink socket_path with Unix.Unix_error _ -> ());
                  let listener =
                    Eio.Net.listen ~sw ~backlog:64 (Eio.Stdenv.net env) (`Unix socket_path)
                  in
                  (try Unix.chmod socket_path 0o600 with Unix.Unix_error _ -> ());
                  let daemon =
                    {
                      Registry.id = Ids.uuid ();
                      root;
                      socket = socket_path;
                      pid = Unix.getpid ();
                      started = Unix.gettimeofday ();
                    }
                  in
                  Registry.write_entry_locked daemon;
                  Ok (listener, daemon)
            in
            match claim with
            | Error message -> (Error message : (unit, string) result)
            | Ok (listener, daemon) ->
                daemon_ref := Some daemon;
                let cfg = cfg_with_overrides ?sandbox selection in
                let tasks =
                  Task.create_registry ~max_running:(max 1 (Config.int cfg "task.max_running"))
                in
                let st =
                  {
                    env;
                    sw;
                    daemon;
                    selection;
                    sandbox;
                    tasks;
                    runs = Runs.create_registry ~keep:16;
                    jobs = Hashtbl.create 8;
                    stop_flag = ref false;
                    stopping = ref false;
                    connections = ref 0;
                    last_activity = ref (Unix.gettimeofday ());
                  }
                in
                (match Registry.parent_of root with
                | Some parent ->
                    notify_daemon ~env ~socket:parent.socket ~method_name:"child_started"
                      ~params:
                        (Jsonu.obj
                           [
                             Jsonu.field "id" (`String daemon.id);
                             Jsonu.field "root" (`String daemon.root);
                             Jsonu.field "socket" (`String daemon.socket);
                             Jsonu.field "pid" (`Int daemon.pid);
                           ])
                | None -> ());
                if install_signals then begin
                  let on_signal _ = st.stop_flag := true in
                  Sys.set_signal Sys.sigterm (Sys.Signal_handle on_signal);
                  Sys.set_signal Sys.sigint (Sys.Signal_handle on_signal)
                end;
                Fiber.fork ~sw (fun () ->
                    let rec accept_loop () =
                      Eio.Net.accept_fork ~sw
                        ~on_error:(fun _ -> ())
                        listener
                        (fun flow _addr -> handle_connection st flow);
                      accept_loop ()
                    in
                    accept_loop ());
                report_ready (Ok daemon);
                (* Exit when told to stop, once a graceful stop has drained all live runs, or after
                   [daemon.idle_timeout] with no client, run, or task to keep the daemon worth
                   its process. 0 disables the idle timer. *)
                let idle_timeout_s =
                  float_of_int (Config.duration_ms cfg "daemon.idle_timeout") /. 1000.
                in
                let busy () =
                  !(st.connections) > 0 || has_live_runs st
                  || Task.running_count st.tasks > 0
                in
                let rec wait_for_exit () =
                  if !(st.stop_flag) then ()
                  else if !(st.stopping) && not (has_live_runs st) then ()
                  else if busy () then begin
                    touch st;
                    Eio.Time.sleep (Eio.Stdenv.clock env) 0.1;
                    wait_for_exit ()
                  end
                  else if
                    idle_timeout_s > 0.
                    && Unix.gettimeofday () -. !(st.last_activity) >= idle_timeout_s
                  then ()
                  else begin
                    Eio.Time.sleep (Eio.Stdenv.clock env) 0.1;
                    wait_for_exit ()
                  end
                in
                wait_for_exit ();
                raise Shutdown
      with
      | Shutdown -> Ok ()
      | Registry.Unsafe_runtime_dir message -> Error message
      | exn -> Error (Printexc.to_string exn)
    in
    (match !daemon_ref with
    | Some daemon ->
        (match Registry.parent_of root with
        | Some parent ->
            notify_daemon ~env ~socket:parent.socket ~method_name:"child_stopped"
              ~params:
                (Jsonu.obj
                   [
                     Jsonu.field "id" (`String daemon.id);
                     Jsonu.field "root" (`String daemon.root);
                   ])
        | None -> ());
        Registry.unregister daemon
    | None -> ());
    (match outcome with Error message -> report_ready (Error message) | Ok () -> ());
    outcome
  end
