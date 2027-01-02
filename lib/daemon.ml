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
  no_network : bool;
  no_compact : bool;
  tasks : Task.registry;
  runs : Runs.registry;
  group : Group.t;
  subagents : Subagent.registry;
  spawn_mutex : Eio.Mutex.t;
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
   environment and configuration script for every request it serves; a sandbox mode,
   [no_network], or [no_compact] given on startup overrides the matching setting the same way. *)
let cfg_with_overrides ?sandbox ?(no_network = false) ?(no_compact = false) selection : Config.t =
  let sandbox_entries =
    match sandbox with Some mode -> setting_entry "sandbox" mode | None -> []
  in
  let network_entries =
    if no_network then setting_entry "no_network" "1" else []
  in
  let compact_entries =
    if no_compact then setting_entry "compact.auto" "0" else []
  in
  {
    Config.env =
      compact_entries @ network_entries @ sandbox_entries @ Selection.env_entries selection
      @ (Config.load ()).Config.env;
  }

let daemon_cfg st =
  cfg_with_overrides ?sandbox:st.sandbox ~no_network:st.no_network ~no_compact:st.no_compact
    st.selection

(* A prompt client's --no-sandbox turns off the sandbox for its own requests, overriding the
   daemon's configuration without persisting the choice. *)
let with_request_sandbox ~cfg params =
  match Jsonu.get_string "sandbox" params with
  | Some mode when String.trim mode <> "" ->
      { Config.env = setting_entry "sandbox" (String.trim mode) @ cfg.Config.env }
  | _ -> cfg

(* Likewise --no-network denies shell commands and background tasks network access for the
   client's own runs. *)
let with_request_no_network ~cfg params =
  match Jsonu.get_bool "no_network" params with
  | Some true -> { Config.env = setting_entry "no_network" "1" @ cfg.Config.env }
  | _ -> cfg

(* Likewise --no-compact disables automatic compaction for the client's own runs. *)
let with_request_no_compact ~cfg params =
  match Jsonu.get_bool "no_compact" params with
  | Some true -> { Config.env = setting_entry "compact.auto" "0" @ cfg.Config.env }
  | _ -> cfg

let config_of_params st params =
  let cfg =
    with_request_sandbox ~cfg:(with_request_credentials ~cfg:(daemon_cfg st) params) params
  in
  with_request_no_compact ~cfg:(with_request_no_network ~cfg params) params

let daemon_json (d : Registry.daemon) =
  Jsonu.obj
    ([
       Jsonu.field "id" (`String d.id);
       Jsonu.field "root" (`String d.root);
       Jsonu.field "socket" (`String d.socket);
       Jsonu.field "pid" (`Int d.pid);
       Jsonu.field "started" (`Float d.started);
     ]
    @ [ Jsonu.f_string "name" d.name ])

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

(* ---- Agent groups and temporary subagents ---- *)

let registry_self (st : state) entries =
  match List.find_opt (fun (d : Registry.daemon) -> d.id = st.daemon.id) entries with
  | Some d -> d
  | None -> st.daemon

let group_context (st : state) =
  let entries = Registry.list () in
  let self = registry_self st entries in
  let leader, members = Registry.group_members_for entries self in
  (entries, self, leader, members)

let group_message_member entries (leader : Registry.daemon) (d : Registry.daemon) :
    Group.member =
  {
    Group.id = d.id;
    name = Registry.agent_name ~leader d;
    root = d.root;
    parent_id =
      Option.map (fun (p : Registry.daemon) -> p.id) (Registry.parent_of_entries entries d.root);
  }

let agents_result (st : state) =
  let entries, self, leader, members = group_context st in
  let agent_json (d : Registry.daemon) =
    let member = group_message_member entries leader d in
    Jsonu.obj
      ([
         Jsonu.field "id" (`String d.id);
         Jsonu.field "root" (`String d.root);
         Jsonu.field "name" (`String member.Group.name);
         Jsonu.field "self" (`Bool (d.id = self.id));
       ]
      @ [ Jsonu.f_string "parent" member.Group.parent_id ])
  in
  Jsonu.obj
    [
      Jsonu.field "leader"
        (Jsonu.obj
           [
             Jsonu.field "id" (`String leader.id);
             Jsonu.field "root" (`String leader.root);
             Jsonu.field "name" (`String (Registry.agent_name ~leader leader));
           ]);
      Jsonu.field "agents" (`List (List.map agent_json members));
    ]

let format_agents (st : state) =
  let entries, self, leader, members = group_context st in
  let sorted =
    List.sort
      (fun (a : Registry.daemon) (b : Registry.daemon) ->
        if a.id = leader.id then -1
        else if b.id = leader.id then 1
        else compare a.root b.root)
      members
  in
  let lines =
    List.map
      (fun (d : Registry.daemon) ->
        let name = Registry.agent_name ~leader d in
        let marker = if d.id = self.id then "*" else "-" in
        let parent =
          match Registry.parent_of_entries entries d.root with
          | Some (p : Registry.daemon) -> " parent=" ^ p.id
          | None -> ""
        in
        let self_note = if d.id = self.id then " (self)" else "" in
        Printf.sprintf "%s %s (%s)%s root=%s%s" marker name d.id self_note
          (Paths.display_path d.root) parent)
      sorted
  in
  String.concat "\n" lines

(* Deliver a message through the group leader, which owns the mailboxes. Returns the leader's
   result object on success. *)
let deliver_message (st : state) ~from_id ~to_ ~text : (Jsonu.t, string) result =
  let _, _, leader, _ = group_context st in
  if leader.Registry.id <> st.daemon.id then
    let params =
      Jsonu.obj
        [
          Jsonu.field "from" (`String from_id);
          Jsonu.field "to" (`String to_);
          Jsonu.field "text" (`String text);
        ]
    in
    call_remote ~env:st.env ~socket:leader.socket ~method_name:"message" ~params ()
  else
    let entries, self, leader, members =
      group_context st
    in
    ignore self;
    let group_members = List.map (group_message_member entries leader) members in
    match Group.resolve_target ~members:group_members ~sender_id:from_id ~to_ with
    | Error message -> Error message
    | Ok recipients ->
        let sender_name =
          match List.find_opt (fun (m : Group.member) -> m.id = from_id) group_members with
          | Some member -> member.Group.name
          | None -> from_id
        in
        List.iter
          (fun (recipient : Group.member) ->
            ignore
              (Group.deliver st.group ~from_id ~from_name:sender_name
                 ~to_id:recipient.Group.id ~text))
          recipients;
        Ok
          (Jsonu.obj
             [
               Jsonu.field "delivered" (`Int (List.length recipients));
               Jsonu.field "to"
                 (`List (List.map (fun (r : Group.member) -> `String r.Group.name) recipients));
             ])

(* Drain [agent_id]'s mailbox; messages are stored by the group leader. *)
let drain_agent_messages (st : state) ~agent_id : (Group.message list, string) result =
  let _, _, leader, _ = group_context st in
  if leader.Registry.id <> st.daemon.id then
    let params = Jsonu.obj [ Jsonu.field "agent" (`String agent_id) ] in
    match call_remote ~env:st.env ~socket:leader.socket ~method_name:"messages" ~params () with
    | Error message -> Error message
    | Ok result ->
        let messages =
          Option.value (Jsonu.get_list "messages" result) ~default:[]
          |> List.filter_map Group.of_json
        in
        Ok messages
  else Ok (Group.drain st.group ~agent_id)

let wait_for_child_daemon (st : state) ~root ~attempts =
  let rec loop remaining =
    match Registry.find_by_root root with
    | Some daemon -> Ok daemon
    | None ->
        if remaining <= 0 then
          Error (Printf.sprintf "subagent daemon did not start in %s" (Paths.display_path root))
        else begin
          Eio.Time.sleep (clock st) 0.05;
          loop (remaining - 1)
        end
  in
  loop attempts

let subagent_result_of_json json : Subagent.result =
  {
    Subagent.outcome = Option.value (Jsonu.get_string "outcome" json) ~default:"error";
    text = Jsonu.get_string "text" json;
    error = Jsonu.get_string "error" json;
    session_id = Jsonu.get_string "session_id" json;
    turns = Jsonu.get_int "turns" json;
    elapsed_ms = Jsonu.get_int "elapsed_ms" json;
  }

let subagent_request_params (cfg : Config.t) (selection : Selection.t) ~cwd ~prompt ~run_id =
  let selection_fields =
    [
      Jsonu.f_string "provider" (Selection.nonempty selection.Selection.provider);
      Jsonu.f_string "model" (Selection.nonempty selection.Selection.model);
      Jsonu.f_string "effort" (Selection.nonempty selection.Selection.effort);
    ]
  in
  let credential_fields =
    match selection.Selection.provider with
    | None -> []
    | Some id -> (
        match Config.find_provider cfg id with
        | None -> []
        | Some def -> (
            match (def.Config.api_key_env, Config.api_key cfg def) with
            | Some env, Some key ->
                [
                  Jsonu.field "api_key_env" (`String env);
                  Jsonu.field "api_key" (`String key);
                ]
            | _ -> []))
  in
  let sandbox_fields =
    match Config.string_opt cfg "sandbox" with
    | Some mode -> [ Jsonu.field "sandbox" (`String mode) ]
    | None -> []
  in
  let no_network_fields =
    if Config.bool cfg "no_network" then [ Jsonu.field "no_network" (`Bool true) ] else []
  in
  let no_compact_fields =
    if Config.bool cfg "compact.auto" then [] else [ Jsonu.field "no_compact" (`Bool true) ]
  in
  Jsonu.obj
    ([
       Jsonu.field "cwd" (`String cwd);
       Jsonu.field "prompt" (`String prompt);
       Jsonu.field "run_id" (`String run_id);
       Jsonu.field "after" (`Int 0);
     ]
    @ selection_fields @ sandbox_fields @ no_network_fields @ no_compact_fields
    @ credential_fields)

let stop_subagent_daemon ~env (child : Registry.daemon) =
  let outcomes = Client.stop_tree ~env ~daemon:child in
  if List.exists (fun (_, stopped) -> not stopped) outcomes then
    ignore (Client.kill_tree ~env ~daemon:child)

(* Run the delegated prompt in the child daemon, stop the temporary daemon, then publish the
   result on the handle. The child's run is cancelled when the parent run's cancellation fires. *)
let run_subagent_worker (st : state) ~cfg ~selection ~target ~prompt ~handle ~parent_cancel =
  let child = handle.Subagent.child in
  let run_id = handle.Subagent.run_id in
  let params = subagent_request_params cfg selection ~cwd:target ~prompt ~run_id in
  let stream_child ~sw =
    if Cancel.is_cancelled parent_cancel then Error "subagent cancelled"
    else
    try
      let flow = Eio.Net.connect ~sw (net st) (`Unix child.socket) in
      Protocol.with_connection
        (flow :> [> Eio.Flow.two_way_ty ] Eio.Resource.t)
        (fun conn ->
          Protocol.send conn (Protocol.request ~id:1 ~method_name:"prompt" ~params ());
          if Cancel.is_cancelled parent_cancel then
            Client.send_cancel ~env:st.env ~socket:child.socket ~run_id;
          let rec loop () =
            match Protocol.recv conn with
            | None -> Error "subagent daemon closed the connection"
            | Some msg ->
                if Jsonu.get_int "id" msg <> Some 1 then loop ()
                else (
                  match Jsonu.get_bool "ok" msg with
                  | Some true ->
                      let json =
                        Option.value (Jsonu.get_obj "result" msg) ~default:(`Assoc [])
                      in
                      Ok (subagent_result_of_json json)
                  | Some false ->
                      Error
                        (Option.value (Jsonu.get_string "error" msg)
                           ~default:"subagent failed")
                  | None -> loop ())
          in
          loop ())
    with Eio.Io _ | Unix.Unix_error _ | End_of_file -> Error "subagent daemon unreachable"
  in
  let outcome =
    try
      let stream_result = ref None in
      (* The watcher lives on its own switch: a switch waits for forked fibers when the body
         returns, so it is failed explicitly to cancel the watcher once the stream is done. *)
      (try
         Eio.Switch.run @@ fun watch_sw ->
         Eio.Fiber.fork ~sw:watch_sw (fun () ->
             Cancel.await parent_cancel;
             if Cancel.is_cancelled parent_cancel then
               Client.send_cancel ~env:st.env ~socket:child.socket ~run_id);
         Eio.Switch.run @@ fun io_sw ->
         stream_result := Some (stream_child ~sw:io_sw);
         Eio.Switch.fail watch_sw Exit
       with Exit -> ());
      match !stream_result with
      | Some result -> result
      | None -> Error "subagent stream did not run"
    with
    | Eio.Cancel.Cancelled _ -> Error "subagent cancelled"
    | exn -> Error (Printexc.to_string exn)
  in
  let result =
    match outcome with
    | Ok result -> result
    | Error message ->
        {
          Subagent.outcome = (if Cancel.is_cancelled parent_cancel then "interrupted" else "error");
          text = None;
          error = Some message;
          session_id = None;
          turns = None;
          elapsed_ms = None;
        }
  in
  (try stop_subagent_daemon ~env:st.env child with _ -> ());
  Subagent.finish handle result

let spawn_subagent (st : state) ~cfg ~selection ~cwd ~session_id ~path ~prompt ~name
    ~parent_cancel =
  Eio.Mutex.use_rw ~protect:false st.spawn_mutex (fun () ->
      let root = Paths.canonical st.daemon.root in
      let target = Paths.canonical (Paths.resolve ~cwd path) in
      if (not (Paths.is_subpath ~root target)) || target = root then
        Error
          (Printf.sprintf "subagent path must be a subdirectory of %s"
             (Paths.display_path root))
      else if not (try Sys.is_directory target with Sys_error _ -> false) then
        Error (Printf.sprintf "subagent path is not a directory: %s" (Paths.display_path target))
      else
        let entries, _self, leader, members = group_context st in
        match
          List.find_opt
            (fun (d : Registry.daemon) -> Paths.is_subpath ~root:target d.root)
            entries
        with
        | Some daemon when daemon.root = target ->
            Error (Printf.sprintf "a daemon already inhabits %s" (Paths.display_path daemon.root))
        | Some daemon ->
            Error
              (Printf.sprintf "a daemon inhabits %s below %s"
                 (Paths.display_path daemon.root) (Paths.display_path target))
        | None ->
            if Subagent.running_count st.subagents >= st.subagents.max_running then
              Error
                (Printf.sprintf
                   "too many running subagents (max %d): wait on or stop one first"
                   st.subagents.max_running)
            else
              let used_names = List.map (Registry.agent_name ~leader) members in
              let allowed c =
                (c >= 'a' && c <= 'z')
                || (c >= 'A' && c <= 'Z')
                || (c >= '0' && c <= '9')
                || c = '-' || c = '_' || c = '.'
              in
              let choose_name =
                match name with
                | Some raw ->
                    let raw = String.trim raw in
                    if raw = "" then Error "'name' must not be empty"
                    else if String.length raw > 64 then
                      Error "subagent name must be at most 64 characters"
                    else if not (String.for_all allowed raw) then
                      Error "subagent name may contain only letters, digits, '-', '_' and '.'"
                    else if List.mem raw used_names then
                      Error (Printf.sprintf "an agent named %s already exists in this group" raw)
                    else Ok raw
                | None ->
                    let relative = Registry.relative_root ~leader_root:leader.root target in
                    let base =
                      String.map (fun c -> if allowed c then c else '-') relative
                    in
                    let base =
                      if base = "" then "subagent"
                      else if String.length base > 48 then String.sub base 0 48
                      else base
                    in
                    let rec unique n =
                      let candidate = if n = 1 then base else Printf.sprintf "%s-%d" base n in
                      if List.mem candidate used_names then unique (n + 1) else candidate
                    in
                    Ok (unique 1)
              in
              (match choose_name with
              | Error message -> Error message
              | Ok chosen_name -> (
                  match
                    Client.spawn_daemon ~env:st.env ~root:target
                      ~env_overrides:[ ("AGENTD_AGENT_NAME", chosen_name) ] ()
                  with
                  | Error message -> Error message
                  | Ok () -> (
                      match wait_for_child_daemon st ~root:target ~attempts:80 with
                      | Error message -> Error message
                      | Ok child ->
                          let run_id = Ids.uuid () in
                          let handle =
                            Subagent.create st.subagents ~name:chosen_name ~session_id
                              ~root:target ~child ~run_id ~prompt
                          in
                          let display =
                            Registry.relative_root ~leader_root:leader.root target
                          in
                          let description =
                            Printf.sprintf "started subagent %s (%s) in %s" chosen_name handle.id
                              display
                          in
                          ignore
                            (Fiber.fork ~sw:st.sw (fun () ->
                                 run_subagent_worker st ~cfg ~selection ~target ~prompt ~handle
                                   ~parent_cancel));
                          Ok (handle.id, description)))))

let wait_subagent (st : state) ~cancel ~id ~timeout_ms ~slice_ms ~kill =
  match Subagent.lookup st.subagents id with
  | None -> None
  | Some handle ->
      let clock = clock st in
      let now = Eio.Time.now clock in
      let deadline = now +. (float_of_int timeout_ms /. 1000.) in
      if kill then begin
        if timeout_ms > 0 then Subagent.wait_until ~clock ~cancel ~deadline handle;
        (match Subagent.status handle with
        | Subagent.Finished _ -> ()
        | Subagent.Running ->
            (try Client.send_cancel ~env:st.env ~socket:handle.child.socket ~run_id:handle.run_id
             with _ -> ());
            let grace_deadline = Eio.Time.now clock +. 1.0 in
            Subagent.wait_until ~clock ~cancel ~deadline:grace_deadline handle;
            (match Subagent.status handle with
            | Subagent.Finished _ -> ()
            | Subagent.Running ->
                Subagent.finish handle
                  {
                    Subagent.outcome = "interrupted";
                    text = None;
                    error = None;
                    session_id = None;
                    turns = None;
                    elapsed_ms = None;
                  };
                (try ignore (Client.kill_tree ~env:st.env ~daemon:handle.child) with _ -> ())));
        Subagent.mark_announced handle;
        Some (Subagent.format_report handle)
      end
      else begin
        let window =
          if slice_ms > 0 then Float.min deadline (now +. (float_of_int slice_ms /. 1000.))
          else deadline
        in
        let stop () =
          Subagent.has_pending_report st.subagents ~session_id:handle.Subagent.session_id
        in
        Subagent.wait_until ~stop ~clock ~cancel ~deadline:window handle;
        (match Subagent.status handle with
        | Subagent.Finished _ -> Subagent.mark_announced handle
        | Subagent.Running -> ());
        Some (Subagent.format_report handle)
      end

let make_cluster (st : state) ~cancel : Tools.cluster =
  let _entries, self, leader, _members = group_context st in
  let self_name = Registry.agent_name ~leader self in
  {
    Tools.self_id = st.daemon.id;
    self_name;
    spawn =
      (fun ~cwd ~cfg ~selection ~session_id ~path ~prompt ~name ->
        spawn_subagent st ~cfg ~selection ~cwd ~session_id ~path ~prompt ~name
          ~parent_cancel:cancel);
    wait =
      (fun ~cancel:tool_cancel ~id ~timeout_ms ~slice_ms ~kill ->
        wait_subagent st ~cancel:tool_cancel ~id ~timeout_ms ~slice_ms ~kill);
    send =
      (fun ~to_ ~text ->
        match deliver_message st ~from_id:st.daemon.id ~to_ ~text with
        | Error message -> Error message
        | Ok result ->
            let names =
              Option.value (Jsonu.get_list "to" result) ~default:[]
              |> List.filter_map Jsonu.string
            in
            Ok (Printf.sprintf "sent message to %s" (String.concat ", " names)));
    receive =
      (fun ~session_id ->
        let messages =
          match drain_agent_messages st ~agent_id:st.daemon.id with
          | Ok messages -> List.map Group.format_message messages
          | Error _ -> []
        in
        messages @ Subagent.drain_finished st.subagents ~session_id);
    members = (fun () -> format_agents st);
  }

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
  let cluster =
    if Config.bool cfg "no_subagents" then None else Some (make_cluster st ~cancel:run.cancel)
  in
  let on_event event =
    (match event with
    | Agent.Started { session_id; provider; model; _ } ->
        Runs.set_started run ~session_id ~provider ~model
    | _ -> ());
    match agent_event_json event with
    | Some fields -> ignore (Runs.append run fields)
    | None -> ()
  in
  let resume = Jsonu.get_bool "resume" params = Some true in
  let run_request inherited_session_id : Agent.run_request =
    {
      cwd;
      root = st.daemon.root;
      prompt = run.prompt;
      selection = selection_of_params params;
      resume;
      inherited_session_id = (if resume then None else inherited_session_id);
      on_event;
      cancel = run.cancel;
      remote = (fun ~path ~tool ~args -> forward_tool st ~path ~tool ~args);
      cluster;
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
      let resume = Jsonu.get_bool "resume" params = Some true in
      (match
         Agent.resolve ~model_hint:(Jsonu.get_string "model_hint" params)
           ~preflight:true ~env:st.env ~cfg ~requested ~cwd ~resume
           ~inherited_session_id:None ~cancel:(Cancel.create ())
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
          selection = Selection.empty;
          model = Config.string cfg "model";
          cancel = Cancel.create ();
          remote = (fun ~path:_ ~tool:_ ~args:_ -> None);
          cluster = None;
        }
      in
      let output = Tools.run tool_ctx ~name:tool ~args in
      Protocol.send conn
        (Protocol.result ~id [ Jsonu.field "output" (`String output) ])
  | _ -> Protocol.send conn (Protocol.error ~id "missing tool or args parameter")

let json_fields = function
  | `Assoc fields -> List.map (fun (key, value) -> [ (key, value) ]) fields
  | other -> [ [ ("result", other) ] ]

let handle_agents (st : state) conn ~id =
  Protocol.send conn (Protocol.result ~id (json_fields (agents_result st)))

let handle_message (st : state) conn ~id ~params =
  match
    ( Jsonu.get_string "from" params,
      Jsonu.get_string "to" params,
      Jsonu.get_string "text" params )
  with
  | Some from_id, Some to_, Some text -> (
      match deliver_message st ~from_id ~to_ ~text with
      | Ok result -> Protocol.send conn (Protocol.result ~id (json_fields result))
      | Error message -> Protocol.send conn (Protocol.error ~id message))
  | _ -> Protocol.send conn (Protocol.error ~id "missing from, to, or text parameter")

let handle_messages (st : state) conn ~id ~params =
  match Jsonu.get_string "agent" params with
  | None -> Protocol.send conn (Protocol.error ~id "missing agent parameter")
  | Some agent_id -> (
      match drain_agent_messages st ~agent_id with
      | Error message -> Protocol.send conn (Protocol.error ~id message)
      | Ok messages ->
          Protocol.send conn
            (Protocol.result ~id
               [
                 Jsonu.field "messages"
                   (`List (List.map Group.to_json messages));
               ]))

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
  (* Only runs in flight: a finished run belongs to the journal and the session, not to the
     daemon's present state.  Their aggregate activity saves a client from deriving it from
     [runs]; it is absent while the daemon is idle. *)
  let runs =
    Runs.list st.runs () |> List.filter (fun (run : Runs.summary) -> run.status <> Runs.Finished)
  in
  let activity =
    if List.is_empty runs then None
    else if List.exists (fun (run : Runs.summary) -> run.status = Runs.Running) runs then
      Some "running"
    else Some "queued"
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
         Jsonu.f_string "activity" activity;
         Jsonu.field "runs" (`List (List.map run_summary_json runs));
       ])

let handle_selection (st : state) conn ~id =
  let selection = Selection.of_config (daemon_cfg st) in
  Protocol.send conn
    (Protocol.result ~id [ Jsonu.field "selection" (Selection.to_json selection) ])

(* Finish a run that was removed from its directory queue before it could start. The job is
   dropped so the worker cannot run it later, and the waiting client sees an interrupted
   result. *)
let finish_queued (st : state) (run : Runs.run) =
  Hashtbl.remove st.jobs run.Runs.id;
  let result =
    Agent.empty_result ~provider:"" ~model:"" ~effort:None ~outcome:`Interrupted ()
  in
  Runs.finish run (result_fields result)

(* Delete a queued run at the request of 'agentctl queue delete'. The lookup and dequeue are
   atomic, so a run that starts while the client is deleting it is refused instead of being
   cancelled after it has begun. *)
let handle_queue_delete (st : state) conn ~id ~params =
  let cwd =
    match Jsonu.get_string "cwd" params with
    | Some cwd -> Paths.canonical cwd
    | None -> st.daemon.root
  in
  match Registry.owner_of cwd with
  | Some owner when owner.id <> st.daemon.id ->
      forward_request st conn ~id ~method_name:"queue_delete" ~params ~target_socket:owner.socket
  | _ -> (
      let run_id = Option.value (Jsonu.get_string "run_id" params) ~default:"" in
      match Runs.delete_queued st.runs ~id:run_id with
      | Runs.Missing -> Protocol.send conn (Protocol.error ~id ("no such run: " ^ run_id))
      | Runs.Not_queued -> Protocol.send conn (Protocol.error ~id "run is not queued")
      | Runs.Deleted run ->
          finish_queued st run;
          let summary = Runs.summary st.runs run in
          Runs.forget st.runs ~id:run_id;
          Protocol.send conn
            (Protocol.result ~id [ Jsonu.field "run" (run_summary_json summary) ]))

(* Cancellation is explicit: closing a client connection only detaches it, so the run stays
   available for re-attachment. A run that is still waiting in its directory queue is removed
   and finished at once instead of occupying its turn later. *)
let cancel_run (st : state) run_id =
  match Runs.find st.runs run_id with
  | None -> ()
  | Some run -> (
      match Runs.take_queued st.runs ~id:run_id with
      | Some queued -> finish_queued st queued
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
  | "status" -> handle_status st conn ~id
  | "resolve" -> handle_resolve st conn ~id ~params
  | "prompt" ->
      if !(st.stopping) then
        Protocol.send conn (Protocol.error ~id "daemon is stopping")
      else handle_prompt st conn ~id ~params
  | "attach" -> handle_attach st conn ~id ~params
  | "runs" -> handle_runs st conn ~id ~params
  | "queue_delete" -> handle_queue_delete st conn ~id ~params
  | "tool" -> handle_tool st conn ~id ~params
  | "selection" -> handle_selection st conn ~id
  | "agents" -> handle_agents st conn ~id
  | "message" -> handle_message st conn ~id ~params
  | "messages" -> handle_messages st conn ~id ~params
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
    ?sandbox ?(no_network = false) ?(no_compact = false) ~(env : Eio_unix.Stdenv.base) ~root
    ~selection () =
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
    let cfg = cfg_with_overrides ?sandbox ~no_network ~no_compact selection in
    let agent_name = Config.string_opt cfg "agent_name" in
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
                      name = agent_name;
                    }
                  in
                  Registry.write_entry_locked daemon;
                  Ok (listener, daemon)
            in
            match claim with
            | Error message -> (Error message : (unit, string) result)
            | Ok (listener, daemon) ->
                daemon_ref := Some daemon;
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
                    no_network;
                    no_compact;
                    tasks;
                    runs = Runs.create_registry ~keep:16;
                    group = Group.create ();
                    subagents =
                      Subagent.create_registry
                        ~max_running:(max 1 (Config.int cfg "subagent.max_running"))
                        ();
                    spawn_mutex = Eio.Mutex.create ();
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
                  || Subagent.running_count st.subagents > 0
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
