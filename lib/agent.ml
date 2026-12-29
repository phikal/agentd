(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Agent loop: session loading, provider round-trips, tool dispatch, compaction, and event
   emission. The daemon owns the Eio environment; this module owns conversation semantics. *)

type result = {
  outcome : Types.outcome;
  text : string option;
  error : string option;
  session_id : string option;
  turns : int;
  elapsed_ms : int;
  usage : Types.usage;
  cost : float option;
  context_tokens : int option;
  provider : string;
  model : string;
  served_model : string option;
  effort : string option;
}

type event =
  | Started of {
      session_id : string option;
      provider : string;
      model : string;
      effort : string option;
      auto_selected : bool;
      resumed : bool;
    }
  | Text_delta of string
  | Item of Jsonu.t
  | Retry of {
      attempt : int;
      max_attempts : int;
      delay_ms : int;
      http_status : int;
      message : string;
    }
  | Done of result

type run_request = {
  cwd : string;
  root : string;
  prompt : string;
  selection : Selection.t;
  resume_id : string option;
  continue_session : bool;
  inherited_session_id : string option;
  on_event : event -> unit;
  cancel : Cancel.t;
  remote : path:string -> tool:string -> args:string -> string option;
}

let empty_result ~provider ~model ~effort ~outcome ?error ?session_id () =
  {
    outcome;
    text = None;
    error;
    session_id;
    turns = 0;
    elapsed_ms = 0;
    usage = Types.empty_usage;
    cost = None;
    context_tokens = None;
    provider;
    model;
    served_model = None;
    effort;
  }

let usage_has_values (u : Types.usage) =
  u.input <> None || u.output <> None || u.cached <> None || u.cache_write <> None || u.cost <> None

(* Load the session a run will resume or continue, if any. *)
let load_existing ~cwd ~resume_id ~continue_session =
  match (resume_id, continue_session) with
  | Some id, _ -> (
      match Session.find ~cwd id with
      | Some loaded -> Ok (Some loaded)
      | None ->
          Error
            (Printf.sprintf
               "no session matching %s for this directory; run 'agentctl sessions' to list \
                recorded sessions"
               id))
  | None, true -> (
      match Session.newest ~cwd with
      | Some loaded -> Ok (Some loaded)
      | None ->
          Error
            "no session to continue for this directory; run 'agentctl do' to start a new one")
  | None, false -> Ok None

type resolution = {
  existing : Session.loaded option;
  selection : Selection.t;
  provider_def : Config.provider_def;
  model : string;
  effort : string option;
  auto_selected : bool;
}

(* Cheap local half of [resolve]: load the session, layer the selection, and check the
   provider. No network access. *)
let resolve_cheap ~(cfg : Config.t) ~(requested : Selection.t) ~cwd ~resume_id ~continue_session
    ~inherited_session_id =
  match
    match (resume_id, continue_session, inherited_session_id) with
    | Some id, _, _ -> load_existing ~cwd ~resume_id:(Some id) ~continue_session
    | _, true, _ -> load_existing ~cwd ~resume_id ~continue_session
    | None, false, Some id -> load_existing ~cwd ~resume_id:(Some id) ~continue_session:false
    | None, false, None -> Ok None
  with
  | Error message -> Error message
  | Ok existing ->
      let session_selection =
        match existing with Some loaded -> loaded.Session.last_selection | None -> Selection.empty
      in
      let selection = Selection.resolve ~cfg ~session:session_selection ~requested in
      (match Selection.resolve_provider ~cfg selection with
      | Error message -> Error message
      | Ok resolved ->
          Ok
            {
              existing;
              selection;
              provider_def = resolved.Selection.provider_def;
              model = Option.value resolved.Selection.model ~default:"";
              effort = resolved.Selection.effort;
              auto_selected = selection.Selection.provider = None;
            })

(* Fully resolve provider and model for a request, running model inference when needed. Shared
   by the run loop and the [resolve] protocol method so clients can fail before a prompt. *)
let resolve ~model_hint ~preflight ~(env : Eio_unix.Stdenv.base) ~(cfg : Config.t)
    ~(requested : Selection.t) ~cwd ~resume_id ~continue_session ~inherited_session_id ~cancel =
  match
    resolve_cheap ~cfg ~requested ~cwd ~resume_id ~continue_session ~inherited_session_id
  with
  | Error message -> Error message
  | Ok resolved -> (
      let def = resolved.provider_def in
      let requested_model = if resolved.model = "" then None else Some resolved.model in
      match Provider.resolve_model ?hint:model_hint ~preflight ~env ~cfg ~def ~cancel requested_model with
      | Error message -> Error message
      | Ok model -> Ok { resolved with model })

let run ~(env : Eio_unix.Stdenv.base) ~sw ~(cfg : Config.t) ~(tasks : Task.registry)
    (req : run_request) : result =
  let started_at = Eio.Time.now (Eio.Stdenv.clock env) in
  let elapsed_ms () = int_of_float ((Eio.Time.now (Eio.Stdenv.clock env) -. started_at) *. 1000.) in
  let finish_early ?session_id outcome ?error () =
    let result =
      empty_result ~provider:"" ~model:"" ~effort:None ~outcome ?error ?session_id ()
    in
    req.on_event (Done result);
    result
  in
  match
    resolve ~model_hint:None ~preflight:false ~env ~cfg ~requested:req.selection ~cwd:req.cwd
      ~resume_id:req.resume_id ~continue_session:req.continue_session
      ~inherited_session_id:req.inherited_session_id ~cancel:req.cancel
  with
  | exception Cancel.Cancelled -> finish_early `Interrupted ()
  | Error message -> finish_early `Error ~error:message ()
  | Ok resolved -> (
      let existing = resolved.existing in
      let selection = resolved.selection in
      let def = resolved.provider_def in
      let model = resolved.model in
      let existing_items =
        match existing with Some loaded -> loaded.Session.items | None -> []
      in
      let prompt_text, prompt_origin =
        if String.trim req.prompt <> "" then (Some req.prompt, None)
        else if existing_items <> [] then
          (Some "Continue.", Some Types.Continuation)
        else (None, None)
      in
      let resume_session_id =
        Option.map (fun (l : Session.loaded) -> l.header.id) existing
      in
      (match prompt_text with
      | None ->
          finish_early ?session_id:resume_session_id `Error
            ~error:"no prompt provided" ()
      | Some prompt_text ->
      let effective_selection =
        Selection.normalize
          {
            Selection.provider = Some def.Config.id;
            model = Some model;
            effort = resolved.effort;
          }
      in
              let session_file, session_id =
                match existing with
                | Some loaded -> (loaded.Session.path, loaded.header.id)
                | None ->
                    let path, header = Session.create ~cwd:req.cwd ~selection:effective_selection in
                    (path, header.Session.id)
              in
              let items = ref (match existing with Some l -> l.Session.items | None -> []) in
              let emit_item item =
                let json = Types.item_to_json item in
                Session.append_record session_file (Session.Item item);
                req.on_event (Item json)
              in
              let emit_control record =
                Session.append_record session_file record;
                req.on_event (Item (Session.record_to_json record))
              in
              (* Record a selection change on resume when the effective selection differs. *)
              (match existing with
              | Some loaded when loaded.Session.last_selection <> effective_selection ->
                  emit_control (Session.Selection_record effective_selection)
              | _ -> ());
              req.on_event
                (Started
                   {
                     session_id = Some session_id;
                     provider = def.Config.id;
                     model;
                     effort = resolved.effort;
                     auto_selected = selection.Selection.provider = None;
                     resumed = existing <> None;
                   });
              let owner_id = session_id in
              let append_item item =
                items := !items @ [ item ];
                emit_item item
              in
              append_item (Types.User { text = prompt_text; origin = prompt_origin });
                  (* The model the provider reports having served a turn. A router such as
                     OpenRouter answers with a model of its own choosing, so the model that did
                     the work can differ from the one that was requested; attribution follows
                     the served model once a turn names it, in the Environment section the model
                     reads and in the Git author of commits it makes. *)
                  let served_model = ref None in
                  let attributed_model () =
                    match !served_model with Some m when m <> model -> m | _ -> model
                  in
                  let prompt_cache = ref None in
                  let system () =
                    let label = attributed_model () in
                    match !prompt_cache with
                    | Some (cached, text) when cached = label -> text
                    | _ ->
                        let text = Prompt.build ~root:req.root ~cfg ~cwd:req.cwd ~model:label () in
                        prompt_cache := Some (label, text);
                        text
                  in
                  let tools =
                    List.map
                      (fun (tool : Tools.t) ->
                        {
                          Llm.name = tool.name;
                          description = tool.description;
                          schema = Tools.schema_of_tool tool;
                        })
                      (Tools.definitions cfg)
                  in
                  let max_turns = Config.int cfg "max_turns" in
                  let total_usage = ref Types.empty_usage in
                  let total_cost = ref None in
                  let context_tokens = ref None in
                  let turns_done = ref 0 in
                  let add_usage ~usage ~elapsed_ms ~origin ~response_id ~served_model () =
                    let turn_cost = usage.Types.cost in
                    total_usage := Types.add_usage !total_usage { usage with cost = None };
                    total_cost := Types.add_opt ( +. ) !total_cost turn_cost;
                    context_tokens :=
                      Some
                        (Types.tokens_of_items (Types.context_window !items)
                        + Types.text_token_estimate (system ()));
                    ignore response_id;
                    ignore served_model;
                    ignore elapsed_ms;
                    ignore origin;
                    ()
                  in
                  let usage_item ~usage ~elapsed_ms ~origin ~response_id ~served_model () =
                    let item_usage : Types.usage = { usage with cost = None } in
                    let cost_total = usage.Types.cost in
                    Types.Turn_usage
                      {
                        usage =
                          {
                            usage = item_usage;
                            elapsed_ms = Some elapsed_ms;
                            uncached_input = None;
                            cost_total;
                            cost_estimated = false;
                            context_limit = Some (Config.context_limit cfg def);
                            provenance =
                              {
                                Types.provider_label = None;
                                (* A router's answer names the model that was actually served,
                                   which is what the record should be attributed to. *)
                                model_label =
                                  (match served_model with
                                  | Some m when m <> model -> Some m
                                  | _ -> None);
                                effort = resolved.effort;
                                served_model;
                                route = None;
                                response_id;
                              };
                          };
                        origin;
                      }
                  in
                  let finish outcome text error =
                    let elapsed_ms = elapsed_ms () in
                    emit_control (Session.User_turn { elapsed_ms });
                    let result =
                      {
                        outcome;
                        text;
                        error;
                        session_id = Some session_id;
                        turns = !turns_done;
                        elapsed_ms;
                        usage = !total_usage;
                        cost = !total_cost;
                        context_tokens = !context_tokens;
                        provider = def.Config.id;
                        model = attributed_model ();
                        served_model =
                          (match !served_model with
                          | Some served when served <> model -> Some served
                          | _ -> None);
                        effort = resolved.effort;
                      }
                    in
                    req.on_event (Done result);
                    result
                  in
                  let compact_now ~focus =
                    let window = Types.context_window !items in
                    let compact_events event =
                      match event with
                      | Llm.Retry r ->
                          req.on_event
                            (Retry
                               {
                                 attempt = r.attempt;
                                 max_attempts = r.max_attempts;
                                 delay_ms = r.delay_ms;
                                 http_status = r.http_status;
                                 message = r.message;
                               })
                      | _ -> ()
                    in
                    let summary_result =
                      Compact.run ~session_id:(Some session_id) ~env ~cfg ~def ~cancel:req.cancel
                        ~model ~items:window ~focus
                        ~on_event:compact_events
                    in
                    match summary_result.Compact.summary with
                    | Some summary ->
                        append_item
                          (Types.User
                             { text = "Summary of earlier conversation:\n\n" ^ summary;
                               origin = Some Types.Compact_seed });
                        let item =
                          usage_item ~usage:summary_result.usage
                            ~elapsed_ms:summary_result.elapsed_ms ~origin:(Some Types.Compaction)
                            ~response_id:summary_result.response_id
                            ~served_model:summary_result.served_model ()
                        in
                        append_item item;
                        Ok ()
                    | None ->
                        Error (Option.value summary_result.error ~default:"compaction failed")
                  in
                  let should_auto_compact () =
                    Config.bool cfg "compact.auto"
                    &&
                    let window = Types.context_window !items in
                    let has_history =
                      List.exists
                        (function Types.Assistant _ | Types.Tool_result _ -> true | _ -> false)
                        window
                    in
                    has_history
                    &&
                    let tokens =
                      Types.tokens_of_items window + Types.text_token_estimate (system ())
                    in
                    let limit = Config.context_limit cfg def in
                    let threshold = max 1 (Config.int cfg "compact.threshold") in
                    tokens * 100 >= limit * threshold
                  in
                  let rec loop () =
                    Cancel.check req.cancel;
                    if max_turns > 0 && !turns_done >= max_turns then finish `Max_turns None None
                    else begin
                      if should_auto_compact () then ignore (compact_now ~focus:None);
                      let notes = Task.drain_finished ~session_id:owner_id tasks in
                      List.iter
                        (fun text -> append_item (Types.User { text; origin = Some Types.Task_note }))
                        notes;
                      append_item Types.Turn_boundary;
                      let turn = Turn.init () in
                      let done_info = ref None in
                      let error_info = ref None in
                      let turn_started = Eio.Time.now (Eio.Stdenv.clock env) in
                      let emit_llm event =
                        match event with
                        | Llm.Text_delta text ->
                            Turn.consume turn event;
                            req.on_event (Text_delta text)
                        | Llm.Tool_call_start _ | Llm.Tool_call_delta _ | Llm.Tool_call_end _
                        | Llm.Reasoning_item _ ->
                            Turn.consume turn event
                        | Llm.Reasoning_delta _ | Llm.Progress _ -> ()
                        | Llm.Retry r ->
                            req.on_event
                              (Retry
                                 {
                                   attempt = r.attempt;
                                   max_attempts = r.max_attempts;
                                   delay_ms = r.delay_ms;
                                   http_status = r.http_status;
                                   message = r.message;
                                 })
                        | Llm.Done { usage; response_id; served_model = served; _ } ->
                            (match served with
                            | Some m when String.trim m <> "" -> served_model := Some m
                            | _ -> ());
                            done_info := Some (usage, response_id, served);
                            Turn.consume turn event
                        | Llm.Error { message; usage; _ } ->
                            error_info := Some (message, usage);
                            Turn.consume turn event
                      in
                      let request : Llm.request =
                        {
                          cwd = req.cwd;
                          system = system ();
                          items = Types.context_window !items;
                          tools;
                          effort = resolved.effort;
                          session_id = Some session_id;
                          max_tokens = Config.max_tokens def;
                        }
                      in
                      Diag.log_transcript cfg ~system:(system ()) ~tools request.Llm.items;
                      let cancelled = ref false in
                      (try Provider.stream ~env ~cfg ~def ~cancel:req.cancel request ~model ~on_event:emit_llm
                       with Cancel.Cancelled -> cancelled := true);
                      let turn_elapsed_ms =
                        int_of_float ((Eio.Time.now (Eio.Stdenv.clock env) -. turn_started) *. 1000.)
                      in
                      if !cancelled then begin
                        (* Record the cut turn even when nothing streamed yet, so the session
                           keeps a visible interrupted response instead of an unanswered prompt. *)
                        Turn.interrupt turn;
                        let assembled = Turn.take_items turn in
                        List.iter append_item assembled;
                        List.iter
                          (function
                            | Types.Tool_call { call_id; _ } ->
                                append_item
                                  (Types.Tool_result
                                     { call_id; output = "[interrupted]"; origin = Some Types.Skipped })
                            | _ -> ())
                          assembled;
                        finish `Interrupted None None
                      end
                      else begin
                        turns_done := !turns_done + 1;
                        match (!error_info, !done_info) with
                        | Some (message, usage_opt), _ ->
                            let assembled = Turn.take_items turn in
                            let kept =
                              List.filter
                                (function Types.Assistant _ -> true | _ -> false)
                                assembled
                            in
                            List.iter append_item kept;
                            (match usage_opt with
                            | Some usage when usage_has_values usage ->
                                add_usage ~usage ~elapsed_ms:turn_elapsed_ms ~origin:None
                                  ~response_id:None ~served_model:None ();
                                append_item
                                  (usage_item ~usage ~elapsed_ms:turn_elapsed_ms ~origin:None
                                     ~response_id:None ~served_model:None ())
                            | _ -> ());
                            finish `Error None (Some message)
                        | None, Some (usage, response_id, served_model) ->
                            let assembled = Turn.take_items turn in
                            List.iter append_item assembled;
                            add_usage ~usage ~elapsed_ms:turn_elapsed_ms ~origin:None ~response_id
                              ~served_model ();
                            append_item
                              (usage_item ~usage ~elapsed_ms:turn_elapsed_ms ~origin:None
                                 ~response_id ~served_model ());
                            let calls =
                              List.filter_map
                                (function
                                  | Types.Tool_call { call_id; tool_name; arguments } ->
                                      Some (call_id, tool_name, arguments)
                                  | _ -> None)
                                assembled
                            in
                            if calls = [] then begin
                              let texts =
                                List.filter_map
                                  (function
                                    | Types.Assistant { text; _ } -> Some text
                                    | _ -> None)
                                  assembled
                              in
                              let text = String.concat "\n" texts in
                              finish `Complete (Some text) None
                            end
                            else begin
                              let interrupted = ref false in
                              List.iter
                                (fun (call_id, tool_name, arguments) ->
                                  if !interrupted then
                                    append_item
                                      (Types.Tool_result
                                         {
                                           call_id;
                                           output = "[interrupted]";
                                           origin = Some Types.Skipped;
                                         })
                                  else
                                    try
                                      Cancel.check req.cancel;
                                      let tool_ctx : Tools.ctx =
                                        {
                                          env;
                                          sw;
                                          cwd = req.cwd;
                                          root = req.root;
                                          session_id = owner_id;
                                          tasks;
                                          cfg;
                                          model = attributed_model ();
                                          cancel = req.cancel;
                                          remote = req.remote;
                                        }
                                      in
                                      let output =
                                        Tools.run tool_ctx ~name:tool_name
                                          ~args:arguments
                                      in
                                      append_item
                                        (Types.Tool_result { call_id; output; origin = None })
                                    with Cancel.Cancelled ->
                                      interrupted := true;
                                      append_item
                                        (Types.Tool_result
                                           {
                                             call_id;
                                             output = "[interrupted]";
                                             origin = Some Types.Interrupted;
                                           }))
                                calls;
                              if !interrupted then finish `Interrupted None None else loop ()
                            end
                        | None, None ->
                            finish `Error None (Some "provider stream ended without a result")
                      end
                    end
                  in
                  (try loop () with Cancel.Cancelled -> finish `Interrupted None None)))

let compact_session ~(env : Eio_unix.Stdenv.base) ~(cfg : Config.t)
    ~(requested : Selection.t) ~cwd ~session_id ~focus ~(on_event : event -> unit) =
  match Session.find ~cwd session_id with
  | None ->
      Error
        (Printf.sprintf
           "no session matching %s for this directory; run 'agentctl sessions' to list recorded \
            sessions"
           session_id)
  | Some loaded -> (
      let selection =
        Selection.resolve ~cfg ~session:loaded.Session.last_selection ~requested
      in
      match Selection.resolve_provider ~cfg selection with
      | Error message -> Error message
      | Ok resolved -> (
          let def = resolved.Selection.provider_def in
          match Provider.resolve_model ~env ~cfg ~def ~cancel:(Cancel.create ()) resolved.Selection.model with
          | Error message -> Error message
          | Ok model ->
              let window = Types.context_window loaded.Session.items in
              let compact_events event =
                match event with
                | Llm.Retry r ->
                    on_event
                      (Retry
                         {
                           attempt = r.attempt;
                           max_attempts = r.max_attempts;
                           delay_ms = r.delay_ms;
                           http_status = r.http_status;
                           message = r.message;
                         })
                | _ -> ()
              in
              let summary_result =
                Compact.run ~session_id:(Some loaded.header.id) ~env ~cfg ~def ~cancel:(Cancel.create ()) ~model ~items:window ~focus ~on_event:compact_events
              in
              (match summary_result.Compact.summary with
              | None ->
                  Error (Option.value summary_result.error ~default:"compaction failed")
              | Some summary ->
                  let append_item item =
                    Session.append_record loaded.Session.path (Session.Item item);
                    on_event (Item (Types.item_to_json item))
                  in
                  append_item
                    (Types.User
                       {
                         text = "Summary of earlier conversation:\n\n" ^ summary;
                         origin = Some Types.Compact_seed;
                       });
                  append_item
                    (Types.Turn_usage
                       {
                         usage =
                           {
                             Types.usage = { summary_result.usage with cost = None };
                             elapsed_ms = Some summary_result.elapsed_ms;
                             uncached_input = None;
                             cost_total = summary_result.usage.cost;
                             cost_estimated = false;
                             context_limit = Some (Config.context_limit cfg def);
                             provenance =
                               {
                                 Types.provider_label = None;
                                 model_label = None;
                                 effort = resolved.Selection.effort;
                                 served_model = summary_result.served_model;
                                 route = None;
                                 response_id = summary_result.response_id;
                               };
                           };
                         origin = Some Types.Compaction;
                       });
                  Ok ())))
