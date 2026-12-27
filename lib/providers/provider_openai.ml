(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* OpenAI Chat Completions adapter, shared by OpenAI and every OpenAI-compatible endpoint. *)

let kind = Config.Openai
let kind_name = "openai"

let discovery_headers ~(cfg : Config.t) (def : Config.provider_def) =
  Adapter.bearer_header ~cfg def

let list_models ~env ~cfg ~def ~cancel =
  Adapter.fetch_model_ids ~env ~cancel def
    ~headers:(discovery_headers ~cfg def @ def.Config.headers)

let family_score _tokens = 0

let resolve_model ?hint ~preflight ~env ~cfg ~def ~cancel model =
  Adapter.resolve_with_catalog ~list_models ~family_score ?hint ~preflight ~env ~cfg ~def ~cancel
    model

let substitute_session session_id s =
  Text.replace_all ~needle:"{session_id}" ~replacement:session_id s

let build_messages (request : Llm.request) =
  let messages = ref [] in
  let pending : (string list * (string * string * string) list) option ref = ref None in
  let flush () =
    match !pending with
    | None -> ()
    | Some (content_parts, calls) ->
        let content = String.concat "" (List.rev content_parts) in
        let content_field =
          if content <> "" then Jsonu.field "content" (`String content)
          else Jsonu.field "content" `Null
        in
        let calls_field =
          if calls = [] then []
          else
            [
              Jsonu.field "tool_calls"
                (`List
                   (List.rev_map
                      (fun (id, name, args) ->
                        Jsonu.obj
                          [
                            Jsonu.field "id" (`String id);
                            Jsonu.field "type" (`String "function");
                            Jsonu.field "function"
                              (Jsonu.obj
                                 [
                                   Jsonu.field "name" (`String name);
                                   Jsonu.field "arguments"
                                     (`String (if String.trim args = "" then "{}" else args));
                                 ]);
                          ])
                      calls));
            ]
        in
        messages :=
          Jsonu.obj ([ Jsonu.field "role" (`String "assistant"); content_field ] @ calls_field)
          :: !messages;
        pending := None
  in
  let ensure_pending () = if !pending = None then pending := Some ([], []) in
  List.iter
    (function
      | Types.User { text; _ } ->
          flush ();
          messages :=
            Jsonu.obj
              [ Jsonu.field "role" (`String "user"); Jsonu.field "content" (`String text) ]
            :: !messages
      | Types.Assistant { text; _ } -> (
          ensure_pending ();
          match !pending with
          | Some (parts, calls) -> pending := Some (text :: parts, calls)
          | None -> ())
      | Types.Tool_call { call_id; tool_name; arguments } -> (
          ensure_pending ();
          match !pending with
          | Some (parts, calls) ->
              pending := Some (parts, (call_id, tool_name, arguments) :: calls)
          | None -> ())
      | Types.Tool_result { call_id; output; _ } ->
          flush ();
          messages :=
            Jsonu.obj
              [
                Jsonu.field "role" (`String "tool");
                Jsonu.field "tool_call_id" (`String call_id);
                Jsonu.field "content" (`String output);
              ]
            :: !messages
      | Types.Reasoning _ | Types.Turn_boundary | Types.Turn_usage _ -> ())
    request.Llm.items;
  flush ();
  let chronological = List.rev !messages in
  match request.Llm.system with
  | Some system when system <> "" ->
      Jsonu.obj
        [ Jsonu.field "role" (`String "system"); Jsonu.field "content" (`String system) ]
      :: chronological
  | _ -> chronological

let build_json (request : Llm.request) ~model (def : Config.provider_def) =
  let effort_fields =
    match request.Llm.effort with
    | Some e when e <> "" && e <> "none" -> [ Jsonu.field "reasoning_effort" (`String e) ]
    | _ -> []
  in
  let tools =
    if request.Llm.tools = [] then []
    else
      [
        Jsonu.field "tools"
          (`List
             (List.map
                (fun (tool : Llm.tool) ->
                  Jsonu.obj
                    [
                      Jsonu.field "type" (`String "function");
                      Jsonu.field "function"
                        (Jsonu.obj
                           [
                             Jsonu.field "name" (`String tool.name);
                             Jsonu.field "description" (`String tool.description);
                             Jsonu.field "parameters" tool.schema;
                           ]);
                    ])
                request.Llm.tools));
        Jsonu.field "tool_choice" (`String "auto");
      ]
  in
  let max_tokens =
    match request.Llm.max_tokens with Some n -> [ Jsonu.field "max_tokens" (`Int n) ] | None -> []
  in
  let fields =
    [
      Jsonu.field "model" (`String model);
      Jsonu.field "messages" (`List (build_messages request));
      Jsonu.field "stream" (`Bool true);
      Jsonu.field "stream_options" (Jsonu.obj [ Jsonu.field "include_usage" (`Bool true) ]);
    ]
    @ effort_fields
    @ max_tokens
    @ tools
  in
  let extra = match def.Config.extra_body with Some (`Assoc fields) -> fields | _ -> [] in
  let extra_keys = List.map fst extra in
  let kept =
    List.concat fields |> List.filter (fun (k, _) -> not (List.mem k extra_keys))
  in
  Jsonu.obj (List.map (fun pair -> [ pair ]) kept @ [ extra ])

let decode_usage json =
  match Jsonu.get_obj "usage" json with
  | None -> None
  | Some usage ->
      let details = Jsonu.get_obj "prompt_tokens_details" usage in
      let cached =
        match details with
        | Some d -> Jsonu.get_int "cached_tokens" d
        | None -> Jsonu.get_int "cached_tokens" usage
      in
      Some
        {
          Types.input = Jsonu.get_int "prompt_tokens" usage;
          output = Jsonu.get_int "completion_tokens" usage;
          cached;
          cache_write = Jsonu.get_int "cache_write_tokens" usage;
          cost = Jsonu.get_float "cost" usage;
        }

type tool_state = {
  mutable id : string;
  mutable name : string;
  mutable args : string;
  mutable started : bool;
  mutable emitted_len : int;
}

let stream_once ~(env : Eio_unix.Stdenv.base) ~(cfg : Config.t) ~(def : Config.provider_def)
    ~(cancel : Cancel.t) (request : Llm.request) ~model ~(on_event : Llm.event -> unit) :
    Wire.attempt =
  Cancel.check cancel;
  let url = Config.endpoint def "/chat/completions" in
  let headers =
    (match Config.api_key cfg def with
    | Some key -> [ ("authorization", "Bearer " ^ key) ]
    | None -> [])
    @ List.map
        (fun (k, v) ->
          (k, match request.Llm.session_id with Some sid -> substitute_session sid v | None -> v))
        def.Config.headers
    @ [ ("accept", "text/event-stream") ]
  in
  let body = Jsonu.to_string (build_json request ~model def) in
  Diag.trace cfg "request" (url ^ "\n" ^ body);
  let timeout_s = float_of_int (Config.duration_ms cfg "http.timeout") /. 1000. in
  let tool_calls : (int, tool_state) Hashtbl.t = Hashtbl.create 4 in
  let tool_order = ref [] in
  let started_any = ref false in
  let terminal = ref false in
  let error_result = ref None in
  let stop_reason = ref None in
  let usage_ref = ref None in
  let response_id = ref None in
  let served_model = ref None in
  let handle_tool_delta index entry =
    let state =
      match Hashtbl.find_opt tool_calls index with
      | Some s -> s
      | None ->
          let s =
            {
              id = Option.value (Jsonu.get_string "id" entry) ~default:(Printf.sprintf "call_%d" index);
              name = "";
              args = "";
              started = false;
              emitted_len = 0;
            }
          in
          Hashtbl.add tool_calls index s;
          tool_order := index :: !tool_order;
          s
    in
    (match Jsonu.get_string "id" entry with Some id when id <> "" -> state.id <- id | _ -> ());
    (match Jsonu.get_obj "function" entry with
    | Some fn -> (
        (match Jsonu.get_string "name" fn with
        | Some name when name <> "" -> state.name <- name
        | _ -> ());
        match Jsonu.get_string "arguments" fn with
        | Some args when args <> "" -> state.args <- state.args ^ args
        | _ -> ())
    | None -> ());
    if (not state.started) && state.name <> "" then begin
      state.started <- true;
      started_any := true;
      on_event (Tool_call_start { id = state.id; name = state.name });
      if state.args <> "" then begin
        on_event (Tool_call_delta { id = state.id; args_delta = state.args });
        state.emitted_len <- String.length state.args
      end
    end
    else if state.started then begin
      let total = String.length state.args in
      if total > state.emitted_len then begin
        on_event
          (Tool_call_delta
             { id = state.id; args_delta = String.sub state.args state.emitted_len (total - state.emitted_len) });
        state.emitted_len <- total
      end
    end
  in
  let finish_tools () =
    List.iter
      (fun index ->
        match Hashtbl.find_opt tool_calls index with
        | Some state when state.started -> on_event (Tool_call_end { id = state.id })
        | _ -> ())
      (List.rev !tool_order)
  in
  let process_line line =
    Cancel.check cancel;
    Diag.trace cfg "sse" line;
    if not !terminal then
      match Option.bind (Wire.sse_payload line) Jsonu.parse_opt with
      | None -> ()
      | Some json ->
          (match Jsonu.get_string "id" json with Some id -> response_id := Some id | None -> ());
          (match Jsonu.get_string "model" json with
          | Some m -> served_model := Some m
          | None -> ());
          (* OpenRouter can leave [model] set to a router alias. Its final metadata chunk names
             the selected endpoint, which is the model that actually served the request. *)
          (match Jsonu.get_obj "openrouter_metadata" json with
          | Some metadata -> (
              match Jsonu.get_obj "endpoints" metadata with
              | Some endpoints -> (
                  match Jsonu.get_list "available" endpoints with
                  | Some entries ->
                      List.iter
                        (fun entry ->
                          if Jsonu.get_bool "selected" entry = Some true then
                            match Jsonu.get_string "model" entry with
                            | Some m when String.trim m <> "" -> served_model := Some m
                            | _ -> ())
                        entries
                  | None -> ())
              | None -> ())
          | None -> ());
          (match decode_usage json with Some u -> usage_ref := Some u | None -> ());
          (match Jsonu.member "error" json with
          | Some err ->
              let message =
                match Jsonu.get_string "message" err with
                | Some m -> m
                | None -> (
                    match Jsonu.string err with Some m -> m | None -> "provider stream error")
              in
              let code = Option.value (Jsonu.get_string "code" err) ~default:"" in
              terminal := true;
              if not !started_any then
                error_result :=
                  Some
                    (Wire.error ~message ~http_status:None
                       ~retryable:(code = "rate_limit_exceeded" || code = "server_error"))
              else on_event (Error { message; http_status = None; usage = None })
          | None -> (
              match Jsonu.get_list "choices" json with
              | None -> ()
              | Some (choice :: _) -> (
                  (match Jsonu.get_string "finish_reason" choice with
                  | Some reason -> stop_reason := Some reason
                  | None -> ());
                  match Jsonu.get_obj "delta" choice with
                  | None -> ()
                  | Some delta -> (
                      (match Jsonu.get_string "content" delta with
                      | Some text when text <> "" ->
                          started_any := true;
                          on_event (Text_delta text)
                      | _ -> ());
                      match Jsonu.get_list "tool_calls" delta with
                      | Some entries ->
                          List.iter
                            (fun entry ->
                              let index = Option.value (Jsonu.get_int "index" entry) ~default:0 in
                              handle_tool_delta index entry)
                            entries
                      | None -> ()))
              | Some [] -> ()))
  in
  match Http_client.post_stream ~env ~cancel ~url ~headers ~body ~timeout_s ~on_line:process_line with
  | Error message -> Error (Wire.error ~message ~http_status:None ~retryable:true)
  | Ok (status, body) ->
      if status < 200 || status >= 300 then
        Error
          (Wire.error ~message:(Wire.error_message_of_body status body)
             ~http_status:(Some status) ~retryable:(Wire.is_retryable_status status))
      else (
        match !error_result with
        | Some err -> Error err
        | None ->
            finish_tools ();
            on_event
              (Done
                 {
                   stop_reason = !stop_reason;
                   usage = Option.value !usage_ref ~default:Types.empty_usage;
                   response_id = !response_id;
                   served_model = !served_model;
                   route = None;
                 });
            Ok ())
