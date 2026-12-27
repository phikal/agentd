(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Anthropic Messages API adapter. *)

let kind = Config.Anthropic
let kind_name = "anthropic"

let discovery_headers ~(cfg : Config.t) (def : Config.provider_def) =
  (match Config.api_key cfg def with Some key -> [ ("x-api-key", key) ] | None -> [])
  @ [ ("anthropic-version", "2023-06-01") ]

let list_models ~env ~cfg ~def ~cancel =
  Adapter.fetch_model_ids ~env ~cancel def
    ~headers:(discovery_headers ~cfg def @ def.Config.headers)

let family_score tokens =
  if List.mem "sonnet" tokens then 3
  else if List.mem "opus" tokens then 2
  else if List.mem "haiku" tokens then 1
  else 0

let resolve_model ?hint ~preflight ~env ~cfg ~def ~cancel model =
  Adapter.resolve_with_catalog ~list_models ~family_score ?hint ~preflight ~env ~cfg ~def ~cancel
    model

let error = Wire.error
type attempt = Wire.attempt
let is_retryable_status = Wire.is_retryable_status
let error_message_of_body = Wire.error_message_of_body

let build_messages (request : Llm.request) =
  let messages : (string * Jsonu.t list) list ref = ref [] in
  let add_block role block =
    match !messages with
    | (last_role, blocks) :: rest when last_role = role ->
        messages := (role, block :: blocks) :: rest
    | _ -> messages := (role, [ block ]) :: !messages
  in
  let flush_pending_assistant () = () in
  ignore flush_pending_assistant;
  List.iter
    (function
      | Types.User { text; _ } ->
          add_block "user" (Jsonu.obj [ Jsonu.field "type" (`String "text"); Jsonu.field "text" (`String text) ])
      | Types.Assistant { text; _ } ->
          add_block "assistant"
            (Jsonu.obj [ Jsonu.field "type" (`String "text"); Jsonu.field "text" (`String text) ])
      | Types.Tool_call { call_id; tool_name; arguments } ->
          let input = match Jsonu.parse_opt arguments with Some j -> j | None -> Jsonu.obj [] in
          add_block "assistant"
            (Jsonu.obj
               [
                 Jsonu.field "type" (`String "tool_use");
                 Jsonu.field "id" (`String call_id);
                 Jsonu.field "name" (`String tool_name);
                 Jsonu.field "input" input;
               ])
      | Types.Tool_result { call_id; output; _ } ->
          add_block "user"
            (Jsonu.obj
               [
                 Jsonu.field "type" (`String "tool_result");
                 Jsonu.field "tool_use_id" (`String call_id);
                 Jsonu.field "content" (`String output);
               ])
      | Types.Reasoning _ | Types.Turn_boundary | Types.Turn_usage _ -> ())
    request.Llm.items;
  List.rev !messages
  |> List.map (fun (role, blocks_rev) ->
         Jsonu.obj
           [
             Jsonu.field "role" (`String role);
             Jsonu.field "content" (`List (List.rev blocks_rev));
           ])

let build_json (request : Llm.request) ~model =
  let fields =
    [
      Jsonu.field "model" (`String model);
      Jsonu.field "max_tokens" (`Int (Option.value request.Llm.max_tokens ~default:8192));
    ]
    @ (match request.Llm.system with
      | Some s when s <> "" -> [ Jsonu.field "system" (`String s) ]
      | _ -> [])
    @ [
        Jsonu.field "messages" (`List (build_messages request));
        Jsonu.field "stream" (`Bool true);
      ]
    @ (if request.Llm.tools = [] then []
       else
         [
           Jsonu.field "tools"
             (`List
                (List.map
                   (fun (tool : Llm.tool) ->
                     Jsonu.obj
                       [
                         Jsonu.field "name" (`String tool.name);
                         Jsonu.field "description" (`String tool.description);
                         Jsonu.field "input_schema" tool.schema;
                       ])
                   request.Llm.tools));
         ])
  in
  Jsonu.obj fields

type tool_state = { id : string; name : string; mutable args : string }

let stream_once ~(env : Eio_unix.Stdenv.base) ~(cfg : Config.t) ~(def : Config.provider_def)
    ~(cancel : Cancel.t) (request : Llm.request) ~model ~(on_event : Llm.event -> unit) : attempt =
  Cancel.check cancel;
  let url = Config.endpoint def "/messages" in
  let headers =
    (match Config.api_key cfg def with Some key -> [ ("x-api-key", key) ] | None -> [])
    @ [ ("anthropic-version", "2023-06-01"); ("accept", "text/event-stream") ]
    @ def.Config.headers
  in
  let body = Jsonu.to_string (build_json request ~model) in
  Diag.trace cfg "request" (url ^ "\n" ^ body);
  let timeout_s = float_of_int (Config.duration_ms cfg "http.timeout") /. 1000. in
  let tools : (int, tool_state) Hashtbl.t = Hashtbl.create 4 in
  let tool_order = ref [] in
  let started_any = ref false in
  let terminal = ref false in
  let error_result = ref None in
  let stop_reason = ref None in
  let input_tokens = ref None in
  let output_tokens = ref None in
  let cached_tokens = ref None in
  let cache_write = ref None in
  let response_id = ref None in
  let served_model = ref None in
  let usage () =
    if !input_tokens = None && !output_tokens = None && !cached_tokens = None then Types.empty_usage
    else
      {
        Types.input = !input_tokens;
        output = !output_tokens;
        cached = !cached_tokens;
        cache_write = !cache_write;
        cost = None;
      }
  in
  let finish_tools () =
    List.iter
      (fun index ->
        match Hashtbl.find_opt tools index with
        | Some _ -> on_event (Tool_call_end { id = (Hashtbl.find tools index).id })
        | None -> ())
      (List.rev !tool_order);
    Hashtbl.clear tools;
    tool_order := []
  in
  let process_json json =
    match Jsonu.get_string "type" json with
    | Some "message_start" -> (
        match Jsonu.get_obj "message" json with
        | None -> ()
        | Some message ->
            (match Jsonu.get_string "id" message with
            | Some id -> response_id := Some id
            | None -> ());
            (match Jsonu.get_string "model" message with
            | Some m -> served_model := Some m
            | None -> ());
            (match Jsonu.get_obj "usage" message with
            | Some usage ->
                input_tokens := Jsonu.get_int "input_tokens" usage;
                cached_tokens := Jsonu.get_int "cache_read_input_tokens" usage;
                cache_write := Jsonu.get_int "cache_creation_input_tokens" usage
            | None -> ()))
    | Some "content_block_start" -> (
        let index = Option.value (Jsonu.get_int "index" json) ~default:0 in
        match Jsonu.get_obj "content_block" json with
        | Some block -> (
            match Jsonu.get_string "type" block with
            | Some "tool_use" ->
                let id = Option.value (Jsonu.get_string "id" block) ~default:(Printf.sprintf "call_%d" index) in
                let name = Option.value (Jsonu.get_string "name" block) ~default:"" in
                Hashtbl.replace tools index { id; name; args = "" };
                tool_order := index :: !tool_order;
                started_any := true;
                on_event (Tool_call_start { id; name })
            | _ -> ())
        | None -> ())
    | Some "content_block_delta" -> (
        let index = Option.value (Jsonu.get_int "index" json) ~default:0 in
        match Jsonu.get_obj "delta" json with
        | None -> ()
        | Some delta -> (
            match Jsonu.get_string "type" delta with
            | Some "text_delta" -> (
                match Jsonu.get_string "text" delta with
                | Some text when text <> "" ->
                    started_any := true;
                    on_event (Text_delta text)
                | _ -> ())
            | Some "input_json_delta" -> (
                match (Jsonu.get_string "partial_json" delta, Hashtbl.find_opt tools index) with
                | Some partial, Some state when partial <> "" ->
                    state.args <- state.args ^ partial;
                    on_event (Tool_call_delta { id = state.id; args_delta = partial })
                | _ -> ())
            | _ -> ()))
    | Some "content_block_stop" -> (
        let index = Option.value (Jsonu.get_int "index" json) ~default:0 in
        match Hashtbl.find_opt tools index with
        | Some state ->
            Hashtbl.remove tools index;
            on_event (Tool_call_end { id = state.id })
        | None -> ())
    | Some "message_delta" -> (
        (match Jsonu.get_obj "delta" json with
        | Some delta -> (
            match Jsonu.get_string "stop_reason" delta with
            | Some reason -> stop_reason := Some reason
            | None -> ())
        | None -> ());
        match Jsonu.get_obj "usage" json with
        | Some usage -> output_tokens := Jsonu.get_int "output_tokens" usage
        | None -> ())
    | Some "message_stop" ->
        terminal := true;
        finish_tools ();
        on_event
          (Done
             {
               stop_reason = !stop_reason;
               usage = usage ();
               response_id = !response_id;
               served_model = !served_model;
               route = None;
             })
    | Some "error" -> (
        let message =
          match Jsonu.get_obj "error" json with
          | Some err -> (
              match Jsonu.get_string "message" err with Some m -> m | None -> "provider stream error")
          | None -> "provider stream error"
        in
        let err_type =
          match Jsonu.get_obj "error" json with
          | Some err -> Option.value (Jsonu.get_string "type" err) ~default:""
          | None -> ""
        in
        terminal := true;
        if not !started_any then
          error_result :=
            Some
              (error ~message ~http_status:None
                 ~retryable:(err_type = "overloaded_error" || err_type = "rate_limit_error"))
        else on_event (Error { message; http_status = None; usage = Some (usage ()) })
      )
    | _ -> ()
  in
  let process_line line =
    Cancel.check cancel;
    Diag.trace cfg "sse" line;
    if !terminal then ()
    else if String.length line > 5 && String.sub line 0 5 = "data:" then begin
      let payload = String.trim (String.sub line 5 (String.length line - 5)) in
      match Jsonu.parse_opt payload with Some json -> process_json json | None -> ()
    end
  in
  match Http_client.post_stream ~env ~cancel ~url ~headers ~body ~timeout_s ~on_line:process_line with
  | Error message -> Error (error ~message ~http_status:None ~retryable:(true))
  | Ok (status, body) ->
      if status < 200 || status >= 300 then
        Error
          (error ~message:(error_message_of_body status body) ~http_status:(Some status)
             ~retryable:(is_retryable_status status))
      else (
        match !error_result with
        | Some err -> Error err
        | None ->
            if not !terminal then begin
              finish_tools ();
              on_event
                (Done
                   {
                     stop_reason = !stop_reason;
                     usage = usage ();
                     response_id = !response_id;
                     served_model = !served_model;
                     route = None;
                   })
            end;
            Ok ())
