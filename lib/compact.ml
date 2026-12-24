(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Conversation compaction: summarize the current context window into a seed message. /compact
   triggers it manually with an optional focus; the daemon also compacts automatically before a
   model request when estimated context usage crosses [compact.threshold] percent of
   [context_limit] (unless [compact.auto] is off). The seed is appended to the session and later
   context windows start there. *)

type result = {
  summary : string option;
  error : string option;
  usage : Types.usage;
  elapsed_ms : int;
  response_id : string option;
  served_model : string option;
}

let system_prompt =
  "Summarize the conversation so far so work can continue with full context. Include the user's \
   goals and constraints, decisions made, files read or changed, commands run and their \
   outcomes, errors encountered, and remaining work. Be concise but complete, and preserve \
   exact paths, identifiers, and unresolved questions."

let run ~session_id ~(env : Eio_unix.Stdenv.base) ~sw ~(cfg : Config.t)
    ~(def : Config.provider_def) ~(cancel : Cancel.t) ~model ~(items : Types.item list) ~focus
    ~(on_event : Llm.event -> unit) : result =
  let items =
    match focus with
    | Some focus when String.trim focus <> "" ->
        items
        @ [
            Types.User
              {
                text = "Focus the summary on: " ^ focus;
                origin = None;
              };
          ]
    | _ -> items
  in
  let request : Llm.request =
    {
      cwd = ".";
      system = Some system_prompt;
      items;
      tools = [];
      effort = None;
      session_id;
      max_tokens = Config.max_tokens def;
    }
  in
  let turn = Turn.init () in
  let usage = ref Types.empty_usage in
  let error = ref None in
  let response_id = ref None in
  let served_model = ref None in
  let started = Eio.Time.now (Eio.Stdenv.clock env) in
  let emit_event event =
    on_event event;
    match event with
    | Llm.Text_delta _ | Llm.Tool_call_start _ | Llm.Tool_call_delta _ | Llm.Tool_call_end _
    | Llm.Reasoning_item _ ->
        Turn.consume turn event
    | Llm.Done { usage = u; response_id = id; served_model = m; _ } ->
        usage := u;
        response_id := id;
        served_model := m;
        Turn.consume turn event
    | Llm.Error { message; usage = u; _ } ->
        error := Some message;
        (match u with Some u -> usage := u | None -> ());
        Turn.consume turn event
    | Llm.Retry _ | Llm.Progress _ | Llm.Reasoning_delta _ -> ()
  in
  Provider.stream ~env ~sw ~cfg ~def ~cancel request ~model ~on_event:emit_event;
  let elapsed_ms =
    int_of_float ((Eio.Time.now (Eio.Stdenv.clock env) -. started) *. 1000.)
  in
  let assembled = Turn.take_items turn in
  let text =
    assembled
    |> List.filter_map (function Types.Assistant { text; _ } -> Some text | _ -> None)
    |> String.concat "\n"
  in
  match !error with
  | Some e -> { summary = None; error = Some e; usage = !usage; elapsed_ms; response_id = !response_id; served_model = !served_model }
  | None ->
      if String.trim text = "" then
        {
          summary = None;
          error = Some "compaction produced an empty summary";
          usage = !usage;
          elapsed_ms;
          response_id = !response_id;
          served_model = !served_model;
        }
      else
        {
          summary = Some text;
          error = None;
          usage = !usage;
          elapsed_ms;
          response_id = !response_id;
          served_model = !served_model;
        }
