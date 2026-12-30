(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Scripted mock provider for tests and offline demos.

   Point AGENTD_MOCK_SCRIPT (or providers.mock.script) at a script file and select
   --provider mock. The script is a list of turns; each provider request consumes the next turn.
   A turn should end with [end-turn]. Lines are directives; blank lines and lines starting with
   # are ignored:
     text TEXT                        stream assistant text (\n, \t, \\ escapes; {{CWD}} expands
                                      to the session directory; {{CWD}} also expands in the
                                      script path itself)
     reasoning TEXT                   emit a reasoning delta
     tool NAME ARGS_JSON              emit a complete tool call
     delay MS                         sleep before the next directive (interruptible)
     usage in=N out=N cached=N cache_write=N cost=F
                                      set usage for the turn
     model NAME                       report NAME as the served model, as a router that
                                      answers with a different model than the one requested
     error MESSAGE                    emit a provider error
     overflow [limit=N]               emit a context-overflow error with the estimated request size
     end-turn                         finish the turn

   Without a script, or in interactive mode, the mock streams [mock response]. *)

let kind = Config.Mock
let kind_name = "mock"

let discovery_headers ~(cfg : Config.t) (def : Config.provider_def) =
  Adapter.bearer_header ~cfg def

(* The mock has no catalog: it lists its default model, and any requested model is served. *)
let list_models ~env:_ ~cfg:_ ~def ~cancel:_ =
  Ok [ Option.value def.Config.default_model ~default:"mock" ]

let family_score _tokens = 0

let resolve_model ?hint:_ ~preflight:_ ~env:_ ~cfg:_ ~def ~cancel:_ model =
  Ok (Option.value (Adapter.requested_model def model) ~default:"mock")

let error = Wire.error
type attempt = Wire.attempt

let strip_comment line =
  let line = String.trim line in
  if line = "" || line.[0] = '#' then None else Some line

let split_turns content =
  let turns = ref [] in
  let current = ref [] in
  String.split_on_char '\n' content
  |> List.iter (fun raw_line ->
         match strip_comment raw_line with
         | None -> ()
         | Some line ->
             let directive, argument =
               let line = String.trim line in
               match String.index_opt line ' ' with
               | Some i ->
                   ( String.sub line 0 i,
                     String.trim (String.sub line (i + 1) (String.length line - i - 1)) )
               | None -> (line, "")
             in
             if directive = "end-turn" then begin
               turns := List.rev !current :: !turns;
               current := []
             end
             else current := (directive, argument, line) :: !current);
  if !current <> [] then turns := List.rev !current :: !turns;
  List.rev !turns

let decode_escapes text =
  let buf = Buffer.create (String.length text) in
  let i = ref 0 in
  while !i < String.length text do
    if text.[!i] = '\\' && !i + 1 < String.length text then begin
      (match text.[!i + 1] with
      | 'n' -> Buffer.add_char buf '\n'
      | 't' -> Buffer.add_char buf '\t'
      | '\\' -> Buffer.add_char buf '\\'
      | c ->
          Buffer.add_char buf '\\';
          Buffer.add_char buf c);
      i := !i + 2
    end
    else begin
      Buffer.add_char buf text.[!i];
      incr i
    end
  done;
  Buffer.contents buf

let expand_cwd cwd text =
  let needle = "{{CWD}}" in
  let buf = Buffer.create (String.length text) in
  let n = String.length needle in
  let i = ref 0 in
  while !i < String.length text do
    if !i + n <= String.length text && String.sub text !i n = needle then begin
      Buffer.add_string buf cwd;
      i := !i + n
    end
    else begin
      Buffer.add_char buf text.[!i];
      incr i
    end
  done;
  Buffer.contents buf

let parse_usage spec =
  let input = ref None and output = ref None and cached = ref None and cache_write = ref None and cost = ref None in
  String.split_on_char ' ' (String.trim spec)
  |> List.iter (fun token ->
         if token <> "" then
           match String.index_opt token '=' with
           | None -> ()
           | Some i ->
               let key = String.sub token 0 i in
               let value = String.sub token (i + 1) (String.length token - i - 1) in
               (match key with
               | "in" | "input" -> input := int_of_string_opt value
               | "out" | "output" -> output := int_of_string_opt value
               | "cached" | "cache_read" -> cached := int_of_string_opt value
               | "cache_write" -> cache_write := int_of_string_opt value
               | "cost" -> cost := float_of_string_opt value
               | _ -> ()));
  {
    Types.input = !input;
    output = !output;
    cached = !cached;
    cache_write = !cache_write;
    cost = !cost;
  }

let parse_limit argument =
  let prefix = "limit=" in
  if String.length argument > String.length prefix && String.sub argument 0 (String.length prefix) = prefix then
    int_of_string_opt (String.trim (String.sub argument (String.length prefix) (String.length argument - String.length prefix)))
  else None

let cursors : (string, int) Hashtbl.t = Hashtbl.create 8

let sleep_interruptible ~clock ~cancel ms =
  let deadline = Eio.Time.now clock +. (float_of_int ms /. 1000.) in
  let rec loop () =
    Cancel.check cancel;
    let remaining = deadline -. Eio.Time.now clock in
    if remaining > 0. then begin
      Eio.Time.sleep clock (min remaining 0.05);
      loop ()
    end
  in
  loop ()

let stream_once ~(env : Eio_unix.Stdenv.base) ~(cfg : Config.t) ~(def : Config.provider_def)
    ~(cancel : Cancel.t) (request : Llm.request) ~model ~(on_event : Llm.event -> unit) : attempt =
  ignore def;
  Cancel.check cancel;
  let clock = Eio.Stdenv.clock env in
  let script_path =
    Config.string_opt cfg "providers.mock.script"
    |> Option.map (expand_cwd request.Llm.cwd)
  in
  match script_path with
  | None ->
      let text = "mock response" in
      on_event (Text_delta text);
      on_event
        (Done
           {
             stop_reason = Some "end_turn";
             usage = Types.empty_usage;
             response_id = None;
             served_model = Some model;
           });
      Ok ()
  | Some path -> (
      match Paths.read_file_opt path with
      | None -> Error (error ~message:(Printf.sprintf "mock script not found: %s" path) ~http_status:(None) ~retryable:(false))
      | Some content -> (
          let turns = split_turns content in
          let key = Option.value request.Llm.session_id ~default:"default" ^ "\000" ^ path in
          let turn_index = Option.value (Hashtbl.find_opt cursors key) ~default:0 in
          Hashtbl.replace cursors key (turn_index + 1);
          match List.nth_opt turns turn_index with
          | None -> Error (error ~message:"mock script exhausted" ~http_status:None ~retryable:(false))
          | Some directives ->
              let usage = ref Types.empty_usage in
              let served = ref model in
              let stop = ref false in
              List.iter
                (fun (directive, argument, line) ->
                  Cancel.check cancel;
                  if not !stop then
                    match directive with
                    | "delay" -> (
                        match int_of_string_opt argument with
                        | Some ms when ms > 0 -> sleep_interruptible ~clock ~cancel ms
                        | _ -> ())
                    | "text" ->
                        let text = expand_cwd request.Llm.cwd (decode_escapes argument) in
                        if text <> "" then on_event (Text_delta text)
                    | "reasoning" ->
                        let text = expand_cwd request.Llm.cwd (decode_escapes argument) in
                        on_event (Reasoning_delta (Some text))
                    | "tool" -> (
                        match String.index_opt argument ' ' with
                        | None ->
                            on_event
                              (Error
                                 {
                                   message = Printf.sprintf "mock: 'tool' needs name and JSON args: %s" line;
                                   http_status = None;
                                   usage = None;
                                 });
                            stop := true
                        | Some i -> (
                            let name = String.sub argument 0 i in
                            let args =
                              String.trim
                                (String.sub argument (i + 1) (String.length argument - i - 1))
                            in
                            let args = expand_cwd request.Llm.cwd args in
                            let id = Ids.uuid () in
                            on_event (Tool_call_start { id; name });
                            on_event (Tool_call_delta { id; args_delta = args });
                            on_event (Tool_call_end { id })))
                    | "usage" -> usage := parse_usage argument
                    | "model" -> if argument <> "" then served := argument
                    | "error" ->
                        on_event
                          (Error
                             {
                               message = decode_escapes argument;
                               http_status = None;
                               usage = None;
                             });
                        stop := true
                    | "overflow" ->
                        let request_tokens =
                          Types.text_token_estimate request.Llm.system
                          + Types.tokens_of_items request.Llm.items
                        in
                        let message =
                          match parse_limit argument with
                          | Some limit ->
                              Printf.sprintf
                                "request (%d tokens) exceeds the available context size (%d tokens), try increasing it"
                                request_tokens limit
                          | None ->
                              "the request exceeds the available context size, try increasing it"
                        in
                        on_event (Error { message; http_status = Some 400; usage = None });
                        stop := true
                    | "end-turn" -> ()
                    | other ->
                        on_event
                          (Error
                             {
                               message = Printf.sprintf "mock: unknown directive %s" other;
                               http_status = None;
                               usage = None;
                             });
                        stop := true)
                directives;
              Cancel.check cancel;
              if not !stop && not (List.exists (fun (d, _, _) -> d = "error" || d = "overflow") directives) then
                on_event
                  (Done
                     {
                       stop_reason = Some "end_turn";
                       usage = !usage;
                       response_id = Some ("mock-" ^ string_of_int turn_index);
                       served_model = (if !served = "" then None else Some !served);
                     });
              Ok ()))
