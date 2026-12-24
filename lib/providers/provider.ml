(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Provider dispatch: retry policy and model resolution around the per-wire adapters.

   Effort is forwarded as [reasoning_effort] on OpenAI-shaped requests; Anthropic requests do not
   enable extended thinking. When no model is selected (no explicit flag, preset, resumed
   session, config, or provider default_model), [resolve_model] asks the provider's GET /models
   endpoint and ranks the catalog: chat models only, stable releases over previews, newer
   versions, the provider's preferred family (for Anthropic: sonnet, opus, haiku), and
   full-sized over mini/nano tiers. An explicit [auto] skips default_model; when discovery fails
   the run reports the inference error and asks for --model. *)

type error_info = Wire.error_info

let stream_once (def : Config.provider_def) =
  match def.kind with
  | Config.Openai -> Provider_openai.stream_once
  | Config.Anthropic -> Provider_anthropic.stream_once
  | Config.Mock -> Provider_mock.stream_once

let stream ~(env : Eio_unix.Stdenv.base) ~(cfg : Config.t) ~(def : Config.provider_def)
    ~(cancel : Cancel.t) (request : Llm.request) ~model ~(on_event : Llm.event -> unit) =
  let attempt_fn = stream_once def in
  let max_attempts = 1 + max 0 (Config.int cfg "http.max_retries") in
  let base_ms = max 1 (Config.duration_ms cfg "http.retry_base") in
  let clock = Eio.Stdenv.clock env in
  let rec attempt n =
    let emitted_content = ref false in
    let emit event =
      (match event with
      | Llm.Text_delta _ | Llm.Tool_call_start _ | Llm.Tool_call_delta _
      | Llm.Tool_call_end _ ->
          emitted_content := true
      | _ -> ());
      on_event event
    in
    match attempt_fn ~env ~cfg ~def ~cancel request ~model ~on_event:emit with
    | Ok () -> ()
    | Error err ->
        if err.retryable && (not !emitted_content) && n < max_attempts then begin
          let delay_ms =
            min 30000 (base_ms * int_of_float (2.0 ** float_of_int (n - 1)))
          in
          on_event
            (Llm.Retry
               {
                 attempt = n;
                 max_attempts;
                 delay_ms;
                 http_status = Option.value err.http_status ~default:0;
                 message = err.message;
               });
          Eio.Time.sleep clock (float_of_int delay_ms /. 1000.);
          attempt (n + 1)
        end
        else
          on_event
            (Llm.Error { message = err.message; http_status = err.http_status; usage = None })
  in
  attempt 1

(* ---- Model discovery and inference ---- *)

let models_url (def : Config.provider_def) = Config.endpoint def "/models"

(* Headers for [GET /models], shaped for the provider's wire API. *)
let discovery_headers ~(cfg : Config.t) (def : Config.provider_def) =
  match def.kind with
  | Config.Anthropic ->
      (match Config.api_key cfg def with Some key -> [ ("x-api-key", key) ] | None -> [])
      @ [ ("anthropic-version", "2023-06-01") ]
  | _ ->
      (match Config.api_key cfg def with Some key -> [ ("authorization", "Bearer " ^ key) ] | None -> [])

let list_models ~(env : Eio_unix.Stdenv.base) ~(cfg : Config.t) ~(def : Config.provider_def) =
  match
    Http_client.get_json ~env ~url:(models_url def) ~headers:(discovery_headers ~cfg def)
      ~timeout_s:5.0
  with
  | Error e -> Error e
  | Ok (status, body) ->
      if status < 200 || status >= 300 then
        Error (Printf.sprintf "model discovery failed: HTTP %d" status)
      else
        match Jsonu.parse_opt body with
        | None -> Error "model discovery returned invalid JSON"
        | Some json -> (
            match Jsonu.get_list "data" json with
            | None -> Error "model discovery returned no models"
            | Some entries -> (
                match
                  List.filter_map (fun entry -> Jsonu.get_string "id" entry) entries
                with
                | [] -> Error "model discovery returned no models"
                | ids -> Ok ids))

let contains_substring needle haystack =
  let n = String.length needle in
  let rec go i =
    i + n <= String.length haystack
    && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let model_tokens id =
  let lower = String.lowercase_ascii id in
  let is_alnum c = (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') in
  let rec go i acc =
    if i >= String.length lower then List.rev acc
    else if is_alnum lower.[i] then begin
      let j = ref i in
      while !j < String.length lower && is_alnum lower.[!j] do
        incr j
      done;
      go !j (String.sub lower i (!j - i) :: acc)
    end
    else go (i + 1) acc
  in
  go 0 []

(* Models that cannot hold a chat conversation. *)
let non_chat_markers =
  [
    "embed"; "tts"; "whisper"; "audio"; "image"; "dall-e"; "moderation"; "transcribe";
    "realtime"; "rerank"; "speech"; "sora"; "guard"; "search"; "davinci"; "babbage"; "ocr";
  ]

let unstable_tokens =
  [ "preview"; "beta"; "experimental"; "alpha"; "deprecated"; "rc"; "dev" ]

let small_tokens =
  [ "mini"; "nano"; "lite"; "light"; "small"; "tiny"; "micro"; "flash"; "haiku" ]

(* Single-digit numeric components of the model id, so dates and parameter counts are ignored.
   A digit directly followed by [b] is a parameter size (e.g. [70b]), not a version. *)
let version_of tokens =
  let digits_of_token token =
    let rec go i acc =
      if i >= String.length token then List.rev acc
      else if token.[i] >= '0' && token.[i] <= '9' then begin
        let j = ref i in
        while !j < String.length token && token.[!j] >= '0' && token.[!j] <= '9' do
          incr j
        done;
        let run = String.sub token i (!j - i) in
        let param_size = !j < String.length token && token.[!j] = 'b' in
        let acc =
          if String.length run = 1 && not param_size then int_of_string run :: acc else acc
        in
        go !j acc
      end
      else go (i + 1) acc
    in
    go 0 []
  in
  List.concat_map digits_of_token tokens

let family_score kind tokens =
  match kind with
  | Config.Anthropic ->
      if List.mem "sonnet" tokens then 3
      else if List.mem "opus" tokens then 2
      else if List.mem "haiku" tokens then 1
      else 0
  | _ -> 0

(* Larger tuples are better defaults: stable over preview, newer version, preferred family for
   the wire API, and full-sized over mini/nano tiers. *)
let model_rank kind id =
  let tokens = model_tokens id in
  ( (not (List.exists (fun t -> List.mem t tokens) unstable_tokens)),
    version_of tokens,
    family_score kind tokens,
    not (List.exists (fun t -> List.mem t tokens) small_tokens) )

let compare_candidates kind a b =
  match compare (model_rank kind b) (model_rank kind a) with
  | 0 -> String.compare a b
  | c -> c

(* Pick the most suitable chat model out of a provider's [GET /models] catalog. *)
let choose_model ~(kind : Config.provider_kind) (ids : string list) =
  let chat_models =
    List.filter
      (fun id ->
        let lower = String.lowercase_ascii id in
        not (List.exists (fun m -> contains_substring m lower) non_chat_markers))
      ids
  in
  let pool = if chat_models = [] then ids else chat_models in
  match List.sort (compare_candidates kind) pool with id :: _ -> Some id | [] -> None

let infer_model ~(env : Eio_unix.Stdenv.base) ~(cfg : Config.t) ~(def : Config.provider_def) =
  if def.kind = Config.Mock then Ok "mock"
  else
    match list_models ~env ~cfg ~def with
    | Error e -> Error e
    | Ok ids -> (
        match choose_model ~kind:def.kind ids with
        | Some id -> Ok id
        | None -> Error "model discovery returned no models")

(* Resolution order: an explicit model, the provider's configured [default_model], then
   inference from the provider's model catalog. An explicit [auto] skips [default_model]. *)
let resolve_model ~(env : Eio_unix.Stdenv.base) ~(cfg : Config.t)
    ~(def : Config.provider_def) selection_model =
  match selection_model with
  | Some m when m <> "" && String.lowercase_ascii m <> "auto" -> Ok m
  | selection_model -> (
      let configured =
        match selection_model with
        | Some _ -> None
        | None -> def.Config.default_model
      in
      match configured with
      | Some m when m <> "" -> Ok m
      | _ -> (
          match infer_model ~env ~cfg ~def with
          | Ok m -> Ok m
          | Error why ->
              Error
                (Printf.sprintf
                   "no model selected for provider %s and inference failed (%s); pass --model \
                    or set AGENTD_MODEL"
                   def.id why)))
