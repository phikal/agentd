(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Provider dispatch: retry policy and model resolution around the per-wire adapters.

   Effort is forwarded as [reasoning_effort] on OpenAI-shaped requests; Anthropic requests do not
   enable extended thinking. When no model is selected (no explicit flag, resumed session,
   config, or provider default_model), [resolve_model] asks the provider's GET /models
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
          ignore
            (Eio.Fiber.first
               (fun () -> Eio.Time.sleep clock (float_of_int delay_ms /. 1000.))
               (fun () -> Cancel.await cancel));
          Cancel.check cancel;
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

let list_models ~(env : Eio_unix.Stdenv.base) ~(cfg : Config.t) ~(def : Config.provider_def)
    ~(cancel : Cancel.t) =
  if def.kind = Config.Mock then Ok [ Option.value def.default_model ~default:"mock" ]
  else
  match
    Http_client.get_json ~env ~cancel ~url:(models_url def)
      ~headers:(discovery_headers ~cfg def @ def.headers) ~timeout_s:5.0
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
let chat_candidate id =
  let lower = String.lowercase_ascii id in
  String.trim id <> "" && not (List.exists (fun m -> contains_substring m lower) non_chat_markers)

let choose_model ~(kind : Config.provider_kind) (ids : string list) =
  let pool = List.filter chat_candidate ids in
  match List.sort (compare_candidates kind) pool with id :: _ -> Some id | [] -> None

(* A short alias can omit a namespace, version or intervening words. Match
   whole components or prefixes, not arbitrary fragments inside words. *)
let hint_score hint id =
  let words = model_tokens hint and tokens = model_tokens id in
  let compact = String.concat "" in
  if words = [] then 0
  else if compact words = compact tokens then 3
  else if List.for_all (fun word -> List.mem word tokens) words then 2
  else if List.for_all (fun word -> List.exists (String.starts_with ~prefix:word) tokens) words
          || String.starts_with ~prefix:(compact words) (compact tokens) then 1
  else 0

let select_catalog_model ?hint ~kind ~requested ids =
  match hint, requested with
  | Some hint, _ ->
      (* A remembered model is a tie-breaker, not a requirement: the catalog
         may have changed since the run that supplied it. *)
      let rank id = (hint_score hint id, Some id = requested, model_rank kind id) in
      let candidates = List.filter chat_candidate ids |> List.map (fun id -> (rank id, id)) in
      let order (a, x) (b, y) =
        match compare b a with 0 -> String.compare x y | c -> c
      in
      (match List.sort order candidates with
      | (_, id) :: _ -> Ok id
      | [] -> Error "no chat models listed")
  | None, Some id when not (List.mem id ids) -> Error ("model not listed: " ^ id)
  | None, Some id when not (chat_candidate id) -> Error ("not a chat model: " ^ id)
  | None, Some id -> Ok id
  | None, None -> (
      match choose_model ~kind ids with
      | Some id -> Ok id
      | None -> Error "no chat models listed")

let openrouter_auto_alias ~provider ~model =
  provider = "openrouter" && model = "openrouter/auto"

(* The resolve RPC checks explicit selections too. The subsequent prompt reuses the
   checked model without another network request. *)
let resolve_model ?hint ?(preflight = false) ~env ~cfg ~(def : Config.provider_def) ~cancel model =
  let requested =
    match (match model with None -> def.default_model | some -> some) with
    | Some m when m <> "" && String.lowercase_ascii m <> "auto" -> Some m
    | _ -> None
  in
  (* OpenRouter accepts this router alias even though it is not a catalog id. Keep it as the
     requested model so a response can report the concrete model that served the turn. *)
  let router_alias =
    match requested with
    | Some model -> openrouter_auto_alias ~provider:def.Config.id ~model
    | None -> false
  in
  match requested with
  | _ when def.kind = Config.Mock -> Ok (Option.value requested ~default:"mock")
  | Some m when not preflight || router_alias -> Ok m
  | _ ->
      Result.bind (list_models ~env ~cfg ~def ~cancel)
        (select_catalog_model ?hint ~kind:def.kind ~requested)
      |> Result.map_error (fun why -> Printf.sprintf "provider %s: %s" def.id why)
