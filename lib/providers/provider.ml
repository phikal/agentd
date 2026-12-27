(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Provider dispatch: retry policy around the per-wire adapters, which implement [Adapter.S].
   Effort is forwarded as [reasoning_effort] on OpenAI-shaped requests; Anthropic requests do not
   enable extended thinking. Model discovery and inference are the adapters' concern; see
   adapter.ml and model_catalog.ml. *)

(* Adapters by provider kind; the table is the single dispatch point. *)
let adapters : (Config.provider_kind * (module Adapter.S)) list =
  [
    (Config.Openai, (module Provider_openai : Adapter.S));
    (Config.Anthropic, (module Provider_anthropic : Adapter.S));
    (Config.Mock, (module Provider_mock : Adapter.S));
  ]

let adapter (kind : Config.provider_kind) = List.assoc kind adapters

let kind_name (kind : Config.provider_kind) =
  let (module A) = adapter kind in
  A.kind_name

let stream_once (def : Config.provider_def) =
  let (module A) = adapter def.Config.kind in
  A.stream_once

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

let list_models ~(env : Eio_unix.Stdenv.base) ~(cfg : Config.t) ~(def : Config.provider_def)
    ~(cancel : Cancel.t) =
  let (module A) = adapter def.kind in
  A.list_models ~env ~cfg ~def ~cancel

(* The family preference of a provider kind when ranking a model catalog. *)
let family_score (kind : Config.provider_kind) tokens =
  let (module A) = adapter kind in
  A.family_score tokens

(* The model for a request: the explicit selection, or one inferred from the provider's
   catalog. *)
let resolve_model ?hint ?(preflight = false) ~(env : Eio_unix.Stdenv.base) ~(cfg : Config.t)
    ~(def : Config.provider_def) ~(cancel : Cancel.t) model =
  let (module A) = adapter def.kind in
  A.resolve_model ?hint ~preflight ~env ~cfg ~def ~cancel model
