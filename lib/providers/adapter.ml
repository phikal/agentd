(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* The interface a provider wire adapter implements for one provider kind, and the catalog
   helpers its implementations share. Provider dispatch, retries, and model resolution live in
   provider.ml and on top of this signature; per-wire request bodies and stream decoding live in
   the adapters. *)

module type S = sig
  val kind : Config.provider_kind
  val kind_name : string
  val discovery_headers : cfg:Config.t -> Config.provider_def -> (string * string) list
  val list_models : env:Eio_unix.Stdenv.base -> cfg:Config.t -> def:Config.provider_def ->
    cancel:Cancel.t -> (string list, string) result
  val family_score : string list -> int

  val resolve_model : ?hint:string -> preflight:bool -> env:Eio_unix.Stdenv.base ->
    cfg:Config.t -> def:Config.provider_def -> cancel:Cancel.t -> string option ->
    (string, string) result

  val stream_once : env:Eio_unix.Stdenv.base -> cfg:Config.t -> def:Config.provider_def ->
    cancel:Cancel.t -> Llm.request -> model:string -> on_event:(Llm.event -> unit) ->
    Wire.attempt
end

(* The URL of a provider's [GET /models] catalog. *)
let models_url (def : Config.provider_def) = Config.endpoint def "/models"

(* Authorization header for OpenAI-shaped wire APIs. *)
let bearer_header ~(cfg : Config.t) (def : Config.provider_def) =
  match Config.api_key cfg def with
  | Some key -> [ ("authorization", "Bearer " ^ key) ]
  | None -> []

(* Fetch a provider's [GET /models] catalog and return its model ids. *)
let fetch_model_ids ~(env : Eio_unix.Stdenv.base) ~(cancel : Cancel.t)
    (def : Config.provider_def) ~headers =
  match Http_client.get_json ~env ~cancel ~url:(models_url def) ~headers ~timeout_s:5.0 with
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
                match List.filter_map (fun entry -> Jsonu.get_string "id" entry) entries with
                | [] -> Error "model discovery returned no models"
                | ids -> Ok ids))

(* The explicit model selection: the requested model, else the provider's default; blank and
   [auto] mean no explicit selection. *)
let requested_model (def : Config.provider_def) model =
  match (match model with None -> def.default_model | some -> some) with
  | Some m when m <> "" && String.lowercase_ascii m <> "auto" -> Some m
  | _ -> None

(* Resolve a requested model against the provider's catalog. An explicit selection is kept
   unless a preflight check has to confirm it is a listed chat model; without one the catalog is
   listed and ranked. The OpenRouter router alias is kept as the requested model without a
   catalog lookup so a response can report the concrete model that served the turn. *)
let resolve_with_catalog ~list_models ~family_score ?hint ~preflight ~env ~cfg ~def ~cancel model
    =
  let requested = requested_model def model in
  let router_alias =
    match requested with
    | Some model -> Model_catalog.openrouter_auto_alias ~provider:def.Config.id ~model
    | None -> false
  in
  match requested with
  | Some m when (not preflight) || router_alias -> Ok m
  | _ ->
      Result.bind (list_models ~env ~cfg ~def ~cancel)
        (Model_catalog.select_catalog_model ?hint ~family_score ~requested)
      |> Result.map_error (fun why -> Printf.sprintf "provider %s: %s" def.Config.id why)
