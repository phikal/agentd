(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* The interface a provider wire adapter implements for one provider kind, and the catalog
   helpers its implementations share. *)

module type S = sig
  (* The provider kind this adapter serves and the wire name reported for it. *)
  val kind : Config.provider_kind
  val kind_name : string

  (* Headers for [GET /models], shaped for the wire API. *)
  val discovery_headers : cfg:Config.t -> Config.provider_def -> (string * string) list

  (* The provider's model ids: its [GET /models] catalog, or a fixed catalog that needs no
     request. *)
  val list_models :
    env:Eio_unix.Stdenv.base ->
    cfg:Config.t ->
    def:Config.provider_def ->
    cancel:Cancel.t ->
    (string list, string) result

  (* Preference for model families when ranking a catalog; larger is better. *)
  val family_score : string list -> int

  (* The model for a request: the explicit selection, or one inferred from the catalog. *)
  val resolve_model :
    ?hint:string ->
    preflight:bool ->
    env:Eio_unix.Stdenv.base ->
    cfg:Config.t ->
    def:Config.provider_def ->
    cancel:Cancel.t ->
    string option ->
    (string, string) result

  (* One streaming request; retries happen in provider.ml around this call. *)
  val stream_once :
    env:Eio_unix.Stdenv.base ->
    cfg:Config.t ->
    def:Config.provider_def ->
    cancel:Cancel.t ->
    Llm.request ->
    model:string ->
    on_event:(Llm.event -> unit) ->
    Wire.attempt
end

(* The URL of a provider's [GET /models] catalog. *)
val models_url : Config.provider_def -> string

(* Authorization header for OpenAI-shaped wire APIs. *)
val bearer_header : cfg:Config.t -> Config.provider_def -> (string * string) list

(* Fetch a provider's [GET /models] catalog and return its model ids, retrying transient
   transport failures. *)
val fetch_model_ids :
  env:Eio_unix.Stdenv.base ->
  cfg:Config.t ->
  cancel:Cancel.t ->
  Config.provider_def ->
  headers:(string * string) list ->
  (string list, string) result

(* The explicit model selection: the requested model, else the provider's default; blank and
   [auto] mean no explicit selection. *)
val requested_model : Config.provider_def -> string option -> string option

(* Resolve a requested model against the provider's catalog, keeping an explicit selection
   except when a preflight check must confirm it is a listed chat model. *)
val resolve_with_catalog :
  list_models:
    (env:Eio_unix.Stdenv.base ->
     cfg:Config.t ->
     def:Config.provider_def ->
     cancel:Cancel.t ->
     (string list, string) result) ->
  family_score:(string list -> int) ->
  ?hint:string ->
  preflight:bool ->
  env:Eio_unix.Stdenv.base ->
  cfg:Config.t ->
  def:Config.provider_def ->
  cancel:Cancel.t ->
  string option ->
  (string, string) result
