(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Provider dispatch: retry policy around the per-wire adapters, which implement [Adapter.S].
   See provider.ml for the retry and inference rules. *)

(* The wire name of a provider kind, as reported by [agentctl providers] and the daemon. *)
val kind_name : Config.provider_kind -> string

(* Preference for the kind's model families when ranking a catalog; larger is better. *)
val family_score : Config.provider_kind -> string list -> int

(* The provider's catalog: its [GET /models] listing, or a fixed catalog. *)
val list_models :
  env:Eio_unix.Stdenv.base ->
  cfg:Config.t ->
  def:Config.provider_def ->
  cancel:Cancel.t ->
  (string list, string) result

(* The model for a request: the explicit selection, or one inferred from the provider's
   catalog. *)
val resolve_model :
  ?hint:string ->
  ?preflight:bool ->
  env:Eio_unix.Stdenv.base ->
  cfg:Config.t ->
  def:Config.provider_def ->
  cancel:Cancel.t ->
  string option ->
  (string, string) result

(* Stream one turn, retrying transient failures before any content was emitted. *)
val stream :
  env:Eio_unix.Stdenv.base ->
  cfg:Config.t ->
  def:Config.provider_def ->
  cancel:Cancel.t ->
  Llm.request ->
  model:string ->
  on_event:(Llm.event -> unit) ->
  unit
