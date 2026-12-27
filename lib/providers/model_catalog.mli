(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Pure model catalog ranking: which listed model a provider should use by default or for a
   remembered hint. [family_score] is the provider's own preference for model families (larger
   is better), supplied by its wire adapter. See model_catalog.ml for the ranking rules. *)

(* Lowercase alphanumeric components of a model id. *)
val model_tokens : string -> string list

(* Whether [id] names a chat model rather than an embedding, speech, or image model. *)
val chat_candidate : string -> bool

(* Score how well [hint], a provider or model alias, matches the listed model [id]. Three is an
   exact match, two matches all components, one a prefix, zero no match. *)
val hint_score : string -> string -> int

(* The default chat model out of a catalog, or [None] when it lists none. *)
val choose_model : family_score:(string list -> int) -> string list -> string option

(* The model to use for [requested], or the best catalog candidate without one. A [hint] is a
   tie-breaker; [requested] must be a listed chat model when no hint is given. *)
val select_catalog_model :
  ?hint:string ->
  family_score:(string list -> int) ->
  requested:string option ->
  string list ->
  (string, string) result

(* OpenRouter's [openrouter/auto] router alias, which no catalog lists. *)
val openrouter_auto_alias : provider:string -> model:string -> bool
