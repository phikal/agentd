(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Provider-independent conversation records and usage accounting. See types.ml for the
   canonical description of each item kind, origin marker, and the JSON shape. *)

type usage = {
  input : int option;
  output : int option;
  cached : int option;
  cache_write : int option;
  cost : float option;
}

val empty_usage : usage

val add_opt : ('a -> 'a -> 'a) -> 'a option -> 'a option -> 'a option
val add_usage : usage -> usage -> usage

type provenance = {
  provider_label : string option;
  model_label : string option;
  effort : string option;
  served_model : string option;
  route : string option;
  response_id : string option;
}

val empty_provenance : provenance

type turn_usage = {
  usage : usage;
  elapsed_ms : int option;
  uncached_input : int option;
  cost_total : float option;
  cost_estimated : bool;
  context_limit : int option;
  provenance : provenance;
}

type origin =
  | Compact_seed
  | Continuation
  | Interrupted
  | Skipped
  | Refused
  | Summarized
  | Task_note
  | Compaction

val origin_name : origin -> string
val origin_of_name : string -> origin option

type item =
  | User of { text : string; origin : origin option }
  | Assistant of { text : string; origin : origin option }
  | Tool_call of { call_id : string; tool_name : string; arguments : string }
  | Tool_result of { call_id : string; output : string; origin : origin option }
  | Reasoning of {
      reasoning_json : string option;
      reasoning_text : string option;
      provider : string option;
      model : string option;
    }
  | Turn_boundary
  | Turn_usage of { usage : turn_usage; origin : origin option }

val user_text : ?origin:origin -> string -> item
val assistant_text : ?origin:origin -> string -> item

(* Rough token estimate: four bytes per token. *)
val text_token_estimate : string option -> int
val item_token_estimate : item -> int
val tokens_of_items : item list -> int

(* Index of the newest compaction seed, or 0 when there is none. *)
val context_floor : item list -> int
val context_window : item list -> item list

val is_typed_prompt : item -> bool
val fresh_item : item -> item

(* ---- JSON serialization ---- *)
val usage_to_json : usage -> Jsonu.t
val usage_of_json : Jsonu.t -> usage
val provenance_to_fields : provenance -> (string * Jsonu.t) list list
val provenance_of_json : Jsonu.t -> provenance
val turn_usage_fields : turn_usage -> (string * Jsonu.t) list list
val turn_usage_to_json : turn_usage -> Jsonu.t
val turn_usage_of_json : Jsonu.t -> turn_usage
val origin_fields : origin option -> (string * Jsonu.t) list
val item_to_json : item -> Jsonu.t
val item_of_json : Jsonu.t -> item option

type outcome = [ `Complete | `Error | `Interrupted | `Paused | `Max_turns ]

val outcome_name : outcome -> string
