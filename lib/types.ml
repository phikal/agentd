(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Provider-independent conversation records and usage accounting. The canonical conversation is a
   flat list of items; compaction appends a seed and context windows start there.

   Item kinds as serialized in session files and the --json stream: [user] and [assistant]
   (text, optional origin), [tool_call] (call_id, tool_name, arguments as a JSON string),
   [tool_result] (call_id, output, optional origin), [reasoning] (reasoning_json,
   reasoning_text, provider, model), [turn_boundary] (separates provider round-trips), and
   [turn_usage].

   [origin] marks synthetic records: compact_seed (a compaction summary), continuation,
   interrupted, skipped, task_note (a background-task report), and compaction (a turn_usage for a
   summarization request).

   A [turn_usage] item carries a [usage] object (input, output, cached, cache_write, cost) plus
   elapsed_ms, in_tokens, cost_total, cost_estimated, context_limit, served_model, response_id,
   provider_label, model_label, effort, and route; absent values are omitted. Readers ignore
   record kinds and fields they do not recognize. *)

type usage = {
  input : int option;
  output : int option;
  cached : int option;
  cache_write : int option;
  cost : float option;
}

let empty_usage =
  { input = None; output = None; cached = None; cache_write = None; cost = None }

let add_opt f a b =
  match (a, b) with None, x -> x | x, None -> x | Some x, Some y -> Some (f x y)

let add_usage a b =
  {
    input = add_opt ( + ) a.input b.input;
    output = add_opt ( + ) a.output b.output;
    cached = add_opt ( + ) a.cached b.cached;
    cache_write = add_opt ( + ) a.cache_write b.cache_write;
    cost = add_opt ( +. ) a.cost b.cost;
  }

type provenance = {
  provider_label : string option;
  model_label : string option;
  effort : string option;
  served_model : string option;
  route : string option;
  response_id : string option;
}

let empty_provenance =
  {
    provider_label = None;
    model_label = None;
    effort = None;
    served_model = None;
    route = None;
    response_id = None;
  }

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

let origin_name = function
  | Compact_seed -> "compact_seed"
  | Continuation -> "continuation"
  | Interrupted -> "interrupted"
  | Skipped -> "skipped"
  | Refused -> "refused"
  | Summarized -> "summarized"
  | Task_note -> "task_note"
  | Compaction -> "compaction"

let origin_of_name = function
  | "compact_seed" -> Some Compact_seed
  | "continuation" -> Some Continuation
  | "interrupted" -> Some Interrupted
  | "skipped" -> Some Skipped
  | "refused" -> Some Refused
  | "summarized" -> Some Summarized
  | "task_note" -> Some Task_note
  | "compaction" -> Some Compaction
  | _ -> None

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

let user_text ?origin text = User { text; origin }
let assistant_text ?origin text = Assistant { text; origin }

(* Rough token estimate: four bytes per token. Good enough for compaction decisions. *)
let text_token_estimate = function
  | None -> 0
  | Some text -> (String.length text + 3) / 4

let item_token_estimate = function
  | User { text; _ } | Assistant { text; _ } -> text_token_estimate (Some text)
  | Tool_call { tool_name; arguments; _ } ->
      text_token_estimate (Some tool_name) + text_token_estimate (Some arguments)
  | Tool_result { output; _ } -> text_token_estimate (Some output)
  | Reasoning { reasoning_text; _ } -> text_token_estimate reasoning_text
  | Turn_boundary -> 0
  | Turn_usage _ -> 0

let tokens_of_items items = List.fold_left (fun acc i -> acc + item_token_estimate i) 0 items

(* Index of the newest compaction seed, or 0 when there is none. *)
let context_floor items =
  let rec last_seed idx best = function
    | [] -> best
    | User { origin = Some Compact_seed; _ } :: rest -> last_seed (idx + 1) idx rest
    | _ :: rest -> last_seed (idx + 1) best rest
  in
  last_seed 0 0 items

let context_window items =
  let floor = context_floor items in
  let rec drop n l = if n <= 0 then l else match l with [] -> [] | _ :: t -> drop (n - 1) t in
  drop floor items

let is_typed_prompt = function User { origin = None; _ } -> true | _ -> false

let fresh_item = function
  | User { text; _ } -> User { text; origin = None }
  | Assistant { text; _ } -> Assistant { text; origin = None }
  | Tool_call _ as i -> i
  | Tool_result { call_id; output; _ } -> Tool_result { call_id; output; origin = None }
  | Reasoning _ as i -> i
  | Turn_boundary -> Turn_boundary
  | Turn_usage { usage; _ } -> Turn_usage { usage; origin = None }

(* ---- JSON serialization ---- *)

let usage_to_json (u : usage) : Jsonu.t =
  Jsonu.obj
    [
      Jsonu.f_int "input" u.input;
      Jsonu.f_int "output" u.output;
      Jsonu.f_int "cached" u.cached;
      Jsonu.f_int "cache_write" u.cache_write;
      Jsonu.f_float "cost" u.cost;
    ]

let usage_of_json json =
  {
    input = Jsonu.get_int "input" json;
    output = Jsonu.get_int "output" json;
    cached = Jsonu.get_int "cached" json;
    cache_write = Jsonu.get_int "cache_write" json;
    cost = Jsonu.get_float "cost" json;
  }

let provenance_to_fields (p : provenance) =
  [
    Jsonu.f_string "provider_label" p.provider_label;
    Jsonu.f_string "model_label" p.model_label;
    Jsonu.f_string "effort" p.effort;
    Jsonu.f_string "served_model" p.served_model;
    Jsonu.f_string "route" p.route;
    Jsonu.f_string "response_id" p.response_id;
  ]

let provenance_of_json json =
  {
    provider_label = Jsonu.get_string "provider_label" json;
    model_label = Jsonu.get_string "model_label" json;
    effort = Jsonu.get_string "effort" json;
    served_model = Jsonu.get_string "served_model" json;
    route = Jsonu.get_string "route" json;
    response_id = Jsonu.get_string "response_id" json;
  }

let turn_usage_fields (u : turn_usage) : (string * Jsonu.t) list list =
  [
    Jsonu.field "usage" (usage_to_json u.usage);
    Jsonu.f_int "elapsed_ms" u.elapsed_ms;
    Jsonu.f_int "in_tokens" u.uncached_input;
    Jsonu.f_float "cost_total" u.cost_total;
    (if u.cost_estimated then Jsonu.field "cost_estimated" (`Bool true) else []);
    Jsonu.f_int "context_limit" u.context_limit;
  ]
  @ provenance_to_fields u.provenance

let turn_usage_to_json (u : turn_usage) : Jsonu.t = Jsonu.obj (turn_usage_fields u)

let turn_usage_of_json json =
  {
    usage = Jsonu.get_obj "usage" json |> Option.map usage_of_json |> Option.value ~default:empty_usage;
    elapsed_ms = Jsonu.get_int "elapsed_ms" json;
    uncached_input = Jsonu.get_int "in_tokens" json;
    cost_total = Jsonu.get_float "cost_total" json;
    cost_estimated = Jsonu.get_bool "cost_estimated" json |> Option.value ~default:false;
    context_limit = Jsonu.get_int "context_limit" json;
    provenance = provenance_of_json json;
  }

let origin_fields origin = Jsonu.f_string "origin" (Option.map origin_name origin)

let item_to_json = function
  | User { text; origin } ->
      Jsonu.obj
        [ Jsonu.field "kind" (`String "user"); Jsonu.field "text" (`String text);
          origin_fields origin ]
  | Assistant { text; origin } ->
      Jsonu.obj
        [ Jsonu.field "kind" (`String "assistant"); Jsonu.field "text" (`String text);
          origin_fields origin ]
  | Tool_call { call_id; tool_name; arguments } ->
      Jsonu.obj
        [
          Jsonu.field "kind" (`String "tool_call");
          Jsonu.field "call_id" (`String call_id);
          Jsonu.field "tool_name" (`String tool_name);
          Jsonu.field "arguments" (`String arguments);
        ]
  | Tool_result { call_id; output; origin } ->
      Jsonu.obj
        [
          Jsonu.field "kind" (`String "tool_result");
          Jsonu.field "call_id" (`String call_id);
          Jsonu.field "output" (`String output);
          origin_fields origin;
        ]
  | Reasoning { reasoning_json; reasoning_text; provider; model } ->
      Jsonu.obj
        [
          Jsonu.field "kind" (`String "reasoning");
          Jsonu.f_string "reasoning_json" reasoning_json;
          Jsonu.f_string "reasoning_text" reasoning_text;
          Jsonu.f_string "provider" provider;
          Jsonu.f_string "model" model;
        ]
  | Turn_boundary -> Jsonu.obj [ Jsonu.field "kind" (`String "turn_boundary") ]
  | Turn_usage { usage; origin } ->
      Jsonu.obj
        ([ Jsonu.field "kind" (`String "turn_usage") ]
        @ turn_usage_fields usage
        @ [ origin_fields origin ])

let item_of_json json =
  let origin = Option.bind (Jsonu.get_string "origin" json) origin_of_name in
  match Jsonu.get_string "kind" json with
  | Some "user" ->
      Option.map (fun text -> User { text; origin }) (Jsonu.get_string "text" json)
  | Some "assistant" ->
      Option.map (fun text -> Assistant { text; origin }) (Jsonu.get_string "text" json)
  | Some "tool_call" -> (
      match
        ( Jsonu.get_string "call_id" json,
          Jsonu.get_string "tool_name" json,
          Jsonu.get_string "arguments" json )
      with
      | Some call_id, Some tool_name, Some arguments -> Some (Tool_call { call_id; tool_name; arguments })
      | _ -> None)
  | Some "tool_result" -> (
      match (Jsonu.get_string "call_id" json, Jsonu.get_string "output" json) with
      | Some call_id, Some output -> Some (Tool_result { call_id; output; origin })
      | _ -> None)
  | Some "reasoning" ->
      Some
        (Reasoning
           {
             reasoning_json = Jsonu.get_string "reasoning_json" json;
             reasoning_text = Jsonu.get_string "reasoning_text" json;
             provider = Jsonu.get_string "provider" json;
             model = Jsonu.get_string "model" json;
           })
  | Some "turn_boundary" -> Some Turn_boundary
  | Some "turn_usage" -> Some (Turn_usage { usage = turn_usage_of_json json; origin })
  | _ -> None

type outcome = [ `Complete | `Error | `Interrupted | `Paused | `Max_turns ]

let outcome_name = function
  | `Complete -> "complete"
  | `Error -> "error"
  | `Interrupted -> "interrupted"
  | `Paused -> "paused"
  | `Max_turns -> "max_turns"
