(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Anthropic Messages API adapter. *)

include Adapter.S

(* Messages API request body for [request] and [model]. *)
val build_json : Llm.request -> model:string -> Jsonu.t
