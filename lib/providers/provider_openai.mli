(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* OpenAI Chat Completions adapter, shared by OpenAI and every OpenAI-compatible endpoint. *)

include Adapter.S

(* Chat Completions request body for [request] and [model], with the provider's extra body
   fields merged in. *)
val build_json : Llm.request -> model:string -> Config.provider_def -> Jsonu.t
