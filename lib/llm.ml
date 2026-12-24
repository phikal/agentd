(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Provider-independent streaming protocol. Provider adapters translate their native wire format
   into these events; the turn state machine owns everything downstream. *)

type usage = Types.usage

type event =
  | Text_delta of string
  | Tool_call_start of { id : string; name : string }
  | Tool_call_delta of { id : string; args_delta : string }
  | Tool_call_end of { id : string }
  | Reasoning_item of string
  | Reasoning_delta of string option
  | Retry of { attempt : int; max_attempts : int; delay_ms : int; http_status : int; message : string }
  | Progress of { processed : int; total : int; cache : int }
  | Done of {
      stop_reason : string option;
      usage : usage;
      response_id : string option;
      served_model : string option;
      route : string option;
    }
  | Error of { message : string; http_status : int option; usage : usage option }

type tool = { name : string; description : string; schema : Jsonu.t }

type request = {
  cwd : string;
  system : string option;
  items : Types.item list;
  tools : tool list;
  effort : string option;
  session_id : string option;
  max_tokens : int option;
}

type emit = event -> unit

let emit_text emit text = if text <> "" then emit (Text_delta text)

let empty_usage = Types.empty_usage
