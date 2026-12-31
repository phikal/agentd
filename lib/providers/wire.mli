(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Wire-format helpers shared by the provider adapters: attempt errors and SSE framing. *)

type error_info = { message : string; http_status : int option; retryable : bool }
type attempt = (unit, error_info) result

val error : message:string -> http_status:int option -> retryable:bool -> error_info
val is_retryable_status : int -> bool

(* Exponential backoff for the [attempt]-th retry, capped at 30 seconds. *)
val retry_delay_ms : base_ms:int -> attempt:int -> int

(* A one-line description of a non-2xx response from its status and body, using the message
   field of a JSON error body when the provider sent one. *)
val error_message_of_body : int -> string -> string

(* Payload of an SSE [data:] line, or [None] for other lines and the OpenAI [DONE] sentinel. *)
val sse_payload : string -> string option
