(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Wire-format helpers shared by the provider adapters: attempt errors and SSE framing. *)

type error_info = { message : string; http_status : int option; retryable : bool }
type attempt = (unit, error_info) result

let error ~message ~http_status ~retryable = { message; http_status; retryable }

let is_retryable_status status =
  status = 408 || status = 409 || status = 425 || status = 429 || status >= 500

let retry_delay_ms ~base_ms ~attempt =
  let exponent = max 0 (attempt - 1) in
  min 30000 (base_ms * int_of_float (2.0 ** float_of_int exponent))

let error_message_of_body status body =
  let detail =
    match Jsonu.parse_opt body with
    | Some json -> (
        match Jsonu.member "error" json with
        | Some (`String s) -> s
        | Some error -> (
            match Jsonu.get_string "message" error with
            | Some m -> m
            | None -> (
                match Jsonu.get_string "msg" error with
                | Some m -> m
                | None -> String.trim body))
        | None -> (
            match Jsonu.get_string "message" json with
            | Some m -> m
            | None -> String.trim body))
    | None -> String.trim body
  in
  let detail = if String.length detail > 800 then String.sub detail 0 800 else detail in
  if detail = "" then Printf.sprintf "HTTP %d" status
  else Printf.sprintf "HTTP %d: %s" status detail

(* Payload of an SSE [data:] line, or [None] for other lines and the OpenAI [DONE] sentinel. *)
let sse_payload line =
  if String.starts_with ~prefix:"data:" line then
    let payload = String.trim (String.sub line 5 (String.length line - 5)) in
    if payload = "" || payload = "[DONE]" then None else Some payload
  else None
