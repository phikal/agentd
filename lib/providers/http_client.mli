(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Pure-OCaml HTTP/HTTPS client built on cohttp-eio and tls-eio. Connections are released as
   soon as a request completes, and cancellation interrupts a pending connect or body read. *)

(* Transport failures share the provider attempt error shape so callers can tell transient
   network errors (connection resets, EAGAIN, timeouts, unreachable hosts) from permanent ones. *)
type error = Wire.error_info

(* Classify an exception raised during a transport operation. Cancellation exceptions are not
   handled here and must be re-raised by the caller. *)
val error_of_exn : exn -> error

(* Send a POST request and stream response body lines to [on_line] for 2xx responses. Returns
   the status and, for non-2xx responses, the collected body; a 2xx response has an empty body
   and reports transport failures as [Error]. *)
val post_stream :
  env:Eio_unix.Stdenv.base ->
  cancel:Cancel.t ->
  url:string ->
  headers:(string * string) list ->
  body:string ->
  timeout_s:float ->
  on_line:(string -> unit) ->
  (int * string, error) result

(* Send a GET request and return the status and body. *)
val get_json :
  env:Eio_unix.Stdenv.base ->
  cancel:Cancel.t ->
  url:string ->
  headers:(string * string) list ->
  timeout_s:float ->
  (int * string, error) result
