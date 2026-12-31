(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Pure-OCaml HTTP/HTTPS client built on cohttp-eio and tls-eio. *)

type error = Wire.error_info

let ensure_rng = lazy (Mirage_crypto_rng_unix.use_default ())

let authenticator =
  lazy
    (match Ca_certs.authenticator () with
    | Ok a -> a
    | Error (`Msg m) -> failwith ("cannot load CA certificates: " ^ m))

let transport_error ?(retryable = true) message =
  Wire.error ~message ~http_status:None ~retryable

let timeout_error message = transport_error message

(* A short user-facing description of the errno behind a failed socket operation. *)
let unix_error_description = function
  | Unix.EAGAIN | Unix.EWOULDBLOCK -> "network temporarily unavailable (EAGAIN)"
  | Unix.EINTR -> "network operation interrupted"
  | Unix.ECONNREFUSED -> "connection refused"
  | Unix.ECONNRESET -> "connection reset by peer"
  | Unix.ECONNABORTED -> "connection aborted"
  | Unix.EPIPE -> "broken pipe"
  | Unix.ETIMEDOUT -> "connection timed out"
  | Unix.EHOSTUNREACH -> "host unreachable"
  | Unix.ENETUNREACH -> "network unreachable"
  | Unix.ENETDOWN -> "network is down"
  | Unix.EHOSTDOWN -> "host is down"
  | Unix.ENOTCONN -> "socket is not connected"
  | code -> Unix.error_message code

let unix_error_retryable = function
  | Unix.EAGAIN | Unix.EWOULDBLOCK | Unix.EINTR | Unix.ECONNREFUSED | Unix.ECONNRESET
  | Unix.ECONNABORTED | Unix.EPIPE | Unix.ETIMEDOUT | Unix.EHOSTUNREACH | Unix.ENETUNREACH
  | Unix.ENETDOWN | Unix.EHOSTDOWN | Unix.ENOTCONN ->
      true
  | _ -> false

let error_of_unix_error code =
  transport_error ~retryable:(unix_error_retryable code)
    ("HTTP request failed: " ^ unix_error_description code)

let backend_detail ~fallback (backend : Eio.Exn.Backend.t) =
  match backend with
  | Eio_unix.Unix_error (code, _, _) -> unix_error_description code
  | _ -> fallback

let error_of_eio_error (err : Eio.Exn.err) =
  match err with
  | Eio.Net.E (Eio.Net.Connection_failure (Eio.Net.Refused backend)) ->
      transport_error
        ("HTTP request failed: " ^ backend_detail ~fallback:"connection refused" backend)
  | Eio.Net.E (Eio.Net.Connection_failure Eio.Net.Timeout) ->
      timeout_error "HTTP request timed out"
  | Eio.Net.E (Eio.Net.Connection_reset backend) ->
      transport_error
        ("HTTP request failed: "
        ^ backend_detail ~fallback:"connection reset by peer" backend)
  | Eio.Net.E (Eio.Net.Address_lookup_failed gai) ->
      let retryable =
        match gai with
        | Eio.Net.Getaddrinfo_error.AGAIN | Eio.Net.Getaddrinfo_error.FAIL -> true
        | _ -> false
      in
      transport_error ~retryable
        ("HTTP address lookup failed: " ^ Eio.Net.Getaddrinfo_error.to_message gai)
  | Eio.Net.E Eio.Net.Invalid_option ->
      transport_error ~retryable:false "HTTP request failed: invalid socket option"
  | Eio.Exn.X backend ->
      transport_error
        ("HTTP request failed: " ^ backend_detail ~fallback:"network error" backend)
  | _ -> transport_error ("HTTP request failed: " ^ Printexc.to_string (Eio.Exn.create err))

(* Failures that describe a permanent configuration problem rather than a transport outage. *)
let permanent_failure message =
  let mentions needle = Text.contains ~needle message in
  List.exists mentions
    [
      "no host";
      "Unknown scheme";
      "HTTPS not enabled";
      "HTTPS URL has no host";
      "invalid TLS configuration";
      "cannot load CA certificates";
    ]

let error_of_exn = function
  | Eio.Time.Timeout -> timeout_error "HTTP request timed out"
  | Unix.Unix_error (code, _, _) -> error_of_unix_error code
  | Eio.Io (err, _) -> error_of_eio_error err
  | End_of_file -> transport_error "HTTP connection closed unexpectedly"
  | Failure message ->
      transport_error ~retryable:(not (permanent_failure message))
        ("HTTP request failed: " ^ message)
  | Sys_error message ->
      transport_error ~retryable:true ("HTTP request failed: " ^ message)
  | exn -> transport_error ("HTTP request failed: " ^ Printexc.to_string exn)

let truncated_response =
  transport_error "HTTP connection closed before the response was complete"

(* Turn any transport exception into an error result, while letting cancellation propagate. *)
let guard f =
  try f () with
  | Cancel.Cancelled | Eio.Cancel.Cancelled _ as exn -> raise exn
  | exn -> Error (error_of_exn exn)

let make_client (env : Eio_unix.Stdenv.base) =
  let https uri flow =
    let host =
      match Uri.host uri with Some h -> h | None -> failwith "HTTPS URL has no host"
    in
    let config =
      match Tls.Config.client ~authenticator:(Lazy.force authenticator) () with
      | Ok config -> config
      | Error (`Msg m) -> failwith ("invalid TLS configuration: " ^ m)
    in
    let host = Domain_name.host_exn (Domain_name.of_string_exn host) in
    Tls_eio.client_of_flow (Tls.Config.peer config host) ~host flow
  in
  let _ = Lazy.force ensure_rng in
  Cohttp_eio.Client.make ~https:(Some https) (Eio.Stdenv.net env)

let header_list headers =
  Http.Header.of_list (("content-type", "application/json") :: headers)

(* [Cohttp_eio.Client] creates its socket with the switch passed to the request and never closes
   it itself; the connection lives until that switch ends. Each call therefore runs in its own
   switch so the descriptor is released as soon as the request completes, instead of piling up
   on the daemon's long-lived switch. *)

(* Race the exchange against the run flag so cancellation also interrupts a socket connect or
   body read. [Fiber.first] cancels the loser, and ending the switch closes the connection. *)
let with_cancellation ~cancel request =
  Cancel.check cancel;
  Eio.Fiber.first request (fun () ->
      Cancel.await cancel;
      raise Cancel.Cancelled)

(* Send a POST request and stream response body lines to [on_line] for 2xx responses.
   Returns (status, body) where body is only collected for non-2xx responses. *)
let post_stream ~(env : Eio_unix.Stdenv.base) ~(cancel : Cancel.t) ~url ~headers ~body
    ~timeout_s ~on_line =
  guard @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  with_cancellation ~cancel @@ fun () ->
  let uri = Uri.of_string url in
  let clock = Eio.Stdenv.clock env in
  let client = make_client env in
  let request () =
    Cohttp_eio.Client.post ~sw ~headers:(header_list headers)
      ~body:(Cohttp_eio.Body.of_string body) client uri
  in
  match Eio.Time.with_timeout clock timeout_s (fun () -> Ok (request ())) with
  | Error `Timeout -> Error (timeout_error "HTTP request timed out")
  | Ok (response, resp_body) -> (
      let status = Http.Response.status response |> Http.Status.to_int in
      if status < 200 || status >= 300 then
        let text = try Eio.Flow.read_all resp_body with _ -> "" in
        Ok (status, text)
      else
        let br = Eio.Buf_read.of_flow ~max_size:max_int resp_body in
        let rec loop () =
          match Eio.Time.with_timeout clock timeout_s (fun () -> Ok (Eio.Buf_read.line br)) with
          | Error `Timeout -> Error (timeout_error "HTTP read timed out")
          | Ok line ->
              Cancel.check cancel;
              on_line line;
              loop ()
          | exception End_of_file -> Ok ()
        in
        let expected_length = Http.Response.content_length response in
        match loop () with
        | Ok () -> (
            match expected_length with
            | Some expected when Eio.Buf_read.consumed_bytes br < expected ->
                Error truncated_response
            | _ -> Ok (status, ""))
        | Error _ as err -> err)

let get_json ~(env : Eio_unix.Stdenv.base) ~(cancel : Cancel.t) ~url ~headers ~timeout_s =
  guard @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  with_cancellation ~cancel @@ fun () ->
  let uri = Uri.of_string url in
  let clock = Eio.Stdenv.clock env in
  let client = make_client env in
  match
    Eio.Time.with_timeout clock timeout_s (fun () ->
        Ok (Cohttp_eio.Client.get ~sw ~headers:(Http.Header.of_list headers) client uri))
  with
  | Error `Timeout -> Error (timeout_error "HTTP request timed out")
  | Ok (response, resp_body) ->
      let status = Http.Response.status response |> Http.Status.to_int in
      let expected_length = Http.Response.content_length response in
      let text = Eio.Flow.read_all resp_body in
      (match expected_length with
      | Some expected when String.length text < expected -> Error truncated_response
      | _ -> Ok (status, text))
