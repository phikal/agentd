(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Pure-OCaml HTTP/HTTPS client built on cohttp-eio and tls-eio. *)

let ensure_rng = lazy (Mirage_crypto_rng_unix.use_default ())

let authenticator =
  lazy
    (match Ca_certs.authenticator () with
    | Ok a -> a
    | Error (`Msg m) -> failwith ("cannot load CA certificates: " ^ m))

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
  Eio.Switch.run @@ fun sw ->
  with_cancellation ~cancel @@ fun () ->
  let uri = Uri.of_string url in
  let clock = Eio.Stdenv.clock env in
  let client = make_client env in
  let request () =
    Cohttp_eio.Client.post ~sw ~headers:(header_list headers)
      ~body:(Cohttp_eio.Body.of_string body) client uri
  in
  match
    Eio.Time.with_timeout clock timeout_s (fun () -> Ok (request ()))
  with
  | Error `Timeout -> Error "HTTP request timed out"
  | Ok (response, resp_body) -> (
      let status = Http.Response.status response |> Http.Status.to_int in
      if status < 200 || status >= 300 then
        let text = try Eio.Flow.read_all resp_body with _ -> "" in
        Ok (status, text)
      else
        let br = Eio.Buf_read.of_flow ~max_size:max_int resp_body in
        let rec loop () =
          match
            Eio.Time.with_timeout clock timeout_s (fun () -> Ok (Eio.Buf_read.line br))
          with
          | Error `Timeout -> failwith "HTTP read timed out"
          | Ok line ->
              Cancel.check cancel;
              on_line line;
              loop ()
          | exception End_of_file -> ()
        in
        (try
           loop ();
           Ok (status, "")
         with
         | Cancel.Cancelled -> raise Cancel.Cancelled
         | Eio.Cancel.Cancelled _ as exn -> raise exn
         | exn -> Error (Printexc.to_string exn)))

let get_json ~(env : Eio_unix.Stdenv.base) ~(cancel : Cancel.t) ~url ~headers ~timeout_s =
  Eio.Switch.run @@ fun sw ->
  with_cancellation ~cancel @@ fun () ->
  let uri = Uri.of_string url in
  let clock = Eio.Stdenv.clock env in
  let client = make_client env in
  match
    Eio.Time.with_timeout clock timeout_s (fun () ->
        Ok (Cohttp_eio.Client.get ~sw ~headers:(Http.Header.of_list headers) client uri))
  with
  | Error `Timeout -> Error "HTTP request timed out"
  | Ok (response, resp_body) -> (
      let status = Http.Response.status response |> Http.Status.to_int in
      let text = try Eio.Flow.read_all resp_body with _ -> "" in
      Ok (status, text))
