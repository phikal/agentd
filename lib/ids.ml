(* SPDX-License-Identifier: AGPL-3.0-or-later *)

let rng = lazy (Mirage_crypto_rng_unix.use_default ())

(* A version 4 UUID (RFC 4122) formatted as 8-4-4-4-12 hex digits. Run and daemon ids are
   capability-like handles, so they need unpredictable cryptographic randomness. *)
let uuid () =
  Lazy.force rng;
  let random = Mirage_crypto_rng.generate 16 in
  let bytes = Array.init 16 (fun i -> Char.code random.[i]) in
  bytes.(6) <- (bytes.(6) land 0x0F) lor 0x40;
  bytes.(8) <- (bytes.(8) land 0x3F) lor 0x80;
  let hex = "0123456789abcdef" in
  let buf = Buffer.create 36 in
  Array.iteri
    (fun i byte ->
      if i = 4 || i = 6 || i = 8 || i = 10 then Buffer.add_char buf '-';
      Buffer.add_char buf hex.[byte lsr 4];
      Buffer.add_char buf hex.[byte land 0x0F])
    bytes;
  Buffer.contents buf
