(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Cooperative cancellation flag shared by a running agent turn. Fibers check it at natural
   points and raise [Cancelled], which the run handler turns into an interrupted outcome. *)

exception Cancelled

type t = { mutable cancelled : bool }

let create () = { cancelled = false }
let cancel t = t.cancelled <- true
let is_cancelled t = t.cancelled

let check t = if t.cancelled then raise Cancelled
