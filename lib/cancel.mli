(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Cooperative cancellation flag shared by a running agent turn. Fibers check it at natural
   points and raise [Cancelled], which the run handler turns into an interrupted outcome. *)

exception Cancelled

type t

val create : unit -> t
val cancel : t -> unit
val is_cancelled : t -> bool

val check : t -> unit

(* Wait until [cancel] is called. An already-cancelled flag returns immediately. *)
val await : t -> unit
