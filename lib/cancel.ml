(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Cooperative cancellation flag shared by a running agent turn. Fibers check it at natural
   points and raise [Cancelled], which the run handler turns into an interrupted outcome. *)

exception Cancelled

type t = {
  mutable cancelled : bool;
  changed : unit Eio.Promise.t;
  resolve_changed : unit Eio.Promise.u;
}

let create () =
  let changed, resolve_changed = Eio.Promise.create () in
  { cancelled = false; changed; resolve_changed }

let cancel t =
  if not t.cancelled then begin
    t.cancelled <- true;
    ignore (Eio.Promise.try_resolve t.resolve_changed ())
  end

let is_cancelled t = t.cancelled

let check t = if is_cancelled t then raise Cancelled

let await t = Eio.Promise.await t.changed
