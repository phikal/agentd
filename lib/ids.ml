(* SPDX-License-Identifier: AGPL-3.0-or-later *)

let rng = lazy (Random.State.make_self_init ())
let uuid () = Uuidm.to_string (Uuidm.v4_gen (Lazy.force rng) ())
