(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Child-process environments: inherit the daemon environment with [overrides] replacing
   inherited values. *)

val with_overrides : (string * string) list -> string array
