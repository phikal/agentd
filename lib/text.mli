(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* String helpers shared by tools, providers, and path handling. *)

val contains : needle:string -> string -> bool
val replace : limit:int -> needle:string -> replacement:string -> string -> string
val replace_all : needle:string -> replacement:string -> string -> string
val replace_first : needle:string -> replacement:string -> string -> string
