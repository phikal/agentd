(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* String helpers shared by tools, providers, path handling, and plain-text output. *)

(* Incremental removal of terminal control sequences. Tabs and newlines and valid UTF-8 text are
   preserved; other C0/C1 controls and escape-sequence payloads are removed. Incomplete input is
   held until the next chunk, and [finish_terminal_text] discards it at end-of-input. *)
type terminal_sanitizer

val terminal_sanitizer : unit -> terminal_sanitizer
val sanitize_terminal_chunk : terminal_sanitizer -> string -> string
val finish_terminal_text : terminal_sanitizer -> unit
val sanitize_terminal_text : string -> string

val contains : needle:string -> string -> bool
val replace : limit:int -> needle:string -> replacement:string -> string -> string
val replace_all : needle:string -> replacement:string -> string -> string
val replace_first : needle:string -> replacement:string -> string -> string

(* Collapse newlines and carriage returns to single spaces. *)
val one_line : string -> string

(* At most [width] bytes on one line, ending with "..." when shortened; terminal control
   sequences are removed first so the cut cannot split a character or leave an escape behind. *)
val elide : width:int -> string -> string
