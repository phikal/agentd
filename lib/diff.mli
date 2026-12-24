(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Unified diffs for the file tools, produced by diff(1) rather than by a diff of our own.
   [Some ""] means the contents are identical, and [None] means diff(1) could not be run, so
   callers can tell "nothing changed" apart from "no diff to show". *)

val unified :
  env:Eio_unix.Stdenv.base ->
  old_path:string ->
  new_path:string ->
  old_text:string ->
  new_text:string ->
  string option
