(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* The manual pages embedded from docs/man/ and the renderer behind '--help'. *)

(* Render the manual page for [name] ("agentctl" or "agentd") through man(1), which pages on a
   terminal, so that '--help' shows the same manual as 'man'. Returns false only when no
   renderer is installed or cannot be started, leaving the caller free to fall back to its own
   short help. *)
val show : string -> bool
