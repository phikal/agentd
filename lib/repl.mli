(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* REPL shell escapes and the context they add to the next prompt. *)

type shell_escape = {
  command : string;
  keep_output : bool;
}

type shell_exit =
  | Exited of int
  | Signaled of int

type shell_run = {
  command : string;
  output : string;
  status : shell_exit;
}

(* Classify a REPL line that starts with '!': [keep_output] is false for '!!'. *)
val shell_escape : string -> shell_escape option

(* One-line note for a command that did not exit normally, or [None] for exit status 0. *)
val status_text : shell_exit -> string option

(* Append the kept shell runs to [prompt] as context, or leave it unchanged when there are none. *)
val with_context : prompt:string -> shell_run list -> string

(* Detached prompts remembered for a directory and daemon, so a later shell can re-attach. *)
val detached_runs : cwd:string -> daemon:string -> string list
val add_detached_run : cwd:string -> daemon:string -> run_id:string -> unit
val forget_detached_run : cwd:string -> daemon:string -> run_id:string -> unit
