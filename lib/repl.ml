(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* REPL shell escapes and the context they add to the next prompt.

   A REPL line beginning with '!' runs the rest of the line in a shell from the session
   directory. '!cmd' keeps the command and its output as context for the next prompt, while
   '!!cmd' runs the command without keeping it. Kept runs are appended to the next prompt after
   the prompt text, the way piped input is appended to a one-shot prompt; callers cap the kept
   output at [tool_output_cap] before formatting it. *)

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

let shell_escape line =
  let line = String.trim line in
  if String.length line = 0 || line.[0] <> '!' then None
  else
    let keep_output = String.length line = 1 || line.[1] <> '!' in
    let start = if keep_output then 1 else 2 in
    let command = String.trim (String.sub line start (String.length line - start)) in
    Some { command; keep_output }

let status_text = function
  | Exited 0 -> None
  | Exited n -> Some (Printf.sprintf "[exit %d]" n)
  | Signaled s -> Some (Printf.sprintf "[signal %s]" (Posix_signal.name s))

let strip_trailing_newlines text =
  let i = ref (String.length text) in
  while !i > 0 && (text.[!i - 1] = '\n' || text.[!i - 1] = '\r') do
    decr i
  done;
  String.sub text 0 !i

let format_run run =
  let output = strip_trailing_newlines run.output in
  let body = if output = "" then "(no output)" else output in
  let status = match status_text run.status with Some s -> "\n" ^ s | None -> "" in
  Printf.sprintf "$ %s\n%s%s" run.command body status

let with_context ~prompt runs =
  if runs = [] then prompt
  else
    let blocks = String.concat "\n\n" (List.map format_run runs) in
    prompt ^ "\n\nShell commands run in the REPL, provided as context:\n\n" ^ blocks
