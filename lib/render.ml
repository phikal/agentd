(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Plain, line-oriented rendering of session records for the interactive client.

   All output is strictly line-oriented: complete lines only, no escape sequences, cursor
   movement, carriage returns, or live redraws, and the REPL reads whole lines with a plain
   "> " prompt rather than raw mode. Model output is printed after terminal control sequences
   are removed; the original text remains in session and structured output.
   Every other line that is not model text begins with an annotation: one bracketed lowercase
   label naming the kind of record, followed by a one-line summary. Tool calls use the tool
   name as the label ("[bash] ls", "[read] path"), so the annotation matches the tool_name
   recorded in the session file and in the --json stream; the other kinds use "[task]",
   "[agent]", "[compacted]", "[interrupted]", and "[max_turns]". Multi-line detail — tool
   results, a background task's output, and an agent note — follows on tab-indented rows, so it
   reads as output and never as another annotation. *)

let summarize_arguments tool_name args =
  match Jsonu.parse_opt args with
  | Some json -> (
      match tool_name with
      | "bash" -> (
          match Jsonu.get_string "command" json with
          | Some c -> Text.one_line c
          | None -> Text.one_line args)
      | "read" | "write" | "edit" -> (
          match Jsonu.get_string "path" json with
          | Some p -> Text.one_line p
          | None -> Text.one_line args)
      | "wait" -> (
          match Jsonu.get_string "id" json with
          | Some id -> Text.one_line id
          | None -> Text.one_line args)
      | "subagent" -> (
          match Jsonu.get_string "path" json with
          | Some p -> Text.one_line p
          | None -> Text.one_line args)
      | "message" -> (
          match Jsonu.get_string "to" json with
          | Some to_ -> Text.one_line to_
          | None -> Text.one_line args)
      | "messages" | "agents" -> ""
      | _ -> Text.one_line args)
  | None -> Text.one_line args

let gutter_lines output =
  let lines = String.split_on_char '\n' output in
  let lines =
    match List.rev lines with "" :: rest -> List.rev rest | _ -> lines
  in
  String.concat "\n" (List.map (fun line -> "\t" ^ line) lines)

(* Split a background-task report into its one-line summary ("t1: exited 0") and the output
   that follows it. *)
let task_report text =
  match String.index_opt text '\n' with
  | Some i -> (String.sub text 0 i, String.sub text (i + 1) (String.length text - i - 1))
  | None -> (text, "")

(* Render an appended session record for the REPL. Assistant text is streamed separately via
   text_delta events, so assistant items return None here. *)
let render_item json =
  let rendered =
    match Jsonu.get_string "kind" json with
    | Some "user" -> (
        let text = Option.value (Jsonu.get_string "text" json) ~default:"" in
        match Jsonu.get_string "origin" json with
        | Some "task_note" -> (
            let head, body = task_report text in
            match String.trim body with
            | "" -> Some ("[task] " ^ head)
            | _ -> Some ("[task] " ^ head ^ "\n" ^ gutter_lines body))
        | Some "agent_note" -> (
            let head, body = task_report text in
            match String.trim body with
            | "" -> Some ("[agent] " ^ head)
            | _ -> Some ("[agent] " ^ head ^ "\n" ^ gutter_lines body))
        | Some "compact_seed" -> Some "[compacted]"
        | Some "continuation" -> None
        | Some _ -> None
        | None -> None)
    | Some "assistant" -> None
    | Some "tool_call" -> (
        match
          ( Jsonu.get_string "tool_name" json,
            Jsonu.get_string "arguments" json )
        with
        | Some name, Some args ->
            let summary = summarize_arguments name args in
            if summary = "" then Some (Printf.sprintf "[%s]" name)
            else Some (Printf.sprintf "[%s] %s" name summary)
        | _ -> None)
    | Some "tool_result" -> (
        match Jsonu.get_string "output" json with
        | Some output when output <> "" -> Some (gutter_lines output)
        | _ -> None)
    | Some "reasoning" | Some "turn_boundary" | Some "turn_usage" -> None
    | _ -> None
  in
  Option.map Text.sanitize_terminal_text rendered
