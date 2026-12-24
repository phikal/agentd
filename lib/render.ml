(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Plain, line-oriented rendering of session records for the interactive client.

   All output is strictly line-oriented: complete lines only, no escape sequences, cursor
   movement, carriage returns, or live redraws, and the REPL reads whole lines with a plain
   "> " prompt rather than raw mode. Model output is printed as written; tool calls appear as
   "[tool] argument-summary" lines and tool results as tab-prefixed output rows. *)

let one_line text =
  let buf = Buffer.create (String.length text) in
  String.iter
    (fun c -> if c = '\n' || c = '\r' then Buffer.add_char buf ' ' else Buffer.add_char buf c)
    text;
  let s = Buffer.contents buf in
  if String.length s > 120 then String.sub s 0 120 ^ "..." else s

let summarize_arguments tool_name args =
  match Jsonu.parse_opt args with
  | Some json -> (
      match tool_name with
      | "bash" -> (
          match Jsonu.get_string "command" json with Some c -> one_line c | None -> one_line args)
      | "read" | "write" | "edit" -> (
          match Jsonu.get_string "path" json with Some p -> one_line p | None -> one_line args)
      | "task_wait" -> (
          match Jsonu.get_string "id" json with Some id -> one_line id | None -> one_line args)
      | _ -> one_line args)
  | None -> one_line args

let gutter_lines output =
  let lines = String.split_on_char '\n' output in
  let lines =
    match List.rev lines with "" :: rest -> List.rev rest | _ -> lines
  in
  String.concat "\n" (List.map (fun line -> "\t" ^ line) lines)

(* Render an appended session record for the REPL. Assistant text is streamed separately via
   text_delta events, so assistant items return None here. *)
let render_item json =
  match Jsonu.get_string "kind" json with
  | Some "user" -> (
      let text = Option.value (Jsonu.get_string "text" json) ~default:"" in
      match Jsonu.get_string "origin" json with
      | Some "task_note" -> Some ("[task update]\n" ^ text)
      | Some "compact_seed" -> Some "[compacted context]"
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
          Some (Printf.sprintf "[%s] %s" name (summarize_arguments name args))
      | _ -> None)
  | Some "tool_result" -> (
      match Jsonu.get_string "output" json with
      | Some output when output <> "" -> Some (gutter_lines output)
      | _ -> None)
  | Some "reasoning" | Some "turn_boundary" | Some "turn_usage" -> None
  | _ -> None
