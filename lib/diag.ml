(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Optional diagnostics: wire trace and model-facing transcript logs. Both append to the path
   named by AGENTD_TRACE / AGENTD_TRANSCRIPT (or the matching config keys). *)

let append path text =
  try
    let fd = Unix.openfile path [ Unix.O_WRONLY; Unix.O_APPEND; Unix.O_CREAT ] 0o600 in
    Unix.fchmod fd 0o600;
    let oc = Unix.out_channel_of_descr fd in
    set_binary_mode_out oc true;
    Fun.protect
      ~finally:(fun () -> close_out_noerr oc)
      (fun () ->
        output_string oc text;
        flush oc)
  with Sys_error _ -> ()

let trace cfg kind text =
  match Config.string_opt cfg "trace" with
  | None -> ()
  | Some path -> append path (Printf.sprintf "[%s] %s\n%s\n" kind (Session.now_timestamp ()) text)

let origin_label origin =
  match origin with
  | None -> ""
  | Some Types.Compact_seed -> " (compaction seed)"
  | Some Continuation -> " (continuation)"
  | Some Interrupted -> " (interrupted)"
  | Some Skipped -> " (skipped)"
  | Some Refused -> " (refused)"
  | Some Summarized -> " (summarized)"
  | Some Task_note -> " (task update)"
  | Some Compaction -> " (compaction)"

let render_item = function
  | Types.User { text; origin } -> Printf.sprintf "-- user%s --\n%s\n" (origin_label origin) text
  | Types.Assistant { text; origin } ->
      Printf.sprintf "-- assistant%s --\n%s\n" (origin_label origin) text
  | Types.Tool_call { tool_name; arguments; _ } ->
      Printf.sprintf "-- tool call: %s --\n%s\n" tool_name arguments
  | Types.Tool_result { output; origin; _ } ->
      Printf.sprintf "-- tool result%s --\n%s\n" (origin_label origin) output
  | Types.Reasoning { reasoning_text; reasoning_json; _ } ->
      Printf.sprintf "-- reasoning --\n%s\n"
        (match reasoning_text with
        | Some t -> t
        | None -> Option.value reasoning_json ~default:"")
  | Types.Turn_boundary -> "-- turn boundary --\n"
  | Types.Turn_usage _ -> ""

let log_transcript cfg ~system ~(tools : Llm.tool list) items =
  match Config.string_opt cfg "transcript" with
  | None -> ()
  | Some path ->
      let buf = Buffer.create 1024 in
      Buffer.add_string buf "=== request ===\n";
      (match system with
      | Some s when s <> "" -> Buffer.add_string buf ("-- system --\n" ^ s ^ "\n")
      | _ -> ());
      if tools <> [] then
        Buffer.add_string buf
          ("-- tools: " ^ String.concat ", " (List.map (fun (t : Llm.tool) -> t.name) tools) ^ " --\n");
      List.iter (fun item -> Buffer.add_string buf (render_item item)) items;
      append path (Buffer.contents buf)
