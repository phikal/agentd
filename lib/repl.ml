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
  | Signaled s -> Some (Printf.sprintf "[signal %s]" (Child.signal_name s))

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
  if List.is_empty runs then prompt
  else
    let blocks = String.concat "\n\n" (List.map format_run runs) in
    prompt ^ "\n\nShell commands run in the REPL, provided as context:\n\n" ^ blocks

(* Prompts detached from a shell are remembered by run id so that a later shell in the same
   directory can attach to them even if they finished while no client was watching. Entries
   live next to the rlwrap history under the state directory, one JSON object per line, and
   carry the daemon that holds the run so an unrelated daemon in the same directory does not
   consume them. *)

type detached_run = {
  cwd : string;
  daemon : string;
  run_id : string;
}

let detached_runs_path () = Filename.concat (Paths.state_dir ()) "detached_runs"

let read_detached_runs () =
  match Paths.read_file_opt (detached_runs_path ()) with
  | None -> []
  | Some text ->
      String.split_on_char '\n' text
      |> List.filter_map (fun line ->
             match Jsonu.parse_opt line with
             | Some json -> (
                 match
                   ( Jsonu.get_string "cwd" json,
                     Jsonu.get_string "daemon" json,
                     Jsonu.get_string "run_id" json )
                 with
                 | Some cwd, Some daemon, Some run_id -> Some { cwd; daemon; run_id }
                 | _ -> None)
             | None -> None)

let write_detached_runs runs =
  try
    let path = detached_runs_path () in
    if List.is_empty runs then (try Sys.remove path with Sys_error _ -> ())
    else begin
      Paths.mkdir_p (Filename.dirname path);
      let content =
        String.concat ""
          (List.map
             (fun run ->
               Jsonu.to_string
                 (Jsonu.obj
                    [
                      Jsonu.field "cwd" (`String run.cwd);
                      Jsonu.field "daemon" (`String run.daemon);
                      Jsonu.field "run_id" (`String run.run_id);
                    ])
               ^ "\n")
             runs)
      in
      Paths.write_file path content
    end
  with Sys_error _ | Unix.Unix_error _ -> ()

let detached_runs ~cwd ~daemon =
  read_detached_runs ()
  |> List.filter_map (fun run ->
         if run.cwd = cwd && run.daemon = daemon then Some run.run_id else None)

let add_detached_run ~cwd ~daemon ~run_id =
  let runs = read_detached_runs () in
  let known =
    List.exists (fun run -> run.cwd = cwd && run.daemon = daemon && run.run_id = run_id) runs
  in
  if not known then write_detached_runs (runs @ [ { cwd; daemon; run_id } ])

let forget_detached_run ~cwd ~daemon ~run_id =
  let runs = read_detached_runs () in
  let kept =
    List.filter
      (fun run -> not (run.cwd = cwd && run.daemon = daemon && run.run_id = run_id))
      runs
  in
  if List.length kept <> List.length runs then write_detached_runs kept
