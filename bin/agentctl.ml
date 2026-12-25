(* SPDX-License-Identifier: AGPL-3.0-or-later *)

open Agentd_lib
open Cmdliner

(* ---- CLI options ---- *)

type opts = {
  todo : bool;
  json : bool;
  sexp : bool;
  verbose : bool;
  new_daemon : bool;
  continue : bool;
  resume : string option;
  provider : string option;
  model : string option;
  effort : string option;
  prompt_args : string list;
}

let nonempty = function Some "" | None -> None | Some v -> Some v

(* How a run writes its records to standard output: nothing but the assistant's text, one JSON
   object per line, or one s-expression per line for readers that parse those ([--sexp]). *)
type output_mode = Plain | Json | Sexp

let output_mode (opts : opts) =
  if opts.json then Json else if opts.sexp then Sexp else Plain

(* Plain output is a terminal boundary. Structured records bypass this sanitizer so their
   contents and framing remain unchanged. *)
let print_plain text = print_string (Text.sanitize_terminal_text text)
let print_plain_line text =
  print_plain text;
  print_char '\n';
  flush stdout
let prerr_plain text = output_string stderr (Text.sanitize_terminal_text text)
let prerr_plain_line text =
  prerr_plain text;
  output_char stderr '\n';
  flush stderr

let print_record ~(mode : output_mode) json =
  match mode with
  | Plain -> ()
  | Json ->
      print_string (Jsonu.to_string json);
      print_char '\n';
      flush stdout
  | Sexp ->
      print_string (Sexp.of_json_line json);
      print_char '\n';
      flush stdout

(* Add the [type] field an s-expression record stream dispatches on to a record that only carries
   its own [kind], keeping the record's fields in order. *)
let typed_record kind json =
  let fields = match json with `Assoc fields -> fields | other -> [ ("value", other) ] in
  `Assoc (("type", `String kind) :: fields)

let read_all_stdin () =
  let buf = Buffer.create 1024 in
  (try
     while true do
       Buffer.add_string buf (input_line stdin);
       Buffer.add_char buf '\n'
     done
   with End_of_file -> ());
  Buffer.contents buf

let selection_fields (selection : Selection.t) =
  [
    Jsonu.f_string "provider" (Selection.nonempty selection.provider);
    Jsonu.f_string "model" (Selection.nonempty selection.model);
    Jsonu.f_string "effort" (Selection.nonempty selection.effort);
  ]

let prompt_params ~cwd ~prompt ~run_id ~selection ~resume_id ~continue =
  Jsonu.obj
    ([
       Jsonu.field "cwd" (`String cwd);
       Jsonu.field "prompt" (`String prompt);
       Jsonu.field "run_id" (`String run_id);
       Jsonu.field "continue" (`Bool continue);
     ]
    @ selection_fields selection
    @ match resume_id with Some id -> [ Jsonu.field "resume_id" (`String id) ] | None -> [])

(* Ask the daemon to resolve the provider and model for [selection], including model inference,
   so one-shot runs and the REPL can fail before taking a prompt. *)
let resolve_selection ~env conn ~cwd ~selection ~resume_id ~continue =
  let params =
    Jsonu.obj
      ([ Jsonu.field "cwd" (`String cwd) ]
      @ selection_fields selection
      @ [ Jsonu.field "continue" (`Bool continue) ]
      @ match resume_id with Some id -> [ Jsonu.field "resume_id" (`String id) ] | None -> [])
  in
  Client.call ~env conn ~method_name:"resolve" ~params

(* --json turns stdout into a live JSONL stream framed by two records: this leading
   type=session record (session header fields without timestamp; id omitted when recording is
   disabled), the records the run appends as they are written, and the closing type=result
   record below with outcome (complete, error, interrupted, or max_turns), text, error, turns,
   elapsed_ms, context_tokens, cost, session_id (omitted when recording is disabled), and
   run_id (usable with 'agentctl attach ID'). Errors and warnings stay on stderr in both modes. *)
let session_record ~cwd ~session_id ~provider ~model ~effort =
  Jsonu.obj
    [
      Jsonu.field "type" (`String "session");
      Jsonu.field "version" (`Int 1);
      Jsonu.field "agentd_version" (`String Version.version);
      Jsonu.f_string "id" session_id;
      Jsonu.field "cwd" (`String cwd);
      Jsonu.field "provider" (`String provider);
      Jsonu.field "model" (`String model);
      Jsonu.f_string "effort" effort;
    ]

let result_record ~run_id (result : Jsonu.t) =
  Jsonu.obj
    [
      Jsonu.field "type" (`String "result");
      Jsonu.f_string "outcome" (Jsonu.get_string "outcome" result);
      Jsonu.f_string "text" (Jsonu.get_string "text" result);
      Jsonu.f_string "error" (Jsonu.get_string "error" result);
      Jsonu.f_int "turns" (Jsonu.get_int "turns" result);
      Jsonu.f_int "elapsed_ms" (Jsonu.get_int "elapsed_ms" result);
      Jsonu.f_int "context_tokens" (Jsonu.get_int "context_tokens" result);
      Jsonu.f_float "cost" (Jsonu.get_float "cost" result);
      Jsonu.f_string "session_id" (Jsonu.get_string "session_id" result);
      Jsonu.field "run_id" (`String run_id);
    ]

let print_banner started =
  let provider = Option.value (Jsonu.get_string "provider" started) ~default:"none" in
  let model = Option.value (Jsonu.get_string "model" started) ~default:"none" in
  let effort = Jsonu.get_string "effort" started in
  let auto = Option.value (Jsonu.get_bool "auto_selected" started) ~default:false in
  let resumed = Option.value (Jsonu.get_bool "resumed" started) ~default:false in
  let buf = Buffer.create 64 in
  Buffer.add_string buf (Printf.sprintf "agentctl: %s | %s" provider model);
  (match effort with Some e -> Buffer.add_string buf (" | " ^ e) | None -> ());
  if auto then Buffer.add_string buf " (auto-selected)";
  if resumed then Buffer.add_string buf " (resumed)";
  prerr_plain_line (Buffer.contents buf);
  match Jsonu.get_string "session_id" started with
  | Some id -> prerr_plain_line ("session " ^ id)
  | None -> ()

let print_stats (result : Jsonu.t) =
  let usage =
    match Jsonu.get_obj "usage" result with
    | Some json -> Types.usage_of_json json
    | None -> Types.empty_usage
  in
  let parts = ref [] in
  let add s = parts := s :: !parts in
  (match usage.Types.input with Some n -> add (Printf.sprintf "in %d" n) | None -> ());
  (match usage.Types.cached with Some n -> add (Printf.sprintf "cached %d" n) | None -> ());
  (match usage.Types.output with Some n -> add (Printf.sprintf "out %d" n) | None -> ());
  (match Jsonu.get_float "cost" result with
  | Some c -> add (Printf.sprintf "cost $%.4f" c)
  | None -> ());
  (match Jsonu.get_int "turns" result with Some n -> add (Printf.sprintf "turns %d" n) | None -> ());
  (match Jsonu.get_int "elapsed_ms" result with
  | Some ms -> add (Printf.sprintf "%.1fs" (float_of_int ms /. 1000.))
  | None -> ());
  if !parts <> [] then
    prerr_plain_line ("usage: " ^ String.concat " | " (List.rev !parts))

let retry_line event =
  Printf.sprintf "retrying (attempt %d/%d in %dms): %s"
    (Option.value (Jsonu.get_int "attempt" event) ~default:0)
    (Option.value (Jsonu.get_int "max_attempts" event) ~default:0)
    (Option.value (Jsonu.get_int "delay_ms" event) ~default:0)
    (Option.value (Jsonu.get_string "message" event) ~default:"")

let queued_line event =
  let ahead = Option.value (Jsonu.get_int "ahead" event) ~default:1 in
  Printf.sprintf "agentctl: queued (%d %s ahead)" ahead (if ahead = 1 then "run" else "runs")

(* Plain rendering of a streamed run: assistant text as it arrives, session records through
   [Render], retry notices on stderr. When [style] enables color (interactive REPL only) the
   assistant text is bold cyan, tool lines are dimmed, and task reports are yellow. Returns the
   printer and a finisher that closes a dangling line before anything else is printed. *)
let stream_renderer ?(style = Style.disabled) ?(verbose = false) () =
  let needs_newline = ref false in
  let sanitizer = Text.terminal_sanitizer () in
  (* Remember the tool behind each call_id so a result can be tied back to its call. *)
  let tool_names = Hashtbl.create 8 in
  let on_event event =
    match Jsonu.get_string "kind" event with
    | Some "text_delta" -> (
        match Jsonu.get_string "text" event with
        | Some t ->
            let t = Text.sanitize_terminal_chunk sanitizer t in
            print_string (Style.assistant style t);
            flush stdout;
            if t <> "" then needs_newline := t.[String.length t - 1] <> '\n'
        | None -> ())
    | Some "item" -> (
        match Jsonu.get_obj "record" event with
        | Some record -> (
            (match
               ( Jsonu.get_string "kind" record,
                 Jsonu.get_string "call_id" record,
                 Jsonu.get_string "tool_name" record )
             with
            | Some "tool_call", Some call_id, Some name ->
                Hashtbl.replace tool_names call_id name
            | _ -> ());
            let rendered =
              match Jsonu.get_string "kind" record with
              | Some "tool_result" when not verbose -> (
                  match Jsonu.get_string "call_id" record with
                  | Some call_id when Hashtbl.find_opt tool_names call_id = Some "read" -> None
                  | _ -> Render.render_item record)
              | _ -> Render.render_item record
            in
            match rendered with
            | Some rendered ->
                if !needs_newline then begin
                  print_char '\n';
                  needs_newline := false
                end;
                let rendered =
                  match Jsonu.get_string "kind" record with
                  | Some "tool_call" | Some "tool_result" -> Style.dim style rendered
                  | Some "user" -> Style.warning style rendered
                  | _ -> rendered
                in
                print_endline rendered;
                flush stdout;
                (* A finished background task is a job; surface it as an OSC 9 notification too. *)
                (match Jsonu.get_string "origin" record with
                | Some "task_note" ->
                    let text = Option.value (Jsonu.get_string "text" record) ~default:"" in
                    let first_line =
                      match String.index_opt text '\n' with
                      | Some i -> String.sub text 0 i
                      | None -> text
                    in
                    print_string (Style.notify style ("agentd: " ^ first_line));
                    flush stdout
                | _ -> ())
            | None -> ())
        | None -> ())
    | Some "retry" -> prerr_plain_line (retry_line event)
    | Some "queued" -> prerr_plain_line (queued_line event)
    | _ -> ()
  in
  let finish () =
    Text.finish_terminal_text sanitizer;
    if !needs_newline then begin
      print_char '\n';
      needs_newline := false
    end;
    flush stdout
  in
  (on_event, finish)

(* Report a finished run and return the process exit code. [streamed] is true when the assistant
   text was already rendered from events, so the final text is not printed a second time. *)
let report_run_result ~mode ~verbose ~streamed ~was_interrupted ~run_id (result : Jsonu.t) =
  let outcome = Option.value (Jsonu.get_string "outcome" result) ~default:"error" in
  if mode <> Plain then begin
    print_record ~mode (result_record ~run_id result);
    if outcome = "complete" then 0 else if outcome = "interrupted" then 130 else 1
  end
  else begin
    let exit_code =
      match outcome with
      | "complete" -> (
          match Jsonu.get_string "text" result with
          | Some text when (not streamed) && text <> "" ->
              let text = Text.sanitize_terminal_text text in
              print_plain text;
              if text <> "" && text.[String.length text - 1] <> '\n' then print_char '\n';
              flush stdout;
              0
          | _ -> 0)
      | "interrupted" ->
          prerr_endline "agentctl: interrupted";
          130
      | "max_turns" ->
          prerr_endline "agentctl: stopped (max_turns)";
          1
      | _ ->
          prerr_plain_line
            ("agentctl: "
            ^ Option.value (Jsonu.get_string "error" result) ~default:"run failed");
          1
    in
    if verbose then begin
      print_stats result;
      (match Jsonu.get_string "session_id" result with
      | Some id -> prerr_plain_line (Printf.sprintf "resume with: agentctl do --resume=%s" id)
      | None -> ());
      prerr_plain_line (Printf.sprintf "re-attach with: agentctl attach %s" run_id)
    end;
    if was_interrupted && exit_code = 0 then 130 else exit_code
  end

(* ---- One-shot run ---- *)

(* Write the record stream for one event, in [--json] or [--sexp] mode. Returns whether the mode
   streams records at all, so a plain run falls through to its own rendering. *)
let emit_event_record ~mode ~cwd event =
  if mode = Plain then false
  else begin
    (match (Jsonu.get_string "kind" event, mode) with
    | Some "started", _ ->
        print_record ~mode
          (session_record ~cwd
             ~session_id:(Jsonu.get_string "session_id" event)
             ~provider:(Option.value (Jsonu.get_string "provider" event) ~default:"")
             ~model:(Option.value (Jsonu.get_string "model" event) ~default:"")
             ~effort:(Jsonu.get_string "effort" event))
    | Some "text_delta", Sexp -> (
        match Jsonu.get_string "text" event with
        | Some text ->
            print_record ~mode
              (Jsonu.obj
                 [
                   Jsonu.field "type" (`String "text");
                   Jsonu.field "text" (`String text);
                 ])
        | None -> ())
    | Some "item", _ -> (
        match Jsonu.get_obj "record" event with
        | Some record ->
            (* An item record carries its own [kind], so the s-expression stream types it
               [item]; a session control record already carries its own [type]. *)
            let record =
              match (mode, Jsonu.get_string "type" record) with
              | Sexp, Some _ -> record
              | Sexp, None -> typed_record "item" record
              | _ -> record
            in
            print_record ~mode record
        | None -> ())
    | Some "retry", _ -> print_record ~mode (typed_record "retry" event)
    | Some "queued", _ -> print_record ~mode (typed_record "queued" event)
    | _ -> ());
    true
  end

let run_once ~on_interrupt ~session ~env ~conn ~daemon ~cwd ~opts ~selection ~prompt =
  let mode = output_mode opts in
  let run_id = Ids.uuid () in
  let params =
    prompt_params ~cwd ~prompt ~run_id ~selection ~resume_id:!session ~continue:opts.continue
  in
  (* Plain output streams the same annotations as the REPL and --todo, so tool calls and
     background task reports are visible as they happen; structured record modes stream
     records instead. *)
  let render, flush_line =
    if mode = Plain then
      let render, flush_line = stream_renderer ~verbose:opts.verbose () in
      (Some render, flush_line)
    else (None, fun () -> ())
  in
  let on_event event =
    (* [retry] and [queued] are progress notices on stderr as they happen, without waiting for
       [--verbose]; in a record stream they are also records of their own so JSON and
       s-expression readers see the same events. *)
    (match Jsonu.get_string "kind" event with
    | Some "retry" -> prerr_plain_line (retry_line event)
    | Some "queued" -> prerr_plain_line (queued_line event)
    | _ -> ());
    if not (emit_event_record ~mode ~cwd event) then
      match Jsonu.get_string "kind" event with
      | Some "started" when opts.verbose -> print_banner event
      | Some _ -> Option.iter (fun render -> render event) render
      | None -> ()
  in
  let result, was_interrupted =
    Client.with_cancel_signal ~env ~socket:daemon.Registry.socket ~run_id (fun () ->
        Client.follow_run ~auto_spawn:(not opts.todo) ~env ~cwd ~run_id ~on_event
          ~first:(fun ~on_event ->
            Client.stream conn ~method_name:"prompt" ~params ~on_event))
  in
  flush_line ();
  match result with
  | Error message ->
      prerr_plain_line ("agentctl: " ^ message);
      1
  | Ok result ->
      session := Jsonu.get_string "session_id" result;
      let outcome = Jsonu.get_string "outcome" result in
      let code =
        report_run_result ~mode ~verbose:opts.verbose
          ~streamed:(mode = Plain) ~was_interrupted ~run_id result
      in
      if was_interrupted && outcome = Some "interrupted" then on_interrupt ();
      code

(* ---- Attaching to a run in the daemon ---- *)

let runs_for_cwd ~env conn ~cwd =
  match
    Client.call ~env conn ~method_name:"runs"
      ~params:(Jsonu.obj [ Jsonu.field "cwd" (`String cwd) ])
  with
  | Error e -> Error e
  | Ok result -> Ok (Option.value (Jsonu.get_list "runs" result) ~default:[])

(* Resolve the run to attach to: the requested id, or the newest running run for this
   directory, falling back to a queued run when nothing is executing. *)
let resolve_attach_run ~env conn ~cwd requested =
  match runs_for_cwd ~env conn ~cwd with
  | Error e -> Error e
  | Ok runs -> (
      let in_state state (run : Jsonu.t) = Jsonu.get_string "state" run = Some state in
      match requested with
      | Some id when id <> "" -> (
          match
            List.find_opt (fun (run : Jsonu.t) -> Jsonu.get_string "run_id" run = Some id) runs
          with
          | Some run -> Ok run
          | None -> Error ("no such run: " ^ id))
      | _ -> (
          match List.find_opt (in_state "running") runs with
          | Some run -> Ok run
          | None -> (
              match List.find_opt (in_state "queued") runs with
              | Some run -> Ok run
              | None -> Error "no active run for this directory")))

let run_attach ~env ~conn ~daemon ~cwd ~attach ~(opts : opts) =
  match resolve_attach_run ~env conn ~cwd attach with
  | Error message ->
      prerr_plain_line ("agentctl: " ^ message);
      1
  | Ok run ->
      let run_id = Option.value (Jsonu.get_string "run_id" run) ~default:"" in
      (* Replay the whole journal, including the session header, so attaching to a run that has
         already produced output does not silently skip it. *)
      let after = 0 in
      let mode = output_mode opts in
      let render, flush_line = stream_renderer ~verbose:opts.verbose () in
      let on_event event =
        if not (emit_event_record ~mode ~cwd event) then
          match Jsonu.get_string "kind" event with
          | Some "started" -> print_banner event
          | Some _ -> render event
          | None -> ()
      in
      let params =
        Jsonu.obj
          [
            Jsonu.field "cwd" (`String cwd);
            Jsonu.field "run_id" (`String run_id);
            Jsonu.field "after" (`Int after);
          ]
      in
      let result, was_interrupted =
        Client.with_cancel_signal ~env ~socket:daemon.Registry.socket ~run_id (fun () ->
            Client.follow_run ~auto_spawn:true ~env ~cwd ~run_id ~on_event
              ~first:(fun ~on_event ->
                Client.stream conn ~method_name:"attach" ~params ~on_event))
      in
      if mode = Plain then flush_line ();
      match result with
      | Error message ->
          prerr_plain_line ("agentctl: " ^ message);
          1
      | Ok result ->
          report_run_result ~mode ~verbose:opts.verbose ~streamed:true ~was_interrupted ~run_id
            result

(* ---- Interactive REPL ---- *)

type repl_state = {
  mutable session_id : string option;
  mutable selection : Selection.t;
  mutable pending_context : Repl.shell_run list;
}

(* Session files live under XDG state, so listing and finding the newest session is a local
   read: it must work without a daemon and must not start one. *)
let local_session_json ~cwd =
  Session.list ~cwd
  |> List.map (fun (loaded : Session.loaded) ->
         let selection = loaded.last_selection in
         let _, cost = Session.total_usage loaded.items in
         Jsonu.obj
           [
             Jsonu.field "id" (`String loaded.header.id);
             Jsonu.field "timestamp" (`String loaded.header.timestamp);
             Jsonu.f_string "provider" (Selection.nonempty selection.provider);
             Jsonu.f_string "model" (Selection.nonempty selection.model);
             Jsonu.f_string "effort" (Selection.nonempty selection.effort);
             Jsonu.field "turns" (`Int (Session.user_turns loaded.items));
             Jsonu.field "items" (`Int (List.length loaded.items));
             Jsonu.f_string "prompt" (Session.first_prompt loaded.items);
             Jsonu.f_float "cost" cost;
             Jsonu.field "cwd" (`String loaded.header.cwd);
           ])

let run_repl_prompt ~env ~conn ~daemon ~cwd ~(state : repl_state) ~style ~verbose ~text =
  let prompt = Repl.with_context ~prompt:text state.pending_context in
  state.pending_context <- [];
  let run_id = Ids.uuid () in
  let params =
    prompt_params ~cwd ~prompt ~run_id ~selection:state.selection
      ~resume_id:state.session_id ~continue:false
  in
  let on_event, flush_line = stream_renderer ~style ~verbose () in
  let result, _ =
    Client.with_cancel_signal ~env ~socket:daemon.Registry.socket ~run_id (fun () ->
        Client.follow_run ~auto_spawn:true ~env ~cwd ~run_id ~on_event
          ~first:(fun ~on_event ->
            Client.stream conn ~method_name:"prompt" ~params ~on_event))
  in
  flush_line ();
  match result with
  | Error message -> prerr_plain_line ("agentctl: " ^ message)
  | Ok result ->
      let outcome = Option.value (Jsonu.get_string "outcome" result) ~default:"error" in
      (match outcome with
      | "error" ->
          prerr_endline
            (Style.error style
               ("error: " ^ Option.value (Jsonu.get_string "error" result) ~default:"run failed"))
      | "interrupted" -> prerr_endline (Style.warning style "[interrupted]")
      | "max_turns" -> prerr_endline (Style.warning style "[max_turns]")
      | _ -> ());
      (* Notify that the prompt finished; a cancelled run was acknowledged by the user's Ctrl-C. *)
      if outcome <> "interrupted" then begin
        print_string (Style.bell_notice style);
        print_string
          (Style.notify style
             (match outcome with
             | "complete" -> "agentd: prompt finished"
             | "error" -> "agentd: prompt failed"
             | "max_turns" -> "agentd: stopped (max_turns)"
             | _ -> "agentd: finished"));
        flush stdout
      end;
      (match Jsonu.get_string "session_id" result with
      | Some id when id <> "" -> state.session_id <- Some id
      | _ -> ());
      (match Jsonu.get_string "provider" result with
      | Some p when p <> "" ->
          state.selection <-
            {
              state.selection with
              provider = Some p;
            }
      | _ -> ());
      (match Jsonu.get_string "model" result with
      | Some m when m <> "" ->
          state.selection <-
            {
              state.selection with
              model = Some m;
            }
      | _ -> ());
      state.selection <-
        {
          state.selection with
          effort = nonempty (Jsonu.get_string "effort" result);
        }

(* Run one '!' command in a shell from the session directory, printing its combined output as
   it arrives and returning what was captured plus the exit status. Standard input is
   /dev/null: the REPL stays line-oriented and never shares its own input with the child. *)
let run_repl_shell ~env ~cwd ~cfg command =
  let mgr = Eio.Stdenv.process_mgr env in
  let cwd_path = Eio.Path.( / ) (Eio.Stdenv.fs env) cwd in
  let shell =
    match String.trim (Config.string cfg "bash.shell") with
    | "" -> Paths.shell ()
    | shell -> shell
  in
  let output = Buffer.create 256 in
  let sanitizer = Text.terminal_sanitizer () in
  let status = ref (Repl.Exited 127) in
  let failure = ref None in
  let spawn () =
    Eio.Switch.run @@ fun shell_sw ->
    let out_r, out_w = Eio_unix.pipe shell_sw in
    let null_fd = Unix.openfile "/dev/null" [ Unix.O_RDONLY ] 0 in
    let null = Eio_unix.Fd.of_unix ~sw:shell_sw ~close_unix:true null_fd in
    let proc =
      Eio_unix.Process.spawn_unix ~sw:shell_sw mgr ~cwd:cwd_path
        ~fds:
          [
            (0, null, `Blocking);
            (1, Eio_unix.Resource.fd out_w, `Blocking);
            (2, Eio_unix.Resource.fd out_w, `Blocking);
          ]
        ~executable:shell [ shell; "-c"; command ]
    in
    Eio.Flow.close out_w;
    let reader_done, reader_u = Eio.Promise.create () in
    Eio.Fiber.fork ~sw:shell_sw (fun () ->
        (try
           let buf = Cstruct.create 4096 in
           let rec read () =
             match Eio.Flow.single_read out_r buf with
             | n ->
                 let text = Cstruct.to_string (Cstruct.sub buf 0 n) in
                 Buffer.add_string output text;
                 print_string (Text.sanitize_terminal_chunk sanitizer text);
                 flush stdout;
                 read ()
             | exception End_of_file -> ()
           in
           read ()
         with _ -> ());
        Eio.Promise.resolve reader_u ());
    let exit_status =
      try Eio.Process.await proc with
      | Sys.Break -> `Signaled Sys.sigint
      | _ -> `Signaled Sys.sigkill
    in
    (try
       Eio.Fiber.first
         (fun () -> Eio.Promise.await reader_done)
         (fun () -> Eio.Time.sleep (Eio.Stdenv.clock env) 0.5)
     with _ -> ());
    status :=
      (match exit_status with `Exited n -> Repl.Exited n | `Signaled s -> Repl.Signaled s)
  in
  (try spawn () with
  | Sys.Break -> status := Repl.Signaled Sys.sigint
  | exn -> failure := Some (Printexc.to_string exn));
  Text.finish_terminal_text sanitizer;
  match !failure with
  | Some message -> Error message
  | None -> Ok (Buffer.contents output, !status)

(* Handle a '!cmd' or '!!cmd' REPL line: run it, print its output, and keep it as context for
   the next prompt unless the line used '!!'. *)
let handle_shell_escape ~env ~cwd ~cfg ~(state : repl_state) (escape : Repl.shell_escape) =
  if escape.command = "" then prerr_endline "agentctl: missing command after '!'"
  else
    match run_repl_shell ~env ~cwd ~cfg escape.command with
    | Error message -> prerr_plain_line ("agentctl: " ^ message)
    | Ok (output, status) ->
        (if output <> "" && output.[String.length output - 1] <> '\n' then begin
           print_char '\n';
           flush stdout
         end);
        (match Repl.status_text status with
        | Some text ->
            print_endline text;
            flush stdout
        | None -> ());
        if escape.keep_output then begin
          let cap = Config.size cfg "tool_output_cap" in
          let output = Tools.truncate_output cap output in
          state.pending_context <-
            state.pending_context @ [ { Repl.command = escape.command; output; status } ]
        end

let repl ~env ~conn ~daemon ~cwd ~(opts : opts) ~selection =
  let cfg = Config.load () in
  let style = Style.for_interactive cfg in
  let state =
    {
      session_id = None;
      selection;
      pending_context = [];
    }
  in
  match
    resolve_selection ~env conn ~cwd ~selection ~resume_id:opts.resume ~continue:opts.continue
  with
  | Error message ->
      prerr_plain_line ("agentctl: " ^ message);
      1
  | Ok resolved ->
      state.session_id <- Jsonu.get_string "session_id" resolved;
      (match Jsonu.get_string "model" resolved with
      | Some model when model <> "" ->
          state.selection <- { state.selection with model = Some model }
      | _ -> ());
      Sys.catch_break true;
      (* Piped standard input is a batch of lines, not a terminal conversation: keep stdout
         free of prompts and the closing newline. Escape sequences typed at a terminal (such
         as arrow keys, which a plain line reader receives as raw bytes) are removed before
         the line becomes a prompt. *)
      let interactive_input = Unix.isatty Unix.stdin in
      let rec loop () =
        if interactive_input then begin
          print_string "> ";
          flush stdout
        end;
        let line =
          try Some (input_line stdin)
          with
          | End_of_file -> None
          | Sys.Break ->
              if interactive_input then print_newline ();
              Some ""
        in
        match line with
        | None ->
            if interactive_input then print_newline ();
            0
        | Some line ->
            let trimmed = String.trim (Text.sanitize_terminal_text line) in
            if trimmed = "" then loop ()
            else
              match Repl.shell_escape trimmed with
              | Some escape ->
                  handle_shell_escape ~env ~cwd ~cfg ~state escape;
                  loop ()
              | None ->
                  run_repl_prompt ~env ~conn ~daemon ~cwd ~state ~style ~verbose:opts.verbose
                    ~text:trimmed;
                  loop ()
      in
      loop ()

(* ---- Daemon management commands ---- *)

let list_command ~(opts : opts) rest =
  match rest with
  | [] ->
      let daemons = Registry.list () in
      if opts.json then
        List.iter (fun (d : Registry.daemon) -> print_record ~mode:Json (Registry.to_json d)) daemons
      else if daemons = [] then print_endline "no daemons running"
      else
        List.iter
          (fun (d : Registry.daemon) ->
            print_plain_line (Printf.sprintf "%s  pid %d  %s" d.root d.pid d.socket))
          daemons;
      0
  | _ ->
      prerr_endline "usage: agentctl list";
      2

let status_command ~(opts : opts) rest =
  match rest with
  | [] | [ _ ] ->
      let dir = match rest with [] -> Paths.canonical (Sys.getcwd ()) | d :: _ -> Paths.canonical d in
      Mirage_crypto_rng_unix.use_default ();
      Eio_main.run @@ fun env ->
      (match Registry.owner_of dir with
      | None ->
          prerr_plain_line (Printf.sprintf "no daemon owns %s" dir);
          1
      | Some daemon -> (
          try
            Eio.Switch.run @@ fun sw ->
            let flow = Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Unix daemon.socket) in
            Protocol.with_connection
              (flow :> [> Eio.Flow.two_way_ty ] Eio.Resource.t)
              (fun conn ->
                match Client.call ~env conn ~method_name:"status" ~params:(Jsonu.obj []) with
                | Error e ->
                    prerr_plain_line (Printf.sprintf "agentctl: %s" e);
                    1
                | Ok result when opts.json ->
                    print_record ~mode:Json result;
                    0
                | Ok result ->
                    (match Jsonu.get_obj "daemon" result with
                    | Some d ->
                        (match Jsonu.get_string "root" d with
                        | Some root -> print_plain_line (Printf.sprintf "root: %s" root)
                        | None -> ());
                        (match Jsonu.get_string "id" d with
                        | Some id -> print_plain_line (Printf.sprintf "id: %s" id)
                        | None -> ());
                        (match Jsonu.get_int "pid" d with
                        | Some pid -> print_plain_line (Printf.sprintf "pid: %d" pid)
                        | None -> ());
                        (match Jsonu.get_string "socket" d with
                        | Some socket -> print_plain_line (Printf.sprintf "socket: %s" socket)
                        | None -> ())
                    | None -> ());
                    (match Jsonu.get_string "version" result with
                    | Some v -> print_plain_line (Printf.sprintf "version: %s" v)
                    | None -> ());
                    (match Jsonu.get_int "protocol" result with
                    | Some p -> print_plain_line (Printf.sprintf "protocol: %d" p)
                    | None -> ());
                    let children = Option.value (Jsonu.get_list "children" result) ~default:[] in
                    print_plain_line (Printf.sprintf "children: %d" (List.length children));
                    List.iter
                      (fun (child : Jsonu.t) ->
                        print_plain_line (Printf.sprintf "  %s"
                          (Option.value (Jsonu.get_string "root" child) ~default:"?")))
                      children;
                    let tasks = Option.value (Jsonu.get_list "tasks" result) ~default:[] in
                    print_plain_line (Printf.sprintf "tasks: %d" (List.length tasks));
                    0)
          with Eio.Io _ | Unix.Unix_error _ | End_of_file ->
            prerr_plain_line (Printf.sprintf "agentctl: cannot connect to agentd for %s" dir);
            1))
  | _ ->
      prerr_endline "usage: agentctl status [DIR]";
      2

(* 'agentctl runs': list the runs the owning daemon knows about for a directory, so a run id
   can be found later for 'agentctl attach'. Never starts a daemon. *)
let runs_command ~(opts : opts) rest =
  match rest with
  | [] | [ _ ] ->
      let dir = match rest with [] -> Paths.canonical (Sys.getcwd ()) | d :: _ -> Paths.canonical d in
      Mirage_crypto_rng_unix.use_default ();
      Eio_main.run @@ fun env ->
      (match
         Client.with_daemon ~auto_spawn:false ~env ~cwd:dir (fun conn _daemon ->
             runs_for_cwd ~env conn ~cwd:dir)
       with
      | Error e ->
          prerr_plain_line ("agentctl: " ^ e);
          1
      | Ok (Error e) ->
          prerr_plain_line ("agentctl: " ^ e);
          1
      | Ok (Ok runs) ->
          if opts.json then List.iter (fun (run : Jsonu.t) -> print_record ~mode:Json run) runs
          else if runs = [] then print_endline "no runs for this directory"
          else
            List.iter
              (fun (run : Jsonu.t) ->
                let state = Option.value (Jsonu.get_string "state" run) ~default:"?" in
                let position =
                  match Jsonu.get_int "queue_position" run with
                  | Some position when state = "queued" -> Printf.sprintf "  q%d" position
                  | _ -> ""
                in
                print_plain_line
                  (Printf.sprintf "%s  %s  %s/%s  session %s%s"
                     (Option.value (Jsonu.get_string "run_id" run) ~default:"?")
                     state
                     (Option.value (Jsonu.get_string "provider" run) ~default:"?")
                     (Option.value (Jsonu.get_string "model" run) ~default:"?")
                     (Option.value (Jsonu.get_string "session_id" run) ~default:"(none)")
                     position))
              runs;
          0)
  | _ ->
      prerr_endline "usage: agentctl runs [DIR]";
      2

(* ---- Main ---- *)

(* argv[0] may be a symlink named after a configured provider, for example a
   ~/.local/bin/deepseek link to agentctl. Use that name as a selection hint, resolved
   dynamically against the configuration (providers, including custom ones) rather than from a
   hard-coded table. *)
(* The names the client is installed and built under: the bytecode build is called
   agentctl.bc.exe by dune. Any other argv[0] is an alias. *)
let own_names = [ "agentctl"; "agentctl.exe"; "agentctl.bc.exe" ]

let argv0_selection cfg =
  let prog = Filename.basename Sys.argv.(0) in
  if prog = "" || List.mem prog own_names then None
  else
    let lower = String.lowercase_ascii prog in
    match
      List.find_opt
        (fun (d : Config.provider_def) ->
          String.lowercase_ascii d.Config.id = lower
          || String.lowercase_ascii d.Config.display_name = lower)
        (Config.all_providers cfg)
    with
    | Some d -> Some d.Config.id
    | None -> None

let aliased_binary () =
  let prog = Filename.basename Sys.argv.(0) in
  prog <> "" && not (List.mem prog own_names)

let selection_from_opts ~(cfg : Config.t) ~(opts : opts) =
  let provider =
    match opts.provider with
    | Some _ -> opts.provider
    | None -> argv0_selection cfg
  in
  Selection.normalize
    {
      provider;
      model = (match opts.model with
        | None when opts.resume = None && not opts.continue -> Config.string_opt cfg "model"
        | model -> model);
      effort = opts.effort;
    }

(* 'agentctl sessions [DIR]': list recorded sessions for a directory, newest first. Reads the
   session files directly and never starts a daemon. *)
let sessions_command ~(opts : opts) rest =
  match rest with
  | [] | [ _ ] ->
      let dir =
        match rest with [] -> Paths.canonical (Sys.getcwd ()) | d :: _ -> Paths.canonical d
      in
      let sessions = local_session_json ~cwd:dir in
      if opts.json then
        List.iter (fun (session : Jsonu.t) -> print_record ~mode:Json session) sessions
      else if sessions = [] then print_endline "no sessions for this directory"
      else
        List.iter
          (fun (session : Jsonu.t) ->
            let turns = Option.value (Jsonu.get_int "turns" session) ~default:0 in
            let preview =
              Text.elide ~width:60
                (Option.value (Jsonu.get_string "prompt" session) ~default:"")
            in
            print_plain_line
              (Printf.sprintf "%s  %s  %s/%s  %d %s  %s"
                 (Option.value (Jsonu.get_string "id" session) ~default:"?")
                 (Option.value (Jsonu.get_string "timestamp" session) ~default:"?")
                 (Option.value (Jsonu.get_string "provider" session) ~default:"?")
                 (Option.value (Jsonu.get_string "model" session) ~default:"?")
                 turns
                 (if turns = 1 then "turn" else "turns")
                 preview))
          sessions;
      0
  | _ ->
      prerr_endline "usage: agentctl sessions [DIR]";
      2

(* Map a resume request to a concrete session id. [Some "latest"] resolves to the newest
   session for [cwd]. A leading "=" is stripped so that the short spelling "-r=ID" behaves
   like "--resume=ID". *)
let normalize_resume_id = function
  | Some id when String.length id > 1 && id.[0] = '=' ->
      Some (String.sub id 1 (String.length id - 1))
  | other -> other

let resolved_resume_id ~cwd ~resume_id =
  match resume_id with
  | Some "latest" -> (
      match Session.newest ~cwd with
      | Some loaded -> Ok (Some loaded.Session.header.id)
      | None -> Error "no session to resume for this directory; run 'agentctl sessions'")
  | other -> Ok other

(* 'agentctl do': run one prompt to completion and exit. *)
let do_main opts rest =
  Mirage_crypto_rng_unix.use_default ();
  Eio_main.run @@ fun env ->
  let cfg = Config.load () in
  let cwd = Paths.canonical (Sys.getcwd ()) in
  let selection = selection_from_opts ~cfg ~opts in
  let args_text = String.concat " " rest in
  let resume_opt = normalize_resume_id opts.resume in
  let resuming = resume_opt <> None || opts.continue in
  let stdin_text =
    if opts.todo then ""
    else if Unix.isatty Unix.stdin then ""
    else read_all_stdin ()
  in
  let implicit_resume =
    if not opts.todo && String.trim args_text = "" && String.trim stdin_text = "" && not resuming then
      Option.map (fun (loaded : Session.loaded) -> loaded.header.id) (Session.newest ~cwd)
    else None
  in
  if implicit_resume = None && not opts.todo && String.trim args_text = "" && String.trim stdin_text = "" && not resuming then begin
    prerr_endline "agentctl: no prompt provided";
    2
  end
  else
    match resolved_resume_id ~cwd ~resume_id:resume_opt with
    | Error e ->
        prerr_plain_line ("agentctl: " ^ e);
        1
    | Ok resume_opt ->
    let resume_id =
      match (resume_opt, implicit_resume) with
      | Some id, _ -> Some id
      | None, id -> id
    in
    (* Preflight locally, without a daemon: a missing provider or an unusable selection must
       fail before anything spawns an idle daemon. Model inference (the /models listing) is
       left to the daemon below. *)
    let local =
      Agent.resolve_cheap ~cfg ~requested:selection ~cwd ~resume_id
        ~continue_session:opts.continue ~inherited_session_id:None
    in
    (match local with
    | Error e ->
        prerr_plain_line ("agentctl: " ^ e);
        1
    | Ok _ ->
    let resolved =
      match
        Client.with_daemon ~new_daemon:opts.new_daemon ~env ~cwd (fun conn _daemon ->
            resolve_selection ~env conn ~cwd ~selection ~resume_id ~continue:opts.continue)
      with
      | Error e -> Error e
      | Ok result -> result
    in
    (match resolved with
    | Error e ->
        prerr_plain_line ("agentctl: " ^ e);
        1
    | Ok resolved ->
        (* Reuse the inferred model so the run does not query /models twice. *)
        let selection =
          match Jsonu.get_string "model" resolved with
          | Some model when model <> "" -> { selection with model = Some model }
          | _ -> selection
        in
        let session = ref resume_id in
        let run_prompt ?on_interrupt prompt =
          match
            Client.with_daemon ~new_daemon:opts.new_daemon ~auto_spawn:(not opts.todo) ~env ~cwd
              (fun conn daemon ->
                run_once ~on_interrupt:(Option.value on_interrupt ~default:(fun () -> ()))
                  ~session ~env ~conn ~daemon ~cwd ~opts ~selection ~prompt)
          with
          | Ok code -> code
          | Error e ->
              prerr_plain_line ("agentctl: " ^ e);
              1
        in
        let submit prompt = run_prompt prompt in
        let rec submit_todo prompt =
          let interrupted = ref false in
          let code =
            run_prompt ~on_interrupt:(fun () -> interrupted := true) prompt
          in
          if not !interrupted then code
          else begin
            prerr_endline
              "agentctl: --todo: interrupted; enter a correction, press Enter to retry the \
               TODO prompt, or Ctrl-C again to stop.";
            prerr_string "> ";
            flush stderr;
            Sys.catch_break true;
            let line =
              Fun.protect ~finally:(fun () -> Sys.catch_break false) (fun () ->
                  try Some (input_line stdin) with End_of_file | Sys.Break -> None)
            in
            match line with
            | Some line when String.trim line <> "" -> submit_todo (String.trim line)
            | Some _ -> submit_todo prompt
            | None -> 130
          end
        in
        if opts.todo then
          Todo.with_watcher ~env ~cwd (fun wait ->
              Todo.run
                ~on_idle:(fun () ->
                  prerr_plain_line
                    (Printf.sprintf "agentctl: --todo: no pending notes; watching %s" cwd))
                ~idle:wait ~cwd ~submit:submit_todo ())
        else
          match (String.trim args_text, String.trim stdin_text) with
          | "", "" when not resuming && implicit_resume = None ->
              prerr_endline "agentctl: no prompt provided";
              2
          | a, "" -> submit a
          | "", s -> submit s
          | a, s -> submit (a ^ "\n\n" ^ s)))

(* 'agentctl shell' (the default with no subcommand): interactive REPL. *)
let shell_main opts =
  begin
    Mirage_crypto_rng_unix.use_default ();
    Eio_main.run @@ fun env ->
    let cfg = Config.load () in
    let cwd = Paths.canonical (Sys.getcwd ()) in
    let selection = selection_from_opts ~cfg ~opts in
    let resume_opt = normalize_resume_id opts.resume in
    (match resolved_resume_id ~cwd ~resume_id:resume_opt with
      | Error e ->
          prerr_plain_line ("agentctl: " ^ e);
          1
      | Ok resume_id ->
          let opts = { opts with resume = resume_id } in
          (match
             Client.with_daemon ~new_daemon:opts.new_daemon ~env ~cwd (fun conn daemon ->
                 repl ~env ~conn ~daemon ~cwd ~opts ~selection)
           with
          | Ok code -> code
          | Error e ->
              prerr_plain_line ("agentctl: " ^ e);
              1))
  end

(* 'agentctl attach': follow a run already executing in the daemon. *)
let attach_main opts rest =
  match rest with
    | [] | [ _ ] ->
        let attach = match rest with [] -> None | id :: _ -> Some id in
        Mirage_crypto_rng_unix.use_default ();
        Eio_main.run @@ fun env ->
        let cwd = Paths.canonical (Sys.getcwd ()) in
        (match
           Client.with_daemon ~auto_spawn:false ~env ~cwd (fun conn daemon ->
               run_attach ~env ~conn ~daemon ~cwd ~attach ~opts)
         with
        | Ok code -> code
        | Error e ->
            prerr_plain_line ("agentctl: " ^ e);
            1)
    | _ ->
        prerr_endline "usage: agentctl attach [ID]";
        2

(* 'agentctl stop' / 'agentctl kill': stop the closest daemon and its sub-daemons, children
   first. [action] is "stop" (graceful) or "kill" (forceful). With [--json], write one object
   per daemon in stop order carrying its identity and whether it left the registry. *)
let tree_stop_command ~(opts : opts) ~action rest =
  match rest with
  | [] | [ _ ] ->
      let dir =
        match rest with [] -> Paths.canonical (Sys.getcwd ()) | d :: _ -> Paths.canonical d
      in
      Mirage_crypto_rng_unix.use_default ();
      Eio_main.run @@ fun env ->
      (match Registry.owner_of dir with
      | None ->
          prerr_plain_line (Printf.sprintf "no daemon owns %s" dir);
          1
      | Some daemon ->
          let outcomes =
            match action with
            | "stop" -> Client.stop_tree ~env ~daemon
            | _ -> Client.kill_tree ~env ~daemon
          in
          let all_stopped = List.for_all snd outcomes in
          if opts.json then
            List.iter
              (fun ((d : Registry.daemon), stopped) ->
                print_record ~mode:Json
                  (Jsonu.obj
                     [
                       Jsonu.field "action" (`String action);
                       Jsonu.field "id" (`String d.id);
                       Jsonu.field "root" (`String d.root);
                       Jsonu.field "pid" (`Int d.pid);
                       Jsonu.field "socket" (`String d.socket);
                       Jsonu.field "started" (`Float d.started);
                       Jsonu.field "stopped" (`Bool stopped);
                     ]))
              outcomes
          else if all_stopped then
            print_plain_line
              (Printf.sprintf "%s daemon for %s"
                 (if action = "stop" then "stopped" else "killed")
                 daemon.root);
          if all_stopped then 0
          else begin
            prerr_plain_line (Printf.sprintf "agentctl: daemon for %s did not stop" dir);
            1
          end)
  | _ ->
      prerr_endline (Printf.sprintf "usage: agentctl %s [DIR]" action);
      2

(* The subcommands, with a one-line description each, in the order 'agentctl help' lists them. *)
let subcommands =
  [
    ("shell", "run the interactive read-eval-print loop (default)");
    ("do", "run one prompt to completion and exit");
    ("attach", "follow a run already executing in the daemon");
    ("sessions", "list recorded sessions for a directory");
    ("list", "list running daemons");
    ("status", "show the daemon owning a directory");
    ("runs", "list the runs a daemon knows about");
    ("stop", "gracefully stop a daemon and its sub-daemons");
    ("kill", "forcefully stop a daemon and its sub-daemons");
    ("help", "show help for agentctl or one subcommand");
    ("version", "print the version");
  ]

(* Which options each subcommand accepts. Anything else is a usage error rather than silently
   ignored, so a typo or a flag meant for another command cannot change nothing unnoticed. *)
let allowed_options = function
  | "do" ->
      [
        "todo";
        "json";
        "sexp";
        "verbose";
        "new";
        "continue";
        "resume";
        "provider";
        "model";
        "effort";
      ]
  | "shell" -> [ "verbose"; "new"; "continue"; "resume"; "provider"; "model"; "effort" ]
  | "attach" -> [ "json"; "sexp"; "verbose" ]
  | "sessions" | "list" | "status" | "runs" | "stop" | "kill" -> [ "json" ]
  | "help" | "version" -> []
  | _ -> []

(* The options the user supplied, in a stable order, keyed by their long spelling. *)
let supplied_options (opts : opts) =
  List.filter_map
    (fun (name, given) -> if given then Some name else None)
    [
      ("--todo", opts.todo);
      ("--json", opts.json);
      ("--sexp", opts.sexp);
      ("--verbose", opts.verbose);
      ("--new", opts.new_daemon);
      ("--continue", opts.continue);
      ("--resume", opts.resume <> None);
      ("--provider", opts.provider <> None);
      ("--model", opts.model <> None);
      ("--effort", opts.effort <> None);
    ]

(* Reject options that do not apply to [command]. Returns [Ok ()] or the exit code to use after
   reporting the problem on standard error. *)
let validate_options ~command ~(opts : opts) =
  let allowed = allowed_options command in
  let rejected =
    supplied_options opts
    |> List.filter (fun name ->
           let bare = String.sub name 2 (String.length name - 2) in
           not (List.mem bare allowed))
  in
  match rejected with
  | [] -> Ok ()
  | [ one ] ->
      prerr_endline
        (Printf.sprintf "agentctl: %s is not valid with 'agentctl %s'" one command);
      Error 2
  | many ->
      prerr_endline
        (Printf.sprintf "agentctl: %s are not valid with 'agentctl %s'"
           (String.concat ", " many) command);
      Error 2

(* Option documentation shared by cmdliner's top-level help and the per-subcommand help page.
   The strings stay free of cmdliner markup so the same text reads cleanly in both renderings. *)
let todo_doc =
  "Process TODO files and comments with live output; wait for changes when idle. Ctrl-C pauses \
   a run for correction, or stops an idle wait."

let json_doc =
  "Write JSON output: with 'agentctl do' and 'attach', a JSONL stream of conversation and result \
   records; with 'list', 'status', 'runs', 'sessions', 'stop', and 'kill', one JSON object per \
   line."

let sexp_doc =
  "Like --json, but write one s-expression per line: a keyword plist that an s-expression reader \
   such as Emacs reads without a JSON parser."

let verbose_doc =
  "Show the diagnostics that are not part of the assistant's response on standard error."

let new_doc =
  "Start a sub-agent in the current directory instead of using the closest owning agent."

let continue_doc = "Resume the most recent session for this directory."

let resume_doc =
  "Resume a session by ID or unique prefix, or 'latest' for the most recent session. Use \
   'agentctl sessions' to list recorded sessions."

let provider_doc = "Select the provider for this run."

let model_doc =
  "Select the model (default: AGENTD_MODEL). Use 'auto' to infer one from the provider's \
   /models listing."

let effort_doc = "Select reasoning effort for this run."

(* A short help page for one subcommand, listing only the options it accepts. The top-level
   help remains cmdliner's, which also covers the common --help and --version options. *)
let print_command_help command =
  let description =
    match List.assoc_opt command subcommands with Some d -> d | None -> ""
  in
  print_plain_line (Printf.sprintf "agentctl %s - %s" command description);
  print_plain_line "";
  let synopsis =
    match command with
    | "shell" -> "agentctl [OPTIONS] shell"
    | "do" -> "agentctl do [OPTIONS] [PROMPT...]"
    | "attach" -> "agentctl attach [OPTIONS] [ID]"
    | "sessions" | "status" | "runs" | "stop" | "kill" ->
        Printf.sprintf "agentctl %s [OPTIONS] [DIR]" command
    | "list" -> "agentctl list [OPTIONS]"
    | "help" -> "agentctl help [COMMAND]"
    | "version" -> "agentctl version"
    | _ -> Printf.sprintf "agentctl %s" command
  in
  print_plain_line ("Usage: " ^ synopsis);
  print_plain_line "";
  (* Each entry is its key in [allowed_options], the spelling shown in the help, and the doc. *)
  let option_docs =
    [
      ("todo", "--todo", todo_doc);
      ("json", "--json", json_doc);
      ("sexp", "--sexp", sexp_doc);
      ("verbose", "-v, --verbose", verbose_doc);
      ("new", "--new", new_doc);
      ("continue", "-c, --continue", continue_doc);
      ("resume", "-r, --resume=ID", resume_doc);
      ("provider", "-p, --provider=NAME", provider_doc);
      ("model", "-m, --model=ID", model_doc);
      ("effort", "-e, --effort=LEVEL", effort_doc);
    ]
  in
  let applicable =
    List.filter (fun (key, _, _) -> List.mem key (allowed_options command)) option_docs
  in
  if applicable <> [] then begin
    print_plain_line "Options:";
    List.iter
      (fun (_, label, doc) -> print_plain_line (Printf.sprintf "  %-22s %s" label doc))
      applicable
  end

(* Print the top-level help; set after [cmd] is built so the help subcommand can reach it
   without a recursive module cycle. *)
let print_top_help = ref (fun () -> ())

let help_command rest =
  match rest with
  | [] ->
      !print_top_help ();
      0
  | [ name ] when List.mem_assoc name subcommands ->
      print_command_help name;
      0
  | [ name ] ->
      prerr_endline
        (Printf.sprintf "agentctl: unknown command: %s (try 'agentctl --help')" name);
      2
  | _ ->
      prerr_endline "usage: agentctl help [COMMAND]";
      2

let version_command rest =
  match rest with
  | [] ->
      print_plain_line Version.version;
      0
  | _ ->
      prerr_endline "usage: agentctl version";
      2

(* [cmdliner] only knows the long help option; accept [-h] as the documented short spelling
   wherever it appears as an option (not after [--], where the rest is positional prompt
   text). When a subcommand precedes the help option, print that subcommand's help instead of
   the top-level one. *)
let argv_with_short_help argv =
  let n = Array.length argv in
  let value_options = [ "-p"; "--provider"; "-m"; "--model"; "-r"; "--resume"; "-e"; "--effort" ] in
  let known_subcommand name = List.mem_assoc name subcommands in
  let rec scan i subcommand help_requested =
    if i >= n || argv.(i) = "--" then (subcommand, help_requested)
    else if argv.(i) = "-h" || argv.(i) = "--help" then scan (i + 1) subcommand true
    else if argv.(i) = "--version" then scan (i + 1) subcommand help_requested
    else if List.mem argv.(i) value_options then scan (i + 2) subcommand help_requested
    else if String.length argv.(i) > 0 && argv.(i).[0] = '-' then
      scan (i + 1) subcommand help_requested
    else
      let subcommand =
        match subcommand with Some _ -> subcommand | None -> Some argv.(i)
      in
      scan (i + 1) subcommand help_requested
  in
  let subcommand, help_requested = scan 1 None false in
  match (subcommand, help_requested) with
  | Some name, true when known_subcommand name && name <> "help" ->
      [| argv.(0); "help"; name |]
  | _ ->
      let rec rewrite i acc =
        if i >= n then Array.of_list (List.rev acc)
        else if argv.(i) = "--" then
          Array.of_list (List.rev_append acc (Array.to_list (Array.sub argv i (n - i))))
        else
          let arg = if argv.(i) = "-h" then "--help" else argv.(i) in
          rewrite (i + 1) (arg :: acc)
      in
      rewrite 0 []

let run opts =
  if opts.json && opts.sexp then begin
    prerr_endline "agentctl: --json and --sexp are mutually exclusive";
    2
  end
  else
  let subcommand, rest =
    if aliased_binary () then
      (* A renamed binary (e.g. a 'deepseek' symlink to agentctl) behaves like 'agentctl do',
         with the name acting as a provider hint. *)
      ("do", opts.prompt_args)
    else
      match opts.prompt_args with
      | first :: rest -> (first, rest)
      | [] -> ("shell", [])
  in
  let command =
    if opts.todo then "do" else subcommand
  in
  if (not opts.todo) && not (List.mem_assoc command subcommands) then begin
    prerr_endline
      ("agentctl: unknown command: " ^ subcommand ^ " (try 'agentctl --help')");
    2
  end
  else
  match validate_options ~command ~opts with
  | Error code -> code
  | Ok () -> (
      match subcommand with
      | _ when opts.todo ->
          if (opts.prompt_args = [] || opts.prompt_args = [ "do" ])
             && opts.resume = None && not opts.continue then do_main opts []
          else begin
            prerr_endline "agentctl: use --todo alone or with do, without a prompt or resume option";
            2
          end
      | "shell" when rest = [] -> shell_main opts
      | "shell" ->
          prerr_endline "agentctl: shell takes no arguments";
          2
      | "do" -> do_main opts rest
      | "attach" -> attach_main opts rest
      | "sessions" -> sessions_command ~opts rest
      | "list" -> list_command ~opts rest
      | "status" -> status_command ~opts rest
      | "runs" -> runs_command ~opts rest
      | "stop" -> tree_stop_command ~opts ~action:"stop" rest
      | "kill" -> tree_stop_command ~opts ~action:"kill" rest
      | "help" -> help_command rest
      | "version" -> version_command rest
      | other ->
          prerr_endline
            ("agentctl: unknown command: " ^ other ^ " (try 'agentctl --help')");
          2)

let json_term = Arg.(value & flag & info [ "json" ] ~doc:json_doc)
let sexp_term = Arg.(value & flag & info [ "sexp" ] ~doc:sexp_doc)
let verbose_term = Arg.(value & flag & info [ "v"; "verbose" ] ~doc:verbose_doc)
let new_term = Arg.(value & flag & info [ "new" ] ~doc:new_doc)
let continue_term = Arg.(value & flag & info [ "c"; "continue" ] ~doc:continue_doc)
let resume_term = Arg.(value & opt (some string) None & info [ "r"; "resume" ] ~docv:"ID" ~doc:resume_doc)
let provider_term = Arg.(value & opt (some string) None & info [ "p"; "provider" ] ~docv:"NAME" ~doc:provider_doc)
let model_term = Arg.(value & opt (some string) None & info [ "m"; "model" ] ~docv:"ID" ~doc:model_doc)
let effort_term = Arg.(value & opt (some string) None & info [ "e"; "effort" ] ~docv:"LEVEL" ~doc:effort_doc)

let prompt_args_term =
  let doc =
    "A subcommand (shell, do, attach, sessions, list, status, runs, stop, kill) followed by its \
     arguments. With no subcommand, 'shell' is used. The 'do' subcommand takes the prompt text \
     as its arguments (or on standard input)."
  in
  Arg.(value & pos_all string [] & info [] ~docv:"COMMAND" ~doc)

let todo_term = Arg.(value & flag & info [ "todo" ] ~doc:todo_doc)

let make_opts todo json sexp verbose new_daemon continue resume provider model effort prompt_args =
  {
    todo;
    json;
    sexp;
    verbose;
    new_daemon;
    continue;
    resume;
    provider;
    model;
    effort;
    prompt_args;
  }

let cmd =
  let doc = "line-oriented coding assistant client" in
  let info =
    Cmd.info "agentctl" ~version:Version.version ~doc
      ~man:
        [
          `S Manpage.s_description;
          `P
            "Talks to the closest agentd daemon owning the current directory, starting one when \
             needed; '--new' instead starts a sub-agent rooted at the current directory. With no \
             subcommand (or with 'shell') it runs an interactive line-oriented \
             REPL. 'agentctl do <prompt...>' runs a single prompt to completion and exits, \
             'agentctl attach [ID]' follows a run already executing in the daemon, 'agentctl \
             list' / 'agentctl status [DIR]' / 'agentctl runs [DIR]' inspect daemons and their \
             runs, and \
             'agentctl stop' / 'agentctl kill' shut the closest daemon and its sub-daemons down \
             gracefully or forcefully.";
        ]
  in
  let opts_term =
    Term.(
      const make_opts $ todo_term $ json_term $ sexp_term $ verbose_term $ new_term $ continue_term $ resume_term
      $ provider_term $ model_term $ effort_term $ prompt_args_term)
  in
  let term =
    Term.(
      const
        (fun opts -> try run opts with Sys_error message when message = "Broken pipe" -> 0)
        $ opts_term)
  in
  Cmd.v info term

(* 'agentctl help' prints the same top-level help that 'agentctl --help' does. *)
let () = print_top_help := (fun () -> ignore (Cmd.eval' ~argv:[| "agentctl"; "--help" |] cmd))

let () =
  let code = Cmd.eval' ~argv:(argv_with_short_help Sys.argv) cmd in
  (* Command-line usage errors are documented to exit 2; cmdliner's own parse-error status is
     an internal detail. *)
  exit (if code = Cmd.Exit.cli_error then 2 else code)
