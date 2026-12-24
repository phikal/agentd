(* SPDX-License-Identifier: AGPL-3.0-or-later *)

open Agentd_lib
open Cmdliner

(* ---- CLI options ---- *)

type opts = {
  json : bool;
  verbose : bool;
  continue : bool;
  resume : string option;
  review : bool;
  no_session : bool;
  raw : bool;
  bare : bool;
  provider : string option;
  model : string option;
  effort : string option;
  preset : string option;
  prompt_args : string list;
}

let nonempty = function Some "" | None -> None | Some v -> Some v

let print_json_line json =
  print_string (Jsonu.to_string json);
  print_char '\n';
  flush stdout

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
    Jsonu.f_string "preset" (Selection.nonempty selection.preset);
  ]

let prompt_params ~cwd ~prompt ~run_id ~selection ~raw ~bare ~no_session ~resume_id ~continue =
  Jsonu.obj
    ([
       Jsonu.field "cwd" (`String cwd);
       Jsonu.field "prompt" (`String prompt);
       Jsonu.field "run_id" (`String run_id);
       Jsonu.field "raw" (`Bool raw);
       Jsonu.field "bare" (`Bool bare);
       Jsonu.field "no_session" (`Bool no_session);
       Jsonu.field "continue" (`Bool continue);
     ]
    @ selection_fields selection
    @ match resume_id with Some id -> [ Jsonu.field "resume_id" (`String id) ] | None -> [])

(* Ask the daemon to resolve the provider and model for [selection], including model inference,
   so one-shot runs and the REPL can fail before taking a prompt. *)
let resolve_selection conn ~cwd ~selection ~resume_id ~continue =
  let params =
    Jsonu.obj
      ([ Jsonu.field "cwd" (`String cwd) ]
      @ selection_fields selection
      @ [ Jsonu.field "continue" (`Bool continue) ]
      @ match resume_id with Some id -> [ Jsonu.field "resume_id" (`String id) ] | None -> [])
  in
  Client.call conn ~method_name:"resolve" ~params

(* --json turns stdout into a live JSONL stream framed by two records: this leading
   type=session record (session header fields without timestamp; id omitted when recording is
   disabled), the records the run appends as they are written, and the closing type=result
   record below with outcome (complete, error, interrupted, or max_turns), text, error, turns,
   elapsed_ms, context_tokens, cost, session_id (omitted when recording is disabled), and
   run_id (usable with 'agentctl attach ID'). Errors and warnings stay on stderr in both modes. *)
let session_record ~cwd ~session_id ~provider ~model ~effort ~preset =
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
      Jsonu.f_string "preset" preset;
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
  prerr_endline (Buffer.contents buf);
  match Jsonu.get_string "session_id" started with
  | Some id -> prerr_endline ("session " ^ id)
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
    prerr_endline ("usage: " ^ String.concat " | " (List.rev !parts))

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
let stream_renderer ?(style = Style.disabled) () =
  let needs_newline = ref false in
  let on_event event =
    match Jsonu.get_string "kind" event with
    | Some "text_delta" -> (
        match Jsonu.get_string "text" event with
        | Some t ->
            print_string (Style.assistant style t);
            flush stdout;
            if t <> "" then needs_newline := t.[String.length t - 1] <> '\n'
        | None -> ())
    | Some "item" -> (
        match Jsonu.get_obj "record" event with
        | Some record -> (
            match Render.render_item record with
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
    | Some "retry" -> prerr_endline (retry_line event)
    | Some "queued" -> prerr_endline (queued_line event)
    | _ -> ()
  in
  let finish () =
    if !needs_newline then begin
      print_char '\n';
      needs_newline := false
    end;
    flush stdout
  in
  (on_event, finish)

(* Report a finished run and return the process exit code. [streamed] is true when the assistant
   text was already rendered from events, so the final text is not printed a second time. *)
let report_run_result ~json_mode ~verbose ~streamed ~was_interrupted ~run_id (result : Jsonu.t) =
  let outcome = Option.value (Jsonu.get_string "outcome" result) ~default:"error" in
  if json_mode then begin
    print_json_line (result_record ~run_id result);
    if outcome = "complete" then 0 else if outcome = "interrupted" then 130 else 1
  end
  else begin
    let exit_code =
      match outcome with
      | "complete" -> (
          match Jsonu.get_string "text" result with
          | Some text when (not streamed) && text <> "" ->
              print_string text;
              if text.[String.length text - 1] <> '\n' then print_char '\n';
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
          prerr_endline
            ("agentctl: "
            ^ Option.value (Jsonu.get_string "error" result) ~default:"run failed");
          1
    in
    if verbose then begin
      print_stats result;
      (match Jsonu.get_string "session_id" result with
      | Some id -> prerr_endline (Printf.sprintf "resume with: agentctl do --resume=%s" id)
      | None -> ());
      prerr_endline (Printf.sprintf "re-attach with: agentctl attach %s" run_id)
    end;
    if was_interrupted && exit_code = 0 then 130 else exit_code
  end

(* ---- One-shot run ---- *)

let run_once ~env ~sw ~conn ~daemon ~cwd ~opts ~selection ~prompt =
  let json_mode = opts.json in
  let run_id = Ids.uuid () in
  let resume_id = match opts.resume with Some id when id <> "latest" -> Some id | _ -> None in
  let params =
    prompt_params ~cwd ~prompt ~run_id ~selection ~raw:opts.raw ~bare:opts.bare
      ~no_session:opts.no_session ~resume_id ~continue:opts.continue
  in
  let on_event event =
    match Jsonu.get_string "kind" event with
    | Some "started" ->
        if json_mode then
          print_json_line
            (session_record ~cwd
               ~session_id:(Jsonu.get_string "session_id" event)
               ~provider:(Option.value (Jsonu.get_string "provider" event) ~default:"")
               ~model:(Option.value (Jsonu.get_string "model" event) ~default:"")
               ~effort:(Jsonu.get_string "effort" event)
               ~preset:(Jsonu.get_string "preset" event))
        else if opts.verbose then print_banner event
    | Some "item" -> (
        if json_mode then
          match Jsonu.get_obj "record" event with
          | Some record -> print_json_line record
          | None -> ())
    | Some "retry" when opts.verbose -> prerr_endline (retry_line event)
    | Some "queued" when opts.verbose -> prerr_endline (queued_line event)
    | _ -> ()
  in
  let result, was_interrupted =
    Client.with_cancel_signal ~env ~sw ~socket:daemon.Registry.socket ~run_id (fun () ->
        Client.follow_run ~env ~cwd ~run_id ~on_event ~first:(fun ~on_event ->
            Client.stream conn ~method_name:"prompt" ~params ~on_event))
  in
  match result with
  | Error message ->
      prerr_endline ("agentctl: " ^ message);
      1
  | Ok result ->
      report_run_result ~json_mode ~verbose:opts.verbose ~streamed:false ~was_interrupted ~run_id
        result

(* ---- Attaching to a run in the daemon ---- *)

let runs_for_cwd conn ~cwd =
  match
    Client.call conn ~method_name:"runs"
      ~params:(Jsonu.obj [ Jsonu.field "cwd" (`String cwd) ])
  with
  | Error e -> Error e
  | Ok result -> Ok (Option.value (Jsonu.get_list "runs" result) ~default:[])

(* Resolve the run to attach to: the requested id, or the newest running run for this
   directory, falling back to a queued run when nothing is executing. *)
let resolve_attach_run conn ~cwd requested =
  match runs_for_cwd conn ~cwd with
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

let run_attach ~env ~sw ~conn ~daemon ~cwd ~attach ~(opts : opts) =
  match resolve_attach_run conn ~cwd attach with
  | Error message ->
      prerr_endline ("agentctl: " ^ message);
      1
  | Ok run ->
      let run_id = Option.value (Jsonu.get_string "run_id" run) ~default:"" in
      let after =
        if opts.review then 0
        else Option.value (Jsonu.get_int "last_seq" run) ~default:0
      in
      let json_mode = opts.json in
      let render, flush_line = stream_renderer () in
      let on_event event =
        match Jsonu.get_string "kind" event with
        | Some "started" ->
            if json_mode then
              print_json_line
                (session_record ~cwd
                   ~session_id:(Jsonu.get_string "session_id" event)
                   ~provider:(Option.value (Jsonu.get_string "provider" event) ~default:"")
                   ~model:(Option.value (Jsonu.get_string "model" event) ~default:"")
                   ~effort:(Jsonu.get_string "effort" event)
                   ~preset:(Jsonu.get_string "preset" event))
            else print_banner event
        | Some "item" ->
            if json_mode then
              match Jsonu.get_obj "record" event with
              | Some record -> print_json_line record
              | None -> ()
            else render event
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
        Client.with_cancel_signal ~env ~sw ~socket:daemon.Registry.socket ~run_id (fun () ->
            Client.follow_run ~env ~cwd ~run_id ~on_event ~first:(fun ~on_event ->
                Client.stream conn ~method_name:"attach" ~params ~on_event))
      in
      if not json_mode then flush_line ();
      match result with
      | Error message ->
          prerr_endline ("agentctl: " ^ message);
          1
      | Ok result ->
          report_run_result ~json_mode ~verbose:true ~streamed:true ~was_interrupted ~run_id
            result

(* ---- Interactive REPL ---- *)

type repl_state = {
  mutable session_id : string option;
  mutable selection : Selection.t;
  mutable pending_context : Repl.shell_run list;
  raw : bool;
  bare : bool;
  no_session : bool;
}

exception Quit

let list_sessions conn ~cwd =
  match
    Client.call conn ~method_name:"sessions"
      ~params:(Jsonu.obj [ Jsonu.field "cwd" (`String cwd) ])
  with
  | Error e -> Error e
  | Ok result -> Ok (Option.value (Jsonu.get_list "sessions" result) ~default:[])

let session_selection (session : Jsonu.t) : Selection.t =
  Selection.normalize
    {
      provider = nonempty (Jsonu.get_string "provider" session);
      model = nonempty (Jsonu.get_string "model" session);
      effort = nonempty (Jsonu.get_string "effort" session);
      preset = nonempty (Jsonu.get_string "preset" session);
    }

let apply_preset_to_selection (cfg : Config.t) (selection : Selection.t) name =
  match Config.find_preset cfg name with
  | None -> Error (Printf.sprintf "unknown preset: %s" name)
  | Some preset ->
      Ok
        {
          Selection.provider = (match preset.Config.provider with Some _ -> preset.provider | None -> selection.provider);
          model = (match preset.model with Some _ -> preset.model | None -> selection.model);
          effort = (match preset.effort with Some _ -> preset.effort | None -> selection.effort);
          preset = Some name;
        }

let run_repl_prompt ~env ~sw ~conn ~daemon ~cwd ~(state : repl_state) ~style ~text =
  let prompt = Repl.with_context ~prompt:text state.pending_context in
  state.pending_context <- [];
  let run_id = Ids.uuid () in
  let params =
    prompt_params ~cwd ~prompt ~run_id ~selection:state.selection ~raw:state.raw
      ~bare:state.bare ~no_session:state.no_session ~resume_id:state.session_id ~continue:false
  in
  let on_event, flush_line = stream_renderer ~style () in
  let result, _ =
    Client.with_cancel_signal ~env ~sw ~socket:daemon.Registry.socket ~run_id (fun () ->
        Client.follow_run ~env ~cwd ~run_id ~on_event ~first:(fun ~on_event ->
            Client.stream conn ~method_name:"prompt" ~params ~on_event))
  in
  flush_line ();
  match result with
  | Error message -> prerr_endline ("agentctl: " ^ message)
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
          preset = nonempty (Jsonu.get_string "preset" result);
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
                 print_string text;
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
  match !failure with
  | Some message -> Error message
  | None -> Ok (Buffer.contents output, !status)

(* Handle a '!cmd' or '!!cmd' REPL line: run it, print its output, and keep it as context for
   the next prompt unless the line used '!!'. *)
let handle_shell_escape ~env ~cwd ~cfg ~(state : repl_state) (escape : Repl.shell_escape) =
  if escape.command = "" then prerr_endline "agentctl: missing command after '!'"
  else
    match run_repl_shell ~env ~cwd ~cfg escape.command with
    | Error message -> prerr_endline ("agentctl: " ^ message)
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

let slash_help =
  String.concat "\n"
    [
      "commands:";
      "  /new [preset]          start a fresh conversation";
      "  /resume [id]           list or resume a past session";
      "  /provider [id]         list providers or switch provider";
      "  /model [id]            show or set the model";
      "  /effort [level]        show or set reasoning effort";
      "  /preset [name]         list or apply a preset";
      "  /compact [focus]       summarize older context";
      "  /tasks [kill <id>|all] list or stop background tasks";
      "  /session               show the current session and usage";
      "  /config [key]          show resolved settings";
      "  /help                  list commands";
      "  /quit                  exit";
      "shell escapes:";
      "  !command               run in a shell; add the output to the next prompt as context";
      "  !!command              run in a shell without adding the output to the context";
    ]

let handle_slash ~conn ~cwd ~(state : repl_state) ~(cfg : Config.t) line =
  let body =
    if String.length line > 0 && line.[0] = '/' then String.sub line 1 (String.length line - 1)
    else line
  in
  let command, rest =
    match String.index_opt body ' ' with
    | Some i ->
        ( String.sub body 0 i,
          String.trim (String.sub body (i + 1) (String.length body - i - 1)) )
    | None -> (String.trim body, "")
  in
  match command with
  | "help" -> print_endline slash_help
  | "quit" | "exit" -> raise Quit
  | "new" -> (
      state.session_id <- None;
      state.selection <- Selection.empty;
      (match (if rest = "" then None else Some rest) with
      | None -> ()
      | Some name -> (
          match apply_preset_to_selection cfg state.selection name with
          | Ok selection -> state.selection <- selection
          | Error e -> prerr_endline e));
      print_endline "new conversation")
  | "resume" -> (
      match list_sessions conn ~cwd with
      | Error e -> prerr_endline ("agentctl: " ^ e)
      | Ok [] -> print_endline "no sessions for this directory"
      | Ok sessions ->
          if rest = "" then
            List.iter
              (fun (session : Jsonu.t) ->
                print_endline
                  (Printf.sprintf "%s  %s  %s/%s  %d msgs"
                     (Option.value (Jsonu.get_string "id" session) ~default:"?")
                     (Option.value (Jsonu.get_string "timestamp" session) ~default:"?")
                     (Option.value (Jsonu.get_string "provider" session) ~default:"?")
                     (Option.value (Jsonu.get_string "model" session) ~default:"?")
                     (Option.value (Jsonu.get_int "items" session) ~default:0)))
              sessions
          else
            let match_session (session : Jsonu.t) =
              match Jsonu.get_string "id" session with
              | Some id -> String.length rest <= String.length id && String.sub id 0 (String.length rest) = rest
              | None -> false
            in
            (match List.find_opt match_session sessions with
            | None -> prerr_endline ("no session matching " ^ rest)
            | Some session ->
                state.session_id <- Jsonu.get_string "id" session;
                state.selection <- session_selection session;
                print_endline
                  ("resumed "
                  ^ Option.value (Jsonu.get_string "id" session) ~default:"?")))
  | "provider" -> (
      match
        Client.call conn ~method_name:"providers" ~params:(Jsonu.obj [])
      with
      | Error e -> prerr_endline ("agentctl: " ^ e)
      | Ok result -> (
          let providers = Option.value (Jsonu.get_list "providers" result) ~default:[] in
          if rest = "" then
            List.iter
              (fun (provider : Jsonu.t) ->
                let id = Option.value (Jsonu.get_string "id" provider) ~default:"?" in
                let name =
                  Option.value (Jsonu.get_string "display_name" provider) ~default:id
                in
                let available = Option.value (Jsonu.get_bool "available" provider) ~default:false in
                let marker =
                  if state.selection.Selection.provider = Some id then "*" else " "
                in
                let status =
                  if available then "available"
                  else
                    "unavailable: "
                    ^ Option.value (Jsonu.get_string "reason" provider) ~default:"unknown"
                in
                let model =
                  match Jsonu.get_string "default_model" provider with
                  | Some m -> " (default model: " ^ m ^ ")"
                  | None -> ""
                in
                print_endline
                  (Printf.sprintf "%s %s (%s) - %s%s" marker id name status model))
              providers
          else
            match List.find_opt (fun (p : Jsonu.t) -> Jsonu.get_string "id" p = Some rest) providers with
            | None -> prerr_endline ("unknown provider: " ^ rest)
            | Some provider ->
                if not (Option.value (Jsonu.get_bool "available" provider) ~default:false) then
                  prerr_endline
                    ("warning: provider " ^ rest ^ " is unavailable: "
                    ^ Option.value (Jsonu.get_string "reason" provider) ~default:"unknown");
                state.selection <-
                  {
                    state.selection with
                    provider = Some rest;
                    model = Jsonu.get_string "default_model" provider;
                  };
                print_endline ("provider: " ^ rest)))
  | "model" ->
      if rest = "" then
        print_endline
          ("model: "
          ^ match state.selection.Selection.model with Some m -> m | None -> "(not set)")
      else begin
        state.selection <- { state.selection with model = Some rest };
        print_endline ("model: " ^ rest)
      end
  | "effort" ->
      if rest = "" then
        print_endline
          ("effort: "
          ^ match state.selection.Selection.effort with Some e -> e | None -> "(default)")
      else if rest = "none" || rest = "default" then begin
        state.selection <- { state.selection with effort = None };
        print_endline "effort: (default)"
      end
      else begin
        state.selection <- { state.selection with effort = Some rest };
        print_endline ("effort: " ^ rest)
      end
  | "preset" ->
      let presets = Config.presets cfg in
      if rest = "" then
        if presets = [] then print_endline "no presets configured"
        else
          List.iter
            (fun (p : Config.preset) ->
              let marker =
                if state.selection.Selection.preset = Some p.name then "*" else " "
              in
              let desc =
                match p.description with Some d -> " - " ^ d | None -> ""
              in
              print_endline
                (Printf.sprintf "%s %s%s%s" marker p.name
                   (match p.provider, p.model with
                   | Some prov, Some model -> Printf.sprintf " (%s/%s)" prov model
                   | Some prov, None -> Printf.sprintf " (%s)" prov
                   | None, _ -> "")
                   desc))
            presets
      else
        (match apply_preset_to_selection cfg state.selection rest with
        | Error e -> prerr_endline e
        | Ok selection ->
            state.selection <- selection;
            print_endline ("preset: " ^ rest))
  | "session" -> (
      match state.session_id with
      | None -> print_endline "no session yet"
      | Some id -> (
          match
            Client.call conn ~method_name:"session_info"
              ~params:
                (Jsonu.obj
                   [
                     Jsonu.field "cwd" (`String cwd);
                     Jsonu.field "session_id" (`String id);
                   ])
          with
          | Error e -> prerr_endline ("agentctl: " ^ e)
          | Ok result -> (
              match Jsonu.get_obj "session" result with
              | None -> print_endline "no session info"
              | Some session ->
                  print_endline
                    (Printf.sprintf "session %s"
                       (Option.value (Jsonu.get_string "id" session) ~default:id));
                  print_endline
                    (Printf.sprintf "provider: %s"
                       (Option.value (Jsonu.get_string "provider" session) ~default:"(none)"));
                  print_endline
                    (Printf.sprintf "model: %s"
                       (Option.value (Jsonu.get_string "model" session) ~default:"(none)"));
                  (match Jsonu.get_string "effort" session with
                  | Some e -> print_endline ("effort: " ^ e)
                  | None -> ());
                  print_endline
                    (Printf.sprintf "messages: %d"
                       (Option.value (Jsonu.get_int "items" session) ~default:0));
                  (match Jsonu.get_float "cost" session with
                  | Some cost -> print_endline (Printf.sprintf "cost: $%.4f" cost)
                  | None -> ()))))
  | "compact" -> (
      match state.session_id with
      | None -> prerr_endline "no session to compact"
      | Some session_id -> (
          let params =
            Jsonu.obj
              [
                Jsonu.field "cwd" (`String cwd);
                Jsonu.field "session_id" (`String session_id);
                Jsonu.f_string "focus" (if rest = "" then None else Some rest);
              ]
          in
          let on_event event =
            match Jsonu.get_string "kind" event with
            | Some "retry" -> prerr_endline (retry_line event)
            | Some "item" -> (
                match Jsonu.get_obj "record" event with
                | Some record -> (
                    match Render.render_item record with
                    | Some rendered -> print_endline rendered
                    | None -> ())
                | None -> ())
            | _ -> ()
          in
          match Client.stream_call conn ~method_name:"compact" ~params ~on_event with
          | Ok _ -> ()
          | Error e -> prerr_endline ("compaction failed: " ^ e)))
  | "tasks" -> (
      let session_id = Option.value state.session_id ~default:"" in
      match Client.call conn ~method_name:"tasks" ~params:(Jsonu.obj [ Jsonu.field "session_id" (`String session_id) ]) with
      | Error e -> prerr_endline ("agentctl: " ^ e)
      | Ok result ->
          let tasks = Option.value (Jsonu.get_list "tasks" result) ~default:[] in
          let split_words s =
            String.split_on_char ' ' s |> List.filter (fun w -> w <> "")
          in
          if rest = "" then begin
            if tasks = [] then print_endline "no background tasks"
            else
              List.iter
                (fun (task : Jsonu.t) ->
                  print_endline
                    (Printf.sprintf "%s%s  %s  %s"
                       (Option.value (Jsonu.get_string "id" task) ~default:"?")
                       (match Jsonu.get_string "name" task with
                       | Some n -> " (" ^ n ^ ")"
                       | None -> "")
                       (Option.value (Jsonu.get_string "status" task) ~default:"?")
                       (Option.value (Jsonu.get_string "command" task) ~default:"")))
                tasks
          end
          else
            match split_words rest with
            | "kill" :: targets ->
                let ids =
                  if targets = [ "all" ] then
                    List.filter_map (fun (t : Jsonu.t) ->
                        if Option.value (Jsonu.get_bool "running" t) ~default:false then
                          Jsonu.get_string "id" t
                        else None)
                      tasks
                  else targets
                in
                List.iter
                  (fun id ->
                    match
                      Client.call conn ~method_name:"task_kill"
                        ~params:
                          (Jsonu.obj
                             [
                               Jsonu.field "session_id" (`String session_id);
                               Jsonu.field "id" (`String id);
                             ])
                    with
                    | Ok _ -> print_endline ("killed " ^ id)
                    | Error e -> prerr_endline ("task_kill: " ^ e))
                  ids
            | _ -> prerr_endline "usage: /tasks [kill <id>... | kill all]")
  | "config" -> (
      let key, value =
        match String.index_opt rest ' ' with
        | Some i ->
            ( String.sub rest 0 i,
              String.trim (String.sub rest (i + 1) (String.length rest - i - 1)) )
        | None -> (rest, "")
      in
      if key = "" then
        match Client.call conn ~method_name:"config" ~params:(Jsonu.obj []) with
        | Error e -> prerr_endline ("agentctl: " ^ e)
        | Ok result ->
            let settings = Option.value (Jsonu.get_list "settings" result) ~default:[] in
            List.iter
              (fun (setting : Jsonu.t) ->
                let key = Option.value (Jsonu.get_string "key" setting) ~default:"?" in
                let value = Option.value (Jsonu.get_string "value" setting) ~default:"" in
                let displayed = if value = "" then "(unset)" else value in
                print_endline (Printf.sprintf "%s = %s" key displayed))
              settings
      else if value <> "" then
        prerr_endline
          "config overrides are not supported; set AGENTD_* variables or edit ~/.config/agentd/config.sh"
      else
        match
          Client.call conn ~method_name:"config"
            ~params:(Jsonu.obj [ Jsonu.field "key" (`String key) ])
        with
        | Error e -> prerr_endline ("agentctl: " ^ e)
        | Ok result ->
            print_endline
              (Option.value (Jsonu.get_string "value" result) ~default:"(unset)"))
  | "" -> ()
  | other -> prerr_endline ("unknown command: /" ^ other ^ " (try /help)")

let repl ~env ~sw ~conn ~daemon ~cwd ~(opts : opts) ~selection =
  let cfg = Config.load () in
  let style = Style.for_interactive cfg in
  let state =
    {
      session_id = None;
      selection;
      pending_context = [];
      raw = opts.raw;
      bare = opts.bare;
      no_session = opts.no_session;
    }
  in
  (match (opts.resume, opts.continue) with
  | Some id, _ when id <> "latest" -> (
      match list_sessions conn ~cwd with
      | Error _ -> ()
      | Ok sessions -> (
          match
            List.find_opt
              (fun (s : Jsonu.t) ->
                match Jsonu.get_string "id" s with
                | Some sid -> String.length id <= String.length sid && String.sub sid 0 (String.length id) = id
                | None -> false)
              sessions
          with
          | Some session ->
              state.session_id <- Jsonu.get_string "id" session;
              state.selection <- session_selection session
          | None -> prerr_endline ("no session matching " ^ id)))
  | _, true -> (
      match list_sessions conn ~cwd with
      | Error _ -> ()
      | Ok (session :: _) ->
          state.session_id <- Jsonu.get_string "id" session;
          state.selection <- session_selection session
      | Ok [] -> ())
  | _ -> ());
  match
    resolve_selection conn ~cwd ~selection:state.selection ~resume_id:state.session_id
      ~continue:false
  with
  | Error message ->
      prerr_endline ("agentctl: " ^ message);
      1
  | Ok resolved ->
      (match Jsonu.get_string "model" resolved with
      | Some model when model <> "" ->
          state.selection <- { state.selection with model = Some model }
      | _ -> ());
      Sys.catch_break true;
      let rec loop () =
        print_string "> ";
        flush stdout;
        let line =
          try Some (input_line stdin)
          with
          | End_of_file -> None
          | Sys.Break ->
              print_newline ();
              Some ""
        in
        match line with
        | None ->
            print_newline ();
            0
        | Some line ->
            let trimmed = String.trim line in
            if trimmed = "" then loop ()
            else
              match Repl.shell_escape trimmed with
              | Some escape ->
                  handle_shell_escape ~env ~cwd ~cfg ~state escape;
                  loop ()
              | None ->
                  if trimmed.[0] = '/' then (
                    try
                      handle_slash ~conn ~cwd ~state ~cfg trimmed;
                      loop ()
                    with Quit -> 0)
                  else begin
                    run_repl_prompt ~env ~sw ~conn ~daemon ~cwd ~state ~style ~text:trimmed;
                    loop ()
                  end
      in
      loop ()

(* ---- Daemon management commands ---- *)

let print_daemon_info (d : Registry.daemon) =
  Printf.printf "root: %s\npid: %d\nsocket: %s\nid: %s\n%!" d.root d.pid d.socket d.id

let daemon_command args =
  let usage = "usage: agentctl daemon <list|status [DIR]|start [DIR]>" in
  match args with
  | [ "list" ] | [] ->
      let daemons = Registry.list () in
      if daemons = [] then print_endline "no daemons running"
      else
        List.iter
          (fun (d : Registry.daemon) ->
            Printf.printf "%s  pid %d  %s\n" d.root d.pid d.socket)
          daemons;
      0
  | "status" :: rest ->
      let dir = match rest with [ d ] -> Paths.canonical d | _ -> Paths.canonical (Sys.getcwd ()) in
      Mirage_crypto_rng_unix.use_default ();
      Eio_main.run @@ fun env ->
      (match Registry.owner_of dir with
      | None ->
          Printf.eprintf "no daemon owns %s\n%!" dir;
          1
      | Some daemon -> (
          try
            Eio.Switch.run @@ fun sw ->
            let flow = Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Unix daemon.socket) in
            Protocol.with_connection
              (flow :> [> Eio.Flow.two_way_ty ] Eio.Resource.t)
              (fun conn ->
                match Client.call conn ~method_name:"status" ~params:(Jsonu.obj []) with
                | Error e ->
                    Printf.eprintf "agentctl: %s\n%!" e;
                    1
                | Ok result ->
                    (match Jsonu.get_obj "daemon" result with
                    | Some d -> (
                        match Jsonu.get_string "root" d with
                        | Some root -> Printf.printf "root: %s\n" root
                        | None -> ());
                        (match Jsonu.get_int "pid" d with
                        | Some pid -> Printf.printf "pid: %d\n" pid
                        | None -> ());
                        (match Jsonu.get_string "socket" d with
                        | Some socket -> Printf.printf "socket: %s\n" socket
                        | None -> ())
                    | None -> ());
                    (match Jsonu.get_string "version" result with
                    | Some v -> Printf.printf "version: %s\n" v
                    | None -> ());
                    (match Jsonu.get_int "protocol" result with
                    | Some p -> Printf.printf "protocol: %d\n" p
                    | None -> ());
                    let children = Option.value (Jsonu.get_list "children" result) ~default:[] in
                    Printf.printf "children: %d\n" (List.length children);
                    List.iter
                      (fun (child : Jsonu.t) ->
                        Printf.printf "  %s\n"
                          (Option.value (Jsonu.get_string "root" child) ~default:"?"))
                      children;
                    let tasks = Option.value (Jsonu.get_list "tasks" result) ~default:[] in
                    Printf.printf "tasks: %d\n" (List.length tasks);
                    0)
          with Eio.Io _ | Unix.Unix_error _ | End_of_file ->
            Printf.eprintf "agentctl: cannot connect to agentd for %s\n%!" dir;
            1))
  | "start" :: rest ->
      let dir = match rest with [ d ] -> Paths.canonical d | _ -> Paths.canonical (Sys.getcwd ()) in
      Mirage_crypto_rng_unix.use_default ();
      Eio_main.run @@ fun env ->
      (match Registry.owner_of dir with
      | Some d ->
          print_daemon_info d;
          print_endline "already running";
          0
      | None ->
          let root = match Prompt.git_root dir with Some r -> r | None -> dir in
          Client.spawn_daemon ~env ~root;
          let clock = Eio.Stdenv.clock env in
          let rec wait n =
            if n <= 0 then None
            else
              match Registry.find_by_root root with
              | Some d -> Some d
              | None ->
                  Eio.Time.sleep clock 0.05;
                  wait (n - 1)
          in
          (match wait 100 with
          | Some d ->
              print_daemon_info d;
              0
          | None ->
              Printf.eprintf "agentctl: daemon did not start for %s\n%!" root;
              1))
  | _ ->
      prerr_endline usage;
      2

(* ---- Main ---- *)

(* argv[0] may be a symlink named after a configured provider or preset, for example a
   ~/.local/bin/deepseek link to agentctl. Use that name as a selection hint, resolved
   dynamically against the configuration (providers and presets, including custom ones) rather
   than from a hard-coded table. *)
let argv0_selection cfg =
  let prog = Filename.basename Sys.argv.(0) in
  if prog = "" || prog = "agentctl" || prog = "agentctl.exe" then None
  else
    let lower = String.lowercase_ascii prog in
    match
      List.find_opt
        (fun (p : Config.preset) -> String.lowercase_ascii p.Config.name = lower)
        (Config.presets cfg)
    with
    | Some p -> Some (`Preset p.Config.name)
    | None -> (
        match
          List.find_opt
            (fun (d : Config.provider_def) ->
              String.lowercase_ascii d.Config.id = lower
              || String.lowercase_ascii d.Config.display_name = lower)
            (Config.all_providers cfg)
        with
        | Some d -> Some (`Provider d.Config.id)
        | None -> None)

let aliased_binary () =
  let prog = Filename.basename Sys.argv.(0) in
  prog <> "" && prog <> "agentctl" && prog <> "agentctl.exe"

let selection_from_opts ~(cfg : Config.t) ~(opts : opts) =
  let provider, preset =
    match (opts.provider, opts.preset) with
    | Some _, _ | None, Some _ -> (opts.provider, opts.preset)
    | None, None -> (
        match argv0_selection cfg with
        | Some (`Preset name) -> (None, Some name)
        | Some (`Provider id) -> (Some id, None)
        | None -> (None, None))
  in
  Selection.normalize
    {
      provider;
      model = opts.model;
      effort = opts.effort;
      preset;
    }

let list_sessions_exit ~env ~cwd =
  let result =
    Eio.Switch.run @@ fun _sw ->
    Client.with_daemon ~env ~cwd (fun conn _daemon -> list_sessions conn ~cwd)
  in
  match result with
  | Ok (Ok sessions) ->
      if sessions = [] then print_endline "no sessions for this directory"
      else
        List.iter
          (fun (session : Jsonu.t) ->
            print_endline
              (Printf.sprintf "%s  %s  %s/%s  %d msgs"
                 (Option.value (Jsonu.get_string "id" session) ~default:"?")
                 (Option.value (Jsonu.get_string "timestamp" session) ~default:"?")
                 (Option.value (Jsonu.get_string "provider" session) ~default:"?")
                 (Option.value (Jsonu.get_string "model" session) ~default:"?")
                 (Option.value (Jsonu.get_int "items" session) ~default:0)))
          sessions;
      0
  | Ok (Error e) ->
      prerr_endline ("agentctl: " ^ e);
      1
  | Error e ->
      prerr_endline ("agentctl: " ^ e);
      1

(* 'agentctl do': run one prompt to completion and exit. *)
let do_main opts rest =
  if opts.review then begin
    prerr_endline "agentctl: --review is only valid with 'agentctl attach'";
    2
  end
  else begin
    Mirage_crypto_rng_unix.use_default ();
    Eio_main.run @@ fun env ->
    let cfg = Config.load () in
    let cwd = Paths.canonical (Sys.getcwd ()) in
    (* A first prompt word naming a preset selects it, as does the argv[0] alias. *)
    let rest, preset =
      match rest with
      | first :: rest' when opts.preset = None && Config.find_preset cfg first <> None ->
          (rest', Some first)
      | _ -> (rest, opts.preset)
    in
    let selection = selection_from_opts ~cfg ~opts:{ opts with preset } in
    let args_text = String.concat " " rest in
    let resuming = opts.resume <> None || opts.continue in
    if opts.resume = Some "latest" then list_sessions_exit ~env ~cwd
    else if String.trim args_text = "" && Unix.isatty Unix.stdin && not resuming then begin
      prerr_endline "agentctl: no prompt provided";
      2
    end
    else
      let resume_id =
        match opts.resume with Some id when id <> "latest" -> Some id | _ -> None
      in
      let resolved =
        match
          Client.with_daemon ~env ~cwd (fun conn _daemon ->
              resolve_selection conn ~cwd ~selection ~resume_id ~continue:opts.continue)
        with
        | Error e -> Error e
        | Ok result -> result
      in
      (match resolved with
      | Error e ->
          prerr_endline ("agentctl: " ^ e);
          1
      | Ok resolved ->
          (* Reuse the inferred model so the run does not query /models twice. *)
          let selection =
            match Jsonu.get_string "model" resolved with
            | Some model when model <> "" -> { selection with model = Some model }
            | _ -> selection
          in
          let stdin_text = if Unix.isatty Unix.stdin then "" else read_all_stdin () in
          let prompt =
            match (String.trim args_text, String.trim stdin_text) with
            | "", "" -> ""
            | a, "" -> a
            | "", s -> s
            | a, s -> a ^ "\n\n" ^ s
          in
          if String.trim prompt = "" && not resuming then begin
            prerr_endline "agentctl: no prompt provided";
            2
          end
          else
            match
              Client.with_daemon ~env ~cwd (fun conn daemon ->
                  Eio.Switch.run @@ fun sw ->
                  run_once ~env ~sw ~conn ~daemon ~cwd ~opts ~selection ~prompt)
            with
            | Ok code -> code
            | Error e ->
                prerr_endline ("agentctl: " ^ e);
                1)
  end

(* 'agentctl shell' (the default with no subcommand): interactive REPL. *)
let shell_main opts =
  if opts.json then begin
    prerr_endline "agentctl: --json is only valid with 'agentctl do'";
    2
  end
  else begin
    Mirage_crypto_rng_unix.use_default ();
    Eio_main.run @@ fun env ->
    let cfg = Config.load () in
    let cwd = Paths.canonical (Sys.getcwd ()) in
    let selection = selection_from_opts ~cfg ~opts in
    if opts.resume = Some "latest" then list_sessions_exit ~env ~cwd
    else
      match
        Client.with_daemon ~env ~cwd (fun conn daemon ->
            (* The REPL needs a switch for its cancel-signal fibers; with_daemon owns one
               internally, but with_cancel_signal attaches to the daemon-level switch provided by
               the Eio runtime root. Use a long-lived child switch here. *)
            Eio.Switch.run @@ fun sw ->
            repl ~env ~sw ~conn ~daemon ~cwd ~opts ~selection)
      with
      | Ok code -> code
      | Error e ->
          prerr_endline ("agentctl: " ^ e);
          1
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
           Client.with_daemon ~env ~cwd (fun conn daemon ->
               Eio.Switch.run @@ fun sw ->
               run_attach ~env ~sw ~conn ~daemon ~cwd ~attach ~opts)
         with
        | Ok code -> code
        | Error e ->
            prerr_endline ("agentctl: " ^ e);
            1)
    | _ ->
        prerr_endline "usage: agentctl attach [ID]";
        2

(* 'agentctl stop': gracefully stop the closest daemon and its sub-daemons, children first. *)
let stop_command rest =
  match rest with
  | [] | [ _ ] ->
      let dir =
        match rest with [] -> Paths.canonical (Sys.getcwd ()) | d :: _ -> Paths.canonical d
      in
      Mirage_crypto_rng_unix.use_default ();
      Eio_main.run @@ fun env ->
      (match Registry.owner_of dir with
      | None ->
          Printf.eprintf "no daemon owns %s\n%!" dir;
          1
      | Some daemon ->
          if Client.stop_tree ~env ~daemon then begin
            Printf.printf "stopped daemon for %s\n%!" daemon.root;
            0
          end
          else begin
            Printf.eprintf "agentctl: daemon for %s did not stop\n%!" dir;
            1
          end)
  | _ ->
      prerr_endline "usage: agentctl stop [DIR]";
      2

(* 'agentctl kill': forcefully stop the closest daemon and its sub-daemons, escalating to
   SIGKILL when a daemon does not exit promptly. *)
let kill_command rest =
  match rest with
  | [] | [ _ ] ->
      let dir =
        match rest with [] -> Paths.canonical (Sys.getcwd ()) | d :: _ -> Paths.canonical d
      in
      Mirage_crypto_rng_unix.use_default ();
      Eio_main.run @@ fun env ->
      (match Registry.owner_of dir with
      | None ->
          Printf.eprintf "no daemon owns %s\n%!" dir;
          1
      | Some daemon ->
          if Client.kill_tree ~env ~daemon then begin
            Printf.printf "killed daemon for %s\n%!" daemon.root;
            0
          end
          else begin
            Printf.eprintf "agentctl: daemon for %s did not stop\n%!" dir;
            1
          end)
  | _ ->
      prerr_endline "usage: agentctl kill [DIR]";
      2

let run opts =
  let subcommand, rest =
    if aliased_binary () then
      (* A renamed binary (e.g. a 'deepseek' symlink to agentctl) behaves like 'agentctl do',
         with the name acting as a provider/preset hint. *)
      ("do", opts.prompt_args)
    else
      match opts.prompt_args with
      | first :: rest -> (first, rest)
      | [] -> ("shell", [])
  in
  match subcommand with
  | "shell" when rest = [] -> shell_main opts
  | "shell" ->
      prerr_endline "agentctl: shell takes no arguments";
      2
  | "do" -> do_main opts rest
  | "attach" -> attach_main opts rest
  | "daemon" -> daemon_command rest
  | "stop" -> stop_command rest
  | "kill" -> kill_command rest
  | other ->
      prerr_endline
        ("agentctl: unknown command: " ^ other ^ " (try 'agentctl --help')");
      2

let json_term =
  let doc =
    "With 'agentctl do', write JSONL output: conversation records and a result record."
  in
  Arg.(value & flag & info [ "j"; "json" ] ~doc)

let verbose_term =
  let doc =
    "Show the diagnostics that are not part of the assistant's response on standard error."
  in
  Arg.(value & flag & info [ "v"; "verbose" ] ~doc)

let continue_term =
  let doc = "Resume the most recent session for this directory." in
  Arg.(value & flag & info [ "c"; "continue" ] ~doc)

let resume_term =
  let doc = "Resume a session by ID (or list sessions when given without an ID)." in
  Arg.(value & opt ~vopt:(Some "latest") (some string) None & info [ "r"; "resume" ] ~docv:"ID" ~doc)

let review_term =
  let doc =
    "With 'agentctl attach', replay the run's buffered output from the start instead of only its \
     unseen output."
  in
  Arg.(value & flag & info [ "R"; "review" ] ~doc)

let no_session_term =
  let doc = "Do not record this conversation." in
  Arg.(value & flag & info [ "n"; "no-session" ] ~doc)

let raw_term =
  let doc = "Send only the prompt: no system prompt, context, or tools." in
  Arg.(value & flag & info [ "w"; "raw" ] ~doc)

let bare_term =
  let doc = "Keep the base prompt, environment, and tools, but omit project context." in
  Arg.(value & flag & info [ "b"; "bare" ] ~doc)

let provider_term =
  let doc = "Select the provider for this run." in
  Arg.(value & opt (some string) None & info [ "p"; "provider" ] ~docv:"NAME" ~doc)

let model_term =
  let doc =
    "Select the model for this run. When omitted or $(b,auto), infer one from the provider's \
     $(b,/models) listing."
  in
  Arg.(value & opt (some string) None & info [ "m"; "model" ] ~docv:"ID" ~doc)

let effort_term =
  let doc = "Select reasoning effort for this run." in
  Arg.(value & opt (some string) None & info [ "e"; "effort" ] ~docv:"LEVEL" ~doc)

let preset_term =
  let doc = "Apply a named preset." in
  Arg.(value & opt (some string) None & info [ "P"; "preset" ] ~docv:"NAME" ~doc)

let prompt_args_term =
  let doc =
    "A subcommand (shell, do, attach, daemon, stop, kill) followed by its arguments. With no \
     subcommand, 'shell' is used. The 'do' subcommand takes the prompt text as its arguments (or \
     on standard input)."
  in
  Arg.(value & pos_all string [] & info [] ~docv:"COMMAND" ~doc)

let make_opts json verbose continue resume review no_session raw bare provider model effort
    preset prompt_args =
  {
    json;
    verbose;
    continue;
    resume;
    review;
    no_session;
    raw;
    bare;
    provider;
    model;
    effort;
    preset;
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
             needed. With no subcommand (or with 'shell') it runs an interactive line-oriented \
             REPL. 'agentctl do <prompt...>' runs a single prompt to completion and exits, \
             'agentctl attach [ID]' follows a run already executing in the daemon, 'agentctl \
             daemon <list|status|start>' manages daemons, and 'agentctl stop' / 'agentctl kill' \
             shut the closest daemon and its sub-daemons down gracefully or forcefully.";
        ]
  in
  let opts_term =
    Term.(
      const make_opts $ json_term $ verbose_term $ continue_term $ resume_term
      $ review_term $ no_session_term $ raw_term $ bare_term $ provider_term
      $ model_term $ effort_term $ preset_term $ prompt_args_term)
  in
  let term = Term.(const run $ opts_term) in
  Cmd.v info term

let () = exit (Cmd.eval' cmd)
