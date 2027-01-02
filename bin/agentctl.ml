(* SPDX-License-Identifier: AGPL-3.0-or-later *)

open Agentd_lib
open Cmdliner

(* Agentctl is the single user interface: it runs prompts one-shot ('do'), starts the
   interactive REPL ('shell'), and administers daemons and runs. Invoking it through a symlink
   under another name suggests a provider or model for a new session. *)

(* Diagnostic prefixes follow the executable that the user invoked. *)
let program_name =
  let name = Filename.basename Sys.argv.(0) in
  let name =
    if Filename.check_suffix name ".bc.exe" then Filename.chop_suffix name ".bc.exe"
    else if Filename.check_suffix name ".exe" then Filename.chop_suffix name ".exe"
    else name
  in
  match name with
  | "" -> "agentctl"
  | name -> name

let error_prefix = program_name ^ ": "

(* ---- CLI options ---- *)

type opts = {
  json : bool;
  verbose : bool;
  new_daemon : bool;
  no_daemon : bool;
  no_sandbox : bool;
  no_network : bool;
  no_compact : bool;
  continue_session : bool;
  provider : string option;
  model : string option;
  effort : string option;
  prompt_args : string list;
}

(* How a run writes its records to standard output: nothing but the assistant's text, or one
   JSON object per line ([--json]). *)
type output_mode = Plain | Json

let output_mode (opts : opts) = if opts.json then Json else Plain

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

(* Add the [type] field a record stream dispatches on to a record that only carries its own
   [kind], keeping the record's fields in order. *)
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

(* Credentials stay out of session state and are sent only over the local RPC. The daemon
   overlays them on its own environment for this resolve or prompt, so a long-lived daemon does
   not keep using a key from its startup environment after the user's key changes. *)
type credentials = {
  api_key_env : string option;
  api_key : string option;
}

let credentials_of_resolution ~cfg (resolved : Agent.resolution) =
  {
    api_key_env = resolved.provider_def.Config.api_key_env;
    api_key = Config.api_key cfg resolved.provider_def;
  }

let credential_fields (credentials : credentials) =
  [
    Jsonu.f_string "api_key_env" credentials.api_key_env;
    Jsonu.f_string "api_key" credentials.api_key;
  ]

(* --no-sandbox asks the daemon to turn the sandbox off for the runs this client starts, without
   changing the daemon's configuration for other clients. *)
let sandbox_of_opts (opts : opts) = if opts.no_sandbox then Some "off" else None

let sandbox_fields = function
  | Some mode -> [ Jsonu.field "sandbox" (`String mode) ]
  | None -> []

(* --no-network asks the daemon to deny shell commands and background tasks network access for
   the runs this client starts, without changing the daemon's configuration for other clients.
   The daemon's own provider connections stay outside the sandbox. *)
let no_network_of_opts (opts : opts) = opts.no_network

let no_network_fields = function
  | true -> [ Jsonu.field "no_network" (`Bool true) ]
  | false -> []

(* --no-compact asks the daemon to skip automatic compaction for the runs this client starts,
   without changing the daemon's configuration for other clients. *)
let no_compact_of_opts (opts : opts) = opts.no_compact

let no_compact_fields = function
  | true -> [ Jsonu.field "no_compact" (`Bool true) ]
  | false -> []

let resume_fields = function
  | true -> [ Jsonu.field "resume" (`Bool true) ]
  | false -> []

let prompt_params ~cwd ~prompt ~run_id ~selection ~sandbox ~no_network ~no_compact ~resume
    ~credentials =
  Jsonu.obj
    ([
       Jsonu.field "cwd" (`String cwd);
       Jsonu.field "prompt" (`String prompt);
       Jsonu.field "run_id" (`String run_id);
     ]
    @ selection_fields selection
    @ sandbox_fields sandbox
    @ no_network_fields no_network
    @ no_compact_fields no_compact
    @ credential_fields credentials
    @ resume_fields resume)

(* Ask the daemon to resolve the provider and model for [selection], including model inference,
   so one-shot runs and the REPL can fail before taking a prompt. *)
let resolve_selection ~model_hint ~env conn ~cwd ~selection ~sandbox ~no_network ~no_compact
    ~resume ~credentials =
  let params =
    Jsonu.obj
      ([ Jsonu.field "cwd" (`String cwd); Jsonu.f_string "model_hint" model_hint ]
      @ selection_fields selection
      @ sandbox_fields sandbox
      @ no_network_fields no_network
      @ no_compact_fields no_compact
      @ credential_fields credentials
      @ resume_fields resume)
  in
  Client.call ~env conn ~method_name:"resolve" ~params

(* --json turns stdout into a live JSONL stream framed by two records: this leading
   type=session record (session header fields without timestamp; id omitted when recording is
   disabled), the records the run appends as they are written, and the closing type=result
   record below with outcome (complete, error, interrupted, or max_turns), text, error, turns,
   elapsed_ms, context_tokens, cost, session_id (omitted when recording is disabled), provider,
   model, and served_model (when it differs from the requested model). Errors and warnings stay
   on stderr in both modes. *)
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

let result_record (result : Jsonu.t) =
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
      Jsonu.f_string "provider" (Jsonu.get_string "provider" result);
      Jsonu.f_string "model" (Jsonu.get_string "model" result);
      Jsonu.f_string "served_model" (Jsonu.get_string "served_model" result);
    ]

let print_selection selection =
  let field key label =
    Option.iter (fun value -> prerr_plain_line (label ^ ": " ^ value))
      (Jsonu.get_string key selection)
  in
  field "provider" "provider";
  field "model" "model";
  field "effort" "effort";
  if Jsonu.get_bool "auto_selected" selection = Some true then
    prerr_plain_line "auto-selected: yes";
  if Jsonu.get_bool "resumed" selection = Some true then prerr_plain_line "resumed: yes";
  field "session_id" "session"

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
  Printf.sprintf "%squeued (%d %s ahead)" error_prefix ahead
    (if ahead = 1 then "run" else "runs")

(* Plain rendering of a streamed run: assistant text as it arrives, session records through
   [Render], retry notices on stderr. When [style] enables color (interactive REPL only) the
   assistant text is bold cyan, tool lines are dimmed, and task reports are yellow.

   The newline that ends a line is held back until the next output or [finish], so the caller
   can end the transcript's last line with zero-width sequences (the completion bell or an
   OSC 9 notification) before its newline. rlwrap and other prompt wrappers take everything
   the child writes after its last newline as the next prompt, and would count those control
   bytes as visible width. Returns the printer and the finisher, which closes the open line and
   reports whether it did; a notice passed to a finisher with no open line is left for the
   caller to place. *)
let stream_renderer ?(style = Style.disabled) ?(verbose = false) () =
  (* Newlines that end rendered output are held here until more output needs them or [finish]
     prints them; [line_open] means the current line has content but no newline yet. *)
  let pending_newlines = ref "" in
  let line_open = ref false in
  let sanitizer = Text.terminal_sanitizer () in
  (* Remember the tool behind each call_id so a result can be tied back to its call. *)
  let tool_names = Hashtbl.create 8 in
  let flush_pending_newlines () =
    if !pending_newlines <> "" then begin
      print_string !pending_newlines;
      pending_newlines := "";
      flush stdout
    end
  in
  (* End the current line before line-oriented output [stderr] that must not share it. *)
  let end_line () =
    flush_pending_newlines ();
    if !line_open then begin
      print_char '\n';
      line_open := false;
      flush stdout
    end
  in
  let on_event event =
    match Jsonu.get_string "kind" event with
    | Some "text_delta" -> (
        match Jsonu.get_string "text" event with
        | Some t ->
            let t = Text.sanitize_terminal_chunk sanitizer t in
            if t <> "" then begin
              flush_pending_newlines ();
              let len = String.length t in
              let i = ref len in
              while !i > 0 && t.[!i - 1] = '\n' do
                decr i
              done;
              let body = String.sub t 0 !i in
              let trailing = String.sub t !i (len - !i) in
              if body <> "" then begin
                print_string (Style.assistant style body);
                line_open := true;
                flush stdout
              end;
              if trailing <> "" then begin
                pending_newlines := trailing;
                line_open := false
              end
            end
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
                end_line ();
                let rendered =
                  match Jsonu.get_string "kind" record with
                  | Some "tool_call" | Some "tool_result" -> Style.dim style rendered
                  | Some "user" -> Style.warning style rendered
                  | _ -> rendered
                in
                print_string rendered;
                (* A finished background task is a job; surface it as an OSC 9 notification too. *)
                (match Jsonu.get_string "origin" record with
                | Some "task_note" ->
                    let text = Option.value (Jsonu.get_string "text" record) ~default:"" in
                    let first_line =
                      match String.index_opt text '\n' with
                      | Some i -> String.sub text 0 i
                      | None -> text
                    in
                    print_string (Style.notify style ("agentd: " ^ first_line))
                | _ -> ());
                pending_newlines := "\n";
                flush stdout
            | None -> ())
        | None -> ())
    | Some "retry" ->
        end_line ();
        prerr_plain_line (retry_line event)
    | Some "queued" ->
        end_line ();
        prerr_plain_line (queued_line event)
    | _ -> ()
  in
  let finish ?(notice = "") () =
    Text.finish_terminal_text sanitizer;
    let closed =
      if !pending_newlines <> "" then begin
        print_string notice;
        print_string !pending_newlines;
        pending_newlines := "";
        true
      end
      else if !line_open then begin
        print_string notice;
        print_char '\n';
        line_open := false;
        true
      end
      else false
    in
    flush stdout;
    closed
  in
  (on_event, finish)

(* Report a finished run and return the process exit code. [streamed] is true when the assistant
   text was already rendered from events, so the final text is not printed a second time. *)
let report_run_result ~mode ~verbose ~streamed ~was_interrupted (result : Jsonu.t) =
  let outcome = Option.value (Jsonu.get_string "outcome" result) ~default:"error" in
  if verbose then
    Option.iter
      (fun model -> prerr_plain_line ("served model: " ^ model))
      (Jsonu.get_string "served_model" result);
  if mode <> Plain then begin
    print_record ~mode (result_record result);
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
          prerr_endline (error_prefix ^ "interrupted");
          130
      | "max_turns" ->
          prerr_endline (error_prefix ^ "stopped (max_turns)");
          1
      | _ ->
          prerr_plain_line
            (error_prefix
            ^ Option.value (Jsonu.get_string "error" result) ~default:"prompt failed");
          1
    in
    if verbose then begin
      print_stats result;
      (match Jsonu.get_string "session_id" result with
      | Some _ -> prerr_plain_line "continue with: agentctl do --continue"
      | None -> ())
    end;
    if was_interrupted && exit_code = 0 then 130 else exit_code
  end

(* ---- One-shot run ---- *)

(* A write or edit tool call names the file it changes in its arguments. Emit that target as a
   record of its own, with the absolute path, so an editor client can lock the file without
   parsing the tool's arguments or knowing its name. *)
let file_edit_record ~cwd record =
  match (Jsonu.get_string "kind" record, Jsonu.get_string "tool_name" record) with
  | Some "tool_call", Some ("write" | "edit") -> (
      match Jsonu.get_string "arguments" record with
      | Some arguments -> (
          match Jsonu.parse_opt arguments with
          | Some args -> (
              match Jsonu.get_string "path" args with
              | Some path when path <> "" ->
                  Some
                    (Jsonu.obj
                       [
                         Jsonu.field "type" (`String "file_edit");
                         Jsonu.field "path" (`String (Paths.resolve ~cwd path));
                       ])
              | _ -> None)
          | None -> None)
      | None -> None)
  | _ -> None

(* Write the record stream for one event, in [--json] mode. Returns whether the mode streams
   records at all, so a plain run falls through to its own rendering. *)
let emit_event_record ~mode ~cwd event =
  if mode = Plain then false
  else begin
    (match Jsonu.get_string "kind" event with
    | Some "started" ->
        print_record ~mode
          (session_record ~cwd
             ~session_id:(Jsonu.get_string "session_id" event)
             ~provider:(Option.value (Jsonu.get_string "provider" event) ~default:"")
             ~model:(Option.value (Jsonu.get_string "model" event) ~default:"")
             ~effort:(Jsonu.get_string "effort" event))
    | Some "item" -> (
        match Jsonu.get_obj "record" event with
        | Some record ->
            print_record ~mode record;
            Option.iter (print_record ~mode) (file_edit_record ~cwd record)
        | None -> ())
    | Some "retry" -> print_record ~mode (typed_record "retry" event)
    | Some "queued" -> print_record ~mode (typed_record "queued" event)
    | _ -> ());
    true
  end

let run_once ~resume ~env ~conn ~daemon ~cwd ~opts ~selection ~credentials ~prompt =
  let mode = output_mode opts in
  let run_id = Ids.uuid () in
  let params =
    prompt_params ~cwd ~prompt ~run_id ~selection ~sandbox:(sandbox_of_opts opts)
      ~no_network:(no_network_of_opts opts) ~no_compact:(no_compact_of_opts opts) ~resume
      ~credentials
  in
  (* Plain output streams the same annotations as the REPL, so tool calls and background
     task reports are visible as they happen; structured record modes stream records
     instead. *)
  let render, flush_line =
    if mode = Plain then
      let render, finish = stream_renderer ~verbose:opts.verbose () in
      (Some render, fun () -> ignore (finish ()))
    else (None, fun () -> ())
  in
  let on_event event =
    let kind = Jsonu.get_string "kind" event in
    if emit_event_record ~mode ~cwd event then
      (* In a record stream the progress notices are records of their own, so JSON and
         s-expression readers see the same events; they are still announced on stderr as they
         happen, without waiting for [--verbose]. *)
      match kind with
      | Some "retry" -> prerr_plain_line (retry_line event)
      | Some "queued" -> prerr_plain_line (queued_line event)
      | _ -> ()
    else
      (* Plain output: the renderer announces [retry] and [queued] on stderr itself. *)
      match kind with
      | Some "started" when opts.verbose -> print_selection event
      | Some _ -> Option.iter (fun render -> render event) render
      | None -> ()
  in
  let finished =
    Client.with_cancel_signal ~env ~socket:daemon.Registry.socket ~run_id (fun () ->
        Client.follow_run ~auto_spawn:true ~env ~cwd ~run_id ~on_event
          ~first:(fun ~on_event ->
            Client.stream conn ~method_name:"prompt" ~params ~on_event))
  in
  flush_line ();
  match finished with
  | `Detached -> 1 (* unreachable: detaching is only enabled in the shell *)
  | `Finished (Error message, _) ->
      prerr_plain_line (error_prefix ^ message);
      1
  | `Finished (Ok result, was_interrupted) ->
      report_run_result ~mode ~verbose:opts.verbose ~streamed:(mode = Plain) ~was_interrupted
        result

(* ---- Interactive REPL ---- *)

type repl_state = {
  (* Prompts continue the directory's newest session when it has one, so the REPL never needs
     to name a session or track whether one exists. *)
  mutable selection : Selection.t;
  credentials : credentials;
  mutable pending_context : Repl.shell_run list;
}

(* Stream one prompt in the REPL and report its outcome. [first] starts the stream, either a
   new prompt or an attach to a run the daemon still holds. SIGQUIT detaches: the shell exits
   with [`Detached] while the run keeps going in the daemon. *)
let follow_repl_run ~env ~socket ~cwd ~run_id ~(state : repl_state) ~style ~verbose ~auto_spawn
    ~first =
  let on_event, flush_line = stream_renderer ~style ~verbose () in
  match
    Client.with_cancel_signal ~allow_detach:true ~env ~socket ~run_id (fun () ->
        Client.follow_run ~auto_spawn ~env ~cwd ~run_id ~on_event ~first)
  with
  | `Detached ->
      ignore (flush_line ());
      prerr_endline (Style.warning style "[detached]");
      `Detached
  | `Finished (Error message, _) ->
      ignore (flush_line ());
      prerr_plain_line (error_prefix ^ message);
      `Done
  | `Finished (Ok result, _) ->
      let outcome = Option.value (Jsonu.get_string "outcome" result) ~default:"error" in
      (* Notify that the prompt finished; a cancelled run was acknowledged by the user's Ctrl-C.
         The notice is written before the newline that ends the transcript, not after it: rlwrap
         takes everything the child writes after its last newline as the next prompt, so control
         bytes left there would be counted into the prompt's width and corrupt the line on
         Enter. When nothing was streamed, the notice precedes the first report line instead. *)
      let notice =
        if outcome = "interrupted" then ""
        else
          Style.bell_notice style
          ^ Style.notify style
              (match outcome with
              | "complete" -> "agentd: prompt finished"
              | "error" -> "agentd: prompt failed"
              | "max_turns" -> "agentd: stopped (max_turns)"
              | _ -> "agentd: finished")
      in
      let closed = flush_line ~notice () in
      let pending_notice = ref (if closed then "" else notice) in
      (* Hand [notice] to the next stderr line, whose newline then ends the notice's line. *)
      let release_notice () =
        if !pending_notice <> "" then begin
          print_string !pending_notice;
          flush stdout;
          pending_notice := ""
        end
      in
      if verbose then
        Option.iter
          (fun model ->
            release_notice ();
            prerr_plain_line ("served model: " ^ model))
          (Jsonu.get_string "served_model" result);
      (match outcome with
      | "error" ->
          release_notice ();
          prerr_endline
            (Style.error style
               ("error: " ^ Option.value (Jsonu.get_string "error" result) ~default:"prompt failed"))
      | "interrupted" -> prerr_endline (Style.warning style "[interrupted]")
      | "max_turns" ->
          release_notice ();
          prerr_endline (Style.warning style "[max_turns]")
      | _ -> ());
      if !pending_notice <> "" then begin
        print_string !pending_notice;
        print_char '\n';
        flush stdout;
        pending_notice := ""
      end;
      (match Jsonu.get_string "provider" result with
      | Some p when p <> "" ->
          state.selection <-
            {
              state.selection with
              provider = Some p;
            }
      | _ -> ());
      (* A router alias must remain the requested selection so the next turn can be routed
         afresh; the result's model records the concrete model that served this turn. *)
      let router_alias =
        match (state.selection.provider, state.selection.model) with
        | Some provider, Some model -> Model_catalog.openrouter_auto_alias ~provider ~model
        | _ -> false
      in
      if not router_alias then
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
          effort = Selection.nonempty (Jsonu.get_string "effort" result);
        };
      `Done

(* Submit one prompt to the daemon over a connection of its own. A detached prompt closes
   that connection so the daemon stops streaming to us, and its run id is remembered for the
   next shell in the directory. *)
let run_repl_prompt ~env ~cwd ~new_daemon ~auto_spawn ~(state : repl_state) ~style ~verbose
    ~no_sandbox ~no_network ~no_compact ~text =
  let prompt = Repl.with_context ~prompt:text state.pending_context in
  state.pending_context <- [];
  let run_id = Ids.uuid () in
  let sandbox = if no_sandbox then Some "off" else None in
  let params =
    prompt_params ~cwd ~prompt ~run_id ~selection:state.selection ~sandbox ~no_network
      ~no_compact ~resume:true ~credentials:state.credentials
  in
  match
    Client.with_daemon ~new_daemon ~auto_spawn ~env ~cwd (fun conn daemon ->
        let first ~on_event = Client.stream conn ~method_name:"prompt" ~params ~on_event in
        match
          follow_repl_run ~env ~socket:daemon.Registry.socket ~cwd ~run_id ~state ~style
            ~verbose ~auto_spawn ~first
        with
        | `Detached ->
            Repl.add_detached_run ~cwd ~daemon:daemon.Registry.id ~run_id;
            `Detached
        | `Done -> `Done)
  with
  | Ok outcome -> outcome
  | Error message ->
      prerr_plain_line (error_prefix ^ message);
      `Done

(* Attach to the prompts the daemon still holds for this shell's directory: runs a shell
   detached from (remembered under the state directory even after they finished) and a run
   still executing in the session the shell resumes. Their output is printed before the first
   prompt, so leaving and re-entering the shell does not lose it. *)
let attach_repl_runs ~env ~cwd ~(state : repl_state) ~style ~verbose ~new_daemon ~auto_spawn
    ~session_id =
  let queried =
    Client.with_daemon ~new_daemon ~auto_spawn ~env ~cwd (fun conn daemon ->
        match
          Client.call ~env conn ~method_name:"runs"
            ~params:(Jsonu.obj [ Jsonu.field "cwd" (`String cwd) ])
        with
        | Ok result ->
            Some (daemon.Registry.id, Option.value (Jsonu.get_list "runs" result) ~default:[])
        | Error _ -> None)
  in
  match queried with
  | Error _ | Ok None -> `Done
  | Ok (Some (daemon_id, runs)) ->
      let run_id_of run = Jsonu.get_string "run_id" run in
      let started_of run = Option.value (Jsonu.get_float "started" run) ~default:0.0 in
      let runs_of id = List.find_opt (fun run -> run_id_of run = Some id) runs in
      let candidates = ref [] in
      let add id =
        if id <> "" && not (List.mem id !candidates) then candidates := id :: !candidates
      in
      List.iter
        (fun id ->
          if runs_of id = None then
            Repl.forget_detached_run ~cwd ~daemon:daemon_id ~run_id:id
          else add id)
        (Repl.detached_runs ~cwd ~daemon:daemon_id);
      (match session_id with
      | Some session_id when session_id <> "" ->
          List.iter
            (fun run ->
              if
                Jsonu.get_string "state" run = Some "running"
                && Jsonu.get_string "session_id" run = Some session_id
              then Option.iter add (run_id_of run))
            runs
      | _ -> ());
      let ordered =
        List.rev !candidates
        |> List.filter_map runs_of
        |> List.sort (fun a b -> Float.compare (started_of a) (started_of b))
      in
      List.fold_left
        (fun acc run ->
          match acc with
          | `Detached -> `Detached
          | `Done -> (
              let run_id = Option.value (run_id_of run) ~default:"" in
              match
                Client.with_daemon ~new_daemon ~auto_spawn ~env ~cwd (fun conn daemon ->
                    let params =
                      Jsonu.obj
                        [
                          Jsonu.field "cwd" (`String cwd);
                          Jsonu.field "run_id" (`String run_id);
                          Jsonu.field "after" (`Int 0);
                        ]
                    in
                    let first ~on_event =
                      Client.stream conn ~method_name:"attach" ~params ~on_event
                    in
                    match
                      follow_repl_run ~env ~socket:daemon.Registry.socket ~cwd ~run_id ~state
                        ~style ~verbose ~auto_spawn ~first
                    with
                    | `Detached ->
                        Repl.add_detached_run ~cwd ~daemon:daemon_id ~run_id;
                        `Detached
                    | `Done ->
                        Repl.forget_detached_run ~cwd ~daemon:daemon_id ~run_id;
                        `Done)
              with
              | Ok outcome -> outcome
              | Error message ->
                  prerr_plain_line (error_prefix ^ message);
                  `Done))
        `Done ordered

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
    let executable, argv = Child.wrap ~executable:shell ~argv:[ shell; "-c"; command ] in
    let proc =
      Eio_unix.Process.spawn_unix ~sw:shell_sw mgr ~cwd:cwd_path
        ~fds:
          [
            (0, null, `Blocking);
            (1, Eio_unix.Resource.fd out_w, `Blocking);
            (2, Eio_unix.Resource.fd out_w, `Blocking);
          ]
        ~executable argv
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
  if escape.command = "" then prerr_endline (error_prefix ^ "missing command after '!'")
  else
    match run_repl_shell ~env ~cwd ~cfg escape.command with
    | Error message -> prerr_plain_line (error_prefix ^ message)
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

let repl ~model_hint ~env ~cwd ~(opts : opts) ~selection ~credentials =
  let cfg = Config.load () in
  let style = Style.for_interactive cfg in
  let state = { selection; credentials; pending_context = [] } in
  let resolved =
    match
      Client.with_daemon ~new_daemon:opts.new_daemon ~auto_spawn:(not opts.no_daemon) ~env ~cwd
        (fun conn _ ->
          resolve_selection ~model_hint ~env conn ~cwd ~selection
            ~sandbox:(sandbox_of_opts opts) ~no_network:(no_network_of_opts opts)
            ~no_compact:(no_compact_of_opts opts) ~resume:true ~credentials)
    with
    | Error message -> Error message
    | Ok result -> result
  in
  match resolved with
  | Error message ->
      prerr_plain_line (error_prefix ^ message);
      1
  | Ok resolved ->
      if opts.verbose then print_selection resolved;
      (match Jsonu.get_string "model" resolved with
      | Some model when model <> "" ->
          state.selection <- { state.selection with model = Some model }
      | _ -> ());
      Sys.catch_break true;
      let auto_spawn = not opts.no_daemon in
      (match
         attach_repl_runs ~env ~cwd ~state ~style ~verbose:opts.verbose
           ~new_daemon:opts.new_daemon ~auto_spawn
           ~session_id:(Jsonu.get_string "session_id" resolved)
       with
      | `Detached -> 0
      | `Done ->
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
                  | None -> (
                      match
                        run_repl_prompt ~env ~cwd ~new_daemon:opts.new_daemon ~auto_spawn ~state
                          ~style ~verbose:opts.verbose ~no_sandbox:opts.no_sandbox
                          ~no_network:opts.no_network ~no_compact:opts.no_compact ~text:trimmed
                      with
                      | `Detached -> 0
                      | `Done -> loop ())
          in
          loop ())

(* ---- Daemon management commands ---- *)

let print_run_summary ?label (run : Jsonu.t) =
  let state =
    match label with
    | Some label -> label
    | None -> Option.value (Jsonu.get_string "state" run) ~default:"?"
  in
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
       position)

let list_command ~(opts : opts) rest =
  match rest with
  | [] ->
      let daemons = Registry.list () in
      if opts.json then
        List.iter (fun (d : Registry.daemon) -> print_record ~mode:Json (Registry.to_json d)) daemons
      else if List.is_empty daemons then print_endline "no daemons running"
      else
        List.iter
          (fun (d : Registry.daemon) ->
            print_plain_line (Printf.sprintf "%s  pid %d" d.root d.pid))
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
          prerr_plain_line (Printf.sprintf "no daemon inhabits %s" dir);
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
                    prerr_plain_line (error_prefix ^ e);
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
                        (match Jsonu.get_int "pid" d with
                        | Some pid -> print_plain_line (Printf.sprintf "pid: %d" pid)
                        | None -> ());
                        (match Jsonu.get_string "name" d with
                        | Some name when name <> "" ->
                            print_plain_line (Printf.sprintf "name: %s" name)
                        | _ -> ())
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
                    let runs = Option.value (Jsonu.get_list "runs" result) ~default:[] in
                    print_plain_line (Printf.sprintf "runs: %d" (List.length runs));
                    List.iter print_run_summary runs;
                    0)
          with Eio.Io _ | Unix.Unix_error _ | End_of_file ->
            prerr_plain_line (Printf.sprintf "%scannot connect to agentd for %s" error_prefix dir);
            1))
  | _ ->
      prerr_endline "usage: agentctl status [DIR]";
      2

let queue_usage =
  "usage: agentctl queue [DIR]\n\
  \       agentctl queue delete ID"

(* Delete a waiting run by its non-monotonic run id. Looking the run up and removing it from
   the queue happen atomically in the daemon, so deleting an entry after earlier ones started
   or finished cannot hit a different prompt the way a queue position would. *)
let queue_delete_command ~(opts : opts) ~cwd run_id =
  Mirage_crypto_rng_unix.use_default ();
  Eio_main.run @@ fun env ->
  (match
     Client.with_daemon ~auto_spawn:false ~env ~cwd (fun conn _daemon ->
         Client.call ~env conn ~method_name:"queue_delete"
           ~params:
             (Jsonu.obj
                [
                  Jsonu.field "cwd" (`String cwd);
                  Jsonu.field "run_id" (`String run_id);
                ]))
   with
  | Error e | Ok (Error e) ->
      prerr_plain_line (error_prefix ^ e);
      1
  | Ok (Ok result) ->
      let run = Option.value (Jsonu.get_obj "run" result) ~default:result in
      if opts.json then print_record ~mode:Json run
      else print_run_summary ~label:"deleted" run;
      0)

(* 'agentctl queue': list the runs the daemon inhabiting a directory knows about, so a run id
   can be found for deletion, and delete a run waiting in the queue before it starts. Never
   starts a daemon. *)
let queue_command ~(opts : opts) rest =
  let cwd = Paths.canonical (Sys.getcwd ()) in
  match rest with
  | [ "delete"; run_id ] -> queue_delete_command ~opts ~cwd run_id
  | "delete" :: _ ->
      prerr_endline queue_usage;
      2
  | [] | [ _ ] ->
      let dir = match rest with [] -> cwd | d :: _ -> Paths.canonical d in
      Mirage_crypto_rng_unix.use_default ();
      Eio_main.run @@ fun env ->
      (match
         Client.with_daemon ~auto_spawn:false ~env ~cwd:dir (fun conn _daemon ->
             Client.call ~env conn ~method_name:"runs"
               ~params:(Jsonu.obj [ Jsonu.field "cwd" (`String dir) ]))
       with
      | Error e | Ok (Error e) ->
          prerr_plain_line (error_prefix ^ e);
          1
      | Ok (Ok result) ->
          let runs = Option.value (Jsonu.get_list "runs" result) ~default:[] in
          if opts.json then
            List.iter (fun (run : Jsonu.t) -> print_record ~mode:Json run) runs
          else if List.is_empty runs then print_plain_line "no runs for this directory"
          else List.iter print_run_summary runs;
          0)
  | _ ->
      prerr_endline queue_usage;
      2

(* 'agentctl providers': list the configured providers and whether each is usable, reading the
   configuration directly and never starting a daemon. *)
let providers_command ~(opts : opts) rest =
  match rest with
  | [] ->
      let cfg = Config.load () in
      let providers = Config.all_providers cfg in
      if opts.json then
        List.iter
          (fun (def : Config.provider_def) ->
            print_record ~mode:Json
              (Jsonu.obj
                 [
                   Jsonu.field "id" (`String def.id);
                   Jsonu.field "display_name" (`String def.display_name);
                   Jsonu.field "kind" (`String (Provider.kind_name def.kind));
                   Jsonu.field "available" (`Bool (Config.available cfg def));
                   Jsonu.f_string "reason" (Config.unavailable_reason cfg def);
                   Jsonu.f_string "default_model" def.default_model;
                   Jsonu.field "internal" (`Bool def.internal);
                 ]))
          providers
      else
        List.iter
          (fun (def : Config.provider_def) ->
            let status =
              match Config.unavailable_reason cfg def with
              | None -> "available"
              | Some reason -> "unavailable: " ^ reason
            in
            let model =
              match def.default_model with Some m -> "  default model " ^ m | None -> ""
            in
            print_plain_line
              (Printf.sprintf "%s  %s  %s%s" def.id def.display_name status model))
          providers;
      0
  | _ ->
      prerr_endline "usage: agentctl providers";
      2

(* 'agentctl models [PROVIDER]': list the models a provider offers, as reported by its /models
   endpoint, so a provider/model pair can be picked without the user having to guess an id. *)
let models_command ~(opts : opts) rest =
  match rest with
  | [] | [ _ ] ->
      let cfg = Config.load () in
      let provider_id =
        match rest with
        | [ id ] -> Some id
        | _ -> (
            match Config.string_opt cfg "provider" with
            | Some id -> Some id
            | None -> Option.map (fun (d : Config.provider_def) -> d.id) (Config.autoselect cfg))
      in
      Mirage_crypto_rng_unix.use_default ();
      Eio_main.run @@ fun env ->
      let find () =
        match provider_id with
        | None -> Error "no provider selected or available; pass a provider id or set AGENTD_PROVIDER"
        | Some id -> (
            match Config.find_provider cfg id with
            | None -> Error ("unknown provider " ^ id)
            | Some def -> (
                match Config.unavailable_reason cfg def with
                | Some reason -> Error (Printf.sprintf "provider %s unavailable: %s" def.id reason)
                | None -> Ok def))
      in
      (match find () with
      | Error message ->
          prerr_plain_line (error_prefix ^ message);
          1
      | Ok def -> (
          match Provider.list_models ~env ~cfg ~def ~cancel:(Cancel.create ()) with
          | Error e ->
              prerr_plain_line (error_prefix ^ e);
              1
          | Ok ids ->
              let ids = List.sort String.compare ids in
              if opts.json then
                List.iter
                  (fun id ->
                    print_record ~mode:Json
                      (Jsonu.obj
                         [
                           Jsonu.field "provider" (`String def.id);
                           Jsonu.field "model" (`String id);
                         ]))
                  ids
              else List.iter print_plain_line ids;
              0))
  | _ ->
      prerr_endline "usage: agentctl models [PROVIDER]";
      2

(* ---- Selection and session resolution ---- *)

let argv0_hint =
  let name = String.lowercase_ascii program_name in
  match name with
  | "agentctl" -> None
  | _ -> if List.is_empty (Model_catalog.model_tokens name) then None else Some name

(* Consult the bounded run journals, not conversation contents. A stale socket
   must not hold up a prompt, and looking for hints must never start a daemon. *)
let live_models ~env ~cwd =
  let runs daemon =
    match Client.call_daemon ~env ~timeout:0.2 daemon ~method_name:"runs" with
    | None -> []
    | Some result -> Option.value (Jsonu.get_list "runs" result) ~default:[]
  in
  let priority run =
    ( Jsonu.get_string "cwd" run = Some cwd,
      Jsonu.get_bool "active" run = Some true,
      Jsonu.get_float "started" run )
  in
  Registry.list () |> Eio.Fiber.List.map runs |> List.concat
  |> List.sort (fun a b -> compare (priority b) (priority a))
  |> List.filter_map (fun run ->
         match Jsonu.get_string "provider" run, Jsonu.get_string "model" run with
         | Some provider, Some model -> Some (provider, model)
         | _ -> None)

let hinted_selection ~env ~cwd ~cfg ~(opts : opts) hint =
  let defs = Config.all_providers cfg |> List.filter (Config.available cfg) in
  let named =
    List.find_map
      (fun (d : Config.provider_def) ->
        if Model_catalog.hint_score hint d.id = 3
           || Model_catalog.hint_score hint d.display_name = 3
        then Some d.id
        else None)
      defs
  in
  let provider = match opts.provider with Some _ as id -> id | None -> named in
  let configured = Selection.of_config cfg in
  let defaults =
    List.filter_map
      (fun (d : Config.provider_def) ->
        Option.map (fun model -> (d.id, model)) d.default_model)
      defs
  in
  let defaults =
    match configured.provider, configured.model with
    | Some id, Some model -> (id, model) :: defaults
    | _ -> defaults
  in
  let consider (rank, _ as best) (id, model) =
    if (provider <> None && provider <> Some id)
       || not (List.exists (fun (d : Config.provider_def) -> d.id = id) defs)
       || not (Model_catalog.chat_candidate model) then best
    else
      let score = Model_catalog.hint_score hint model in
      let score = if named = Some id then max 1 score else score in
      if score > rank then (score, Some (id, model)) else best
  in
  let best =
    if opts.model <> None && provider <> None then None
    else List.fold_left consider (0, None) (live_models ~env ~cwd @ defaults) |> snd
  in
  let provider, preferred =
    match best with
    | Some (id, model) -> (Some id, Some model)
    | None when provider <> None && provider <> configured.provider -> (provider, Some "auto")
    | None -> (provider, configured.model)
  in
  (provider, match opts.model with Some _ as model -> model | None -> preferred)

(* A daemon started by hand can carry a selection (--provider, --model, --effort) that this
   process's environment does not. Read it from the daemon that would serve [cwd] so the local
   preflight and model choice agree with the daemon; never starts or replaces a daemon. *)
let daemon_selection ~env ~cwd ~new_daemon =
  let cwd = Paths.canonical cwd in
  let daemon = if new_daemon then Registry.find_by_root cwd else Registry.owner_of cwd in
  match daemon with
  | None -> Selection.empty
  | Some daemon -> (
      match Client.call_daemon ~env ~timeout:0.5 daemon ~method_name:"selection" with
      | None -> Selection.empty
      | Some result ->
          Selection.of_json (Option.value (Jsonu.get_obj "selection" result) ~default:(`Assoc [])))

let with_daemon_selection ~env ~cwd ~new_daemon (cfg : Config.t) : Config.t =
  let daemon = daemon_selection ~env ~cwd ~new_daemon in
  let fill key field =
    if Config.string_opt cfg key = None then field daemon else None
  in
  let fallback =
    Selection.normalize
      {
        provider = fill "provider" (fun s -> s.Selection.provider);
        model = fill "model" (fun s -> s.Selection.model);
        effort = fill "effort" (fun s -> s.Selection.effort);
      }
  in
  { Config.env = Selection.env_entries fallback @ cfg.Config.env }

let selection_from_opts ~env ~cwd ~cfg ~(opts : opts) ~resuming =
  let hint = if resuming then None else argv0_hint in
  let provider, model =
    match hint with
    | Some name -> hinted_selection ~env ~cwd ~cfg ~opts name
    | None ->
        let model = match opts.model with
          | None when not resuming -> Config.string_opt cfg "model"
          | model -> model
        in
        (opts.provider, model)
  in
  let model_hint = if opts.model = None then hint else None in
  (Selection.normalize { provider; model; effort = opts.effort }, model_hint)

(* Run prompts in the daemon. [opts.continue_session] continues the directory's newest session
   when there is one, and starts a new one otherwise; 'agentctl do' with no prompt continues it
   too, while a prompt without either starts a new session. *)
let do_main opts rest =
  Mirage_crypto_rng_unix.use_default ();
  Eio_main.run @@ fun env ->
  let cfg = Config.load () in
  let cwd = Paths.canonical (Sys.getcwd ()) in
  let cfg = with_daemon_selection ~env ~cwd ~new_daemon:opts.new_daemon cfg in
  let args_text = String.concat " " rest in
  let stdin_text =
    if Unix.isatty Unix.stdin then "" else read_all_stdin ()
  in
  let has_prompt = String.trim args_text <> "" || String.trim stdin_text <> "" in
  let has_session = Session.newest ~cwd <> None in
  let resume = opts.continue_session || ((not has_prompt) && has_session) in
  if (not has_prompt) && not has_session then begin
    prerr_endline
      (Printf.sprintf
         "%sno prompt provided; try 'agentctl do \"your prompt\"', pipe text to 'agentctl \
          do', or run 'agentctl shell'"
         error_prefix);
    2
  end
  else
    let selection, model_hint =
      selection_from_opts ~env ~cwd ~cfg ~opts ~resuming:resume
    in
    (* Preflight locally, without a daemon: a missing provider or an unusable selection must
       fail before anything spawns an idle daemon. Model inference (the /models listing) is
       left to the daemon below. *)
    let local =
      Agent.resolve_cheap ~cfg ~requested:selection ~cwd ~resume
        ~inherited_session_id:None
    in
    (match local with
    | Error e ->
        prerr_plain_line (error_prefix ^ e);
        1
    | Ok local_resolved ->
    let credentials = credentials_of_resolution ~cfg local_resolved in
    let resolved =
      match
        Client.with_daemon ~new_daemon:opts.new_daemon ~env ~cwd (fun conn _daemon ->
            resolve_selection ~model_hint ~env conn ~cwd ~selection
              ~sandbox:(sandbox_of_opts opts) ~no_network:(no_network_of_opts opts)
              ~no_compact:(no_compact_of_opts opts) ~resume ~credentials)
      with
      | Error e -> Error e
      | Ok result -> result
    in
    (match resolved with
    | Error e ->
        prerr_plain_line (error_prefix ^ e);
        1
    | Ok resolved ->
        (* Reuse the inferred model so the run does not query /models twice. *)
        let selection =
          match Jsonu.get_string "model" resolved with
          | Some model when model <> "" -> { selection with model = Some model }
          | _ -> selection
        in
        let submit prompt =
          match
            Client.with_daemon ~new_daemon:opts.new_daemon ~env ~cwd
              (fun conn daemon ->
                run_once ~resume ~env ~conn ~daemon ~cwd ~opts ~selection ~credentials
                  ~prompt)
          with
          | Ok code -> code
          | Error e ->
              prerr_plain_line (error_prefix ^ e);
              1
        in
        match (String.trim args_text, String.trim stdin_text) with
        | a, "" -> submit a
        | "", s -> submit s
        | a, s -> submit (a ^ "\n\n" ^ s)))

(* The directory the shell's own daemon inhabits when --no-daemon is given: the same root a
   normally spawned daemon would take. *)
let no_daemon_root ~cwd ~new_daemon =
  if new_daemon then cwd
  else match Prompt.git_root cwd with Some root -> root | None -> cwd

(* Run the shell against a daemon started in this process. The daemon reports readiness once
   its socket is listening and its registry entry is written; the shell then connects with
   auto-spawning disabled so no separate daemon process can appear behind its back. On exit the
   daemon is stopped and awaited before the process returns, so a normal exit releases the
   socket and registry entry, while a killed shell takes the daemon with it. *)
let shell_with_no_daemon ~env ~cwd ~(opts : opts) ~selection ~model_hint ~credentials =
  let root = no_daemon_root ~cwd ~new_daemon:opts.new_daemon in
  (* The daemon started in the shell process must be the daemon serving [cwd]; without --new
     that is the closest daemon, which may be rooted at an ancestor of [root] and would
     otherwise be shadowed. With --new, only a daemon already rooted at [cwd] itself
     conflicts. *)
  let conflict =
    if opts.new_daemon then Registry.find_by_root root else Registry.owner_of cwd
  in
  match conflict with
  | Some daemon ->
      prerr_plain_line
        (error_prefix
         ^ Printf.sprintf "a daemon already inhabits %s (pid %d); stop it with: agentctl stop %s"
             daemon.root daemon.pid daemon.root);
      1
  | None ->
      Eio.Switch.run @@ fun sw ->
      let ready, resolve_ready = Eio.Promise.create () in
      let finished, resolve_finished = Eio.Promise.create () in
      Eio.Fiber.fork ~sw (fun () ->
          let result =
            Daemon.run ~install_signals:false
              ~on_ready:(fun report -> ignore (Eio.Promise.try_resolve resolve_ready report))
              ~env ~root ~selection ()
          in
          ignore (Eio.Promise.try_resolve resolve_finished result));
      (match Eio.Promise.await ready with
      | Error message ->
          ignore (Eio.Promise.await finished);
          prerr_plain_line (error_prefix ^ message);
          1
      | Ok daemon ->
          Fun.protect
            ~finally:(fun () ->
              ignore (Client.call_daemon ~env ~timeout:1.0 daemon ~method_name:"kill");
              match Eio.Promise.await finished with
              | Ok () -> ()
              | Error message -> prerr_plain_line (error_prefix ^ message))
            (fun () -> repl ~model_hint ~env ~cwd ~opts ~selection ~credentials))

(* Interactive line-oriented REPL. *)
let shell_main opts =
  Mirage_crypto_rng_unix.use_default ();
  Eio_main.run @@ fun env ->
  let cfg = Config.load () in
  let cwd = Paths.canonical (Sys.getcwd ()) in
  let cfg = with_daemon_selection ~env ~cwd ~new_daemon:opts.new_daemon cfg in
  (* A session the shell continues fixes the selection, so a new conversation may still take
     the program-name suggestion or the configured model. *)
  let resuming = Session.newest ~cwd <> None in
  let selection, model_hint =
    selection_from_opts ~env ~cwd ~cfg ~opts ~resuming
  in
  match
    Agent.resolve_cheap ~cfg ~requested:selection ~cwd ~resume:true
      ~inherited_session_id:None
  with
  | Error e ->
      prerr_plain_line (error_prefix ^ e);
      1
  | Ok local_resolved ->
      let credentials = credentials_of_resolution ~cfg local_resolved in
      if opts.no_daemon then
        shell_with_no_daemon ~env ~cwd ~opts ~selection ~model_hint ~credentials
      else repl ~model_hint ~env ~cwd ~opts ~selection ~credentials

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
          prerr_plain_line (Printf.sprintf "no daemon inhabits %s" dir);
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
              (Printf.sprintf "%s daemon inhabiting %s"
                 (if action = "stop" then "stopped" else "killed")
                 daemon.root);
          if all_stopped then 0
          else begin
            prerr_plain_line
              (Printf.sprintf "%sdaemon inhabiting %s did not stop" error_prefix dir);
            1
          end)
  | _ ->
      prerr_endline (Printf.sprintf "usage: agentctl %s [DIR]" action);
      2

(* ---- Command line ---- *)

let subcommands =
  [
    ("do", "run one prompt to completion and exit");
    ("shell", "run the interactive line-oriented read-eval-print loop ('repl' is an alias)");
    ("list", "list running daemons");
    ("status", "show the daemon inhabiting a directory");
    ("queue", "list a directory's runs and delete a queued one");
    ("providers", "list configured providers");
    ("models", "list a provider's available models");
    ("stop", "gracefully stop a daemon and its sub-daemons");
    ("kill", "forcefully stop a daemon and its sub-daemons");
    ("version", "print the version");
  ]

(* Subcommand aliases, accepted anywhere the canonical name is. *)
let command_aliases = [ ("repl", "shell") ]

let canonical_command name =
  match List.assoc_opt name command_aliases with Some name -> name | None -> name

let allowed_options = function
  | "do" ->
      [ "json"; "verbose"; "new"; "no-sandbox"; "no-network"; "no-compact"; "continue";
        "provider"; "model"; "effort" ]
  | "shell" ->
      [ "verbose"; "new"; "no-daemon"; "no-sandbox"; "no-network"; "no-compact"; "provider";
        "model"; "effort" ]
  | "list" | "status" | "queue" | "providers" | "models" | "stop" | "kill" -> [ "json" ]
  | "version" -> []
  | _ -> []

let supplied_options (opts : opts) =
  List.filter_map
    (fun (name, given) -> if given then Some name else None)
    [
      ("--json", opts.json);
      ("--verbose", opts.verbose);
      ("--new", opts.new_daemon);
      ("--no-daemon", opts.no_daemon);
      ("--no-sandbox", opts.no_sandbox);
      ("--no-network", opts.no_network);
      ("--no-compact", opts.no_compact);
      ("--continue", opts.continue_session);
      ("--provider", opts.provider <> None);
      ("--model", opts.model <> None);
      ("--effort", opts.effort <> None);
    ]

let validate_options ~command ~(opts : opts) =
  let rejected =
    supplied_options opts
    |> List.filter (fun name ->
           let bare = String.sub name 2 (String.length name - 2) in
           not (List.mem bare (allowed_options command)))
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

let json_doc =
  "Write JSON output: with 'do', a JSONL stream of conversation and result records; with the \
   inspection subcommands, one JSON object per line."

let verbose_doc =
  "Show the provider and model on separate lines, along with other diagnostics, on standard error."

let new_doc =
  "Start a sub-agent in the current directory instead of using the closest inhabiting daemon."

let no_daemon_doc =
  "With 'shell', run the daemon in the shell process instead of spawning a separate one, so it \
   exits when the shell does."

let no_sandbox_doc =
  "Disable the filesystem sandbox for the prompts this client submits, without changing \
   the configuration of the daemon serving other clients."

let no_network_doc =
  "Deny shell commands and background tasks of the prompts this client submits network access \
   through the sandbox mechanism, without changing the configuration of the daemon serving \
   other clients. The daemon's own provider connections are unaffected."

let no_compact_doc =
  "Disable automatic compaction for the prompts this client submits, without changing \
   the configuration of the daemon serving other clients."

let continue_doc =
  "With 'do', continue the directory's newest session instead of starting a new one with the \
   prompt. When the directory has no session yet, the prompt starts one."

let provider_doc = "Select the provider for this prompt."

let model_doc =
  "Select the model (default: AGENTD_MODEL). Use 'auto' to infer one from the provider's \
   /models listing."

let effort_doc = "Select reasoning effort for this prompt."

let json_term = Arg.(value & flag & info [ "json" ] ~doc:json_doc)
let verbose_term = Arg.(value & flag & info [ "v"; "verbose" ] ~doc:verbose_doc)
let new_term = Arg.(value & flag & info [ "new" ] ~doc:new_doc)
let no_daemon_term = Arg.(value & flag & info [ "no-daemon" ] ~doc:no_daemon_doc)
let no_sandbox_term = Arg.(value & flag & info [ "no-sandbox" ] ~doc:no_sandbox_doc)
let no_network_term = Arg.(value & flag & info [ "no-network" ] ~doc:no_network_doc)
let no_compact_term = Arg.(value & flag & info [ "no-compact" ] ~doc:no_compact_doc)
let continue_term = Arg.(value & flag & info [ "c"; "continue" ] ~doc:continue_doc)

let provider_term =
  Arg.(
    value & opt (some string) None
    & info [ "p"; "provider" ] ~docv:"NAME" ~doc:provider_doc)

let model_term =
  Arg.(value & opt (some string) None & info [ "m"; "model" ] ~docv:"ID" ~doc:model_doc)

let effort_term =
  Arg.(
    value & opt (some string) None & info [ "e"; "effort" ] ~docv:"LEVEL" ~doc:effort_doc)

(* ---- Invocation name and argv rewriting ---- *)

let value_options = [ "-p"; "--provider"; "-m"; "--model"; "-e"; "--effort" ]

(* Return the requested subcommand, if the first positional argument names one, and whether
   help or version output was requested. Options that take a separate value are skipped
   together with that value. *)
let scan_argv argv =
  let n = Array.length argv in
  let rec go i subcommand wants_help =
    if i >= n || argv.(i) = "--" then (subcommand, wants_help)
    else
      match argv.(i) with
      | "-h" | "--help" -> go (i + 1) subcommand true
      | arg when List.mem arg value_options -> go (i + 2) subcommand wants_help
      | arg when String.length arg > 0 && arg.[0] = '-' -> go (i + 1) subcommand wants_help
      | arg ->
          let subcommand =
            match subcommand with Some _ -> subcommand | None -> Some arg
          in
          go (i + 1) subcommand wants_help
  in
  let subcommand, wants_help = go 1 None false in
  (Option.map canonical_command subcommand, wants_help)

(* Rewrite -h to --help so cmdliner handles it as the long option. *)
let argv_with_short_help argv =
  let rec rewrite i acc =
    if i >= Array.length argv then Array.of_list (List.rev acc)
    else if argv.(i) = "--" then
      Array.of_list
        (List.rev_append acc (Array.to_list (Array.sub argv i (Array.length argv - i))))
    else
      let arg = if argv.(i) = "-h" then "--help" else argv.(i) in
      rewrite (i + 1) (arg :: acc)
  in
  rewrite 0 []

let asks_for_help_or_version argv =
  let rec scan i =
    if i >= Array.length argv then false
    else
      match argv.(i) with
      | "--" -> false
      | "-h" | "--help" | "--version" -> true
      | _ -> scan (i + 1)
  in
  scan 1

let print_command_help command =
  let description =
    match List.assoc_opt command subcommands with Some description -> description | None -> ""
  in
  print_plain_line (Printf.sprintf "agentctl %s - %s" command description);
  print_plain_line "";
  let synopsis =
    match command with
    | "do" -> "agentctl do [OPTIONS] [PROMPT...]"
    | "shell" -> "agentctl shell [OPTIONS]"
    | "status" | "stop" | "kill" ->
        Printf.sprintf "agentctl %s [OPTIONS] [DIR]" command
    | "queue" -> "agentctl queue [OPTIONS] [DIR] | agentctl queue delete [OPTIONS] ID"
    | "providers" -> "agentctl providers [OPTIONS]"
    | "models" -> "agentctl models [OPTIONS] [PROVIDER]"
    | "list" -> "agentctl list [OPTIONS]"
    | "version" -> "agentctl version"
    | _ -> Printf.sprintf "agentctl %s" command
  in
  print_plain_line ("Usage: " ^ synopsis);
  let option_docs =
    [
      ("json", "--json", json_doc);
      ("verbose", "-v, --verbose", verbose_doc);
      ("new", "--new", new_doc);
      ("no-daemon", "--no-daemon", no_daemon_doc);
      ("no-sandbox", "--no-sandbox", no_sandbox_doc);
      ("no-network", "--no-network", no_network_doc);
      ("no-compact", "--no-compact", no_compact_doc);
      ("continue", "-c, --continue", continue_doc);
      ("provider", "-p, --provider=NAME", provider_doc);
      ("model", "-m, --model=ID", model_doc);
      ("effort", "-e, --effort=LEVEL", effort_doc);
    ]
  in
  let applicable =
    List.filter (fun (key, _, _) -> List.mem key (allowed_options command)) option_docs
  in
  if applicable <> [] then begin
    print_plain_line "";
    print_plain_line "Options:";
    List.iter
      (fun (_, label, doc) ->
        print_plain_line (Printf.sprintf "  %-22s %s" label doc))
      applicable
  end

let unknown_command name =
  prerr_endline
    (Printf.sprintf "agentctl: unknown command: %s (try 'agentctl --help')" name)

let print_top_help = ref (fun () -> ())

let version_command rest =
  match rest with
  | [] ->
      print_plain_line Version.version;
      0
  | _ ->
      prerr_endline "usage: agentctl version";
      2

let run (opts : opts) =
  match opts.prompt_args with
  | [] ->
      !print_top_help ();
      0
  | subcommand :: rest ->
      let subcommand = canonical_command subcommand in
      if not (List.mem_assoc subcommand subcommands) then begin
        unknown_command subcommand;
        2
      end
      else
        match validate_options ~command:subcommand ~opts with
        | Error code -> code
        | Ok () -> (
            match subcommand with
            | "do" -> do_main opts rest
            | "shell" when List.is_empty rest -> shell_main opts
            | "shell" ->
                prerr_endline "agentctl: shell takes no arguments";
                2
            | "list" -> list_command ~opts rest
            | "status" -> status_command ~opts rest
            | "queue" -> queue_command ~opts rest
            | "providers" -> providers_command ~opts rest
            | "models" -> models_command ~opts rest
            | "stop" -> tree_stop_command ~opts ~action:"stop" rest
            | "kill" -> tree_stop_command ~opts ~action:"kill" rest
            | "version" -> version_command rest
            | other ->
                unknown_command other;
                2)

(* rlwrap gives the plain line reader arrow-key editing and a persistent history. The child
   sees [rlwrap_marker] and keeps its plain reader instead of wrapping itself again. *)
let rlwrap_marker = "AGENTD_SHELL_RLWRAP"

(* History belongs with the other per-user state, not in the home directory. rlwrap cannot
   create the parent directory itself, so only pass a path whose directory exists. *)
let rlwrap_history () =
  let path = Filename.concat (Paths.state_dir ()) "shell_history" in
  try
    Paths.mkdir_p (Filename.dirname path);
    Some path
  with _ -> None

(* A dumb or absent TERM cannot drive readline, and redirected standard output or error must
   keep receiving the transcript rather than being reopened on the terminal by rlwrap. *)
let rlwrap_terminal_ok () =
  match Sys.getenv_opt "TERM" with
  | None | Some "" | Some "dumb" -> false
  | Some _ -> Unix.isatty Unix.stdin && Unix.isatty Unix.stdout && Unix.isatty Unix.stderr

let wants_shell () =
  match fst (scan_argv Sys.argv) with Some "shell" -> true | _ -> false

let reexec_under_rlwrap () =
  if
    wants_shell () && Sys.getenv_opt rlwrap_marker = None && rlwrap_terminal_ok ()
    && not (asks_for_help_or_version Sys.argv)
  then
    match Paths.which "rlwrap" with
    | None -> ()
    | Some rlwrap ->
        (* Keep the invocation name: it may carry a model hint. *)
        let self = Sys.argv.(0) in
        let extra = Array.to_list (Array.sub Sys.argv 1 (Array.length Sys.argv - 1)) in
        let history =
          match rlwrap_history () with
          | Some path -> [ "-H"; path ]
          | None -> []
        in
        let env = Array.append (Unix.environment ()) [| rlwrap_marker ^ "=1" |] in
        let argv = Array.of_list ((rlwrap :: history) @ (self :: extra)) in
        (try Unix.execve rlwrap argv env with Unix.Unix_error _ -> ())

let make_opts json verbose new_daemon no_daemon no_sandbox no_network no_compact continue_session
    provider model effort prompt_args =
  {
    json;
    verbose;
    new_daemon;
    no_daemon;
    no_sandbox;
    no_network;
    no_compact;
    continue_session;
    provider;
    model;
    effort;
    prompt_args;
  }

let prompt_args_term =
  let doc =
    "A subcommand (do, shell, list, status, queue, providers, models, stop, kill, or version; \
     'repl' is an alias for 'shell') followed by its arguments. 'do' takes the prompt text as \
     its arguments (or on standard input); with no subcommand, agentctl shows the manual. Use \
     'agentctl --help' for the manual and 'agentctl SUBCOMMAND --help' for a subcommand's \
     short help."
  in
  Arg.(value & pos_all string [] & info [] ~docv:"COMMAND" ~doc)

let cmd =
  let info =
    Cmd.info "agentctl" ~version:Version.version
      ~doc:"administer agentd daemons and run prompts"
      ~man:
        [
          `S Manpage.s_description;
          `P
            "Runs prompts (one-shot with 'do', continuing the directory's newest session with \
             '--continue', and interactively with 'shell') and administers the closest agentd \
             daemon. \
             'agentctl list' and 'agentctl status [DIR]' inspect daemons, and \
             'agentctl queue [DIR]' lists a directory's runs so a waiting one can be \
             deleted with 'agentctl queue delete ID'. \
             'agentctl providers' and 'models' inspect configuration. 'agentctl stop' and \
             'kill' shut down a daemon tree.";
          `S Manpage.s_see_also;
          `P "agentd(1)";
          `P "The project's website is at https://phikal.github.io/agentd/.";
        ]
  in
  let opts_term =
    Term.(
      const make_opts $ json_term $ verbose_term $ new_term $ no_daemon_term
      $ no_sandbox_term $ no_network_term $ no_compact_term $ continue_term $ provider_term
      $ model_term $ effort_term $ prompt_args_term)
  in
  let protect f = try f () with Sys_error message when message = "Broken pipe" -> 0 in
  let term = Term.(const (fun opts -> protect (fun () -> run opts)) $ opts_term) in
  Cmd.v info term

(* The manual page that 'man agentctl' shows replaces the generated top-level summary; the
   summary remains the fallback when no man renderer is installed. *)
let () =
  print_top_help :=
    fun () ->
      if not (Man_page.show "agentctl") then
        ignore (Cmd.eval' ~argv:[| "agentctl"; "--help" |] cmd)

let () =
  Child.handle_helper_mode ();
  reexec_under_rlwrap ();
  (* Without a subcommand there is no short help, so '-h' and '--help' show the manual.
     After a subcommand, they show that subcommand's short help. *)
  (match scan_argv Sys.argv with
  | None, true ->
      !print_top_help ();
      exit 0
  | Some name, true when List.mem_assoc name subcommands ->
      print_command_help name;
      exit 0
  | _ -> ());
  let code = Cmd.eval' ~argv:(argv_with_short_help Sys.argv) cmd in
  exit (if code = Cmd.Exit.cli_error then 2 else code)
