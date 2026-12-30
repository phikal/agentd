(* SPDX-License-Identifier: AGPL-3.0-or-later *)

open Agentd_lib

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
  in_process : bool;
  no_sandbox : bool;
  resume : string option;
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

let prompt_params ~cwd ~prompt ~run_id ~selection ~sandbox ~resume_id ~credentials =
  Jsonu.obj
    ([
       Jsonu.field "cwd" (`String cwd);
       Jsonu.field "prompt" (`String prompt);
       Jsonu.field "run_id" (`String run_id);
     ]
    @ selection_fields selection
    @ sandbox_fields sandbox
    @ credential_fields credentials
    @ match resume_id with Some id -> [ Jsonu.field "resume_id" (`String id) ] | None -> [])

(* Ask the daemon to resolve the provider and model for [selection], including model inference,
   so one-shot runs and the REPL can fail before taking a prompt. *)
let resolve_selection ~model_hint ~env conn ~cwd ~selection ~sandbox ~resume_id ~credentials =
  let params =
    Jsonu.obj
      ([ Jsonu.field "cwd" (`String cwd); Jsonu.f_string "model_hint" model_hint ]
      @ selection_fields selection
      @ sandbox_fields sandbox
      @ credential_fields credentials
      @ match resume_id with Some id -> [ Jsonu.field "resume_id" (`String id) ] | None -> [])
  in
  Client.call ~env conn ~method_name:"resolve" ~params

(* --json turns stdout into a live JSONL stream framed by two records: this leading
   type=session record (session header fields without timestamp; id omitted when recording is
   disabled), the records the run appends as they are written, and the closing type=result
   record below with outcome (complete, error, interrupted, or max_turns), text, error, turns,
   elapsed_ms, context_tokens, cost, session_id (omitted when recording is disabled), provider,
   model, served_model (when it differs from the requested model), and run_id (usable with
   'agentctl attach ID'). Errors and warnings stay on stderr in both modes. *)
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
      Jsonu.f_string "provider" (Jsonu.get_string "provider" result);
      Jsonu.f_string "model" (Jsonu.get_string "model" result);
      Jsonu.f_string "served_model" (Jsonu.get_string "served_model" result);
      Jsonu.field "run_id" (`String run_id);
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
let report_run_result ~mode ~verbose ~streamed ~was_interrupted ~run_id (result : Jsonu.t) =
  let outcome = Option.value (Jsonu.get_string "outcome" result) ~default:"error" in
  if verbose then
    Option.iter
      (fun model -> prerr_plain_line ("served model: " ^ model))
      (Jsonu.get_string "served_model" result);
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
          prerr_endline (error_prefix ^ "interrupted");
          130
      | "max_turns" ->
          prerr_endline (error_prefix ^ "stopped (max_turns)");
          1
      | _ ->
          prerr_plain_line
            (error_prefix
            ^ Option.value (Jsonu.get_string "error" result) ~default:"run failed");
          1
    in
    if verbose then begin
      print_stats result;
      (match Jsonu.get_string "session_id" result with
      | Some _ -> prerr_plain_line "resume with: agentctl do --resume=latest"
      | None -> ());
      prerr_plain_line "re-attach with: agentctl attach"
    end;
    if was_interrupted && exit_code = 0 then 130 else exit_code
  end

(* ---- One-shot run ---- *)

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
        | Some record -> print_record ~mode record
        | None -> ())
    | Some "retry" -> print_record ~mode (typed_record "retry" event)
    | Some "queued" -> print_record ~mode (typed_record "queued" event)
    | _ -> ());
    true
  end

let run_once ~session ~env ~conn ~daemon ~cwd ~opts ~selection ~credentials ~prompt =
  let mode = output_mode opts in
  let run_id = Ids.uuid () in
  let params =
    prompt_params ~cwd ~prompt ~run_id ~selection ~sandbox:(sandbox_of_opts opts)
      ~resume_id:!session ~credentials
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
  let result, was_interrupted =
    Client.with_cancel_signal ~env ~socket:daemon.Registry.socket ~run_id (fun () ->
        Client.follow_run ~auto_spawn:true ~env ~cwd ~run_id ~on_event
          ~first:(fun ~on_event ->
            Client.stream conn ~method_name:"prompt" ~params ~on_event))
  in
  flush_line ();
  match result with
  | Error message ->
      prerr_plain_line (error_prefix ^ message);
      1
  | Ok result ->
      session := Jsonu.get_string "session_id" result;
      report_run_result ~mode ~verbose:opts.verbose ~streamed:(mode = Plain) ~was_interrupted
        ~run_id result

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
              | None ->
                  Error
                    "no active run for this directory; use 'agentctl queue [DIR]' to find a run \
                     id for 'agentctl attach ID'")))

let run_attach ~env ~conn ~daemon ~cwd ~attach ~(opts : opts) =
  match resolve_attach_run ~env conn ~cwd attach with
  | Error message ->
      prerr_plain_line (error_prefix ^ message);
      1
  | Ok run ->
      let run_id = Option.value (Jsonu.get_string "run_id" run) ~default:"" in
      (* Replay the whole journal, including the session header, so attaching to a run that has
         already produced output does not silently skip it. *)
      let after = 0 in
      let mode = output_mode opts in
      let render, finish = stream_renderer ~verbose:opts.verbose () in
      let on_event event =
        if not (emit_event_record ~mode ~cwd event) then
          match Jsonu.get_string "kind" event with
          | Some "started" -> print_selection event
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
      if mode = Plain then ignore (finish ());
      match result with
      | Error message ->
          prerr_plain_line (error_prefix ^ message);
          1
      | Ok result ->
          report_run_result ~mode ~verbose:opts.verbose ~streamed:true ~was_interrupted ~run_id
            result

(* ---- Interactive REPL ---- *)

type repl_state = {
  mutable session_id : string option;
  mutable selection : Selection.t;
  credentials : credentials;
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

let run_repl_prompt ~env ~conn ~daemon ~cwd ~(state : repl_state) ~style ~verbose ~auto_spawn
    ~no_sandbox ~text =
  let prompt = Repl.with_context ~prompt:text state.pending_context in
  state.pending_context <- [];
  let run_id = Ids.uuid () in
  let sandbox = if no_sandbox then Some "off" else None in
  let params =
    prompt_params ~cwd ~prompt ~run_id ~selection:state.selection ~sandbox
      ~resume_id:state.session_id ~credentials:state.credentials
  in
  let on_event, flush_line = stream_renderer ~style ~verbose () in
  let result, _ =
    Client.with_cancel_signal ~env ~socket:daemon.Registry.socket ~run_id (fun () ->
        Client.follow_run ~auto_spawn ~env ~cwd ~run_id ~on_event
          ~first:(fun ~on_event ->
            Client.stream conn ~method_name:"prompt" ~params ~on_event))
  in
  match result with
  | Error message ->
      ignore (flush_line ());
      prerr_plain_line (error_prefix ^ message)
  | Ok result ->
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
               ("error: " ^ Option.value (Jsonu.get_string "error" result) ~default:"run failed"))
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

let repl ~model_hint ~env ~conn ~daemon ~cwd ~(opts : opts) ~selection ~credentials =
  let cfg = Config.load () in
  let style = Style.for_interactive cfg in
  let state =
    {
      session_id = None;
      selection;
      credentials;
      pending_context = [];
    }
  in
  match
    resolve_selection ~model_hint ~env conn ~cwd ~selection ~sandbox:(sandbox_of_opts opts)
      ~resume_id:opts.resume ~credentials
  with
  | Error message ->
      prerr_plain_line (error_prefix ^ message);
      1
  | Ok resolved ->
      if opts.verbose then print_selection resolved;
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
                    ~auto_spawn:(not opts.in_process) ~no_sandbox:opts.no_sandbox ~text:trimmed;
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
            prerr_plain_line (Printf.sprintf "%scannot connect to agentd for %s" error_prefix dir);
            1))
  | _ ->
      prerr_endline "usage: agentctl status [DIR]";
      2

(* Request parameters for editing a waiting run; omitted fields leave that part unchanged. *)
let run_update_params ~cwd ~run_id ~prompt ~position ~held =
  Jsonu.obj
    ([ Jsonu.field "cwd" (`String cwd); Jsonu.field "run_id" (`String run_id) ]
    @ (match prompt with Some text -> [ Jsonu.field "prompt" (`String text) ] | None -> [])
    @ (match position with
      | Some position -> [ Jsonu.field "position" (`Int position) ]
      | None -> [])
    @ match held with Some held -> [ Jsonu.field "held" (`Bool held) ] | None -> [])

let print_run_summary (run : Jsonu.t) =
  let state = Option.value (Jsonu.get_string "state" run) ~default:"?" in
  let position =
    match Jsonu.get_int "queue_position" run with
    | Some position when state = "queued" -> Printf.sprintf "  q%d" position
    | _ -> ""
  in
  let held = if Jsonu.get_bool "held" run = Some true then "  held" else "" in
  print_plain_line
    (Printf.sprintf "%s  %s  %s/%s  session %s%s%s"
       (Option.value (Jsonu.get_string "run_id" run) ~default:"?")
       state
       (Option.value (Jsonu.get_string "provider" run) ~default:"?")
       (Option.value (Jsonu.get_string "model" run) ~default:"?")
       (Option.value (Jsonu.get_string "session_id" run) ~default:"(none)")
       position held)

let run_update_command ~(opts : opts) ~cwd ~run_id ~prompt ~position ~held =
  Mirage_crypto_rng_unix.use_default ();
  Eio_main.run @@ fun env ->
  match
    Client.with_daemon ~auto_spawn:false ~env ~cwd (fun conn _daemon ->
        Client.call ~env conn ~method_name:"run_update"
          ~params:(run_update_params ~cwd ~run_id ~prompt ~position ~held))
  with
  | Error e | Ok (Error e) ->
      prerr_plain_line (error_prefix ^ e);
      1
  | Ok (Ok result) ->
      let summary = Option.value (Jsonu.get_obj "run" result) ~default:result in
      if opts.json then print_record ~mode:Json summary else print_run_summary summary;
      0

let queue_usage =
  "usage: agentctl queue [DIR]\n\
  \       agentctl queue hold ID\n\
  \       agentctl queue release ID\n\
  \       agentctl queue move ID POSITION\n\
  \       agentctl queue edit ID [PROMPT...]"

(* 'agentctl queue': list the runs the daemon inhabiting a directory knows about, so a run id
   can be found later for 'agentctl attach', and change a waiting run before it starts: replace
   its prompt, move it to another queue position, or hold and release it. Never starts a
   daemon. *)
let runs_command ~(opts : opts) rest =
  let cwd = Paths.canonical (Sys.getcwd ()) in
  match rest with
  | "hold" :: [ run_id ] ->
      run_update_command ~opts ~cwd ~run_id ~prompt:None ~position:None ~held:(Some true)
  | "release" :: [ run_id ] ->
      run_update_command ~opts ~cwd ~run_id ~prompt:None ~position:None ~held:(Some false)
  | "move" :: [ run_id; position ] -> (
      match int_of_string_opt position with
      | Some position when position >= 1 ->
          run_update_command ~opts ~cwd ~run_id ~prompt:None ~position:(Some position)
            ~held:None
      | _ ->
          prerr_endline queue_usage;
          2)
  | "edit" :: run_id :: prompt_args ->
      let prompt =
        if prompt_args = [] then read_all_stdin () else String.concat " " prompt_args
      in
      run_update_command ~opts ~cwd ~run_id ~prompt:(Some prompt) ~position:None ~held:None
  | [] | [ _ ] ->
      let dir = match rest with [] -> cwd | d :: _ -> Paths.canonical d in
      Mirage_crypto_rng_unix.use_default ();
      Eio_main.run @@ fun env ->
      (match
         Client.with_daemon ~auto_spawn:false ~env ~cwd:dir (fun conn _daemon ->
             runs_for_cwd ~env conn ~cwd:dir)
       with
      | Error e ->
          prerr_plain_line (error_prefix ^ e);
          1
      | Ok (Error e) ->
          prerr_plain_line (error_prefix ^ e);
          1
      | Ok (Ok runs) ->
          if opts.json then List.iter (fun (run : Jsonu.t) -> print_record ~mode:Json run) runs
          else if runs = [] then print_endline "no runs for this directory"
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
  | _ -> if Model_catalog.model_tokens name = [] then None else Some name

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
      match Client.call_daemon ~env ~timeout:0.5 daemon ~method_name:"config" with
      | None -> Selection.empty
      | Some result ->
          let settings = Option.value (Jsonu.get_list "settings" result) ~default:[] in
          let value key =
            List.find_map
              (fun entry ->
                if Jsonu.get_string "key" entry = Some key then Jsonu.get_string "value" entry
                else None)
              settings
          in
          Selection.normalize
            { provider = value "provider"; model = value "model"; effort = value "effort" })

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

(* Run prompts in the daemon. *)
let do_main opts rest =
  Mirage_crypto_rng_unix.use_default ();
  Eio_main.run @@ fun env ->
  let cfg = Config.load () in
  let cwd = Paths.canonical (Sys.getcwd ()) in
  let cfg = with_daemon_selection ~env ~cwd ~new_daemon:opts.new_daemon cfg in
  let args_text = String.concat " " rest in
  let resume_opt = normalize_resume_id opts.resume in
  let resuming = resume_opt <> None in
  let stdin_text =
    if Unix.isatty Unix.stdin then "" else read_all_stdin ()
  in
  let implicit_resume =
    if String.trim args_text = "" && String.trim stdin_text = "" && not resuming then
      Option.map (fun (loaded : Session.loaded) -> loaded.header.id) (Session.newest ~cwd)
    else None
  in
  if implicit_resume = None && String.trim args_text = "" && String.trim stdin_text = "" && not resuming then begin
    prerr_endline
      (Printf.sprintf
         "%sno prompt provided; try 'agentctl do \"your prompt\"', pipe text to 'agentctl \
          do', or run 'agentctl shell'"
         error_prefix);
    2
  end
  else
    match resolved_resume_id ~cwd ~resume_id:resume_opt with
    | Error e ->
        prerr_plain_line (error_prefix ^ e);
        1
    | Ok resume_opt ->
    let resume_id =
      match (resume_opt, implicit_resume) with
      | Some id, _ -> Some id
      | None, id -> id
    in
    let selection, model_hint =
      selection_from_opts ~env ~cwd ~cfg ~opts ~resuming:(resume_id <> None)
    in
    (* Preflight locally, without a daemon: a missing provider or an unusable selection must
       fail before anything spawns an idle daemon. Model inference (the /models listing) is
       left to the daemon below. *)
    let local =
      Agent.resolve_cheap ~cfg ~requested:selection ~cwd ~resume_id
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
              ~sandbox:(sandbox_of_opts opts) ~resume_id ~credentials)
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
        let session = ref resume_id in
        let submit prompt =
          match
            Client.with_daemon ~new_daemon:opts.new_daemon ~env ~cwd
              (fun conn daemon ->
                run_once ~session ~env ~conn ~daemon ~cwd ~opts ~selection ~credentials
                  ~prompt)
          with
          | Ok code -> code
          | Error e ->
              prerr_plain_line (error_prefix ^ e);
              1
        in
        match (String.trim args_text, String.trim stdin_text) with
        | "", "" when not resuming && implicit_resume = None ->
            prerr_endline
              (Printf.sprintf
                 "%sno prompt provided; try 'agentctl do \"your prompt\"', pipe text to \
                  'agentctl do', or run 'agentctl shell'"
                 error_prefix);
            2
        | a, "" -> submit a
        | "", s -> submit s
        | a, s -> submit (a ^ "\n\n" ^ s)))

(* The directory an in-process daemon inhabits when the shell starts it: the same root a
   normally spawned daemon would take. *)
let in_process_root ~cwd ~new_daemon =
  if new_daemon then cwd
  else match Prompt.git_root cwd with Some root -> root | None -> cwd

(* Run the shell against a daemon started in this process. The daemon reports readiness once
   its socket is listening and its registry entry is written; the shell then connects with
   auto-spawning disabled so no separate daemon process can appear behind its back. On exit the
   daemon is stopped and awaited before the process returns, so a normal exit releases the
   socket and registry entry, while a killed shell takes the daemon with it. *)
let shell_with_in_process_daemon ~env ~cwd ~(opts : opts) ~selection ~model_hint ~credentials =
  let root = in_process_root ~cwd ~new_daemon:opts.new_daemon in
  (* The in-process daemon must be the daemon serving [cwd]. A daemon already inhabiting [root]
     or a more specific directory between [root] and [cwd] would either conflict with it or
     take precedence over it, so report that daemon instead of starting a hidden one. *)
  let conflict =
    match Registry.owner_of cwd with
    | Some daemon when Paths.is_subpath ~root daemon.Registry.root -> Some daemon
    | _ -> None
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
            (fun () ->
              match
                Client.with_daemon ~new_daemon:opts.new_daemon ~auto_spawn:false ~env ~cwd
                  (fun conn daemon ->
                    repl ~model_hint ~env ~conn ~daemon ~cwd ~opts ~selection ~credentials)
              with
              | Ok code -> code
              | Error e ->
                  prerr_plain_line (error_prefix ^ e);
                  1))

(* Interactive line-oriented REPL. *)
let shell_main opts =
  Mirage_crypto_rng_unix.use_default ();
  Eio_main.run @@ fun env ->
  let cfg = Config.load () in
  let cwd = Paths.canonical (Sys.getcwd ()) in
  let cfg = with_daemon_selection ~env ~cwd ~new_daemon:opts.new_daemon cfg in
  let selection, model_hint =
    selection_from_opts ~env ~cwd ~cfg ~opts ~resuming:(opts.resume <> None)
  in
  let resume_opt = normalize_resume_id opts.resume in
  match resolved_resume_id ~cwd ~resume_id:resume_opt with
  | Error e ->
      prerr_plain_line (error_prefix ^ e);
      1
  | Ok resume_id -> (
      let opts = { opts with resume = resume_id } in
      match
        Agent.resolve_cheap ~cfg ~requested:selection ~cwd ~resume_id
          ~inherited_session_id:None
      with
      | Error e ->
          prerr_plain_line (error_prefix ^ e);
          1
      | Ok local_resolved ->
          let credentials = credentials_of_resolution ~cfg local_resolved in
          if opts.in_process then
            shell_with_in_process_daemon ~env ~cwd ~opts ~selection ~model_hint ~credentials
          else
            (match
               Client.with_daemon ~new_daemon:opts.new_daemon ~env ~cwd (fun conn daemon ->
                   repl ~model_hint ~env ~conn ~daemon ~cwd ~opts ~selection ~credentials)
             with
            | Ok code -> code
            | Error e ->
                prerr_plain_line (error_prefix ^ e);
                1))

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
            prerr_plain_line (error_prefix ^ e);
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
