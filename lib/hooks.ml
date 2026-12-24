(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Git-style executable hooks. Hooks live in ~/.config/agentd/hooks/<name> and in
   .agentd/hooks/<name> directories from the git root down to the session directory. A hook is
   any executable regular file (a non-executable file with the hook name is ignored); it receives
   a JSON payload on stdin, event details in environment variables and arguments, and runs with
   the session directory as its working directory. Global hooks run first, then project hooks
   from broadest to narrowest.

   Events: before-prompt (before a prompt enters the model loop), after-prompt (after a run
   finishes with complete, error, interrupted, or max_turns), before-tool (before a tool call
   runs), and after-tool (after a successful tool call). before-prompt and before-tool hooks
   abort or block when they exit nonzero or time out, and stop at the first failing hook;
   after-prompt and after-tool hooks are notifications whose exit status is ignored and all run.

   Each hook gets the hook name, session id (empty when unrecorded), and session directory as
   argv[1], argv[2], and argv[3], and one line of JSON on stdin carrying hook, cwd, session_id,
   provider, model, effort, and preset plus event fields: prompt and resumed for before-prompt;
   outcome, text, error, turns, elapsed_ms, cost, usage, and context_tokens for after-prompt;
   tool (call_id, tool_name, parsed arguments) for tool hooks, plus output for after-tool. The
   environment also carries AGENTD_HOOK, AGENTD_CWD, AGENTD_SESSION_ID, AGENTD_PROVIDER,
   AGENTD_MODEL, AGENTD_EFFORT, AGENTD_PRESET, AGENTD_OUTCOME (after-prompt), and AGENTD_TOOL
   (tool hooks); the daemon's environment is inherited otherwise. Each hook gets hooks.timeout
   (default 30 seconds) and has its process group killed on timeout. [no_hooks] disables all
   hooks. *)

type context = {
  env : Eio_unix.Stdenv.base;
  sw : Eio.Switch.t;
  cfg : Config.t;
  cwd : string;
  session_id : string option;
  provider : string option;
  model : string option;
  effort : string option;
  preset : string option;
}

type run_result = {
  ran : bool;
  ok : bool;
  failure : string option;
}

let max_capture = 64 * 1024

let truncate s =
  if String.length s <= max_capture then s
  else String.sub s 0 max_capture ^ "\n[truncated]"

let executable_file path =
  match (try Some (Unix.stat path) with Unix.Unix_error _ -> None) with
  | Some st -> st.Unix.st_kind = Unix.S_REG && st.st_perm land 0o111 <> 0
  | None -> false

let project_hook_dirs cwd =
  let hook_dir dir = Filename.concat (Filename.concat dir ".agentd") "hooks" in
  match Prompt.git_root cwd with
  | Some root ->
      let rec ancestors dir acc =
        if dir = root then dir :: acc else ancestors (Filename.dirname dir) (dir :: acc)
      in
      List.map hook_dir (ancestors cwd [])
  | None -> [ hook_dir cwd ]

let hook_dirs cwd =
  let global = Filename.concat (Paths.config_dir ()) "hooks" in
  global :: project_hook_dirs cwd

let find_hooks cwd hook_name =
  hook_dirs cwd
  |> List.map (fun dir -> Filename.concat dir hook_name)
  |> List.filter executable_file

let base_env ctx hook_name extra_env =
  [
    ("AGENTD_HOOK", hook_name);
    ("AGENTD_CWD", ctx.cwd);
    ("AGENTD_SESSION_ID", Option.value ctx.session_id ~default:"");
    ("AGENTD_PROVIDER", Option.value ctx.provider ~default:"");
    ("AGENTD_MODEL", Option.value ctx.model ~default:"");
    ("AGENTD_EFFORT", Option.value ctx.effort ~default:"");
    ("AGENTD_PRESET", Option.value ctx.preset ~default:"");
  ]
  @ extra_env

let merged_env overrides =
  let overridden = List.map fst overrides in
  let inherited =
    Array.to_list (Unix.environment ())
    |> List.filter (fun entry ->
           match String.index_opt entry '=' with
           | Some i -> not (List.mem (String.sub entry 0 i) overridden)
           | None -> true)
  in
  Array.of_list (inherited @ List.map (fun (k, v) -> k ^ "=" ^ v) overrides)

let format_failure hook_name ~timed_out ~timeout_s ~spawn_error ~stderr status =
  match spawn_error with
  | Some message -> Some (Printf.sprintf "%s hook failed to run: %s" hook_name message)
  | None ->
      let stderr = String.trim stderr in
      if timed_out then
        Some
          (Printf.sprintf "%s hook timed out after %.1fs" hook_name timeout_s)
      else
        match status with
        | Some (`Exited 0) -> None
        | Some (`Exited n) ->
            Some
              (if stderr <> "" then Printf.sprintf "%s hook failed: %s" hook_name stderr
               else Printf.sprintf "%s hook failed with exit status %d" hook_name n)
        | Some (`Signaled s) ->
            Some
              (if stderr <> "" then Printf.sprintf "%s hook failed: %s" hook_name stderr
               else Printf.sprintf "%s hook was killed by signal %s" hook_name (Posix_signal.name s))
        | None ->
            Some
              (if stderr <> "" then Printf.sprintf "%s hook failed: %s" hook_name stderr
               else Printf.sprintf "%s hook failed" hook_name)

(* Run one hook executable with [payload] on stdin. *)
let run_one (ctx : context) ~path ~hook_name ~payload ~extra_env =
  let clock = Eio.Stdenv.clock ctx.env in
  let timeout_ms = Config.duration_ms ctx.cfg "hooks.timeout" in
  let timeout_s = max 0.05 (float_of_int timeout_ms /. 1000.) in
  let payload_text = Jsonu.to_string payload ^ "\n" in
  let out_buf = Buffer.create 1024 in
  let err_buf = Buffer.create 1024 in
  let env = merged_env (base_env ctx hook_name extra_env) in
  let args =
    [ path; hook_name; Option.value ctx.session_id ~default:""; ctx.cwd ]
  in
  let cwd_path = Eio.Path.( / ) (Eio.Stdenv.fs ctx.env) ctx.cwd in
  let mgr = Eio.Stdenv.process_mgr ctx.env in
  let timed_out = ref false in
  let exit_status = ref None in
  let spawn_error = ref None in
  (try
     Eio.Switch.run @@ fun hook_sw ->
     let stdin_r, stdin_w = Eio_unix.pipe hook_sw in
     let stdout_r, stdout_w = Eio_unix.pipe hook_sw in
     let stderr_r, stderr_w = Eio_unix.pipe hook_sw in
     let proc =
       Eio_unix.Process.spawn_unix ~sw:hook_sw mgr ~cwd:cwd_path ~pgid:0
         ~fds:
           [
             (0, Eio_unix.Resource.fd stdin_r, `Blocking);
             (1, Eio_unix.Resource.fd stdout_w, `Blocking);
             (2, Eio_unix.Resource.fd stderr_w, `Blocking);
           ]
         ~env ~executable:path args
     in
     Eio.Flow.close stdin_r;
     Eio.Flow.close stdout_w;
     Eio.Flow.close stderr_w;
     Eio.Fiber.fork ~sw:hook_sw (fun () ->
         (try Eio.Flow.copy_string payload_text stdin_w with _ -> ());
         try Eio.Flow.close stdin_w with _ -> ());
     let out_done, out_u = Eio.Promise.create () in
     Eio.Fiber.fork ~sw:hook_sw (fun () ->
         (try Eio.Flow.copy stdout_r (Eio.Flow.buffer_sink out_buf) with _ -> ());
         Eio.Promise.resolve out_u ());
     let err_done, err_u = Eio.Promise.create () in
     Eio.Fiber.fork ~sw:hook_sw (fun () ->
         (try Eio.Flow.copy stderr_r (Eio.Flow.buffer_sink err_buf) with _ -> ());
         Eio.Promise.resolve err_u ());
     let wait_done, wait_u = Eio.Promise.create () in
     Eio.Fiber.fork ~sw:hook_sw (fun () ->
         Eio.Promise.resolve wait_u (Eio.Process.await proc));
     (match
        Eio.Fiber.first
          (fun () ->
            let status = Eio.Promise.await wait_done in
            exit_status := Some status;
            `Done)
          (fun () ->
            Eio.Time.sleep clock timeout_s;
            `Timeout)
      with
     | `Done -> ()
     | `Timeout ->
         timed_out := true;
         (try Unix.kill (-(Eio.Process.pid proc)) Sys.sigkill
          with Unix.Unix_error _ -> (try Eio.Process.signal proc Sys.sigkill with _ -> ())));
     (try
        Eio.Fiber.first
          (fun () ->
            Eio.Promise.await out_done;
            Eio.Promise.await err_done)
          (fun () -> Eio.Time.sleep clock 0.2)
      with _ -> ());
     (try Eio.Flow.close stdout_r with _ -> ());
     (try Eio.Flow.close stderr_r with _ -> ())
   with exn -> spawn_error := Some (Printexc.to_string exn));
  let stderr = truncate (Buffer.contents err_buf) in
  let failure =
    format_failure hook_name ~timed_out:!timed_out ~timeout_s
      ~spawn_error:!spawn_error ~stderr !exit_status
  in
  let ok = failure = None in
  ignore out_buf;
  (ok, failure)

let run_hooks (ctx : context) ~hook_name ~payload ~extra_env ~stop_on_failure :
    run_result =
  if Config.bool ctx.cfg "no_hooks" then { ran = false; ok = true; failure = None }
  else
    let hooks = find_hooks ctx.cwd hook_name in
    if hooks = [] then { ran = false; ok = true; failure = None }
    else
      let rec loop failure = function
        | [] ->
            { ran = true; ok = (failure = None); failure }
        | path :: rest -> (
            let ok, message = run_one ctx ~path ~hook_name ~payload ~extra_env in
            let failure =
              match failure with
              | Some _ -> failure
              | None -> if ok then None else Some (Option.value message ~default:(hook_name ^ " hook failed"))
            in
            match (failure, stop_on_failure) with
            | Some _, true -> { ran = true; ok = false; failure }
            | _ -> loop failure rest)
      in
      loop None hooks

let base_payload ctx hook_name =
  [
    Jsonu.field "hook" (`String hook_name);
    Jsonu.field "cwd" (`String ctx.cwd);
    Jsonu.f_string "session_id" ctx.session_id;
    Jsonu.f_string "provider" ctx.provider;
    Jsonu.f_string "model" ctx.model;
    Jsonu.f_string "effort" ctx.effort;
    Jsonu.f_string "preset" ctx.preset;
  ]

let before_prompt ctx ~prompt ~resumed =
  let payload =
    Jsonu.obj
      (base_payload ctx "before-prompt"
      @ [
          Jsonu.field "prompt" (`String prompt);
          Jsonu.field "resumed" (`Bool resumed);
        ])
  in
  let result =
    run_hooks ctx ~hook_name:"before-prompt" ~payload ~extra_env:[]
      ~stop_on_failure:true
  in
  if result.ran then result.failure else None

let after_prompt ctx ~outcome ~text ~error ~turns ~elapsed_ms ~cost ~usage
    ~context_tokens =
  let payload =
    Jsonu.obj
      (base_payload ctx "after-prompt"
      @ [
          Jsonu.field "outcome" (`String outcome);
          Jsonu.f_string "text" text;
          Jsonu.f_string "error" error;
          Jsonu.field "turns" (`Int turns);
          Jsonu.field "elapsed_ms" (`Int elapsed_ms);
          Jsonu.f_float "cost" cost;
          Jsonu.field "usage" (Types.usage_to_json usage);
          Jsonu.f_int "context_tokens" context_tokens;
        ])
  in
  ignore
    (run_hooks ctx ~hook_name:"after-prompt" ~payload
       ~extra_env:[ ("AGENTD_OUTCOME", outcome) ]
       ~stop_on_failure:false)

let tool_json ~call_id ~tool_name ~arguments =
  let args_json =
    match Jsonu.parse_opt arguments with
    | Some parsed -> parsed
    | None -> `String arguments
  in
  Jsonu.obj
    [
      Jsonu.field "call_id" (`String call_id);
      Jsonu.field "tool_name" (`String tool_name);
      Jsonu.field "arguments" args_json;
    ]

let before_tool ctx ~call_id ~tool_name ~arguments =
  let payload =
    Jsonu.obj
      (base_payload ctx "before-tool"
      @ [
          Jsonu.field "tool" (tool_json ~call_id ~tool_name ~arguments);
        ])
  in
  let result =
    run_hooks ctx ~hook_name:"before-tool" ~payload
      ~extra_env:[ ("AGENTD_TOOL", tool_name) ]
      ~stop_on_failure:true
  in
  if result.ran then result.failure else None

let after_tool ctx ~call_id ~tool_name ~arguments ~output =
  let payload =
    Jsonu.obj
      (base_payload ctx "after-tool"
      @ [
          Jsonu.field "tool" (tool_json ~call_id ~tool_name ~arguments);
          Jsonu.field "output" (`String output);
        ])
  in
  ignore
    (run_hooks ctx ~hook_name:"after-tool" ~payload
       ~extra_env:[ ("AGENTD_TOOL", tool_name) ]
       ~stop_on_failure:false)
