(* SPDX-License-Identifier: GPL-3.0-or-later *)

open Agentd_lib
open Alcotest
open Helpers

(* ---- Integration tests ---- *)

type integration = {
  root : string;
  proj : string;
  home : string;
  config : string;
  state : string;
  runtime : string;
  script : string;
  agentctl : string;
  agentd : string;
}

let make_integration ?(script_text = "text hello\nusage in=3 out=2\nend-turn\n") name =
  let root = temp_dir ("agentd-int-" ^ name) in
  let proj = Filename.concat root "proj" in
  let home = Filename.concat root "home" in
  let config = Filename.concat root "config" in
  let state = Filename.concat root "state" in
  let runtime = Filename.concat root "run" in
  let script = Filename.concat root "script.txt" in
  List.iter (fun d -> Unix.mkdir d 0o755) [ proj; home; config; state; runtime ];
  write_file script script_text;
  let agentctl, agentd = find_binaries () in
  { root; proj; home; config; state; runtime; script; agentctl; agentd }

let env_of t extra =
  let base =
    if List.mem_assoc "AGENTD_MOCK_SCRIPT" extra then []
    else [ ("AGENTD_MOCK_SCRIPT", t.script) ]
  in
  integration_env ~home:t.home ~config:t.config ~state:t.state ~runtime:t.runtime
    (base @ extra)

let agentctl ?stdin_path ?closed_stdout t args extra =
  run_proc ?stdin_path ?closed_stdout ~prog:t.agentctl ~args ~env:(env_of t extra) ~cwd:t.proj ()

let agentd_do ?stdin_path ?closed_stdout t args extra =
  agentctl ?stdin_path ?closed_stdout t ("do" :: args) extra

let agentd_shell ?stdin_path ?closed_stdout t args extra =
  agentctl ?stdin_path ?closed_stdout t ("shell" :: args) extra

(* Run 'agentctl do --continue', continuing the directory's newest session. *)
let agent_continue ?stdin_path ?closed_stdout t args extra =
  agentctl ?stdin_path ?closed_stdout t ("do" :: "--continue" :: args) extra

let stop_daemons t =
  ignore (agentctl t [ "stop"; t.proj ] []);
  ()

let with_integration ?script_text name f =
  let t = make_integration ?script_text name in
  Fun.protect
    ~finally:(fun () ->
      stop_daemons t;
      rm_rf t.root)
    (fun () -> f t)

let alias t name binary =
  let path = Filename.concat t.root name in
  Unix.symlink binary path;
  path

let count_substring ~sub text =
  let length = String.length sub in
  if length = 0 then 0
  else
    let rec count at n =
      if at + length > String.length text then n
      else if String.sub text at length = sub then count (at + length) (n + 1)
      else count (at + 1) n
    in
    count 0 0

let wait_for_file path timeout =
  let deadline = Unix.gettimeofday () +. timeout in
  let rec go () =
    if Sys.file_exists path then true
    else if Unix.gettimeofday () > deadline then false
    else begin
      Unix.sleepf 0.02;
      go ()
    end
  in
  go ()

let test_e2e_model_alias () =
  with_integration ~script_text:"text hello\nend-turn\ntext again\nend-turn\n" "aliases" (fun t ->
      let model = "deepseek/deepseek-v4.1-flash-1214" in
      let first = agentd_do t [ "--provider"; "mock"; "--model"; model; "hello" ] [] in
      check int "seed the live run journal" 0 (exit_code first);
      let do_link = alias t "deepseek" t.agentctl in
      let shell_link = alias t "flash" t.agentctl in
      let run args =
        let result =
          run_proc ~prog:do_link ~args:(("do" :: "--json" :: args)) ~env:(env_of t [])
            ~cwd:t.proj ()
        in
        check int "linked name exits successfully" 0 (exit_code result);
        Jsonu.get_string "model" (List.hd (json_lines result.stdout))
      in
      check (option string) "reuse matching model" (Some model) (run [ "again" ]);
      let shell =
        run_proc ~prog:shell_link ~args:[ "shell"; "--verbose" ] ~env:(env_of t [])
          ~cwd:t.proj ()
      in
      check int "linked shell exits successfully" 0 (exit_code shell);
      check bool "shell matches a model component" true
        (contains_substring ~sub:model shell.stderr);
      check (option string) "explicit selection wins" (Some "other")
        (run [ "--model"; "other"; "override" ]);
      let resumed =
        run_proc ~prog:do_link ~args:[ "do"; "--continue"; "--json"; "resume" ]
          ~env:(env_of t []) ~cwd:t.proj ()
      in
      check int "--continue exits successfully" 0 (exit_code resumed);
      check (option string) "--continue keeps the session model" (Some "other")
        (Jsonu.get_string "model" (List.hd (json_lines resumed.stdout))))

let test_e2e_oneshot () =
  with_integration ~script_text:"text hello from mock\nusage in=7 out=3\nend-turn\n" "oneshot"
    (fun t ->
      let result = agentd_do t [ "--provider"; "mock"; "--json"; "hello" ] [] in
      check int "exit 0" 0 (exit_code result);
      let records = json_lines result.stdout in
      check bool "has session record" true
        (List.exists (fun j -> Jsonu.get_string "type" j = Some "session") records);
      let result_record = List.find (fun j -> Jsonu.get_string "type" j = Some "result") records in
      check (option string) "outcome" (Some "complete") (Jsonu.get_string "outcome" result_record);
      check (option string) "text" (Some "hello from mock") (Jsonu.get_string "text" result_record);
      check bool "session id present" true (Jsonu.get_string "session_id" result_record <> None);
      (* -p is the short form of --provider. *)
      let short = agentd_do t [ "-p"; "mock"; "--json"; "hello" ] [] in
      check int "-p exits 0" 0 (exit_code short);
      check bool "the session names the provider selected with -p" true
        (List.exists
           (fun j ->
             Jsonu.get_string "type" j = Some "session" && Jsonu.get_string "provider" j = Some "mock")
           (json_lines short.stdout));
      let changed = agentd_do t [ "--provider"; "mock"; "--json"; "again" ]
          [ ("AGENTD_MODEL", "changed") ] in
      check bool "client model reaches running daemon" true
        (List.exists (fun j -> Jsonu.get_string "model" j = Some "changed") (json_lines changed.stdout));
      (* Plain one-shot prints only the final answer on stdout; diagnostics are hidden
         unless --verbose is given, in which case they go to stderr. *)
      let plain = agentd_do t [ "--provider"; "mock"; "plain" ] [] in
      check int "plain exit 0" 0 (exit_code plain);
      check string "plain stdout" "hello from mock\n" plain.stdout;
      check bool "plain stderr has no diagnostics by default" true
        (not (contains_substring ~sub:"provider:" plain.stderr));
      let verbose = agentd_do t [ "--provider"; "mock"; "--verbose"; "plain" ] [] in
      check int "verbose exit 0" 0 (exit_code verbose);
      check string "verbose stdout" "hello from mock\n" verbose.stdout;
      check bool "verbose selection on separate lines" true
        (String.starts_with ~prefix:"provider: mock\nmodel: mock\n" verbose.stderr))

(* The TUI front end in etc/tui/ (the examples/tui branch checked out by `make examples`):
   prompts typed while a run is still going are queued, can be edited through /queue, and are
   sent afterwards, each resuming the session the first one started; tool output folds behind its
   call until Tab reveals it, and reopening the front end starts a new transcript with a new
   session of its own. Driven through a pty because curses needs a terminal. *)
let test_e2e_tui_front_end () =
  match Paths.which "python3" with
  | Some python when Sys.file_exists "../etc/tui/agentd-tui" ->
      let tui = Paths.canonical "../etc/tui/agentd-tui" in
      let script =
        "delay 1800\ntext first answer\nusage in=3 out=2\nend-turn\n\
         text second answer\nusage in=4 out=2\nend-turn\n\
         text recalled answer\nusage in=5 out=2\nend-turn\n\
         tool bash {\"command\":\"echo zzz | tr z y\"}\nend-turn\n\
         text after tool\nusage in=4 out=2\nend-turn\n"
      in
      with_integration ~script_text:script "tui" (fun t ->
          let harness = Filename.concat t.root "drive.py" in
          write_file harness
            {|import fcntl, os, pty, re, select, struct, subprocess, sys, termios, time
tui, agentctl, cwd = sys.argv[1], sys.argv[2], sys.argv[3]
root = os.path.realpath(cwd)
os.chdir(cwd)
os.environ["TERM"] = "xterm"
os.environ["AGENTD_TUI_AGENTCTL"] = agentctl
def spawn():
    global pid, fd, out
    out = b""
    pid, fd = pty.fork()
    if pid == 0:
        os.execvp("python3", ["python3", tui])
    fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("HHHH", 24, 80, 0, 0))
def pump(seconds):
    global out
    end = time.time() + seconds
    while time.time() < end:
        ready, _, _ = select.select([fd], [], [], 0.05)
        if ready:
            try:
                out += os.read(fd, 65536)
            except OSError:
                return
def plain():
    return re.sub(r"\x1b\[[0-9;?]*[A-Za-z]|\x1b[()][A-Za-z0-9]|\x1b[=>]", "\n",
                  out.decode(errors="replace"))
def wait_for(sub, seconds=20):
    deadline = time.time() + seconds
    while time.time() < deadline and sub not in plain():
        pump(0.2)
    return sub in plain()
def listed(text):
    """Whether a line of the transcript consists of TEXT alone."""
    return any(line.strip() == text for line in plain().splitlines())
def finish(seconds=5):
    status = None
    deadline = time.time() + seconds
    while time.time() < deadline:
        pump(0.1)
        got, st = os.waitpid(pid, os.WNOHANG)
        if got:
            status = os.waitstatus_to_exitcode(st)
            break
    if status is None:
        os.kill(pid, 9)
        os.waitpid(pid, 0)
    return status
spawn()
pump(0.8)
os.write(fd, b"one\r")
pump(0.1)
os.write(fd, b"two\r")
pump(0.1)
# /queue lets the pending prompt be edited before it starts.
os.write(fd, b"/queue\r")
pump(0.2)
os.write(fd, b"e")
pump(0.1)
os.write(fd, b"\x7f" * 10 + b"two-edited\r")
pump(0.2)
os.write(fd, b"q")
pump(0.1)
# Queue a third prompt, then drop it with C-u on an empty input line.
os.write(fd, b"dropped-prompt\r")
pump(0.1)
os.write(fd, b"\x15")
print("first-answer=%s" % wait_for("first answer"))
print("second-answer=%s" % wait_for("second answer"))
text = plain()
print("edited-prompt=%s" % ("> two-edited" in text))
print("dropped-notice=%s" % ("dropped:" in text))
# Up recalls the previous prompt; edit it, then send it.  Curses redraws only
# the changed cells, so only the typed text is sent, not the `> ` prefix.
out = b""
os.write(fd, b"\x1bOA")
pump(0.2)
print("recalled-input=%s" % ("dropped-prompt" in plain()))
os.write(fd, b"\x7f" * 40 + b"recalled\r")
print("recalled-answer=%s" % wait_for("recalled answer"))
# A tool call's output stays folded until Tab reveals it.
out = b""
os.write(fd, b"tool\r")
print("after-tool=%s" % wait_for("after tool"))
print("folded-before-tab=%s" % ("yyy" not in plain()))
os.write(fd, b"\t")
pump(0.4)
print("unfolded-after-tab=%s" % ("yyy" in plain()))
os.write(fd, b"\x04")
print("exit=%s" % finish())
# Reopen the front end: it starts an empty transcript, so the earlier answers
# are not replayed and the first prompt starts a session of its own, whose
# script begins from its first turn again.
out = b""
spawn()
pump(1.2)
print("reopened-empty=%s" % (not any(answer in plain()
        for answer in ("first answer", "second answer", "recalled answer", "after tool"))))
os.write(fd, b"reopened\r")
print("reopened-answer=%s" % wait_for("first answer"))
pump(0.4)
# The administration slash commands transcribe agentctl's output.
out = b""
os.write(fd, b"/version\r")
print("version-listed=%s" % wait_for(subprocess.check_output(
    [agentctl, "version"], text=True).strip()))
out = b""
os.write(fd, b"/providers\r")
print("providers-listed=%s" % wait_for("mock  Mock  available"))
out = b""
os.write(fd, b"/models\r")
deadline = time.time() + 10
while time.time() < deadline and not listed("mock"):
    pump(0.2)
print("models-listed=%s" % listed("mock"))
out = b""
os.write(fd, b"/status\r")
print("status-shown=%s" % wait_for("root: %s" % root))
out = b""
os.write(fd, b"/runs\r")
print("runs-listed=%s" % wait_for("finished  mock/mock"))
# Run options are reported and shown in the status line.
out = b""
os.write(fd, b"/sandbox off\r")
pump(0.2)
print("sandbox-off=%s" % ("sandbox: off" in plain() and "no-sandbox" in plain()))
out = b""
os.write(fd, b"/network off\r")
pump(0.2)
print("network-off=%s" % ("network: off" in plain() and "no-network" in plain()))
out = b""
os.write(fd, b"/compact off\r")
pump(0.2)
print("compact-off=%s" % ("compact: off" in plain() and "no-compact" in plain()))
out = b""
os.write(fd, b"/daemon new\r")
pump(0.2)
print("new-daemon=%s" % ("daemon: new" in plain()))
out = b""
os.write(fd, b"/help\r")
pump(0.2)
print("help-listed=%s" % ("/quit  exit the front end" in plain()))
out = b""
os.write(fd, b"/bogus\r")
pump(0.2)
print("unknown-command=%s" % ("unknown command /bogus; try /help" in plain()))
# /new starts a session of its own with the next prompt, so the mock script
# begins from its first turn again.
out = b""
os.write(fd, b"/new\r")
pump(0.2)
print("new-session=%s" % ("session: next prompt starts a new session" in plain()))
out = b""
os.write(fd, b"fresh\r")
print("fresh-answer=%s" % wait_for("first answer"))
# /stop stops the directory's daemon and /list reports that none is running.
out = b""
os.write(fd, b"/stop\r")
print("stopped=%s" % wait_for("stopped daemon inhabiting %s" % root))
out = b""
os.write(fd, b"/list\r")
print("list-empty=%s" % wait_for("no daemons running"))
os.write(fd, b"\x04")
print("second-exit=%s" % finish())
# /quit leaves the front end from the input line, without a running prompt.
out = b""
spawn()
pump(1.2)
os.write(fd, b"/quit\r")
print("quit-exit=%s" % finish())
|};
          let result =
            run_proc ~timeout:60. ~prog:python
              ~args:[ harness; tui; t.agentctl; t.proj ]
              ~env:(env_of t [ ("AGENTD_PROVIDER", "mock") ]) ~cwd:t.proj ()
          in
          let out = result.stdout in
          let has line = contains_substring ~sub:line out in
          check int "tui exits 0" 0 (exit_code result);
          check bool "the driver reports clean exits" true
            (has "exit=0" && has "second-exit=0" && has "quit-exit=0");
          check bool "each prompt was answered" true
            (has "first-answer=True" && has "second-answer=True" && has "recalled-answer=True");
          check bool "the edited queued prompt reached the transcript" true
            (has "edited-prompt=True");
          check bool "Up recalled the dropped prompt into the input line" true
            (has "recalled-input=True");
          check bool "tool output is folded until Tab" true
            (has "folded-before-tab=True" && has "unfolded-after-tab=True");
          check bool "dropping a queued prompt adds no transcript line" true
            (has "dropped-notice=False");
          check bool "the dropped prompt consumed no script turn" false
            (contains_substring ~sub:"mock script exhausted" out);
          check bool "reopening starts an empty transcript" true (has "reopened-empty=True");
          check bool "the reopened front end answers its prompt" true
            (has "reopened-answer=True");
          check bool "the administration commands transcribe agentctl's output" true
            (has "version-listed=True" && has "providers-listed=True"
           && has "models-listed=True" && has "status-shown=True"
           && has "runs-listed=True");
          check bool "run options are reported and shown in the status line" true
            (has "sandbox-off=True" && has "network-off=True" && has "compact-off=True"
           && has "new-daemon=True");
          check bool "/help lists the commands and an unknown one points to it" true
            (has "help-listed=True" && has "unknown-command=True");
          check bool "/new starts a new session and /stop stops the daemon" true
            (has "new-session=True" && has "fresh-answer=True" && has "stopped=True"
           && has "list-empty=True");
          let rec sessions path =
            if not (Sys.file_exists path) then []
            else if Sys.is_directory path then
              Array.to_list (Sys.readdir path)
              |> List.concat_map (fun name -> sessions (Filename.concat path name))
            else if Filename.check_suffix path ".jsonl" then [ path ]
            else []
          in
          let files = sessions (Filename.concat t.state "agentd") in
          check int "each transcript holds one session" 3 (List.length files);
          let count sub text =
            let rec count at n =
              if at + String.length sub > String.length text then n
              else if String.sub text at (String.length sub) = sub then count (at + 1) (n + 1)
              else count (at + 1) n
            in
            count 0 0
          in
          let prompts =
            List.map (fun path -> count {|"kind":"user"|} (Paths.read_file path)) files
          in
          check bool "four prompts resumed one session in the first transcript" true
            (List.mem 4 prompts);
          check bool "the reopened transcript and /new each started a session of their own" true
            (List.length (List.filter (fun n -> n = 1) prompts) = 2))
  | _ -> ()

(* A tool command runs with the default SIGPIPE disposition, so a pipeline whose consumer exits
   early behaves as it does in a terminal: the producer dies quietly instead of reporting a
   broken pipe or a traceback. *)
let test_e2e_bash_default_sigpipe () =
  let script =
    "tool bash {\"command\": \"yes hello | head -1\"}\n\
     end-turn\n\
     text done\n\
     end-turn\n"
  in
  with_integration ~script_text:script "bash-sigpipe" (fun t ->
      let result = agentd_do t [ "--provider"; "mock"; "--json"; "pipe" ] [] in
      check int "exit 0" 0 (exit_code result);
      let outputs =
        List.filter_map
          (fun j ->
            if Jsonu.get_string "kind" j = Some "tool_result" then
              Jsonu.get_string "output" j
            else None)
          (json_lines result.stdout)
      in
      check bool "the consumer's line is the whole output" true
        (List.mem "hello\n" outputs);
      check bool "the producer does not report a broken pipe" false
        (List.exists
           (fun output -> contains_substring ~sub:"Broken pipe" output)
           outputs))

let test_e2e_tools () =
  let script =
    "tool write {\"path\": \"a.txt\", \"content\": \"one\\ntwo\\n\"}\n\
     end-turn\n\
     tool edit {\"path\": \"a.txt\", \"old_string\": \"two\", \"new_string\": \"TWO\"}\n\
     end-turn\n\
     tool bash {\"command\": \"cat a.txt\"}\n\
     end-turn\n\
     text done\n\
     end-turn\n"
  in
  with_integration ~script_text:script "tools" (fun t ->
      let result = agentd_do t [ "--provider"; "mock"; "--json"; "do it" ] [] in
      check int "exit 0" 0 (exit_code result);
      let file = Filename.concat t.proj "a.txt" in
      check string "file content" "one\nTWO\n" (Option.get (Paths.read_file_opt file));
      let records = json_lines result.stdout in
      let result_record = List.find (fun j -> Jsonu.get_string "type" j = Some "result") records in
      check (option string) "outcome" (Some "complete") (Jsonu.get_string "outcome" result_record);
      let tool_results =
        List.filter (fun j -> Jsonu.get_string "kind" j = Some "tool_result") records
      in
      check int "three tool results" 3 (List.length tool_results);
      let file_edits =
        List.filter_map
          (fun j ->
            if Jsonu.get_string "type" j = Some "file_edit" then
              Jsonu.get_string "path" j
            else None)
          records
      in
      let path = Paths.resolve ~cwd:(Paths.canonical t.proj) "a.txt" in
      check (list string) "file_edit records carry the absolute path"
        [ path; path ] file_edits)

(* Plain one-shot output shows tool annotations as they happen; an annotation states what the
   agent is doing instead of leaving only the final answer. *)
let test_e2e_plain_tool_annotations () =
  with_integration "plain-annotations" (fun t ->
      let path = Filename.concat t.proj "plain-annotation.txt" in
      write_file path "file-body\n";
      let turn f =
        Printf.sprintf "tool read {\"path\": \"%s\"}\nend-turn\ntool bash {\"command\": \
                       \"printf out\"}\nend-turn\n%s\nend-turn\n"
          path f
      in
      write_file t.script (turn "text done" ^ turn "text done again");
      let plain = agentd_do t [ "--provider"; "mock"; "go" ] [] in
      check int "plain exit 0" 0 (exit_code plain);
      check bool "read annotation shown" true
        (contains_substring ~sub:("[read] " ^ path) plain.stdout);
      check bool "file contents omitted without -v" false
        (contains_substring ~sub:"file-body" plain.stdout);
      check bool "bash annotation shown" true
        (contains_substring ~sub:"[bash] printf out" plain.stdout);
      check bool "final answer shown" true (contains_substring ~sub:"done\n" plain.stdout);
      let verbose = agentd_do t [ "--verbose"; "--provider"; "mock"; "go again" ] [] in
      check bool "verbose includes read contents" true
        (contains_substring ~sub:"file-body" verbose.stdout))

let test_e2e_git_identity () =
  let script =
    "tool bash {\"command\": \"git init -q && git config user.name 'Repo User' && \
     git config user.email repo@example.com && printf hi > f.txt && git add f.txt && \
     git commit -q -m hello && git log -1 --format='%an|%ae|%cn|%ce'\"}\n\
     end-turn\n\
     text done\n\
     end-turn\n"
  in
  with_integration ~script_text:script "git-identity" (fun t ->
      let result = agentd_do t [ "--provider"; "mock"; "--json"; "commit" ] [] in
      check int "commit run exit 0" 0 (exit_code result);
      let records = json_lines result.stdout in
      let outputs =
        List.filter_map
          (fun j ->
            if Jsonu.get_string "kind" j = Some "tool_result" then
              Jsonu.get_string "output" j
            else None)
          records
      in
      check bool "model author, repo committer" true
        (List.exists
           (fun o ->
             contains_substring ~sub:"mock|mock@localhost|Repo User|repo@example.com" o)
           outputs))

(* A router such as OpenRouter answers with a model other than the one requested. Attribution
   then follows the served model: commits the agent makes are authored by it and the turn's
   usage record names it. *)
let test_e2e_model_attribution () =
  let script =
    "model vendor/actual-model\n\
     tool bash {\"command\": \"true\"}\n\
     end-turn\n\
     model vendor/actual-model\n\
     tool bash {\"command\": \"echo $GIT_AUTHOR_NAME\"}\n\
     end-turn\n\
     model vendor/actual-model\n\
     text done\n\
     end-turn\n"
  in
  with_integration ~script_text:script "attribution" (fun t ->
      let result =
        agentd_do t
          [ "--provider"; "mock"; "--model"; "requested"; "--verbose"; "--json"; "go" ]
          []
      in
      check int "run exit 0" 0 (exit_code result);
      let records = json_lines result.stdout in
      let outputs =
        List.filter_map
          (fun j ->
            if Jsonu.get_string "kind" j = Some "tool_result" then
              Jsonu.get_string "output" j
            else None)
          records
      in
      check bool "commit author is the served model" true
        (List.exists (fun o -> contains_substring ~sub:"vendor/actual-model" o) outputs);
      with_env_var "XDG_STATE_HOME" t.state (fun () ->
          let loaded = Option.get (Session.newest ~cwd:t.proj) in
          let labels =
            List.filter_map
              (function
                | Types.Turn_usage { usage; _ } ->
                    Some (usage.Types.provenance.Types.model_label, usage.Types.provenance.Types.served_model)
                | _ -> None)
              loaded.items
          in
          check bool "turn usage is attributed to the served model" true
            (List.exists
               (fun (label, served) ->
                 label = Some "vendor/actual-model" && served = Some "vendor/actual-model")
               labels));
      let final =
        List.find (fun j -> Jsonu.get_string "type" j = Some "result") records
      in
      check (option string) "result reports the served model" (Some "vendor/actual-model")
        (Jsonu.get_string "model" final);
      check (option string) "result identifies the provider response" (Some "vendor/actual-model")
        (Jsonu.get_string "served_model" final);
      check bool "verbose reports the provider-returned model" true
        (contains_substring ~sub:"served model: vendor/actual-model\n" result.stderr))

(* Wait until the daemon has created a session file for the project directory. *)
let wait_for_session t =
  with_env_var "XDG_STATE_HOME" t.state (fun () ->
      let deadline = Unix.gettimeofday () +. 10. in
      let rec loop () =
        match Session.newest ~cwd:t.proj with
        | Some _ -> true
        | None ->
            if Unix.gettimeofday () > deadline then false
            else begin
              Unix.sleepf 0.05;
              loop ()
            end
      in
      loop ())

(* A second prompt for the same directory waits in the queue while the active run finishes
   its turn; a queued request can be cancelled before it ever starts. *)
let test_e2e_queue () =
  let script =
    "text first\ndelay 1500\nend-turn\n\
     text second\nend-turn\n"
  in
  with_integration ~script_text:script "queue" (fun t ->
      let spawn label extra prompt =
        let io_dir = temp_dir ("agentd-int-io-" ^ label) in
        let out_path = Filename.concat io_dir "stdout" in
        let err_path = Filename.concat io_dir "stderr" in
        let pid =
          spawn_proc ~prog:t.agentctl
            ~args:([ "do"; "--provider"; "mock"; "--json" ] @ extra @ [ prompt ])
            ~env:(env_of t []) ~cwd:t.proj ~out_path ~err_path ()
        in
        (io_dir, out_path, err_path, pid)
      in
      let wait_for_contents path needle deadline =
        let rec loop () =
          let content = Option.value (Paths.read_file_opt path) ~default:"" in
          if contains_substring ~sub:needle content then true
          else if Unix.gettimeofday () > deadline then false
          else begin
            Unix.sleepf 0.05;
            loop ()
          end
        in
        loop ()
      in
      let io1, _out1, _err1, pid1 = spawn "one" [] "one" in
      check bool "first run creates a session" true (wait_for_session t);
      Unix.sleepf 0.2;
      let io2, _out2, err2, pid2 = spawn "two" [] "two" in
      check bool "second run reports queued without --verbose" true
        (wait_for_contents err2 "queued" (Unix.gettimeofday () +. 5.));
      let io3, _out3, err3, pid3 = spawn "three" [] "three" in
      check bool "third run reports queued without --verbose" true
        (wait_for_contents err3 "queued" (Unix.gettimeofday () +. 5.));
      Unix.kill pid3 Sys.sigint;
      Unix.sleepf 0.2;
      let result3 = read_proc_result io3 pid3 10. in
      check int "cancelled queued run exits 130" 130 (exit_code result3);
      let result1 = read_proc_result io1 pid1 15. in
      check int "first run exits 0" 0 (exit_code result1);
      let result2 = read_proc_result io2 pid2 15. in
      check int "second run exits 0" 0 (exit_code result2);
      let result_record stdout =
        json_lines stdout
        |> List.find_opt (fun j -> Jsonu.get_string "type" j = Some "result")
      in
      let outcome_of stdout =
        Option.bind (result_record stdout) (fun j -> Jsonu.get_string "outcome" j)
      in
      check (option string) "first text" (Some "first")
        (Option.bind (result_record result1.stdout) (fun j -> Jsonu.get_string "text" j));
      check (option string) "second text" (Some "second")
        (Option.bind (result_record result2.stdout) (fun j -> Jsonu.get_string "text" j));
      (* The JSON stream carries the queue notice as a record, not only stderr. *)
      check bool "json stream reports the queued record" true
        (List.exists
           (fun j ->
             Jsonu.get_string "type" j = Some "queued" && Jsonu.get_int "ahead" j = Some 1)
           (json_lines result2.stdout));
      check (option string) "cancelled queued outcome" (Some "interrupted")
        (outcome_of result3.stdout);
      let session_ids =
        List.map
          (fun result ->
            Option.bind (result_record result.stdout) (fun j -> Jsonu.get_string "session_id" j))
          [ result1; result2 ]
      in
      (match session_ids with
      | [ Some first_id; Some second_id ] ->
          check string "overlapping prompts share one session" first_id second_id
      | _ -> fail "both runs must report a session");
      (* Both executed prompts inherited the same session in order; the cancelled request
         never started and left no trace. *)
      with_env_var "XDG_STATE_HOME" t.state (fun () ->
          let loaded = Option.get (Session.newest ~cwd:t.proj) in
          let user_texts =
            List.filter_map
              (function Types.User { text; origin = None } -> Some text | _ -> None)
              loaded.items
          in
          check (list string) "queued prompts ran in order" [ "one"; "two" ] user_texts;
          check int "one session holds both prompts" 1 (List.length (Session.session_files ~cwd:t.proj))))

(* 'agentctl queue' lists a directory's runs and deletes a waiting one by its run id. Run ids
   are random identifiers rather than queue positions, so a deletion that arrives after the
   queue has moved on still names the prompt it was read for. *)
let test_e2e_queue_delete () =
  let script = "text first\ndelay 3000\nend-turn\ntext second\nend-turn\n" in
  with_integration ~script_text:script "queue-delete" (fun t ->
      let spawn label prompt =
        let io_dir = temp_dir ("agentd-int-io-" ^ label) in
        let out_path = Filename.concat io_dir "stdout" in
        let err_path = Filename.concat io_dir "stderr" in
        let pid =
          spawn_proc ~prog:t.agentctl
            ~args:[ "do"; "--provider"; "mock"; "--json"; prompt ]
            ~env:(env_of t []) ~cwd:t.proj ~out_path ~err_path ()
        in
        (io_dir, out_path, err_path, pid)
      in
      let wait_for_contents path needle deadline =
        let rec loop () =
          let content = Option.value (Paths.read_file_opt path) ~default:"" in
          if contains_substring ~sub:needle content then true
          else if Unix.gettimeofday () > deadline then false
          else begin
            Unix.sleepf 0.05;
            loop ()
          end
        in
        loop ()
      in
      let outcome_of stdout =
        Option.bind
          (List.find_opt
             (fun j -> Jsonu.get_string "type" j = Some "result")
             (json_lines stdout))
          (fun j -> Jsonu.get_string "outcome" j)
      in
      let io1, _out1, _err1, pid1 = spawn "one" "one" in
      check bool "first run creates a session" true (wait_for_session t);
      Unix.sleepf 0.2;
      let io2, _out2, err2, pid2 = spawn "two" "two" in
      check bool "second run reports queued" true
        (wait_for_contents err2 "queued" (Unix.gettimeofday () +. 5.));
      let io3, _out3, err3, pid3 = spawn "three" "three" in
      check bool "third run reports queued" true
        (wait_for_contents err3 "queued" (Unix.gettimeofday () +. 5.));
      let listed = agentctl t [ "queue"; "--json" ] [] in
      check int "queue lists the directory's runs" 0 (exit_code listed);
      let runs = json_lines listed.stdout in
      let run_id_of prompt =
        List.find_map
          (fun j ->
            if
              Jsonu.get_string "state" j = Some "queued"
              && Jsonu.get_string "prompt" j = Some prompt
            then Jsonu.get_string "run_id" j
            else None)
          runs
      in
      let id_two = Option.value (run_id_of "two") ~default:"" in
      let id_three = Option.value (run_id_of "three") ~default:"" in
      check bool "both waiting prompts are listed" true
        (id_two <> "" && id_three <> "" && id_two <> id_three);
      check bool "run ids are random identifiers" true
        (String.length id_two = 36 && String.contains id_two '-'
        && not (String.for_all (function '0' .. '9' -> true | _ -> false) id_two));
      let plain = agentctl t [ "queue" ] [] in
      check int "plain queue listing exits 0" 0 (exit_code plain);
      check bool "plain listing names the waiting run" true
        (contains_substring ~sub:id_two plain.stdout);
      let deleted = agentctl t [ "queue"; "delete"; id_two ] [] in
      check int "deleting a queued run succeeds" 0 (exit_code deleted);
      check bool "deletion names the run it removed" true
        (contains_substring ~sub:id_two deleted.stdout);
      let result2 = read_proc_result io2 pid2 15. in
      check int "deleted queued run exits 130" 130 (exit_code result2);
      check (option string) "deleted queued run is interrupted" (Some "interrupted")
        (outcome_of result2.stdout);
      let after = agentctl t [ "queue"; "--json" ] [] in
      check int "queue still lists the directory" 0 (exit_code after);
      let remaining = json_lines after.stdout in
      check bool "the deleted run is no longer listed" false
        (List.exists (fun j -> Jsonu.get_string "run_id" j = Some id_two) remaining);
      check bool "the run behind it is still queued" true
        (List.exists (fun j -> Jsonu.get_string "run_id" j = Some id_three) remaining);
      check bool "an unknown id is an error" true
        (exit_code (agentctl t [ "queue"; "delete"; "nope" ] []) <> 0);
      (* Listing a directory with no daemon reports that instead of starting one. *)
      let before = agentctl t [ "list" ] [] in
      let nowhere =
        run_proc ~prog:t.agentctl ~args:[ "queue" ] ~env:(env_of t []) ~cwd:t.home ()
      in
      check int "queue without a daemon fails" 1 (exit_code nowhere);
      check string "queue never starts a daemon" before.stdout
        (agentctl t [ "list" ] []).stdout;
      let result1 = read_proc_result io1 pid1 20. in
      check int "first run exits 0" 0 (exit_code result1);
      let result3 = read_proc_result io3 pid3 20. in
      check int "the surviving queued run exits 0" 0 (exit_code result3);
      check (option string) "the surviving run completed" (Some "complete")
        (outcome_of result3.stdout))

(* A client that stops reading while the daemon is streaming, and then goes away, must not take
   the daemon down with it. The daemon's write into the full socket blocks until the connection
   is torn down, which fails that write and disables the connection's write mutex; the next write
   on the connection then raised [Poisoned] out of a fiber owned by the daemon's root switch and
   ended the daemon, and with it every session it was serving. Typing many prompts into an
   interactive session made the client stop draining the socket exactly like this. *)
let test_e2e_client_stops_reading () =
  let big = String.make 2000 'y' in
  let turn =
    String.concat ""
      (List.init 200 (fun i -> Printf.sprintf "text line %03d %s\n" i big))
  in
  let script = turn ^ "end-turn\ntext after\nend-turn\n" in
  with_integration ~script_text:script "unread" (fun t ->
      let field prefix text =
        List.find_map
          (fun line ->
            if String.starts_with ~prefix line then
              Some (String.trim (String.sub line (String.length prefix) (String.length line - String.length prefix)))
            else None)
          (String.split_on_char '\n' text)
      in
      let status () =
        let result = agentctl t [ "status"; t.proj ] [] in
        (exit_code result, field "pid: " result.stdout)
      in
      let socket_of () =
        let result = agentctl t [ "status"; "--json"; t.proj ] [] in
        check int "status --json exit 0" 0 (exit_code result);
        match json_lines result.stdout with
        | j :: _ -> (
            match Jsonu.get_obj "daemon" j with
            | Some d -> Option.get (Jsonu.get_string "socket" d)
            | None -> failwith "status --json has no daemon object")
        | [] -> failwith "status --json printed nothing"
      in
      let started = agentd_do t [ "--provider"; "mock"; "start" ] [] in
      check int "daemon started by a prompt" 0 (exit_code started);
      let code, pid = status () in
      check int "status exit 0" 0 code;
      let pid = Option.get pid in
      let socket = socket_of () in
      (* Speak the protocol directly: one prompt, and not a single byte read afterwards. *)
      let fd = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
      Unix.connect fd (Unix.ADDR_UNIX socket);
      let out = Unix.out_channel_of_descr fd in
      let params =
        Jsonu.obj
          [
            Jsonu.field "cwd" (`String t.proj);
            Jsonu.field "prompt" (`String "flood");
            Jsonu.field "run_id" (`String "flood-run");
            Jsonu.field "provider" (`String "mock");
            Jsonu.field "model" (`String "mock-model");
            Jsonu.field "after" (`Int 0);
          ]
      in
      output_string out
        (Jsonu.to_string (Jsonu.obj [ Jsonu.field "id" (`Int 1); Jsonu.field "method" (`String "prompt"); Jsonu.field "params" params ]));
      output_string out "\n";
      flush out;
      (* Let the daemon fill the socket and block in the write, then vanish. *)
      Unix.sleepf 1.0;
      Unix.close fd;
      Unix.sleepf 1.5;
      let code, pid_after = status () in
      check int "the daemon still answers status" 0 code;
      check (option string) "the same daemon is still running" (Some pid) pid_after;
      let result = agentd_do t [ "--provider"; "mock"; "--json"; "second" ] [] in
      check int "a following prompt still succeeds" 0 (exit_code result);
      let result_record =
        json_lines result.stdout
        |> List.find_opt (fun j -> Jsonu.get_string "type" j = Some "result")
      in
      check (option string) "following prompt outcome" (Some "complete")
        (Option.bind result_record (fun j -> Jsonu.get_string "outcome" j));
      let _, pid_last = status () in
      check (option string) "same daemon served the next prompt" (Some pid) pid_last;
      (* The abandoned connection must not keep the daemon alive once every prompt finished: a
         leaked connection fiber stops the daemon from ever exiting. *)
      let stopped = agentctl t [ "stop"; t.proj ] [] in
      check int "the daemon stops after the abandoned connection" 0 (exit_code stopped))

let test_e2e_sandbox () =
  match Paths.which "bwrap" with
  | None -> ()
  | Some _ ->
      let agentctl_path, _ = find_binaries () in
      (* The probe writes outside both the session directory and the writable /tmp, which the
         sandbox always keeps writable. *)
      let outside = "/agentd-sandbox-outside.txt" in
      let script =
        Printf.sprintf
          "tool bash {\"command\": \"printf in > inside.txt; (printf out > %s 2>/dev/null || echo write-denied); %s status >/dev/null 2>&1 && echo ipc-ok || echo ipc-failed\"}\n\
           end-turn\n\
           tool write {\"path\": \"../outside-native.txt\", \"content\": \"no\"}\n\
           end-turn\n\
           text done\n\
           end-turn\n"
          outside agentctl_path
      in
      with_integration ~script_text:script "sandbox" (fun t ->
          let result = agentd_do t [ "--provider"; "mock"; "--json"; "hello" ] [] in
          check int "sandbox run exit 0" 0 (exit_code result);
          let records = json_lines result.stdout in
          let outputs =
            List.filter_map
              (fun j ->
                if Jsonu.get_string "kind" j = Some "tool_result" then
                  Jsonu.get_string "output" j
                else None)
              records
          in
          let combined = String.concat "\n" outputs in
          check bool "bash wrote inside cwd" true (Sys.file_exists (Filename.concat t.proj "inside.txt"));
          check bool "bash write outside denied" false (Sys.file_exists outside);
          check bool "native write outside denied" false
            (Sys.file_exists (Filename.concat t.root "outside-native.txt"));
          check bool "outer write denied reported" true
            (contains_substring ~sub:"write-denied" combined);
          check bool "native write denied reported" true
            (contains_substring ~sub:"sandbox confines writes" combined);
          check bool "daemon communication works inside sandbox" true
            (contains_substring ~sub:"ipc-ok" combined));
      (* A daemon inhabiting a higher directory keeps its whole root accessible even when a
         client starts in a subdirectory. *)
      let rooted_script =
        "tool bash {\"command\": \"printf ok > ../root-file.txt; cat ../root-file.txt\"}\n\
         end-turn\n\
         tool write {\"path\": \"../root-native.txt\", \"content\": \"ok\"}\n\
         end-turn\n\
         tool write {\"path\": \"../../escape-native.txt\", \"content\": \"no\"}\n\
         end-turn\n\
         text done\nend-turn\n"
      in
      with_integration ~script_text:"text seed\nend-turn\n" "sandbox-root" (fun t ->
          let seed = agentd_do t [ "--provider"; "mock"; "--json"; "seed" ] [] in
          check int "seed daemon at project root" 0 (exit_code seed);
          write_file t.script rooted_script;
          let sub = Filename.concat t.proj "sub" in
          Unix.mkdir sub 0o755;
          let result =
            run_proc ~prog:t.agentctl
              ~args:[ "do"; "--provider"; "mock"; "--json"; "write" ]
              ~env:(env_of t []) ~cwd:sub ()
          in
          check int "subdirectory run exit 0" 0 (exit_code result);
          let records = json_lines result.stdout in
          let outputs =
            List.filter_map
              (fun j ->
                if Jsonu.get_string "kind" j = Some "tool_result" then
                  Jsonu.get_string "output" j
                else None)
              records
          in
          let combined = String.concat "\n" outputs in
          check bool "bash can write under daemon root from a subdirectory" true
            (Sys.file_exists (Filename.concat t.proj "root-file.txt"));
          check bool "bash output under daemon root shown" true
            (contains_substring ~sub:"ok" combined);
          check bool "native write under daemon root allowed" true
            (Sys.file_exists (Filename.concat t.proj "root-native.txt"));
          check bool "write outside daemon root denied" false
            (Sys.file_exists (Filename.concat t.root "escape-native.txt")));
      (* Confined commands receive the user's resolved Git committer identity in their
         environment, so commits made through the bash tool name the configured user instead of
         the account database the sandbox would fall back to. *)
      let git_config_script =
        "tool bash {\"command\": \"git init -q && printf hi > f.txt && git add f.txt\"}\n\
         end-turn\n\
         tool bash {\"command\": \"git commit -q -m hello && git log -1 --format='%cn|%ce'\"}\n\
         end-turn\n\
         text done\n\
         end-turn\n"
      in
      with_integration ~script_text:"text seed\nend-turn\n" "sandbox-git-config" (fun t ->
          write_file (Filename.concat t.home ".gitconfig")
            "[user]\n\tname = Sandbox User\n\temail = sandbox@example.com\n";
          write_file t.script git_config_script;
          let result = agentd_do t [ "--provider"; "mock"; "--json"; "commit" ] [] in
          check int "sandboxed commit run exit 0" 0 (exit_code result);
          let records = json_lines result.stdout in
          let outputs =
            List.filter_map
              (fun j ->
                if Jsonu.get_string "kind" j = Some "tool_result" then
                  Jsonu.get_string "output" j
                else None)
              records
          in
          check bool "sandboxed commit uses the configured committer" true
            (List.exists
               (fun o -> contains_substring ~sub:"Sandbox User|sandbox@example.com" o)
               outputs));
      (* The sandbox can be disabled explicitly. *)
      let disabled_script =
        "tool bash {\"command\": \"printf out > ../escape.txt && echo escaped\"}\n\
         end-turn\n\
         text done\n\
         end-turn\n"
      in
      with_integration ~script_text:disabled_script "sandbox-off" (fun t ->
          write_file (Filename.concat t.config "agentd/config.sh")
            "export AGENTD_SANDBOX=off\n";
          let result = agentd_do t [ "--provider"; "mock"; "--json"; "hello" ] [] in
          check int "sandbox disabled exit 0" 0 (exit_code result);
          check bool "bash writes outside when disabled" true
            (Sys.file_exists (Filename.concat t.root "escape.txt")));
      (* A prompt client turns the sandbox off for the runs it starts without changing the
         daemon's configuration for other runs. The model-facing transcript records whether the
         serving configuration confines the run. *)
      let confined_runs transcript =
        match Paths.read_file_opt transcript with
        | Some text -> count_substring ~sub:"Filesystem sandbox" text
        | None -> 0
      in
      with_integration ~script_text:"text done\nend-turn\n" "sandbox-client-off" (fun t ->
          let transcript = Filename.concat t.root "transcript.txt" in
          let transcript_env = [ ("AGENTD_TRANSCRIPT", transcript) ] in
          let result =
            agentd_do t
              [ "--provider"; "mock"; "--json"; "--no-sandbox"; "hello" ]
              transcript_env
          in
          check int "no-sandbox run exit 0" 0 (exit_code result);
          check int "a no-sandbox run is not confined" 0 (confined_runs transcript);
          let input = Filename.concat t.root "shell-input.txt" in
          write_file input "hello\n";
          let shell =
            agentd_shell ~stdin_path:input t [ "--provider"; "mock"; "--no-sandbox" ] transcript_env
          in
          check int "no-sandbox shell exit 0" 0 (exit_code shell);
          check int "a no-sandbox shell is not confined" 0 (confined_runs transcript);
          (* A following run without the flag is confined again. *)
          let confined =
            agentd_do t [ "--provider"; "mock"; "--json"; "hello" ] transcript_env
          in
          check int "confined run exit 0" 0 (exit_code confined);
          check int "a run without the flag is confined" 1 (confined_runs transcript));
      (* A daemon started with --no-sandbox serves every run unconfined, overriding the
         configuration script. *)
      with_integration ~script_text:"text done\nend-turn\n" "sandbox-daemon-off" (fun t ->
          let transcript = Filename.concat t.root "transcript.txt" in
          write_file (Filename.concat t.config "agentd/config.sh") "export AGENTD_SANDBOX=on\n";
          let started =
            run_proc ~prog:t.agentd
              ~args:[ "--provider"; "mock"; "--no-sandbox"; Paths.canonical t.proj ]
              ~env:(env_of t [ ("AGENTD_DAEMONIZE", "1"); ("AGENTD_TRANSCRIPT", transcript) ])
              ~cwd:t.proj ()
          in
          check int "daemon starts with --no-sandbox" 0 (exit_code started);
          with_env_var "XDG_RUNTIME_DIR" t.runtime (fun () ->
              let socket = Registry.socket_for_root (Paths.canonical t.proj) in
              check bool "daemon registers" true (wait_for_file socket 10.));
          let result = agentd_do t [ "--provider"; "mock"; "--json"; "hello" ] [] in
          check int "run on a no-sandbox daemon exit 0" 0 (exit_code result);
          check int "a no-sandbox daemon serves unconfined runs" 0 (confined_runs transcript))

(* --no-network denies shell commands and background tasks network access for the prompts a
   client submits, and agentd --no-network for every prompt a daemon serves, without changing
   configuration; the daemon's provider connections are unaffected. The model-facing transcript
   records whether the serving configuration denies network access. *)
let test_e2e_no_network () =
  let denied_runs transcript =
    match Paths.read_file_opt transcript with
    | Some text ->
        count_substring ~sub:"Network: unavailable to shell commands and background tasks" text
    | None -> 0
  in
  with_integration ~script_text:"text done\nend-turn\n" "no-network-client" (fun t ->
      let transcript = Filename.concat t.root "transcript.txt" in
      let transcript_env = [ ("AGENTD_TRANSCRIPT", transcript) ] in
      let result =
        agentd_do t [ "--provider"; "mock"; "--json"; "--no-network"; "hello" ] transcript_env
      in
      check int "no-network run exit 0" 0 (exit_code result);
      check int "a no-network run denies network access" 1 (denied_runs transcript);
      let input = Filename.concat t.root "shell-input.txt" in
      write_file input "hello\n";
      let shell =
        agentd_shell ~stdin_path:input t [ "--provider"; "mock"; "--no-network" ] transcript_env
      in
      check int "no-network shell exit 0" 0 (exit_code shell);
      check int "a no-network shell denies network access" 2 (denied_runs transcript);
      let open_run = agentd_do t [ "--provider"; "mock"; "--json"; "hello" ] transcript_env in
      check int "open run exit 0" 0 (exit_code open_run);
      check int "a run without the flag keeps network access" 2 (denied_runs transcript));
  (* --no-network can be combined with --no-sandbox: files stay unconfined while the network
     remains denied. *)
  with_integration ~script_text:"text done\nend-turn\n" "no-network-no-sandbox" (fun t ->
      let transcript = Filename.concat t.root "transcript.txt" in
      let result =
        agentd_do t
          [ "--provider"; "mock"; "--json"; "--no-sandbox"; "--no-network"; "hello" ]
          [ ("AGENTD_TRANSCRIPT", transcript) ]
      in
      check int "no-sandbox no-network run exit 0" 0 (exit_code result);
      check bool "network stays denied with the filesystem sandbox off" true
        (contains_substring ~sub:"Network: unavailable to shell commands and background tasks"
           (Option.value (Paths.read_file_opt transcript) ~default:"")));
  (* A daemon started with --no-network serves every run without network access, overriding
     AGENTD_NO_NETWORK. *)
  with_integration ~script_text:"text done\nend-turn\n" "no-network-daemon" (fun t ->
      let transcript = Filename.concat t.root "transcript.txt" in
      write_file (Filename.concat t.config "agentd/config.sh") "export AGENTD_NO_NETWORK=0\n";
      let started =
        run_proc ~prog:t.agentd
          ~args:[ "--provider"; "mock"; "--no-network"; Paths.canonical t.proj ]
          ~env:(env_of t [ ("AGENTD_DAEMONIZE", "1"); ("AGENTD_TRANSCRIPT", transcript) ])
          ~cwd:t.proj ()
      in
      check int "daemon starts with --no-network" 0 (exit_code started);
      with_env_var "XDG_RUNTIME_DIR" t.runtime (fun () ->
          let socket = Registry.socket_for_root (Paths.canonical t.proj) in
          check bool "daemon registers" true (wait_for_file socket 10.));
      let result =
        agentd_do t [ "--provider"; "mock"; "--json"; "hello" ]
          [ ("AGENTD_TRANSCRIPT", transcript) ]
      in
      check int "run on a no-network daemon exit 0" 0 (exit_code result);
      check int "a no-network daemon denies network access for every run" 1
        (denied_runs transcript))

(* Automatic compaction is disabled by --no-compact for the client's own runs, and by
   agentd --no-compact for every run a daemon serves, without changing configuration. A low
   threshold forces the decision on any history; a disabled compaction leaves the next script
   turn for the response instead of spending it on a summary. *)
let test_e2e_no_compact () =
  let result_fields stdout =
    json_lines stdout |> List.find (fun j -> Jsonu.get_string "type" j = Some "result")
  in
  let seeds stdout = count_substring ~sub:"compact_seed" stdout in
  let script =
    "text first answer\nend-turn\n\
     text seed body\nend-turn\n\
     text second answer\nend-turn\n\
     text third answer\nend-turn\n"
  in
  with_integration ~script_text:script "no-compact" (fun t ->
      write_file (Filename.concat t.config "agentd/config.sh")
        "export AGENTD_COMPACT_THRESHOLD=1\nexport AGENTD_CONTEXT_LIMIT=10\n";
      let first = agentd_do t [ "--provider"; "mock"; "--json"; "--no-compact"; "hello" ] [] in
      check int "no-compact run exit 0" 0 (exit_code first);
      check int "no-compact run does not compact" 0 (seeds first.stdout);
      check (option string) "no-compact run answers from the first turn"
        (Some "first answer") (Jsonu.get_string "text" (result_fields first.stdout));
      let resumed = agent_continue t [ "--provider"; "mock"; "--json"; "again" ] [] in
      check int "resumed run exit 0" 0 (exit_code resumed);
      check int "a run without the flag compacts" 1 (seeds resumed.stdout);
      check (option string) "the answer follows the compaction"
        (Some "second answer") (Jsonu.get_string "text" (result_fields resumed.stdout));
      let off =
        agent_continue t [ "--provider"; "mock"; "--json"; "--no-compact"; "on" ] []
      in
      check int "resumed no-compact run exit 0" 0 (exit_code off);
      check int "no-compact still holds for a resumed session" 0 (seeds off.stdout);
      check (option string) "no-compact run keeps the next turn"
        (Some "third answer") (Jsonu.get_string "text" (result_fields off.stdout)));
  (* The shell passes the override with each prompt it submits. *)
  with_integration ~script_text:"text one\nend-turn\ntext two\nend-turn\n" "no-compact-shell"
    (fun t ->
      write_file (Filename.concat t.config "agentd/config.sh")
        "export AGENTD_COMPACT_THRESHOLD=1\nexport AGENTD_CONTEXT_LIMIT=10\n";
      let input = Filename.concat t.root "shell-input.txt" in
      write_file input "hello\nagain\n";
      let shell = agentd_shell ~stdin_path:input t [ "--provider"; "mock"; "--no-compact" ] [] in
      check int "no-compact shell exit 0" 0 (exit_code shell);
      check bool "both shell prompts are answered" true
        (contains_substring ~sub:"one" shell.stdout && contains_substring ~sub:"two" shell.stdout);
      check bool "the shell does not compact" false
        (contains_substring ~sub:"[compacted]" shell.stdout));
  (* A daemon started with --no-compact serves every run without automatic compaction. *)
  with_integration ~script_text:"text daemon one\nend-turn\ntext daemon two\nend-turn\n"
    "no-compact-daemon" (fun t ->
      write_file (Filename.concat t.config "agentd/config.sh")
        "export AGENTD_COMPACT_THRESHOLD=1\nexport AGENTD_CONTEXT_LIMIT=10\n";
      let started =
        run_proc ~prog:t.agentd
          ~args:[ "--provider"; "mock"; "--no-compact"; Paths.canonical t.proj ]
          ~env:(env_of t [ ("AGENTD_DAEMONIZE", "1") ])
          ~cwd:t.proj ()
      in
      check int "daemon starts with --no-compact" 0 (exit_code started);
      with_env_var "XDG_RUNTIME_DIR" t.runtime (fun () ->
          let socket = Registry.socket_for_root (Paths.canonical t.proj) in
          check bool "daemon registers" true (wait_for_file socket 10.));
      let first = agentd_do t [ "--provider"; "mock"; "--json"; "hello" ] [] in
      check int "run on a no-compact daemon exit 0" 0 (exit_code first);
      let resumed = agent_continue t [ "--provider"; "mock"; "--json"; "again" ] [] in
      check int "resumed run on a no-compact daemon exit 0" 0 (exit_code resumed);
      check int "the no-compact daemon does not compact" 0 (seeds resumed.stdout);
      check (option string) "the daemon serves both turns"
        (Some "daemon two") (Jsonu.get_string "text" (result_fields resumed.stdout)))

(* Automatic compaction summarizes the earlier context and leaves the prompt that triggered
   the run verbatim after the seed, so the model answers the current request instead of an old
   task the seed happens to mention. The summarization request itself does not consume the new
   prompt: compaction runs before the prompt is recorded. *)
let test_e2e_compact_prompt () =
  with_integration
    ~script_text:
      "text first answer\nend-turn\ntext seed body\nend-turn\ntext second answer\nend-turn\n"
    "compact-prompt" (fun t ->
      write_file (Filename.concat t.config "agentd/config.sh")
        "export AGENTD_COMPACT_THRESHOLD=1\nexport AGENTD_CONTEXT_LIMIT=10\n";
      let transcript = Filename.concat t.root "transcript.txt" in
      let input = Filename.concat t.root "shell-input.txt" in
      write_file input "first task\nsecond task here\n";
      let shell =
        agentd_shell ~stdin_path:input t [ "--provider"; "mock" ]
          [ ("AGENTD_TRANSCRIPT", transcript) ]
      in
      check int "shell exit 0" 0 (exit_code shell);
      check bool "both prompts are answered" true
        (contains_substring ~sub:"first answer" shell.stdout
        && contains_substring ~sub:"second answer" shell.stdout);
      let text = Option.value (Paths.read_file_opt transcript) ~default:"" in
      check int "the new prompt is not part of the summarization request" 1
        (count_substring ~sub:"second task here" text);
      check bool "the model sees the seed followed by the current prompt" true
        (contains_substring
           ~sub:
             "-- user (compaction seed) --\nSummary of earlier conversation:\n\nseed body\n\
              -- user --\nsecond task here\n"
           text))

let test_e2e_resume () =
  let script =
    "text first answer\nusage in=4 out=1\nend-turn\n\
     text second answer\nusage in=5 out=2\nend-turn\n\
     text third answer\nusage in=6 out=3\nend-turn\n"
  in
  with_integration ~script_text:script "resume" (fun t ->
      let first = agentd_do t [ "--provider"; "mock"; "--json"; "one" ] [] in
      check int "first exit 0" 0 (exit_code first);
      let records = json_lines first.stdout in
      let result_record = List.find (fun j -> Jsonu.get_string "type" j = Some "result") records in
      let sid = Option.get (Jsonu.get_string "session_id" result_record) in
      (* 'agentctl do --continue' continues the directory's session without naming it. *)
      let second = agent_continue t [ "--provider"; "mock"; "--json"; "two" ] [] in
      check int "second exit 0" 0 (exit_code second);
      let second_records = json_lines second.stdout in
      let second_result =
        List.find (fun j -> Jsonu.get_string "type" j = Some "result") second_records
      in
      check (option string) "second text" (Some "second answer")
        (Jsonu.get_string "text" second_result);
      check (option string) "same session" (Some sid)
        (Jsonu.get_string "session_id" second_result);
      (* Sessions are not addressable by id: --resume is an unknown option. *)
      let rejected =
        agentd_do t [ "--provider"; "mock"; "--json"; "--resume"; sid; "three" ] []
      in
      check int "--resume is rejected" 2 (exit_code rejected);
      let rejected_short = agentd_do t [ "--provider"; "mock"; "-r"; sid; "three" ] [] in
      check int "-r is rejected" 2 (exit_code rejected_short);
      (* 'agentctl do --continue' continues the directory's newest session with a prompt. *)
      let continued = agent_continue t [ "--provider"; "mock"; "--json"; "three" ] [] in
      check int "--continue exit 0" 0 (exit_code continued);
      let continued_session =
        List.find_opt (fun j -> Jsonu.get_string "type" j = Some "session")
          (json_lines continued.stdout)
      in
      check (option string) "--continue keeps the session" (Some sid)
        (Option.bind continued_session (fun j -> Jsonu.get_string "id" j));
      check bool "--continue sends the prompt" true
        (List.exists
           (fun j ->
             Jsonu.get_string "kind" j = Some "user" && Jsonu.get_string "text" j = Some "three")
           (json_lines continued.stdout));
      (* Session file holds all the prompts and answers. *)
      with_env_var "XDG_STATE_HOME" t.state (fun () ->
          let loaded = Option.get (Session.by_id ~cwd:t.proj sid) in
          let user_texts =
            List.filter_map
              (function Types.User { text; origin = None } -> Some text | _ -> None)
              loaded.items
          in
          check (list string) "all user prompts" [ "one"; "two"; "three" ] user_texts))

let test_e2e_parent_daemon () =
  with_integration
    ~script_text:"text parent one\nend-turn\ntext parent two\nend-turn\n" "parent-daemon"
    (fun t ->
      let nested = Filename.concat t.proj "nested" in
      Unix.mkdir nested 0o755;
      write_file (Filename.concat t.root ".git") "";
      write_file (Filename.concat nested ".git") "";
      let run prog cwd args = run_proc ~prog ~args ~env:(env_of t []) ~cwd () in
      let started = run t.agentctl t.root [ "do"; "--provider"; "mock"; "first" ] in
      check int "parent daemon starts" 0 (exit_code started);
      let follow_up = run t.agentctl nested [ "do"; "--provider"; "mock"; "second" ] in
      check int "nested prompt exits" 0 (exit_code follow_up);
      check string "nested prompt answers" "parent one\n" follow_up.stdout;
      let listed = run t.agentctl nested [ "list" ] in
      let daemon_lines =
        String.split_on_char '\n' (String.trim listed.stdout)
        |> List.filter (fun line -> line <> "")
      in
      check int "no nested daemon is created" 1 (List.length daemon_lines);
      let status = run t.agentctl nested [ "status"; nested ] in
      check bool "status names the parent root" true
        (contains_substring ~sub:("root: " ^ Paths.canonical t.root) status.stdout))

let test_e2e_cross_daemon () =
  let root = temp_dir "agentd-int-cross" in
  let home = Filename.concat root "home" in
  let config = Filename.concat root "config" in
  let state = Filename.concat root "state" in
  let runtime = Filename.concat root "run" in
  let parent = Filename.concat root "parent" in
  let sub = Filename.concat parent "sub" in
  List.iter (fun d -> Unix.mkdir d 0o755) [ home; config; state; runtime; parent; sub ];
  let child_script = Filename.concat root "child.txt" in
  write_file child_script "text child ok\nend-turn\n";
  let parent_script = Filename.concat root "parent.txt" in
  write_file parent_script
    "tool write {\"path\": \"{{CWD}}/sub/from-parent.txt\", \"content\": \"forwarded\\n\"}\n\
     end-turn\n\
     text parent ok\n\
     end-turn\n";
  let agentctl, _ = find_binaries () in
  let base_env extra =
    integration_env ~home ~config ~state ~runtime extra
  in
  let run_in ?(prog = agentctl) cwd script args =
    run_proc ~prog ~args ~env:(base_env [ ("AGENTD_MOCK_SCRIPT", script) ]) ~cwd ()
  in
  Fun.protect
    ~finally:(fun () ->
      ignore (run_in parent parent_script [ "stop"; parent ]);
      ignore (run_in sub child_script [ "stop"; sub ]);
      rm_rf root)
    (fun () ->
      let child =
        run_in sub child_script [ "do"; "--provider"; "mock"; "child" ]
      in
      check int "child exit" 0 (exit_code child);
      let parent_run =
        run_in parent parent_script [ "do"; "--provider"; "mock"; "parent" ]
      in
      check int "parent exit" 0 (exit_code parent_run);
      check string "forwarded write" "forwarded\n"
        (Option.get (Paths.read_file_opt (Filename.concat sub "from-parent.txt")));
      let listed = run_in parent parent_script [ "list" ] in
      check bool "lists both daemons" true
        (String.contains listed.stdout '\n'
        && List.length (String.split_on_char '\n' (String.trim listed.stdout)) = 2);
      let status = run_in parent parent_script [ "status"; parent ] in
      check bool "parent reports child" true
        (String.contains status.stdout '1' && String.starts_with ~prefix:"root: " status.stdout))

(* A daemon spawns a temporary subagent rooted at a subdirectory. The child daemon gets the
   delegated prompt, runs with the same provider selection, and is stopped once the delegated
   prompt finishes; a synchronous spawn returns the child's final report. *)
let test_e2e_subagent () =
  let parent_script =
    "tool subagent {\"path\": \"sub\", \"prompt\": \"child task\"}\n\
     end-turn\n\
     text parent done\n\
     end-turn\n\
     tool subagent {\"path\": \"../outside\", \"prompt\": \"nope\"}\n\
     end-turn\n\
     text refused\n\
     end-turn\n"
  in
  let child_script =
    "tool write {\"path\": \"child.txt\", \"content\": \"child ok\\n\"}\n\
     end-turn\n\
     text child finished\n\
     end-turn\n"
  in
  with_integration ~script_text:parent_script "subagent" (fun t ->
      let sub = Filename.concat t.proj "sub" in
      Unix.mkdir sub 0o755;
      write_file (Filename.concat t.proj "mock.txt") parent_script;
      write_file (Filename.concat sub "mock.txt") child_script;
      let env = [ ("AGENTD_MOCK_SCRIPT", "{{CWD}}/mock.txt") ] in
      let result =
        agentd_do t
          [ "--provider"; "mock"; "--model"; "mock"; "--json"; "delegate" ]
          env
      in
      check int "subagent run exits 0" 0 (exit_code result);
      let records = json_lines result.stdout in
      let outputs =
        List.filter_map
          (fun j ->
            if Jsonu.get_string "kind" j = Some "tool_result" then
              Jsonu.get_string "output" j
            else None)
          records
      in
      check bool "the parent receives the child's report" true
        (List.exists
           (fun output ->
             contains_substring ~sub:"a1 (sub): complete" output
             && contains_substring ~sub:"child finished" output)
           outputs);
      check string "the child wrote inside its subdirectory" "child ok\n"
        (Option.value (Paths.read_file_opt (Filename.concat sub "child.txt")) ~default:"");
      let final =
        List.find (fun j -> Jsonu.get_string "type" j = Some "result") records
      in
      check (option string) "the parent finishes afterwards" (Some "parent done")
        (Jsonu.get_string "text" final);
      with_env_var "XDG_STATE_HOME" t.state (fun () ->
          match Session.newest ~cwd:sub with
          | Some loaded ->
              let user_texts =
                List.filter_map
                  (function Types.User { text; origin = None } -> Some text | _ -> None)
                  loaded.Session.items
              in
              check (list string) "the child session records its prompt" [ "child task" ]
                user_texts
          | None -> fail "the child session was not recorded");
      with_env_var "XDG_RUNTIME_DIR" t.runtime (fun () ->
          check bool "the temporary child daemon is stopped" true
            (Registry.find_by_root (Paths.canonical sub) = None));
      (* A path outside the daemon root is refused instead of spawning elsewhere. *)
      let second =
        agent_continue t
          [ "--provider"; "mock"; "--model"; "mock"; "--json"; "again" ]
          env
      in
      check int "second parent prompt exits 0" 0 (exit_code second);
      let second_outputs =
        json_lines second.stdout
        |> List.filter_map (fun j ->
               if Jsonu.get_string "kind" j = Some "tool_result" then
                 Jsonu.get_string "output" j
               else None)
      in
      check bool "a subagent path outside the root is refused" true
        (List.exists
           (fun output -> contains_substring ~sub:"must be a subdirectory" output)
           second_outputs))

(* Two background subagents and their parent form one group: the parent broadcasts to both,
   the subagents exchange messages with a sibling and with the parent, and completions and
   messages reach their recipients as tool results and agent notes. *)
let test_e2e_subagent_group () =
  let parent_script =
    "tool subagent {\"path\": \"a\", \"prompt\": \"task a\", \"background\": true}\n\
     end-turn\n\
     tool subagent {\"path\": \"b\", \"prompt\": \"task b\", \"background\": true}\n\
     end-turn\n\
     tool message {\"to\": \"all\", \"text\": \"go team\"}\n\
     end-turn\n\
     tool wait {\"id\": \"a\", \"timeout_seconds\": 10}\n\
     end-turn\n\
     tool wait {\"id\": \"b\", \"timeout_seconds\": 10}\n\
     end-turn\n\
     text all done\n\
     end-turn\n"
  in
  let a_script =
    "tool messages {\"timeout_seconds\": 5}\n\
     end-turn\n\
     tool agents {}\n\
     end-turn\n\
     tool message {\"to\": \"b\", \"text\": \"from a\"}\n\
     end-turn\n\
     tool write {\"path\": \"a.txt\", \"content\": \"a ok\\n\"}\n\
     end-turn\n\
     text a done\n\
     end-turn\n"
  in
  let b_script =
    "tool messages {\"timeout_seconds\": 5}\n\
     end-turn\n\
     tool messages {\"timeout_seconds\": 1}\n\
     end-turn\n\
     tool message {\"to\": \"parent\", \"text\": \"from b\"}\n\
     end-turn\n\
     tool write {\"path\": \"b.txt\", \"content\": \"b ok\\n\"}\n\
     end-turn\n\
     text b done\n\
     end-turn\n"
  in
  with_integration ~script_text:parent_script "subagent-group" (fun t ->
      let dir_a = Filename.concat t.proj "a" in
      let dir_b = Filename.concat t.proj "b" in
      Unix.mkdir dir_a 0o755;
      Unix.mkdir dir_b 0o755;
      write_file (Filename.concat t.proj "mock.txt") parent_script;
      write_file (Filename.concat dir_a "mock.txt") a_script;
      write_file (Filename.concat dir_b "mock.txt") b_script;
      let result =
        agentd_do t
          [ "--provider"; "mock"; "--model"; "mock"; "--json"; "delegate" ]
          [ ("AGENTD_MOCK_SCRIPT", "{{CWD}}/mock.txt") ]
      in
      check int "group run exits 0" 0 (exit_code result);
      let records = json_lines result.stdout in
      let final =
        List.find (fun j -> Jsonu.get_string "type" j = Some "result") records
      in
      check (option string) "the parent finishes after both waits" (Some "all done")
        (Jsonu.get_string "text" final);
      let tool_outputs =
        List.filter_map
          (fun j ->
            if Jsonu.get_string "kind" j = Some "tool_result" then
              Jsonu.get_string "output" j
            else None)
          records
      in
      check bool "broadcast names both recipients" true
        (List.exists
           (fun output ->
             contains_substring ~sub:"sent message to" output
             && contains_substring ~sub:"a" output
             && contains_substring ~sub:"b" output)
           tool_outputs);
      check bool "both background subagents complete" true
        (List.exists (fun output -> contains_substring ~sub:"a done" output) tool_outputs
        && List.exists (fun output -> contains_substring ~sub:"b done" output) tool_outputs);
      check bool "the parent receives a message as an agent note" true
        (List.exists
           (fun j ->
             Jsonu.get_string "origin" j = Some "agent_note"
             && contains_substring
                  ~sub:"from b: from b"
                  (Option.value (Jsonu.get_string "text" j) ~default:""))
           records);
      check string "agent a wrote in its directory" "a ok\n"
        (Option.value (Paths.read_file_opt (Filename.concat dir_a "a.txt")) ~default:"");
      check string "agent b wrote in its directory" "b ok\n"
        (Option.value (Paths.read_file_opt (Filename.concat dir_b "b.txt")) ~default:"");
      with_env_var "XDG_STATE_HOME" t.state (fun () ->
          (match Session.newest ~cwd:dir_a with
          | Some loaded ->
              let text =
                List.map Types.item_to_json loaded.Session.items
                |> List.map (fun j ->
                       Option.value (Jsonu.get_string "output" j) ~default:
                         (Option.value (Jsonu.get_string "text" j) ~default:""))
                |> String.concat "\n"
              in
              check bool "a child receives the broadcast" true
                (contains_substring ~sub:"go team" text);
              check bool "the agents tool lists the group" true
                (contains_substring ~sub:"(self)" text
                && contains_substring ~sub:"parent=" text)
          | None -> fail "agent a has no session");
          (match Session.newest ~cwd:dir_b with
          | Some loaded ->
              let text =
                List.map Types.item_to_json loaded.Session.items
                |> List.map (fun j ->
                       Option.value (Jsonu.get_string "output" j) ~default:"")
                |> String.concat "\n"
              in
              check bool "b receives a sibling message" true
                (contains_substring ~sub:"from a: from a" text)
          | None -> fail "agent b has no session"));
      with_env_var "XDG_RUNTIME_DIR" t.runtime (fun () ->
          check bool "both temporary child daemons are stopped" true
            (Registry.find_by_root (Paths.canonical dir_a) = None
            && Registry.find_by_root (Paths.canonical dir_b) = None)))

let test_e2e_interrupt () =
  with_integration ~script_text:"text partial\ndelay 8000\ntext never\nend-turn\n" "interrupt"
    (fun t ->
      let io_dir = temp_dir "agentd-int-io" in
      let out_path = Filename.concat io_dir "stdout" in
      let err_path = Filename.concat io_dir "stderr" in
      let pid =
        spawn_proc ~prog:t.agentctl
          ~args:[ "do"; "--provider"; "mock"; "--json"; "hello" ]
          ~env:(env_of t []) ~cwd:t.proj ~out_path ~err_path ()
      in
      Unix.sleepf 0.8;
      Unix.kill pid Sys.sigint;
      let result = read_proc_result io_dir pid 10. in
      check int "exit 130" 130 (exit_code result);
      let records = json_lines result.stdout in
      let result_record = List.find_opt (fun j -> Jsonu.get_string "type" j = Some "result") records in
      check (option string) "interrupted outcome" (Some "interrupted")
        (Option.bind result_record (fun j -> Jsonu.get_string "outcome" j));
      let session_saved =
        List.exists (fun j -> Jsonu.get_string "kind" j = Some "assistant") records
      in
      check bool "partial assistant saved" true session_saved)

let test_e2e_interrupt_group () =
  with_integration
    ~script_text:
      "text partial work\ndelay 8000\ntext never\nend-turn\ntext second answer\nend-turn\n"
    "interrupt-group" (fun t ->
      let io_dir = temp_dir "agentd-int-group-io" in
      let out_path = Filename.concat io_dir "stdout" in
      let err_path = Filename.concat io_dir "stderr" in
      let no_setsid = temp_dir "agentd-no-setsid" in
      Fun.protect
        ~finally:(fun () -> rm_rf no_setsid)
        (fun () ->
          let env =
            List.remove_assoc "PATH" (env_of t []) @ [ ("PATH", no_setsid) ]
          in
          let pid =
            spawn_proc ~new_session:true ~prog:t.agentctl
              ~args:[ "do"; "--provider"; "mock"; "--json"; "first" ]
              ~env ~cwd:t.proj ~out_path ~err_path ()
          in
            Unix.sleepf 0.8;
            (* A terminal Ctrl-C signals the whole foreground process group, client and any daemon
               the client just spawned. The daemon must survive so the session stays live. *)
            (try Unix.kill (-pid) Sys.sigint with Unix.Unix_error _ -> ());
            let result = read_proc_result io_dir pid 10. in
            check int "exit 130" 130 (exit_code result);
            let records = json_lines result.stdout in
            check bool "partial assistant saved" true
              (List.exists (fun j -> Jsonu.get_string "kind" j = Some "assistant") records);
            check bool "a session record precedes the interrupted run" true
              (List.exists (fun j -> Jsonu.get_string "type" j = Some "session") records);
            let follow = agent_continue t [ "--provider"; "mock"; "second" ] [] in
            check int "follow-up exit 0" 0 (exit_code follow);
            (* A fresh daemon would reset the mock script cursor and replay turn one instead. *)
            check string "same daemon answered follow-up" "second answer\n" follow.stdout))

(* A stand-in for a daemon from another build: it claims the root with its own socket and
   registry entry, reports [protocol] from [status] (absent when the daemon predates the field),
   and rejects every other method with "unknown method". *)
let spawn_fake_daemon ?protocol ~root () =
  let socket_path = Registry.socket_for_root root in
  let entry_path = Registry.entry_file_for_root root in
  let pid = Unix.fork () in
  if pid = 0 then begin
    ignore (try Unix.setsid () with Unix.Unix_error _ -> 0);
    Paths.mkdir_p (Filename.dirname socket_path);
    Paths.mkdir_p (Filename.dirname entry_path);
    (try Unix.unlink socket_path with Unix.Unix_error _ -> ());
    let server = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    Unix.bind server (Unix.ADDR_UNIX socket_path);
    Unix.listen server 8;
    Paths.write_file_atomic entry_path
      (Jsonu.to_string
         (Registry.to_json
            {
              Registry.id = "fake-daemon";
              root;
              socket = socket_path;
              pid = Unix.getpid ();
              started = Unix.gettimeofday ();
              name = None;
            }));
    let read_line fd =
      let buf = Buffer.create 256 in
      let byte = Bytes.create 1 in
      let rec go () =
        match Unix.read fd byte 0 1 with
        | 0 -> None
        | _ ->
            let c = Bytes.get byte 0 in
            if c = '\n' then Some (Buffer.contents buf)
            else begin
              Buffer.add_char buf c;
              go ()
            end
      in
      go ()
    in
    let stopped = ref false in
    while not !stopped do
      let client, _ = Unix.accept server in
      (match read_line client with
      | None -> ()
      | Some line -> (
          match Jsonu.parse_opt line with
          | None -> ()
          | Some msg ->
              let id = Jsonu.get_int "id" msg in
              let method_name = Option.value (Jsonu.get_string "method" msg) ~default:"" in
              let response =
                if method_name = "status" then
                  Protocol.result ~id
                    [
                      Jsonu.field "version" (`String "0.1.0");
                      Jsonu.f_int "protocol" protocol;
                    ]
                else if method_name = "shutdown" then begin
                  stopped := true;
                  Protocol.result ~id [ Jsonu.field "stopping" (`Bool true) ]
                end
                else Protocol.error ~id ("unknown method: " ^ method_name)
              in
              let data = Jsonu.to_string response ^ "\n" in
              ignore (Unix.write_substring client data 0 (String.length data))));
      Unix.close client
    done;
    (try Sys.remove entry_path with Sys_error _ -> ());
    (try Unix.unlink socket_path with Unix.Unix_error _ -> ());
    Unix._exit 0
  end
  else pid

(* A daemon started by hand can be given its provider, model, and effort on the command
   line. The flags override the daemon's environment, and clients use them without setting the
   corresponding environment variables while their own options still win. *)
let test_e2e_daemon_selection_flags () =
  with_integration
    ~script_text:"text daemon flags\nend-turn\ntext client model\nend-turn\n" "daemon-flags"
    (fun t ->
      let started =
        run_proc ~prog:t.agentd
          ~args:
            [
              "--provider";
              "mock";
              "--model";
              "flagmodel";
              "--effort";
              "high";
              Paths.canonical t.proj;
            ]
          ~env:
            (env_of t
               [
                 ("AGENTD_DAEMONIZE", "1");
                 ("AGENTD_PROVIDER", "openai");
                 ("AGENTD_MODEL", "envmodel");
                 ("AGENTD_EFFORT", "low");
               ])
          ~cwd:t.proj ()
      in
      check int "daemon starts" 0 (exit_code started);
      with_env_var "XDG_RUNTIME_DIR" t.runtime (fun () ->
          let socket = Registry.socket_for_root (Paths.canonical t.proj) in
          check bool "daemon registers" true (wait_for_file socket 10.));
      let session_field result key =
        let session =
          List.find
            (fun j -> Jsonu.get_string "type" j = Some "session")
            (json_lines result.stdout)
        in
        Jsonu.get_string key session
      in
      let first = agentd_do t [ "--json"; "hello" ] [] in
      check int "first run exits 0" 0 (exit_code first);
      check (option string) "daemon provider flag applies" (Some "mock")
        (session_field first "provider");
      check (option string) "daemon model flag applies" (Some "flagmodel")
        (session_field first "model");
      check (option string) "daemon effort flag applies" (Some "high")
        (session_field first "effort");
      let second = agentd_do t [ "--json"; "--model"; "clientmodel"; "override" ] [] in
      check int "second run exits 0" 0 (exit_code second);
      check (option string) "client model overrides the daemon flag" (Some "clientmodel")
        (session_field second "model");
      check (option string) "daemon provider flag still applies" (Some "mock")
        (session_field second "provider"))

(* A client must not fail with "unknown method" when the daemon inhabiting its directory predates
   binary: it stops that daemon and starts one of its own. *)
let test_e2e_stale_daemon () =
  with_integration ~script_text:"text served by fresh daemon\nend-turn\n" "stale" (fun t ->
      with_env_var "XDG_RUNTIME_DIR" t.runtime (fun () ->
          let stale_pid = spawn_fake_daemon ~root:t.proj () in
          let stale_socket = Registry.socket_for_root t.proj in
          check bool "stale daemon is listening" true (wait_for_file stale_socket 10.);
          let reaped () =
            match Unix.waitpid [ Unix.WNOHANG ] stale_pid with
            | 0, _ -> false
            | _ -> true
            | exception Unix.Unix_error _ -> true
          in
          Fun.protect
            ~finally:(fun () ->
              if not (reaped ()) then begin
                (try Unix.kill stale_pid Sys.sigkill with Unix.Unix_error _ -> ());
                (try ignore (Unix.waitpid [] stale_pid) with Unix.Unix_error _ -> ())
              end)
            (fun () ->
              let result = agentd_do t [ "--provider"; "mock"; "hello" ] [] in
              check int "exit 0 against a replaced daemon" 0 (exit_code result);
              check string "fresh daemon answered" "served by fresh daemon\n" result.stdout;
              let rec wait_exit n =
                if reaped () then true
                else if n <= 0 then false
                else begin
                  Unix.sleepf 0.05;
                  wait_exit (n - 1)
                end
              in
              check bool "stale daemon was stopped" true (wait_exit 100);
              let owner = Registry.find_by_root t.proj in
              check bool "a current daemon inhabits the root"
                true
                (match owner with Some d -> d.Registry.pid <> stale_pid | None -> false))))

(* A daemon speaking a newer protocol than this client is left alone: the client is the stale
   side and says so instead of stopping something it does not understand. *)
let test_e2e_newer_daemon () =
  with_integration ~script_text:"text never reached\nend-turn\n" "newer" (fun t ->
      with_env_var "XDG_RUNTIME_DIR" t.runtime (fun () ->
          let newer_pid = spawn_fake_daemon ~protocol:99 ~root:t.proj () in
          let newer_socket = Registry.socket_for_root t.proj in
          check bool "newer daemon is listening" true (wait_for_file newer_socket 10.);
          Fun.protect
            ~finally:(fun () ->
              (try Unix.kill newer_pid Sys.sigkill with Unix.Unix_error _ -> ());
              (try ignore (Unix.waitpid [] newer_pid) with Unix.Unix_error _ -> ()))
            (fun () ->
              let result = agentd_do t [ "--provider"; "mock"; "hello" ] [] in
              check int "a newer daemon is refused" 1 (exit_code result);
              check bool "the error names both protocols" true
                (contains_substring ~sub:"speaks protocol 99" result.stderr
                && contains_substring ~sub:(Printf.sprintf "this client speaks %d" Protocol.version)
                     result.stderr);
              check bool "the error points at the clients" true
                (contains_substring ~sub:"update the agentd clients" result.stderr);
              check bool "the newer daemon keeps running" true
                (try
                   Unix.kill newer_pid 0;
                   true
                 with Unix.Unix_error _ -> false))))

(* A local provider that accepts only Bearer current. The first client starts a daemon with a
   stale key; the second must succeed against that same daemon with its current key. *)
let read_http_head fd =
  let buf = Buffer.create 1024 in
  let byte = Bytes.create 1 in
  let rec loop matched =
    if matched = 4 || Buffer.length buf >= 65536 then Buffer.contents buf
    else
      match Unix.read fd byte 0 1 with
      | 0 -> Buffer.contents buf
      | _ ->
          let c = Bytes.get byte 0 in
          Buffer.add_char buf c;
          let matched =
            match (matched, c) with
            | 0, '\r' -> 1
            | 1, '\n' -> 2
            | 2, '\r' -> 3
            | 3, '\n' -> 4
            | _, '\r' -> 1
            | _ -> 0
          in
          loop matched
  in
  loop 0

let write_all fd text =
  let rec loop offset =
    if offset < String.length text then
      let written = Unix.write_substring fd text offset (String.length text - offset) in
      if written > 0 then loop (offset + written)
  in
  loop 0

let http_response fd status content_type body =
  let reason = match status with 200 -> "OK" | 401 -> "Unauthorized" | _ -> "Not Found" in
  write_all fd
    (Printf.sprintf
       "HTTP/1.1 %d %s\r\nContent-Type: %s\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
       status reason content_type (String.length body) body)

let spawn_auth_server ?(served_model = "test-model") ?(response_text = "fresh key works")
    ?(chunk_model = served_model) ?(metadata = false) ?(fail_completions = 0)
    ?(drop_completions = 0) ?(fail_models = 0) ?(drop_models = 0) ?request_log () =
  let server = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.bind server (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen server 8;
  let port =
    match Unix.getsockname server with
    | Unix.ADDR_INET (_, port) -> port
    | Unix.ADDR_UNIX _ -> failwith "expected an inet listener"
  in
  let pid = Unix.fork () in
  if pid = 0 then begin
    let completions = ref 0 in
    let models = ref 0 in
    let rec serve () =
      let client, _ = Unix.accept server in
      let dropped = ref false in
      let reset_connection () =
        dropped := true;
        (try Unix.setsockopt_optint client Unix.SO_LINGER (Some 0) with Unix.Unix_error _ -> ());
        Unix.close client
      in
      (try
         let head = read_http_head client in
         Option.iter
           (fun path ->
             let fd = Unix.openfile path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_APPEND ] 0o600 in
             Fun.protect
               ~finally:(fun () -> Unix.close fd)
               (fun () -> write_all fd (head ^ "\n")))
           request_log;
         let lower = String.lowercase_ascii head in
         let authorized =
           contains_substring ~sub:"\r\nauthorization: bearer current\r\n" lower
         in
         let line_end = Option.value (String.index_opt head '\r') ~default:(String.length head) in
         let request_line = String.sub head 0 line_end in
         let path =
           match String.split_on_char ' ' request_line with
           | _ :: path :: _ -> path
           | _ -> ""
         in
         if not authorized then
           http_response client 401 "application/json"
             "{\"error\":{\"message\":\"unknown user\"}}"
         else
           match path with
           | "/v1/models" ->
               incr models;
               if !models <= drop_models then reset_connection ()
               else if !models <= drop_models + fail_models then
                 http_response client 500 "application/json"
                   "{\"error\":{\"message\":\"transient model failure\"}}"
               else
                 http_response client 200 "application/json"
                   "{\"data\":[{\"id\":\"test-model\"}]}"
           | "/v1/chat/completions" ->
               incr completions;
               if !completions <= drop_completions then reset_connection ()
               else if !completions <= drop_completions + fail_completions then
                 http_response client 500 "application/json"
                   "{\"error\":{\"message\":\"transient failure\"}}"
               else
               let event =
                 Printf.sprintf
                   "{\"id\":\"response\",\"model\":%s,\"choices\":[{\"delta\":{\"content\":%s},\"finish_reason\":\"stop\"}],\"usage\":{\"prompt_tokens\":1,\"completion_tokens\":1}}"
                   (Jsonu.to_string (`String chunk_model))
                   (Jsonu.to_string (`String response_text))
               in
               let metadata_event =
                 if metadata then
                   let event =
                     Printf.sprintf
                       "{\"id\":\"response\",\"model\":%s,\"choices\":[],\"openrouter_metadata\":{\"requested\":\"openrouter/auto\",\"endpoints\":{\"available\":[{\"model\":%s,\"selected\":true}]}}}"
                       (Jsonu.to_string (`String chunk_model))
                       (Jsonu.to_string (`String served_model))
                   in
                   "data: " ^ event ^ "\n\n"
                 else ""
               in
               http_response client 200 "text/event-stream"
                 ("data: " ^ event ^ "\n\n" ^ metadata_event ^ "data: [DONE]\n\n")
           | _ -> http_response client 404 "text/plain" "not found"
       with _ -> ());
      if not !dropped then Unix.close client;
      serve ()
    in
    (try serve () with _ -> Unix._exit 0)
  end;
  (pid, port, server)

let stop_auth_server (pid, _, server) =
  (try Unix.close server with Unix.Unix_error _ -> ());
  (try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ());
  try ignore (Unix.waitpid [] pid) with Unix.Unix_error _ -> ()

let test_e2e_current_credentials () =
  let server = spawn_auth_server () in
  Fun.protect
    ~finally:(fun () -> stop_auth_server server)
    (fun () ->
      let _, port, _ = server in
      with_integration "current-credentials" (fun t ->
          let common =
            [
              ( "AGENTD_PROVIDERS_AUTHTEST_BASE_URL",
                Printf.sprintf "http://127.0.0.1:%d/v1" port );
              ("AGENTD_PROVIDERS_AUTHTEST_API_KEY_ENV", "AUTHTEST_API_KEY");
              ("AGENTD_PROVIDERS_AUTHTEST_DEFAULT_MODEL", "test-model");
              ("AGENTD_TRACE", Filename.concat t.root "provider-trace.log");
            ]
          in
          let stale =
            agentd_do t [ "--provider"; "authtest"; "hello" ]
              (common @ [ ("AUTHTEST_API_KEY", "stale") ])
          in
          check int "the stale key is rejected" 1 (exit_code stale);
          check bool "the fixture reports HTTP 401" true
            (contains_substring ~sub:"HTTP 401" stale.stderr);
          let daemon_id () =
            with_env_var "XDG_RUNTIME_DIR" t.runtime (fun () ->
                match Registry.owner_of t.proj with
                | Some daemon -> Some daemon.Registry.id
                | None -> None)
          in
          let first_id = daemon_id () in
          check bool "the stale daemon remains running" true (first_id <> None);
          let input = Filename.concat t.root "shell-input" in
          write_file input "hello\n";
          let current =
            agentd_shell ~stdin_path:input t [ "--provider"; "authtest" ]
              (common @ [ ("AUTHTEST_API_KEY", "current") ])
          in
          check int "the current key succeeds in the shell" 0 (exit_code current);
          check string "the shell receives the provider response" "fresh key works\n"
            current.stdout;
          check bool "the existing daemon is reused" true (daemon_id () = first_id);
          with_env_var "XDG_STATE_HOME" t.state (fun () ->
              let loaded = Option.get (Session.newest ~cwd:t.proj) in
              let recorded =
                Option.value (Paths.read_file_opt loaded.Session.path) ~default:""
              in
              check bool "the key is absent from the session" false
                (contains_substring ~sub:"Bearer current" recorded
                || contains_substring ~sub:"api_key" recorded));
          let trace =
            Option.value
              (Paths.read_file_opt (Filename.concat t.root "provider-trace.log"))
              ~default:""
          in
          check bool "the key is absent from the provider trace" false
            (contains_substring ~sub:"Bearer current" trace
            || contains_substring ~sub:"api_key" trace)))

(* A transient provider failure is announced on stderr once per attempt, whether the client
   streams plain text or records. *)
let test_e2e_retry_notice () =
  let common port =
    [
      ("AGENTD_PROVIDERS_AUTHTEST_BASE_URL", Printf.sprintf "http://127.0.0.1:%d/v1" port);
      ("AGENTD_PROVIDERS_AUTHTEST_API_KEY_ENV", "AUTHTEST_API_KEY");
      ("AGENTD_PROVIDERS_AUTHTEST_DEFAULT_MODEL", "test-model");
      ("AGENTD_HTTP_RETRY_BASE", "10ms");
      ("AUTHTEST_API_KEY", "current");
    ]
  in
  let server = spawn_auth_server ~fail_completions:1 () in
  Fun.protect
    ~finally:(fun () -> stop_auth_server server)
    (fun () ->
      let _, port, _ = server in
      with_integration "retry-notice-plain" (fun t ->
          let plain = agentd_do t [ "--provider"; "authtest"; "hello" ] (common port) in
          check int "the retried run succeeds" 0 (exit_code plain);
          check bool "plain output carries the answer" true
            (contains_substring ~sub:"fresh key works" plain.stdout);
          check int "plain output announces the retry once" 1
            (count_substring ~sub:"retrying (attempt 1/" plain.stderr)));
  let server = spawn_auth_server ~fail_completions:1 () in
  Fun.protect
    ~finally:(fun () -> stop_auth_server server)
    (fun () ->
      let _, port, _ = server in
      with_integration "retry-notice-record" (fun t ->
          let json =
            agentd_do t [ "--provider"; "authtest"; "--json"; "hello" ] (common port)
          in
          check int "the recorded run succeeds" 0 (exit_code json);
          check int "record output announces the retry once" 1
            (count_substring ~sub:"retrying (attempt 1/" json.stderr);
          check bool "the record stream carries the retry record" true
            (List.exists
               (fun j -> Jsonu.get_string "type" j = Some "retry")
               (json_lines json.stdout))))

(* Network outages: a dropped catalog or completion connection is retried, exhausted retries
   fail with a transport error instead of an exception, and the daemon keeps serving after the
   provider becomes unreachable. *)
let unused_port () =
  let socket = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.bind socket (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  let port =
    match Unix.getsockname socket with
    | Unix.ADDR_INET (_, port) -> port
    | Unix.ADDR_UNIX _ -> failwith "expected an inet listener"
  in
  Unix.close socket;
  port

let test_e2e_network_outage () =
  let common port =
    [
      ("AGENTD_PROVIDERS_AUTHTEST_BASE_URL", Printf.sprintf "http://127.0.0.1:%d/v1" port);
      ("AGENTD_PROVIDERS_AUTHTEST_API_KEY_ENV", "AUTHTEST_API_KEY");
      ("AGENTD_PROVIDERS_AUTHTEST_DEFAULT_MODEL", "test-model");
      ("AGENTD_HTTP_RETRY_BASE", "10ms");
      ("AGENTD_HTTP_MAX_RETRIES", "2");
      ("AUTHTEST_API_KEY", "current");
    ]
  in
  let server = spawn_auth_server ~drop_models:1 () in
  Fun.protect
    ~finally:(fun () -> stop_auth_server server)
    (fun () ->
      let _, port, _ = server in
      with_integration "outage-models" (fun t ->
          let result = agentd_do t [ "--provider"; "authtest"; "hello" ] (common port) in
          check int "the run recovers from a dropped catalog request" 0 (exit_code result);
          check bool "the answer arrives after the catalog retry" true
            (contains_substring ~sub:"fresh key works" result.stdout)));
  let server = spawn_auth_server ~drop_completions:1 () in
  Fun.protect
    ~finally:(fun () -> stop_auth_server server)
    (fun () ->
      let _, port, _ = server in
      with_integration "outage-completion" (fun t ->
          let result = agentd_do t [ "--provider"; "authtest"; "hello" ] (common port) in
          check int "the run recovers from a dropped completion connection" 0
            (exit_code result);
          check bool "the answer arrives after the completion retry" true
            (contains_substring ~sub:"fresh key works" result.stdout);
          check int "the completion retry is announced once" 1
            (count_substring ~sub:"retrying (attempt 1/" result.stderr);
          check bool "the retry notice names the connection failure" true
            (contains_substring ~sub:"connection" result.stderr)));
  let server = spawn_auth_server ~drop_completions:100 () in
  Fun.protect
    ~finally:(fun () -> stop_auth_server server)
    (fun () ->
      let _, port, _ = server in
      with_integration "outage-exhausted" (fun t ->
          let result = agentd_do t [ "--provider"; "authtest"; "hello" ] (common port) in
          check int "an unreachable completion endpoint fails the run" 1 (exit_code result);
          check int "each completion retry is announced" 2
            (count_substring ~sub:"retrying (attempt " result.stderr);
          check bool "the error names the connection failure" true
            (contains_substring ~sub:"connection" result.stderr);
          check bool "no raw Eio exception leaks" false
            (contains_substring ~sub:"Eio.Io" result.stderr)));
  let port = unused_port () in
  with_integration ~script_text:"text back online\nend-turn\n" "outage-preflight" (fun t ->
      let result = agentd_do t [ "--provider"; "authtest"; "hello" ] (common port) in
      check int "an unreachable provider fails the run" 1 (exit_code result);
      check bool "the error names the connection failure" true
        (contains_substring ~sub:"connection refused" result.stderr);
      check bool "no raw Eio exception leaks" false
        (contains_substring ~sub:"Eio.Io" result.stderr);
      let next = agentd_do t [ "--provider"; "mock"; "hello" ] [] in
      check int "the daemon keeps serving after an outage" 0 (exit_code next);
      check bool "the next prompt succeeds" true
        (contains_substring ~sub:"back online" next.stdout))

let test_e2e_openrouter_auto () =
  let server =
    spawn_auth_server ~served_model:"vendor/routed-model" ~chunk_model:"openrouter/auto"
      ~metadata:true ~response_text:"router works" ()
  in
  Fun.protect
    ~finally:(fun () -> stop_auth_server server)
    (fun () ->
      let _, port, _ = server in
      with_integration "openrouter-auto" (fun t ->
          let trace_path = Filename.concat t.root "openrouter-trace.log" in
          let result =
            agentd_do t
              [
                "--provider"; "openrouter"; "--model"; "openrouter/auto";
                "--verbose"; "--json"; "go";
              ]
              [
                ( "AGENTD_PROVIDERS_OPENROUTER_BASE_URL",
                  Printf.sprintf "http://127.0.0.1:%d/v1" port );
                ("OPENROUTER_API_KEY", "current");
                ("AGENTD_TRACE", trace_path);
              ]
          in
          check int "OpenRouter auto passes preflight" 0 (exit_code result);
          let records = json_lines result.stdout in
          let session =
            List.find (fun j -> Jsonu.get_string "type" j = Some "session") records
          in
          check (option string) "session keeps the router alias" (Some "openrouter/auto")
            (Jsonu.get_string "model" session);
          let final =
            List.find (fun j -> Jsonu.get_string "type" j = Some "result") records
          in
          check (option string) "result reports the routed model" (Some "vendor/routed-model")
            (Jsonu.get_string "model" final);
          check (option string) "result includes the provider-returned model"
            (Some "vendor/routed-model") (Jsonu.get_string "served_model" final);
          check bool "verbose reports the routed model" true
            (contains_substring ~sub:"served model: vendor/routed-model\n" result.stderr);
          let input = Filename.concat t.root "openrouter-input" in
          write_file input "first\nsecond\n";
          let shell =
            agentd_shell ~stdin_path:input t
              [
                "--provider"; "openrouter"; "--model"; "openrouter/auto";
                "--verbose";
              ]
              [
                ( "AGENTD_PROVIDERS_OPENROUTER_BASE_URL",
                  Printf.sprintf "http://127.0.0.1:%d/v1" port );
                ("OPENROUTER_API_KEY", "current");
                ("AGENTD_TRACE", trace_path);
              ]
          in
          check int "interactive router prompts succeed" 0 (exit_code shell);
          check int "verbose shell reports each routed model" 2
            (count_substring ~sub:"served model: vendor/routed-model\n" shell.stderr);
          let trace = Option.value (Paths.read_file_opt trace_path) ~default:"" in
          let lines = String.split_on_char '\n' trace in
          let rec request_bodies = function
            | header :: url :: body :: rest when String.starts_with ~prefix:"[request] " header ->
                (url ^ "\n" ^ body) :: request_bodies rest
            | _ :: rest -> request_bodies rest
            | [] -> []
          in
          let requests = request_bodies lines in
          check int "three provider requests" 3 (List.length requests);
          List.iter
            (fun request ->
              check bool "request keeps the router alias" true
                (contains_substring ~sub:"\"model\":\"openrouter/auto\"" request))
            requests))

let test_e2e_openrouter_attribution () =
  let request_dir = temp_dir "agentd-openrouter-headers" in
  let request_log = Filename.concat request_dir "requests.log" in
  let server = spawn_auth_server ~request_log () in
  Fun.protect
    ~finally:(fun () ->
      stop_auth_server server;
      rm_rf request_dir)
    (fun () ->
      let _, port, _ = server in
      with_integration "openrouter-attribution" (fun t ->
          let result =
            agentd_do t [ "--provider"; "openrouter"; "hello" ]
              [
                ( "AGENTD_PROVIDERS_OPENROUTER_BASE_URL",
                  Printf.sprintf "http://127.0.0.1:%d/v1" port );
                ("OPENROUTER_API_KEY", "current");
              ]
          in
          check int "OpenRouter discovery and completion succeed" 0 (exit_code result);
          let requests =
            Option.value (Paths.read_file_opt request_log) ~default:""
            |> String.lowercase_ascii
          in
          check int "the title accompanies discovery and completion" 2
            (count_substring ~sub:"\r\nx-title: agentd\r\n" requests);
          check int "the project referer accompanies discovery and completion" 2
            (count_substring
               ~sub:"\r\nhttp-referer: https://phikal.github.io/agentd/\r\n"
               requests);
          check int "routing metadata accompanies discovery and completion" 2
            (count_substring ~sub:"\r\nx-openrouter-metadata: enabled\r\n" requests)))

(* A piped prompt becomes the prompt. *)
let test_e2e_stdin_prompt () =
  with_integration ~script_text:"text stdin answer\nend-turn\n" "stdin" (fun t ->
      let prompt_file = Filename.concat t.root "prompt.txt" in
      write_file prompt_file "explain this\n";
      let piped = agentd_do ~stdin_path:prompt_file t [ "--provider"; "mock"; "--json" ] [] in
      check int "stdin run exit 0" 0 (exit_code piped);
      let records = json_lines piped.stdout in
      let user_record =
        List.find_opt (fun j -> Jsonu.get_string "kind" j = Some "user") records
      in
      check (option string) "stdin became the prompt" (Some "explain this")
        (Option.bind user_record (fun j -> Jsonu.get_string "text" j));
      let result_record =
        List.find (fun j -> Jsonu.get_string "type" j = Some "result") records
      in
      check (option string) "stdin run answers" (Some "stdin answer")
        (Jsonu.get_string "text" result_record);
      check bool "stdin run records a session" true
        (Jsonu.get_string "session_id" result_record <> None);
      with_env_var "XDG_STATE_HOME" t.state (fun () ->
          check int "the run has a session file" 1
            (List.length (Session.list ~cwd:t.proj))))

(* Piped input is appended after positional prompt arguments as context. *)
let test_e2e_stdin_context () =
  with_integration ~script_text:"text reviewed\nend-turn\n" "stdin-context" (fun t ->
      let input = Filename.concat t.root "diff.txt" in
      write_file input "diff --git a/x b/x\n+changed\n";
      let result =
        agentd_do ~stdin_path:input t [ "--provider"; "mock"; "--json"; "review these changes" ] []
      in
      check int "argument and stdin exit 0" 0 (exit_code result);
      let user_record =
        List.find_opt (fun j -> Jsonu.get_string "kind" j = Some "user") (json_lines result.stdout)
      in
      check (option string) "positional prompt followed by piped context"
        (Some "review these changes\n\ndiff --git a/x b/x\n+changed")
        (Option.bind user_record (fun j -> Jsonu.get_string "text" j)))

(* A consumer that exits early closes the pipe: agentctl do stops quietly instead of dumping an
   uncaught Broken pipe exception and exiting 125. *)
let test_e2e_closed_stdout () =
  with_integration ~script_text:"text hello\nend-turn\n" "closed-stdout" (fun t ->
      let result =
        agentd_do ~closed_stdout:true t [ "--provider"; "mock"; "--json"; "hi" ] []
      in
      check int "a closed pipe exits cleanly" 0 (exit_code result);
      check bool "no broken-pipe diagnostics" false
        (contains_substring ~sub:"Broken pipe" result.stderr);
      check bool "no internal-error diagnostics" false
        (contains_substring ~sub:"internal error" result.stderr))

(* Errors that name a missing input or provider also point at the next command to try. *)
let test_e2e_actionable_errors () =
  with_integration
    ~script_text:"text hi\nend-turn\ntext hi\nend-turn\n"
    "actionable-errors" (fun t ->
      let no_prompt = agentd_do t [] [] in
      check int "a missing prompt exits 2" 2 (exit_code no_prompt);
      check bool "the missing prompt names a way forward" true
        (contains_substring ~sub:"no prompt provided" no_prompt.stderr
        && contains_substring ~sub:"agentctl shell" no_prompt.stderr);
      (* --continue on a directory without a session starts one instead of failing, so
         clients never have to track whether a session exists. *)
      let continued = agentd_do t [ "--provider"; "mock"; "--continue"; "--json"; "hi" ] [] in
      check int "--continue without a session exits 0" 0 (exit_code continued);
      let continued_result =
        List.find
          (fun j -> Jsonu.get_string "type" j = Some "result")
          (json_lines continued.stdout)
      in
      check (option string) "--continue without a session completes" (Some "complete")
        (Jsonu.get_string "outcome" continued_result);
      check bool "--continue without a session starts one" true
        (Option.is_some (Jsonu.get_string "session_id" continued_result));
      let no_provider = agentd_do t [ "hi" ] [] in
      check int "a missing provider exits 1" 1 (exit_code no_provider);
      check bool "the missing provider names the variables" true
        (contains_substring ~sub:"no provider configured or available" no_provider.stderr
        && contains_substring ~sub:"OPENAI_API_KEY" no_provider.stderr
        && contains_substring ~sub:"AGENTD_PROVIDER" no_provider.stderr);
      let run = agentd_do t [ "--provider"; "mock"; "hi" ] [] in
      check int "the mock run starts a daemon" 0 (exit_code run))

(* A provider error ends the run with outcome=error and a nonzero exit status. *)
let test_e2e_error_outcome () =
  with_integration ~script_text:"error upstream is down\nend-turn\n" "error-outcome" (fun t ->
      let result = agentd_do t [ "--provider"; "mock"; "--json"; "hi" ] [] in
      check int "a provider error exits 1" 1 (exit_code result);
      let records = json_lines result.stdout in
      let result_record =
        List.find (fun j -> Jsonu.get_string "type" j = Some "result") records
      in
      check (option string) "outcome is error" (Some "error")
        (Jsonu.get_string "outcome" result_record);
      check (option string) "the error message is reported" (Some "upstream is down")
        (Jsonu.get_string "error" result_record);
      (* Without --json the failure is reported on stderr. *)
      let plain = agentd_do t [ "--provider"; "mock"; "hi" ] [] in
      check int "a plain error run exits 1" 1 (exit_code plain);
      check string "a failed plain run prints nothing on stdout" "" plain.stdout;
      check bool "stderr names the error" true
        (contains_substring ~sub:"agentctl: upstream is down" plain.stderr))

(* max_turns stops an unattended run: the outcome is max_turns and the exit status is 1. *)
let test_e2e_max_turns () =
  with_integration
    ~script_text:"tool bash {\"command\": \"echo hi\"}\nend-turn\ntext never\nend-turn\n"
    "max-turns" (fun t ->
      write_file (Filename.concat t.config "agentd/config.sh")
        "export AGENTD_MAX_TURNS=1\n";
      let result = agentd_do t [ "--provider"; "mock"; "--json"; "loop" ] [] in
      check int "max_turns exits 1" 1 (exit_code result);
      let records = json_lines result.stdout in
      let result_record =
        List.find (fun j -> Jsonu.get_string "type" j = Some "result") records
      in
      check (option string) "outcome is max_turns" (Some "max_turns")
        (Jsonu.get_string "outcome" result_record);
      check (option int) "stopped after one turn" (Some 1) (Jsonu.get_int "turns" result_record);
      check bool "the tool call ran before the stop" true
        (List.exists (fun j -> Jsonu.get_string "kind" j = Some "tool_result") records))

(* agentctl do --continue resumes the newest session with its recorded selection. *)
let test_e2e_continue () =
  with_integration
    ~script_text:"text first answer\nend-turn\ntext continued answer\nend-turn\ntext continued answer\nend-turn\n"
    "do-continue" (fun t ->
      let first = agentd_do t [ "--provider"; "mock"; "-m"; "fast-model"; "--json"; "hi" ] [] in
      check int "first run exit 0" 0 (exit_code first);
      let first_session =
        List.find (fun j -> Jsonu.get_string "type" j = Some "session") (json_lines first.stdout)
      in
      check (option string) "model recorded" (Some "fast-model")
        (Jsonu.get_string "model" first_session);
      let session_id = Option.get (Jsonu.get_string "id" first_session) in
      let second = agent_continue t [ "--json"; "again" ] [] in
      check int "--continue exit 0" 0 (exit_code second);
      let second_session =
        List.find (fun j -> Jsonu.get_string "type" j = Some "session") (json_lines second.stdout)
      in
      check (option string) "--continue uses the same session" (Some session_id)
        (Jsonu.get_string "id" second_session);
      check (option string) "the resumed selection is kept" (Some "fast-model")
        (Jsonu.get_string "model" second_session);
      let second_result =
        List.find (fun j -> Jsonu.get_string "type" j = Some "result") (json_lines second.stdout)
      in
      check (option string) "the follow-up answered" (Some "continued answer")
        (Jsonu.get_string "text" second_result);
      (* With no prompt or stdin, continue the newest session instead of rejecting the call.
         Empty redirected input takes the same path. *)
      let empty_input = Filename.concat t.root "empty-input" in
      write_file empty_input "";
      let continued = agent_continue ~stdin_path:empty_input t [ "--json" ] [] in
      check int "promptless --continue exit 0" 0 (exit_code continued);
      let continued_records = json_lines continued.stdout in
      let continued_session =
        List.find_opt (fun j -> Jsonu.get_string "type" j = Some "session") continued_records
      in
      check (option string) "promptless run reuses the latest session" (Some session_id)
        (Option.bind continued_session (fun j -> Jsonu.get_string "id" j));
      check bool "promptless run records a continuation" true
        (List.exists
           (fun j ->
             Jsonu.get_string "kind" j = Some "user"
             && Jsonu.get_string "origin" j = Some "continuation")
           continued_records);
      let third_result =
        List.find (fun j -> Jsonu.get_string "type" j = Some "result") continued_records
      in
      check (option string) "promptless continuation answers" (Some "continued answer")
        (Jsonu.get_string "text" third_result);
      let do_help = agentd_do t [ "--help" ] [] in
      check int "agentctl do help exits 0" 0 (exit_code do_help);
      check bool "agentctl do help omits --resume" false
        (contains_substring ~sub:"--resume" do_help.stdout))

(* Piped REPL input produces no prompt text on stdout, and escape sequences in a line are
   removed before the line becomes a prompt. *)
let test_e2e_repl_piped_input () =
  with_integration ~script_text:"text answer\nend-turn\n" "repl-piped" (fun t ->
      let input = Filename.concat t.root "repl-input.txt" in
      let verbose =
        agentd_shell ~stdin_path:"/dev/null" t [ "-v"; "-p"; "mock"; "-m"; "example" ] []
      in
      check int "verbose shell exit 0" 0 (exit_code verbose);
      check string "no startup text on stdout" "" verbose.stdout;
      check bool "selection before any prompt" true
        (String.starts_with ~prefix:"provider: mock\nmodel: example\n" verbose.stderr);
      write_file input "hello\027[A world\n";
      let result = agentd_shell ~stdin_path:input t [ "--provider"; "mock" ] [] in
      check int "shell exit 0" 0 (exit_code result);
      check string "no prompt text on stdout" "answer\n" result.stdout;
      with_env_var "XDG_STATE_HOME" t.state (fun () ->
          match Session.newest ~cwd:t.proj with
          | None -> fail "expected a session file"
          | Some session ->
              let user_texts =
                List.filter_map
                  (function Types.User { text; _ } -> Some text | _ -> None)
                  session.Session.items
              in
              check (list string) "arrow key bytes are removed from the prompt"
                [ "hello world" ] user_texts))

(* 'shell --no-daemon' runs the daemon in the shell process itself: it is registered while the
   shell is alive and gone once the shell exits, and a daemon that already inhabits the
   directory is reported rather than shadowed. *)
let test_e2e_no_daemon_shell () =
  with_integration ~script_text:"text in process\nend-turn\n" "no-daemon" (fun t ->
      let input = Filename.concat t.root "repl-input.txt" in
      write_file input "hello\n";
      let result = agentd_shell ~stdin_path:input t [ "--provider"; "mock"; "--no-daemon" ] [] in
      check int "no-daemon shell exit 0" 0 (exit_code result);
      check string "no-daemon shell answers the prompt" "in process\n" result.stdout;
      let listed = agentctl t [ "list"; "--json" ] [] in
      check int "list exit 0" 0 (exit_code listed);
      check string "the daemon exits with the shell" "" listed.stdout;
      let seeded = agentd_do t [ "--provider"; "mock"; "hello" ] [] in
      check int "seed a daemon in the directory" 0 (exit_code seeded);
      let conflict =
        agentd_shell ~stdin_path:"/dev/null" t [ "--provider"; "mock"; "--no-daemon" ] []
      in
      check int "no-daemon shell refuses to start beside a daemon" 1 (exit_code conflict);
      check bool "the conflict names the inhabiting daemon" true
        (contains_substring ~sub:"already inhabits" conflict.stderr);
      (* A daemon rooted at an ancestor inhabits the subdirectory too, so a shell there must
         report it instead of starting a nested daemon that would shadow it. *)
      let sub = Filename.concat t.proj "sub" in
      Unix.mkdir sub 0o755;
      let nested =
        run_proc ~prog:t.agentctl
          ~args:[ "shell"; "--provider"; "mock"; "--no-daemon" ]
          ~env:(env_of t []) ~cwd:sub ()
      in
      check int "no-daemon shell refuses to shadow an ancestor daemon" 1 (exit_code nested);
      check bool "the conflict names the ancestor daemon" true
        (contains_substring ~sub:"already inhabits" nested.stderr))

(* The daemon serving a --no-daemon shell is the shell process itself, not a child. *)
let test_e2e_no_daemon_shell_pid () =
  with_integration ~script_text:"delay 4000\ntext slow answer\nend-turn\n" "no-daemon-pid"
    (fun t ->
      let io_dir = temp_dir "agentd-no-daemon" in
      let input = Filename.concat t.root "repl-input.txt" in
      write_file input "hello\n";
      let pid =
        spawn_proc ~stdin_path:input ~prog:t.agentctl
          ~args:[ "shell"; "--provider"; "mock"; "--no-daemon" ]
          ~env:(env_of t []) ~cwd:t.proj
          ~out_path:(Filename.concat io_dir "stdout")
          ~err_path:(Filename.concat io_dir "stderr") ()
      in
      let registered = ref false in
      let deadline = Unix.gettimeofday () +. 10. in
      while (not !registered) && Unix.gettimeofday () < deadline do
        let listed = agentctl t [ "list"; "--json" ] [] in
        List.iter
          (fun j ->
            match Jsonu.get_int "pid" j with
            | Some p when p = pid -> registered := true
            | _ -> ())
          (json_lines listed.stdout);
        if not !registered then Unix.sleepf 0.05
      done;
      check bool "the shell process is the registered daemon" true !registered;
      let result = read_proc_result io_dir pid 30. in
      check int "no-daemon shell exit 0" 0 (exit_code result);
      check string "no-daemon shell answers the prompt" "slow answer\n" result.stdout;
      let listed = agentctl t [ "list"; "--json" ] [] in
      check string "the daemon exits with the shell" "" listed.stdout)

(* 'agentctl shell' continues the directory's newest session: the conversation of an earlier
   run, or of an earlier shell, carries over without 'agentctl do --continue'. *)
let test_e2e_shell_resumes () =
  let script =
    "text first answer\nend-turn\ntext second answer\nend-turn\ntext third answer\nend-turn\n"
  in
  with_integration ~script_text:script "shell-resumes" (fun t ->
      let first = agentd_do t [ "--provider"; "mock"; "-m"; "fast-model"; "--json"; "one" ] [] in
      check int "first run exit 0" 0 (exit_code first);
      let session_id =
        List.find_map
          (fun j ->
            if Jsonu.get_string "type" j = Some "session" then Jsonu.get_string "id" j
            else None)
          (json_lines first.stdout)
      in
      let input = Filename.concat t.root "shell-input.txt" in
      write_file input "two\n";
      let shell = agentd_shell ~stdin_path:input t [ "--provider"; "mock" ] [] in
      check int "shell exit 0" 0 (exit_code shell);
      check string "the shell answers its prompt" "second answer\n" shell.stdout;
      (* A second shell in the same directory continues the same conversation. *)
      write_file input "three\n";
      let again = agentd_shell ~stdin_path:input t [ "--provider"; "mock" ] [] in
      check int "second shell exit 0" 0 (exit_code again);
      check string "the second shell answers its prompt" "third answer\n" again.stdout;
      with_env_var "XDG_STATE_HOME" t.state (fun () ->
          match Session.newest ~cwd:t.proj with
          | None -> fail "expected a session file"
          | Some session ->
              check (option string) "both shells continued the first session" session_id
                (Some session.Session.header.id);
              check (option string) "the resumed selection is kept" (Some "fast-model")
                session.Session.last_selection.Selection.model;
              let user_texts =
                List.filter_map
                  (function Types.User { text; _ } -> Some text | _ -> None)
                  session.Session.items
              in
              check (list string) "the prompts share one conversation" [ "one"; "two"; "three" ]
                user_texts);
      let rec session_files path =
        if not (Sys.file_exists path) then []
        else if Sys.is_directory path then
          Array.to_list (Sys.readdir path)
          |> List.concat_map (fun name -> session_files (Filename.concat path name))
        else if Filename.check_suffix path ".jsonl" then [ path ]
        else []
      in
      check int "the directory keeps one session" 1
        (List.length (session_files (Filename.concat t.state "agentd"))))

(* 'repl' is accepted as an alias for 'shell'. *)
let test_e2e_repl_alias () =
  with_integration ~script_text:"text alias answer\nend-turn\n" "repl-alias" (fun t ->
      let input = Filename.concat t.root "repl-input.txt" in
      write_file input "hello\n";
      let result = agentctl ~stdin_path:input t [ "repl"; "--provider"; "mock" ] [] in
      check int "repl exit 0" 0 (exit_code result);
      check string "repl answers the piped prompt" "alias answer\n" result.stdout;
      let helped = agentctl t [ "repl"; "--help" ] [] in
      check int "agentctl repl --help exits 0" 0 (exit_code helped);
      check bool "repl help describes shell" true
        (contains_substring ~sub:"agentctl shell - " helped.stdout))

let test_e2e_repl_shell_escapes () =
  with_integration ~script_text:"text first answer\nend-turn\ntext second answer\nend-turn\n"
    "repl-shell" (fun t ->
      let input = Filename.concat t.root "repl-input.txt" in
      write_file input
        "!printf kept-output; pwd\nquestion one\n!!printf unkept-output\nquestion two\n";
      let result =
        agentd_shell ~stdin_path:input t [ "--provider"; "mock" ] []
      in
      check int "shell exit 0" 0 (exit_code result);
      check bool "kept shell output is printed" true
        (contains_substring ~sub:"kept-output" result.stdout);
      check bool "unkept shell output is printed" true
        (contains_substring ~sub:"unkept-output" result.stdout);
      check bool "both prompts answered" true
        (contains_substring ~sub:"first answer" result.stdout
        && contains_substring ~sub:"second answer" result.stdout);
      with_env_var "XDG_STATE_HOME" t.state (fun () ->
          let user_texts =
            match Session.newest ~cwd:t.proj with
            | None -> fail "expected a session file"
            | Some session ->
                List.filter_map
                  (function
                    | Types.User { text; _ } -> Some text
                    | _ -> None)
                  session.Session.items
          in
          match user_texts with
          | first :: second :: _ ->
              check bool "kept context reaches the next prompt" true
                (contains_substring ~sub:"question one" first
                && contains_substring ~sub:"$ printf kept-output; pwd" first
                && contains_substring ~sub:"kept-output" first
                && contains_substring ~sub:t.proj first);
              check string "unkept context is not forwarded" "question two" second
          | _ -> fail "expected two user prompts"))

(* In a terminal, agentctl shell re-executes itself under rlwrap when that is installed, so arrow
   keys edit the current line and Up recalls a prompt. The history lives under the state
   directory. *)
let test_e2e_repl_rlwrap () =
  match (Paths.which "rlwrap", Paths.which "python3") with
  | Some _, Some python ->
      with_integration ~script_text:"text first answer\nend-turn\ntext second answer\nend-turn\n"
        "repl-rlwrap" (fun t ->
          let harness = Filename.concat t.root "drive.py" in
          write_file harness
            {|import fcntl, os, pty, re, select, struct, sys, termios, time
shell, cwd, state = sys.argv[1], sys.argv[2], sys.argv[3]
extra = sys.argv[4:]
os.chdir(cwd)
os.environ["TERM"] = "xterm"
os.environ.pop("INSIDE_EMACS", None)
pid, fd = pty.fork()
if pid == 0:
    os.execvp(shell, [shell] + extra)
fcntl.ioctl(fd, termios.TIOCSWINSZ, struct.pack("HHHH", 24, 80, 0, 0))
out = b""
def pump(seconds):
    global out
    end = time.time() + seconds
    while time.time() < end:
        ready, _, _ = select.select([fd], [], [], 0.05)
        if ready:
            try:
                out += os.read(fd, 65536)
            except OSError:
                return
def plain():
    return re.sub(r"\x1b\[[0-9;?]*[A-Za-z]|\x1b[()][A-Za-z0-9]|\x1b[=>]", "", out.decode(errors="replace"))
def screen_lines(data):
    # A minimal screen model: enough CR, LF, backspace, cursor-right, and clear-to-EOL
    # to see what is left on a prompt line when rlwrap redisplays it after Enter.
    lines = []
    line = []
    col = 0
    i = 0
    n = len(data)
    while i < n:
        c = data[i]
        if c == "\r":
            col = 0
            i += 1
        elif c == "\n":
            lines.append("".join(line).rstrip())
            line = []
            col = 0
            i += 1
        elif c == "\x08":
            if col > 0:
                col -= 1
            i += 1
        elif c == "\x07":
            i += 1
        elif c == "\x1b":
            if i + 1 < n and data[i + 1] == "]":
                j = i + 2
                while j < n and data[j] not in "\x07\x1b":
                    j += 1
                i = j + 1 if j < n else j
            elif i + 1 < n and data[i + 1] == "[":
                j = i + 2
                while j < n and not ("@" <= data[j] <= "~"):
                    j += 1
                params = data[i + 2:j]
                final = data[j] if j < n else ""
                if final == "C":
                    col += int(params) if params.isdigit() else 1
                elif final == "D":
                    col = max(0, col - (int(params) if params.isdigit() else 1))
                elif final == "K" and params in ("", "0"):
                    del line[col:]
                i = j + 1
            else:
                i += 2
        else:
            while len(line) < col:
                line.append(" ")
            if col < len(line):
                line[col] = c
            else:
                line.append(c)
            col += 1
            i += 1
    if line:
        lines.append("".join(line))
    return lines
pump(2.0)
os.write(fd, b"first prompt\r")
deadline = time.time() + 20
while time.time() < deadline and "first answer" not in plain():
    pump(0.2)
# Up recalls the previous prompt, so pressing Enter again sends it unchanged.
os.write(fd, b"\x1b[A")
pump(0.3)
os.write(fd, b"\r")
deadline = time.time() + 20
while time.time() < deadline and "second answer" not in plain():
    pump(0.2)
os.write(fd, b"\x04")
status = None
deadline = time.time() + 5
while time.time() < deadline:
    pump(0.1)
    got, st = os.waitpid(pid, os.WNOHANG)
    if got:
        status = os.waitstatus_to_exitcode(st)
        break
if status is None:
    os.kill(pid, 9)
    os.waitpid(pid, 0)
print("exit=%s" % status)
print("first=%s" % ("first answer" in plain()))
print("second=%s" % ("second answer" in plain()))
print("prompts=%s" % "|".join(l for l in screen_lines(out.decode(errors="replace")) if l.startswith("> ")))
history = os.path.join(state, "agentd", "shell_history")
print("history=%s" % (open(history).read().strip() if os.path.exists(history) else "missing"))
|};
          let result =
            run_proc ~timeout:60. ~prog:python
              ~args:[ harness; alias t "flash" t.agentctl; t.proj; t.state; "shell" ]
              ~env:(env_of t
                      [ ("AGENTD_PROVIDERS_MOCK_DEFAULT_MODEL", "mock-flash-v2") ])
              ~cwd:t.proj ()
          in
          let out = result.stdout in
          let has line = contains_substring ~sub:line out in
          check int "driver exits 0" 0 (exit_code result);
          check bool "rlwrapped shell exits cleanly on EOF" true (has "exit=0");
          check bool "both prompts were answered" true (has "first=True" && has "second=True");
          check bool "rlwrap history records the prompt" true (has "history=first prompt");
          (* The completion bell and OSC 9 notifications are written before the transcript's
             last newline; left after it, rlwrap would count them into the prompt width and
             redraw the line shifted, duplicating its first letter on Enter. *)
          check bool "Enter does not duplicate the prompt's first letter" true
            (has "prompts=> first prompt|> first prompt");
          check bool "the shell did not fall back to a plain reader" false
            (contains_substring ~sub:"rlwrap: warning" result.stderr);
          with_env_var "XDG_STATE_HOME" t.state (fun () ->
              match Session.newest ~cwd:t.proj with
              | None -> fail "expected a session file"
              | Some session ->
                  check (option string) "rlwrap preserves the shell provider alias"
                    (Some "mock") session.Session.last_selection.Selection.provider;
                  check (option string) "rlwrap preserves the shell model alias"
                    (Some "mock-flash-v2") session.Session.last_selection.Selection.model;
                  let user_texts =
                    List.filter_map
                      (function Types.User { text; _ } -> Some text | _ -> None)
                      session.Session.items
                  in
                  check (list string) "Up recalled the previous prompt without arrow bytes"
                    [ "first prompt"; "first prompt" ] user_texts))
  | _ -> ()

(* While a prompt runs, SIGQUIT detaches the shell from it: the shell exits 0, the daemon
   finishes the prompt, and the next shell in the directory attaches to it and prints its
   output before processing its own input. *)
let test_e2e_repl_detach () =
  let script =
    "text partial\ndelay 1200\ntext detached answer\nend-turn\n\
     text later answer\nend-turn\n"
  in
  with_integration ~script_text:script "repl-detach" (fun t ->
      let io_dir = temp_dir "agentd-int-detach" in
      let out_path = Filename.concat io_dir "stdout" in
      let err_path = Filename.concat io_dir "stderr" in
      let input = Filename.concat t.root "detach-input.txt" in
      write_file input "first prompt\n";
      let pid =
        spawn_proc ~stdin_path:input ~prog:t.agentctl
          ~args:[ "shell"; "--provider"; "mock" ] ~env:(env_of t []) ~cwd:t.proj ~out_path
          ~err_path ()
      in
      let wait_for path needle deadline =
        let rec loop () =
          let content = Option.value (Paths.read_file_opt path) ~default:"" in
          if contains_substring ~sub:needle content then true
          else if Unix.gettimeofday () > deadline then false
          else begin
            Unix.sleepf 0.05;
            loop ()
          end
        in
        loop ()
      in
      check bool "the prompt starts streaming" true
        (wait_for out_path "partial" (Unix.gettimeofday () +. 10.));
      Unix.kill pid Sys.sigquit;
      let result = read_proc_result io_dir pid 10. in
      check int "detaching exits 0" 0 (exit_code result);
      check bool "the shell reports the detach" true
        (contains_substring ~sub:"[detached]" result.stderr);
      let session_text () =
        with_env_var "XDG_STATE_HOME" t.state (fun () ->
            match Session.newest ~cwd:t.proj with
            | None -> ""
            | Some session ->
                session.Session.items
                |> List.filter_map (function
                     | Types.Assistant { text; _ } -> Some text
                     | _ -> None)
                |> String.concat "\n")
      in
      let deadline = Unix.gettimeofday () +. 10. in
      while
        (not (contains_substring ~sub:"detached answer" (session_text ())))
        && Unix.gettimeofday () < deadline
      do
        Unix.sleepf 0.05
      done;
      check bool "the daemon finishes the detached prompt" true
        (contains_substring ~sub:"detached answer" (session_text ()));
      rm_rf io_dir;
      let input2 = Filename.concat t.root "attach-input.txt" in
      write_file input2 "second prompt\n";
      let second = agentd_shell ~stdin_path:input2 t [ "--provider"; "mock" ] [] in
      check int "the next shell exits 0" 0 (exit_code second);
      check bool "the next shell prints the detached prompt" true
        (contains_substring ~sub:"detached answer" second.stdout);
      check bool "the next shell answers its own prompt" true
        (contains_substring ~sub:"later answer" second.stdout);
      let record = Filename.concat (Filename.concat t.state "agentd") "detached_runs" in
      check bool "the detached run is forgotten after attaching" false
        (Sys.file_exists record))

(* A shell that starts while the directory's session has a prompt running attaches to it and
   prints its output before its own prompts. *)
let test_e2e_repl_attach_running () =
  let script =
    "text running answer\ndelay 2500\nend-turn\ntext second answer\nend-turn\n"
  in
  with_integration ~script_text:script "repl-attach" (fun t ->
      let io_dir = temp_dir "agentd-int-attach" in
      let out_path = Filename.concat io_dir "stdout" in
      let err_path = Filename.concat io_dir "stderr" in
      let pid =
        spawn_proc ~prog:t.agentctl
          ~args:[ "do"; "--provider"; "mock"; "--json"; "first prompt" ]
          ~env:(env_of t []) ~cwd:t.proj ~out_path ~err_path ()
      in
      check bool "the first prompt creates a session" true (wait_for_session t);
      let input = Filename.concat t.root "shell-input.txt" in
      write_file input "second prompt\n";
      let shell = agentd_shell ~stdin_path:input t [ "--provider"; "mock" ] [] in
      let first = read_proc_result io_dir pid 15. in
      check int "the first prompt exits 0" 0 (exit_code first);
      check int "the shell exits 0" 0 (exit_code shell);
      check bool "the shell reattaches to the running prompt" true
        (contains_substring ~sub:"running answer" shell.stdout);
      check bool "the shell answers its own prompt" true
        (contains_substring ~sub:"second answer" shell.stdout))

(* The daemon commands report the protocol generation, list the daemon, and clean up on stop. *)
let test_e2e_daemon_lifecycle () =
  with_integration ~script_text:"text hi\nend-turn\n" "daemon-lifecycle" (fun t ->
      let root = Paths.canonical t.proj in
      check int "status without a daemon exits 1" 1
        (exit_code (agentctl t [ "status"; t.proj ] []));
      check int "the run starts a daemon" 0
        (exit_code (agentd_do t [ "--provider"; "mock"; "hi" ] []));
      let status = agentctl t [ "status"; t.proj ] [] in
      check int "status exit 0" 0 (exit_code status);
      check bool "status reports the root" true (contains_substring ~sub:("root: " ^ root) status.stdout);
      check bool "status reports the protocol generation" true
        (contains_substring ~sub:(Printf.sprintf "protocol: %d" Protocol.version) status.stdout);
      check bool "status reports the version" true (contains_substring ~sub:"version: " status.stdout);
      let listed = agentctl t [ "list" ] [] in
      check bool "list has the daemon" true (contains_substring ~sub:root listed.stdout);
      let stopped = agentctl t [ "stop"; t.proj ] [] in
      check int "stop exit 0" 0 (exit_code stopped);
      check bool "stop names the daemon" true
        (contains_substring ~sub:("stopped daemon inhabiting " ^ root) stopped.stdout);
      check string "list is empty after stop" "no daemons running\n"
        (agentctl t [ "list" ] []).stdout;
      check int "a second stop finds nothing" 1
        (exit_code (agentctl t [ "stop"; t.proj ] [])))

(* The daemon-management commands have machine-readable output: list --json prints one daemon
   object per line and status --json prints the status response as one object. *)
let test_e2e_inspect_json () =
  let script =
    "text first\ndelay 1200\nend-turn\n\
     text second\nend-turn\n"
  in
  with_integration ~script_text:script "inspect-json" (fun t ->
      let root = Paths.canonical t.proj in
      let field key json = Jsonu.member key json in
      (* Without a daemon, status fails without starting one, and list is empty. *)
      check string "list does not start a daemon" "no daemons running\n"
        (agentctl t [ "list" ] []).stdout;
      check string "list --json is empty without daemons" ""
        (agentctl t [ "list"; "--json" ] []).stdout;
      check int "status --json without a daemon exits 1" 1
        (exit_code (agentctl t [ "status"; "--json"; t.proj ] []));
      (* A prompt submitted while another run is active waits for it and is answered after. *)
      let io1 = temp_dir "agentd-int-inspect1" in
      let out1 = Filename.concat io1 "stdout" in
      let err1 = Filename.concat io1 "stderr" in
      let pid1 =
        spawn_proc ~prog:t.agentctl
          ~args:[ "do"; "--provider"; "mock"; "--json"; "one" ]
          ~env:(env_of t []) ~cwd:t.proj ~out_path:out1 ~err_path:err1 ()
      in
      check bool "first run creates a session" true (wait_for_session t);
      Unix.sleepf 0.2;
      let io2 = temp_dir "agentd-int-inspect2" in
      let out2 = Filename.concat io2 "stdout" in
      let err2 = Filename.concat io2 "stderr" in
      let pid2 =
        spawn_proc ~prog:t.agentctl
          ~args:[ "do"; "--provider"; "mock"; "--json"; "two" ]
          ~env:(env_of t []) ~cwd:t.proj ~out_path:out2 ~err_path:err2 ()
      in
      let wait_for_contents path needle deadline =
        let rec loop () =
          let content = Option.value (Paths.read_file_opt path) ~default:"" in
          if contains_substring ~sub:needle content then true
          else if Unix.gettimeofday () > deadline then false
          else begin
            Unix.sleepf 0.05;
            loop ()
          end
        in
        loop ()
      in
      check bool "second run reports queued" true
        (wait_for_contents err2 "queued" (Unix.gettimeofday () +. 5.));
      (* While one run is in flight and the next one waits, the daemon's status names both. *)
      let live = agentctl t [ "status"; "--json"; t.proj ] [] in
      check int "status --json exits 0 while busy" 0 (exit_code live);
      (match json_lines live.stdout with
      | [ j ] -> (
          check (option string) "status --json reports the activity" (Some "running")
            (Jsonu.get_string "activity" j);
          match Jsonu.get_list "runs" j with
          | Some runs ->
              let states =
                List.map
                  (fun run -> Option.value (Jsonu.get_string "state" run) ~default:"?")
                  runs
                |> List.sort String.compare
              in
              check (list string) "status --json lists the runs in flight"
                [ "queued"; "running" ] states
          | None -> fail "status --json has no runs list")
      | _ -> fail "status --json must write one object");
      check bool "status plain lists the runs in flight" true
        (contains_substring ~sub:"runs: 2" (agentctl t [ "status"; t.proj ] []).stdout);
      let result1 = read_proc_result io1 pid1 15. in
      let result2 = read_proc_result io2 pid2 15. in
      check int "first run exits 0" 0 (exit_code result1);
      check int "second run exits 0" 0 (exit_code result2);
      rm_rf io1;
      rm_rf io2;
      check bool "list --json prints one daemon object" true
        (match json_lines (agentctl t [ "list"; "--json" ] []).stdout with
        | [ daemon ] ->
            Jsonu.get_string "id" daemon <> None
            && Jsonu.get_string "root" daemon = Some root
            && Jsonu.get_int "pid" daemon <> None
            && Jsonu.get_string "socket" daemon <> None
            && field "started" daemon <> None
        | _ -> false);
      let status = agentctl t [ "status"; "--json"; t.proj ] [] in
      check int "status --json exits 0" 0 (exit_code status);
      (match json_lines status.stdout with
      | [ j ] ->
          check (option int) "status --json reports the protocol" (Some Protocol.version)
            (Jsonu.get_int "protocol" j);
          check bool "status --json reports the version" true
            (Jsonu.get_string "version" j <> None);
          check bool "status --json reports the daemon" true
            (Option.bind (Jsonu.get_obj "daemon" j) (fun d -> Jsonu.get_string "root" d) = Some root);
          check bool "status --json reports children, tasks, and idle runs as lists" true
            (Jsonu.get_list "children" j <> None
            && Jsonu.get_list "tasks" j <> None
            && Jsonu.get_list "runs" j = Some []
            && Jsonu.get_string "activity" j = None)
      | _ -> fail "status --json must write one object");
      let plain_status = agentctl t [ "status"; t.proj ] [] in
      check bool "status plain reports the daemon id" true
        (contains_substring ~sub:"id: " plain_status.stdout))

(* A manual renderer turns help into the same manual page that 'man' shows; without one the
   binaries fall back to cmdliner's generated summary. *)
let manual_renderer () =
  match (Paths.which "man", Paths.which "mandoc") with
  | Some _, _ | _, Some _ -> true
  | None, None -> false

(* '--help' and '-h' show the manual page itself: the text is what 'man' renders from
   docs/man/, not a separately generated summary. *)
let test_e2e_manual_help () =
  let page name =
    let exe_dir = Filename.dirname Sys.executable_name in
    [
      "../docs/man";
      Filename.concat exe_dir "../../../docs/man";
      "docs/man";
    ]
    |> List.find_map (fun dir ->
           let path = Filename.concat dir (name ^ ".1") in
           if Sys.file_exists path then Some (Paths.canonical path) else None)
  in
  match (Paths.which "man", page "agentctl", page "agentd") with
  | Some man, Some agentctl_page, Some agentd_page ->
      with_integration "manual-help" (fun t ->
          let env = env_of t [] in
          let pages =
            [
              ("agentctl", agentctl_page, t.agentctl);
              ("agentd", agentd_page, t.agentd);
            ]
          in
          let expected =
            List.map
              (fun (name, source, _) ->
                let rendered = run_proc ~prog:man ~args:[ source ] ~env ~cwd:t.proj () in
                check int (Printf.sprintf "man renders the %s manual" name) 0
                  (exit_code rendered);
                (name, rendered.stdout))
              pages
          in
          let invocations =
            [
              ("agentctl", t.agentctl, [ "-h" ]);
              ("agentctl", t.agentctl, [ "--help" ]);
              ("agentd", t.agentd, [ "-h" ]);
              ("agentd", t.agentd, [ "--help" ]);
            ]
          in
          List.iter
            (fun (name, binary, args) ->
              let shown = run_proc ~prog:binary ~args ~env ~cwd:t.proj () in
              let invocation = String.concat " " ((Filename.basename binary) :: args) in
              check int (invocation ^ " exits 0") 0 (exit_code shown);
              let manual = List.assoc name expected in
              check string (invocation ^ " prints the manual") manual shown.stdout)
            invocations)
  | _ -> ()

(* The command line agrees with the manual: the top-level -h and --help show the manual page,
   per-subcommand --help is short, and usage errors exit 2 instead of cmdliner's internal
   status. *)
let test_e2e_cli_usage () =
  with_integration "cli-usage" (fun t ->
      let short = agentctl t [ "-h" ] [] in
      check int "-h exits 0" 0 (exit_code short);
      let manual = manual_renderer () in
      check bool "-h prints help" true
        (if manual then contains_substring ~sub:"PROMPTS AND SHELL ESCAPES" short.stdout
         else contains_substring ~sub:"agentctl - administer" short.stdout);
      let long = agentctl t [ "--help" ] [] in
      check int "--help exits 0" 0 (exit_code long);
      check bool "--help prints the same text as -h" true (long.stdout = short.stdout);
      check bool "help links the website" true
        (contains_substring ~sub:"https://phikal.github.io/agentd/" long.stdout);
      let bogus = agentd_do t [ "--bogus"; "hi" ] [] in
      check int "unknown option exits 2" 2 (exit_code bogus);
      (* There is no 'help' subcommand; the unknown command message points at --help.
         'version' is a subcommand, and per-subcommand --help lists only the options that
         command accepts. *)
      let helped = agentctl t [ "help" ] [] in
      check int "the removed help command exits 2" 2 (exit_code helped);
      check bool "the removed help command is unknown" true
        (contains_substring ~sub:"unknown command: help" helped.stderr);
      check bool "the unknown command points at --help" true
        (contains_substring ~sub:"--help" helped.stderr);
      let agentd_help =
        run_proc ~prog:t.agentd ~args:[ "--help" ] ~env:(env_of t []) ~cwd:t.proj ()
      in
      check int "agentd --help exits 0" 0 (exit_code agentd_help);
      check bool "agentd --help prints the agentd manual" true
        (if manual then contains_substring ~sub:"SANDBOX" agentd_help.stdout
         else contains_substring ~sub:"agentd - line-oriented" agentd_help.stdout);
      check bool "agentd --help links the website" true
        (contains_substring ~sub:"https://phikal.github.io/agentd/" agentd_help.stdout);
      let do_help = agentd_do t [ "--help" ] [] in
      check int "agentctl do help exits 0" 0 (exit_code do_help);
      check bool "agentctl do help names the subcommand" true
        (contains_substring ~sub:"agentctl do - " do_help.stdout);
      check bool "agentctl do help lists its options" true
        (contains_substring ~sub:"--json" do_help.stdout);
      check bool "agentctl do help lists --continue" true
        (contains_substring ~sub:"--continue" do_help.stdout);
      let list_help = agentctl t [ "list"; "--help" ] [] in
      check int "list --help exits 0" 0 (exit_code list_help);
      check bool "list --help names the subcommand" true
        (contains_substring ~sub:"agentctl list - " list_help.stdout);
      check bool "list --help omits unrelated options" false
        (contains_substring ~sub:"--new" list_help.stdout);
      let version = agentctl t [ "version" ] [] in
      check int "version exits 0" 0 (exit_code version);
      check string "version prints the version" (Version.version ^ "\n") version.stdout;
      let unknown_command = agentctl t [ "bogus"; "--json" ] [] in
      check int "unknown command with an option exits 2" 2 (exit_code unknown_command);
      check bool "the unknown command is named" true
        (contains_substring ~sub:"unknown command: bogus" unknown_command.stderr);
      let removed_sessions = agentctl t [ "sessions" ] [] in
      check int "the removed sessions command exits 2" 2 (exit_code removed_sessions);
      check bool "the removed sessions command is unknown" true
        (contains_substring ~sub:"unknown command: sessions" removed_sessions.stderr);
      let removed_continue = agentctl t [ "continue" ] [] in
      check int "the removed continue command exits 2" 2 (exit_code removed_continue);
      check bool "the removed continue command is unknown" true
        (contains_substring ~sub:"unknown command: continue" removed_continue.stderr);
      (* Options that do not apply to a subcommand are rejected instead of ignored. *)
      let rejected = agentctl t [ "list"; "--verbose" ] [] in
      check int "unsupported option exits 2" 2 (exit_code rejected);
      check bool "the unsupported option is named" true
        (contains_substring ~sub:"--verbose is not valid with 'agentctl list'" rejected.stderr);
      let shell_help = agentctl t [ "shell"; "--help" ] [] in
      check int "shell --help exits 0" 0 (exit_code shell_help);
      check bool "shell --help names the subcommand" true
        (contains_substring ~sub:"agentctl shell - " shell_help.stdout);
      check bool "shell --help omits --json" false
        (contains_substring ~sub:"--json" shell_help.stdout);
      let shell_json = agentctl t [ "shell"; "--json" ] [] in
      check int "--json is rejected for shell" 2 (exit_code shell_json);
      check bool "the rejected option is named" true
        (contains_substring ~sub:"--json is not valid with 'agentctl shell'" shell_json.stderr);
      let shell_continue = agentctl t [ "shell"; "--continue" ] [] in
      check int "--continue is rejected for shell" 2 (exit_code shell_continue);
      check bool "the rejected --continue is named" true
        (contains_substring ~sub:"--continue is not valid with 'agentctl shell'"
           shell_continue.stderr);
      let list_no_sandbox = agentctl t [ "list"; "--no-sandbox" ] [] in
      check int "--no-sandbox is rejected for list" 2 (exit_code list_no_sandbox);
      check bool "the rejected --no-sandbox is named" true
        (contains_substring ~sub:"--no-sandbox is not valid with 'agentctl list'"
           list_no_sandbox.stderr);
      let list_no_compact = agentctl t [ "list"; "--no-compact" ] [] in
      check int "--no-compact is rejected for list" 2 (exit_code list_no_compact);
      check bool "the rejected --no-compact is named" true
        (contains_substring ~sub:"--no-compact is not valid with 'agentctl list'"
           list_no_compact.stderr);
      let list_no_network = agentctl t [ "list"; "--no-network" ] [] in
      check int "--no-network is rejected for list" 2 (exit_code list_no_network);
      check bool "the rejected --no-network is named" true
        (contains_substring ~sub:"--no-network is not valid with 'agentctl list'"
           list_no_network.stderr);
      check bool "shell --help documents --no-daemon and --no-network" true
        (contains_substring ~sub:"--no-daemon" shell_help.stdout
        && contains_substring ~sub:"--no-network" shell_help.stdout);
      let shell_args = agentctl t [ "shell"; "extra" ] [] in
      check int "shell rejects positional arguments" 2 (exit_code shell_args);
      check bool "the shell usage error is printed" true
        (contains_substring ~sub:"shell takes no arguments" shell_args.stderr))

let test_e2e_unsafe_runtime_dir () =
  with_integration "unsafe-runtime" (fun t ->
      let _, agentd = find_binaries () in
      let runtime = Filename.concat t.runtime "agentd" in
      Unix.mkdir runtime 0o755;
      Unix.chmod runtime 0o755;
      let result =
        run_proc ~prog:agentd ~args:[ t.proj ] ~env:(env_of t []) ~cwd:t.proj ()
      in
      check int "an unsafe runtime directory prevents startup" 1 (exit_code result);
      check bool "the startup error explains the required mode" true
        (contains_substring ~sub:"has mode 0755; expected 0700" result.stderr);
      check int "startup leaves the unsafe mode untouched" 0o755
        (Unix.stat runtime).st_perm;
      let prompted = agentd_do t [ "--provider"; "mock"; "hello" ] [] in
      check int "automatic startup reports the unsafe directory" 1 (exit_code prompted);
      check bool "automatic startup explains the required mode" true
        (contains_substring ~sub:"has mode 0755; expected 0700" prompted.stderr);
      check bool "no socket is created" false
        (Sys.file_exists
           (with_env_var "XDG_RUNTIME_DIR" t.runtime (fun () ->
                Registry.socket_for_root (Paths.canonical t.proj)))))

(* 'agentctl providers' lists the configured providers and whether each is usable, and
   'agentctl models' lists the models a provider reports, reading configuration directly
   without starting a daemon. *)
let test_e2e_providers_models () =
  with_integration "providers-models" (fun t ->
      let providers = agentctl t [ "providers"; "--json" ] [] in
      check int "providers --json exits 0" 0 (exit_code providers);
      let listed = json_lines providers.stdout in
      let find_provider id =
        List.find_opt (fun j -> Jsonu.get_string "id" j = Some id) listed
      in
      check bool "providers --json lists every configured provider" true
        (List.for_all
           (fun id -> find_provider id <> None)
           [ "openai"; "anthropic"; "llamacpp"; "ollama"; "mock"; "openai-compatible" ]);
      (match find_provider "openai" with
      | Some j ->
          check (option string) "a provider without a key is unavailable" (Some "openai")
            (Jsonu.get_string "kind" j);
          check (option bool) "openai is unavailable without OPENAI_API_KEY" (Some false)
            (Jsonu.get_bool "available" j);
          check bool "the unavailable reason names the key variable" true
            (Option.bind (Jsonu.get_string "reason" j) (fun r ->
                 Some (contains_substring ~sub:"OPENAI_API_KEY" r))
            = Some true)
      | None -> fail "openai must be listed");
      (match find_provider "mock" with
      | Some j ->
          check (option bool) "the mock provider is available" (Some true)
            (Jsonu.get_bool "available" j);
          check (option bool) "the mock provider is internal" (Some true)
            (Jsonu.get_bool "internal" j);
          check (option string) "the mock provider has a default model" (Some "mock")
            (Jsonu.get_string "default_model" j)
      | None -> fail "mock must be listed");
      let plain = agentctl t [ "providers" ] [] in
      check int "providers plain exits 0" 0 (exit_code plain);
      check bool "plain providers names the provider and its usability" true
        (contains_substring ~sub:"mock  Mock  available" plain.stdout
        && contains_substring ~sub:"unavailable: OPENAI_API_KEY is not set" plain.stdout);
      (* Model discovery for the mock provider reports its model instead of making a request. *)
      let models = agentctl t [ "models"; "--json"; "mock" ] [] in
      check int "models --json exits 0" 0 (exit_code models);
      (match json_lines models.stdout with
      | [ j ] ->
          check (option string) "the model record names its provider" (Some "mock")
            (Jsonu.get_string "provider" j);
          check (option string) "the model record names the model" (Some "mock")
            (Jsonu.get_string "model" j)
      | _ -> fail "models --json must write one model per line");
      let plain_models = agentctl t [ "models"; "mock" ] [] in
      check string "plain models prints the model ids" "mock\n" plain_models.stdout;
      let selected =
        agentctl t [ "models"; "--json" ] [ ("AGENTD_PROVIDER", "mock") ]
      in
      check int "models without a provider uses the selection" 0 (exit_code selected);
      check bool "the selected provider's models are listed" true
        (List.exists (fun j -> Jsonu.get_string "model" j = Some "mock")
           (json_lines selected.stdout));
      let unknown = agentctl t [ "models"; "--json"; "bogus" ] [] in
      check int "an unknown provider exits 1" 1 (exit_code unknown);
      check bool "the unknown provider is named" true
        (contains_substring ~sub:"unknown provider bogus" unknown.stderr);
      (* Neither command starts a daemon. *)
      check string "providers and models leave no daemon running" "no daemons running\n"
        (agentctl t [ "list" ] []).stdout;
      let usage = agentctl t [ "providers"; "extra" ] [] in
      check int "providers takes no arguments" 2 (exit_code usage);
      check bool "the providers usage is printed" true
        (contains_substring ~sub:"usage: agentctl providers" usage.stderr);
      let verbose = agentctl t [ "providers"; "--verbose" ] [] in
      check int "--verbose is rejected for providers" 2 (exit_code verbose);
      let helped = agentctl t [ "providers"; "--help" ] [] in
      check int "providers --help exits 0" 0 (exit_code helped);
      check bool "providers --help names the subcommand" true
        (contains_substring ~sub:"agentctl providers - " helped.stdout))

let test_e2e_daemon_idle_timeout () =
  with_integration ~script_text:"text hi\nend-turn\n" "idle-timeout" (fun t ->
      let run env = agentd_do t [ "--provider"; "mock"; "hi" ] env in
      check int "run starts a daemon" 0 (exit_code (run [ ("AGENTD_DAEMON_IDLE_TIMEOUT", "700ms") ]));
      check int "the daemon answers status" 0
        (exit_code (agentctl t [ "status"; t.proj ] []));
      (* The status call above counted as activity, so the timer starts over from it. *)
      Unix.sleepf 1.6;
      check int "the idle daemon exited" 1
        (exit_code (agentctl t [ "status"; t.proj ] []));
      check string "its registry entry is gone" "no daemons running\n"
        (agentctl t [ "list" ] []).stdout;
      check int "a later run starts a fresh daemon" 0
        (exit_code (run [ ("AGENTD_DAEMON_IDLE_TIMEOUT", "0") ]));
      Unix.sleepf 0.9;
      check int "0 disables the idle timer" 0
        (exit_code (agentctl t [ "status"; t.proj ] [])))

let tests =
  [
    test_case "model aliases" `Quick test_e2e_model_alias;
    test_case "one-shot output" `Quick test_e2e_oneshot;
    test_case "tui front end" `Quick test_e2e_tui_front_end;
    test_case "tool loop" `Quick test_e2e_tools;
    test_case "bash default sigpipe" `Quick test_e2e_bash_default_sigpipe;
    test_case "plain tool annotations" `Quick test_e2e_plain_tool_annotations;
    test_case "git identity" `Quick test_e2e_git_identity;
    test_case "model attribution" `Quick test_e2e_model_attribution;
    test_case "queued requests" `Quick test_e2e_queue;
    test_case "queue listing and deletion" `Quick test_e2e_queue_delete;
    test_case "client stops reading" `Quick test_e2e_client_stops_reading;
    test_case "sandbox" `Quick test_e2e_sandbox;
    test_case "no network" `Quick test_e2e_no_network;
    test_case "no compact" `Quick test_e2e_no_compact;
    test_case "compact prompt" `Quick test_e2e_compact_prompt;
    test_case "resume" `Quick test_e2e_resume;
    test_case "stdin prompt" `Quick test_e2e_stdin_prompt;
    test_case "stdin context" `Quick test_e2e_stdin_context;
    test_case "closed stdout" `Quick test_e2e_closed_stdout;
    test_case "actionable errors" `Quick test_e2e_actionable_errors;
    test_case "error outcome" `Quick test_e2e_error_outcome;
    test_case "max_turns" `Quick test_e2e_max_turns;
    test_case "do continue" `Quick test_e2e_continue;
    test_case "repl shell escapes" `Quick test_e2e_repl_shell_escapes;
    test_case "repl rlwrap" `Quick test_e2e_repl_rlwrap;
    test_case "repl piped input" `Quick test_e2e_repl_piped_input;
    test_case "repl detach" `Slow test_e2e_repl_detach;
    test_case "repl attach running" `Slow test_e2e_repl_attach_running;
    test_case "shell resumes" `Quick test_e2e_shell_resumes;
    test_case "no-daemon shell" `Quick test_e2e_no_daemon_shell;
    test_case "no-daemon shell pid" `Quick test_e2e_no_daemon_shell_pid;
    test_case "repl alias" `Quick test_e2e_repl_alias;
    test_case "manual help" `Quick test_e2e_manual_help;
    test_case "cli usage" `Quick test_e2e_cli_usage;
    test_case "daemon lifecycle" `Quick test_e2e_daemon_lifecycle;
    test_case "inspect json" `Quick test_e2e_inspect_json;
    test_case "unsafe runtime directory" `Quick test_e2e_unsafe_runtime_dir;
    test_case "providers and models" `Quick test_e2e_providers_models;
    test_case "daemon idle timeout" `Quick test_e2e_daemon_idle_timeout;
    test_case "parent daemon" `Quick test_e2e_parent_daemon;
    test_case "daemon selection flags" `Quick test_e2e_daemon_selection_flags;
    test_case "cross daemon" `Quick test_e2e_cross_daemon;
    test_case "subagent" `Quick test_e2e_subagent;
    test_case "subagent group" `Quick test_e2e_subagent_group;
    test_case "stale daemon" `Quick test_e2e_stale_daemon;
    test_case "newer daemon" `Quick test_e2e_newer_daemon;
    test_case "current credentials replace stale daemon keys" `Quick test_e2e_current_credentials;
    test_case "retry notice" `Quick test_e2e_retry_notice;
    test_case "network outage" `Quick test_e2e_network_outage;
    test_case "OpenRouter auto alias" `Quick test_e2e_openrouter_auto;
    test_case "OpenRouter attribution" `Quick test_e2e_openrouter_attribution;
    test_case "interrupt" `Slow test_e2e_interrupt;
    test_case "interrupt process group" `Slow test_e2e_interrupt_group;
  ]

let () =
  without_git_identity ();
  Random.self_init ();
  Alcotest.run "agentd" [ ("e2e", tests) ]
