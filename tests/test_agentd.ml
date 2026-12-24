(* SPDX-License-Identifier: AGPL-3.0-or-later *)

open Agentd_lib
open Alcotest

(* ---- Test helpers ---- *)

let temp_dir prefix =
  let base = Filename.get_temp_dir_name () in
  let rec attempt n =
    let path =
      Filename.concat base (Printf.sprintf "%s-%d-%d" prefix (Unix.getpid ()) n)
    in
    try
      Unix.mkdir path 0o755;
      path
    with Unix.Unix_error (Unix.EEXIST, _, _) -> attempt (n + 1)
  in
  attempt (Random.int 100000)

let rec rm_rf path =
  match (try Some (Unix.lstat path) with Unix.Unix_error _ -> None) with
  | None -> ()
  | Some st ->
      if st.Unix.st_kind = Unix.S_DIR then begin
        Array.iter (fun name -> rm_rf (Filename.concat path name)) (Sys.readdir path);
        try Unix.rmdir path with Unix.Unix_error _ -> ()
      end
      else ( try Unix.unlink path with Unix.Unix_error _ -> ())

let write_file path content =
  Paths.mkdir_p (Filename.dirname path);
  Paths.write_file path content

let write_exec path content =
  write_file path content;
  Unix.chmod path 0o755

let contains_substring ~sub s =
  let n = String.length sub in
  let m = String.length s in
  let rec go i = i + n <= m && (String.sub s i n = sub || go (i + 1)) in
  n = 0 || go 0

let with_env_var name value f =
  let previous = Sys.getenv_opt name in
  Unix.putenv name value;
  Fun.protect
    ~finally:(fun () ->
      Unix.putenv name (Option.value previous ~default:""))
    f

let with_isolated_xdg f =
  let dir = temp_dir "agentd-unit" in
  let config = Filename.concat dir "config" in
  let state = Filename.concat dir "state" in
  let cache = Filename.concat dir "cache" in
  let runtime = Filename.concat dir "run" in
  Fun.protect
    ~finally:(fun () -> rm_rf dir)
    (fun () ->
      with_env_var "XDG_CONFIG_HOME" config (fun () ->
          with_env_var "XDG_STATE_HOME" state (fun () ->
              with_env_var "XDG_CACHE_HOME" cache (fun () ->
                  with_env_var "XDG_RUNTIME_DIR" runtime (fun () ->
                      f ~dir ~config ~state)))))

let find_binaries () =
  let exe_dir = Filename.dirname Sys.executable_name in
  let candidates =
    [
      (match Sys.getenv_opt "AGENTD_TEST_BIN" with Some d -> Some (Filename.concat d "agentctl.exe") | None -> None);
      Some (Filename.concat exe_dir "agentctl.exe");
      Some (Filename.concat exe_dir "../bin/agentctl.exe");
      Some (Filename.concat (Sys.getcwd ()) "../bin/agentctl.exe");
    ]
  in
  let agentctl =
    List.find_map
      (fun candidate ->
        match candidate with
        | Some path when Sys.file_exists path -> Some (Paths.canonical path)
        | _ -> None)
      candidates
  in
  match agentctl with
  | Some agentctl ->
      let agentd = Filename.concat (Filename.dirname agentctl) "agentd.exe" in
      if Sys.file_exists agentd then (agentctl, agentd)
      else failwith ("agentd.exe not found next to " ^ agentctl)
  | None -> failwith "agentctl.exe not found for integration tests"

type proc_result = { status : Unix.process_status; stdout : string; stderr : string }

let env_array pairs =
  Array.of_list (List.map (fun (k, v) -> k ^ "=" ^ v) pairs)

let spawn_proc ?(new_session = false) ?(stdin_path = "/dev/null") ~prog ~args ~env ~cwd ~out_path
    ~err_path () =
  let devnull = Unix.openfile stdin_path [ Unix.O_RDONLY ] 0 in
  let out_fd = Unix.openfile out_path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o600 in
  let err_fd = Unix.openfile err_path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o600 in
  let pid = Unix.fork () in
  if pid = 0 then begin
    (try Unix.chdir cwd with Unix.Unix_error _ -> exit 127);
    if new_session then (try ignore (Unix.setsid ()) with Unix.Unix_error _ -> ());
    Unix.dup2 devnull Unix.stdin;
    Unix.dup2 out_fd Unix.stdout;
    Unix.dup2 err_fd Unix.stderr;
    Unix.close devnull;
    Unix.close out_fd;
    Unix.close err_fd;
    (try Unix.execve prog (Array.of_list (prog :: args)) (env_array env)
     with Unix.Unix_error _ -> exit 127)
  end
  else begin
    Unix.close devnull;
    Unix.close out_fd;
    Unix.close err_fd;
    pid
  end

let read_proc_result io_dir pid timeout =
  let out_path = Filename.concat io_dir "stdout" in
  let err_path = Filename.concat io_dir "stderr" in
  let deadline = Unix.gettimeofday () +. timeout in
  let rec wait () =
    match Unix.waitpid [ Unix.WNOHANG ] pid with
    | 0, _ ->
        if Unix.gettimeofday () > deadline then begin
          (try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ());
          ignore (Unix.waitpid [] pid);
          failwith "process timed out"
        end
        else begin
          Unix.sleepf 0.02;
          wait ()
        end
    | _, status -> status
    | exception Unix.Unix_error (Unix.ECHILD, _, _) -> failwith "child vanished"
  in
  let status = wait () in
  let result =
    {
      status;
      stdout = Option.value (Paths.read_file_opt out_path) ~default:"";
      stderr = Option.value (Paths.read_file_opt err_path) ~default:"";
    }
  in
  rm_rf io_dir;
  result

let run_proc ?(timeout = 30.) ?stdin_path ~prog ~args ~env ~cwd () =
  let io_dir = temp_dir "agentd-proc" in
  let out_path = Filename.concat io_dir "stdout" in
  let err_path = Filename.concat io_dir "stderr" in
  let pid = spawn_proc ?stdin_path ~prog ~args ~env ~cwd ~out_path ~err_path () in
  read_proc_result io_dir pid timeout

let exit_code result =
  match result.status with Unix.WEXITED n -> n | Unix.WSIGNALED s -> 128 + s | Unix.WSTOPPED s -> 128 + s

let integration_env ~home ~config ~state ~runtime extra =
  [
    ("HOME", home);
    ("XDG_CONFIG_HOME", config);
    ("XDG_STATE_HOME", state);
    ("XDG_RUNTIME_DIR", runtime);
    ("PATH", "/usr/local/bin:/usr/bin:/bin");
    ("TERM", "dumb");
  ]
  @ extra

let json_lines text =
  String.split_on_char '\n' text
  |> List.filter (fun line -> String.trim line <> "")
  |> List.map (fun line -> Option.value (Jsonu.parse_opt line) ~default:(`Assoc []))

(* ---- Unit tests ---- *)

let test_jsonu () =
  let bad = "ok\255bad" in
  let sanitized = Jsonu.sanitize_utf8 bad in
  check bool "valid utf8 replaced" true (String.length sanitized > 0);
  let json = Jsonu.obj [ Jsonu.field "a" (`String bad); Jsonu.f_string "b" None; Jsonu.f_int "c" (Some 3) ] in
  let rendered = Jsonu.to_string json in
  check bool "json parses after sanitize" true (Jsonu.parse_opt rendered <> None)

let test_types_roundtrip () =
  let usage =
    {
      Types.input = Some 10;
      output = Some 5;
      cached = Some 2;
      cache_write = None;
      cost = Some 0.25;
    }
  in
  let item_usage =
    {
      Types.usage;
      elapsed_ms = Some 123;
      uncached_input = Some 8;
      cost_total = Some 0.25;
      cost_estimated = false;
      context_limit = Some 128000;
      provenance =
        {
          Types.provider_label = Some "P";
          model_label = None;
          effort = Some "high";
          served_model = Some "served";
          route = None;
          response_id = Some "resp-1";
        };
    }
  in
  let items =
    [
      Types.User { text = "hi"; origin = None };
      Types.Turn_boundary;
      Types.Assistant { text = "hello"; origin = None };
      Types.Tool_call { call_id = "c1"; tool_name = "bash"; arguments = "{\"command\":\"true\"}" };
      Types.Tool_result { call_id = "c1"; output = "ok"; origin = None };
      Types.Reasoning { reasoning_json = Some "{}"; reasoning_text = Some "why"; provider = Some "p"; model = Some "m" };
      Types.Turn_usage { usage = item_usage; origin = Some Types.Compaction };
    ]
  in
  let roundtrip item =
    let json = Types.item_to_json item in
    let text = Jsonu.to_string json in
    let parsed = Option.value (Jsonu.parse_opt text) ~default:(`Assoc []) in
    match Types.item_of_json parsed with
    | Some decoded -> check string "item json" text (Jsonu.to_string (Types.item_to_json decoded))
    | None -> fail "item failed to decode"
  in
  List.iter roundtrip items;
  check int "context floor" 0 (Types.context_floor items);
  let seed = Types.User { text = "summary"; origin = Some Types.Compact_seed } in
  let compacted = seed :: items in
  check int "context floor at seed" 0 (Types.context_floor compacted);
  check int "window starts at seed" (List.length compacted)
    (List.length (Types.context_window compacted));
  let compacted_mid = List.filteri (fun i _ -> i < 2) items @ (seed :: List.filteri (fun i _ -> i >= 2) items) in
  check int "context floor mid list" 2 (Types.context_floor compacted_mid);
  check int "window from mid seed" (List.length compacted_mid - 2)
    (List.length (Types.context_window compacted_mid));
  check bool "typed prompt" true (Types.is_typed_prompt (List.hd items));
  check bool "synthetic not typed" false
    (Types.is_typed_prompt (Types.User { text = "x"; origin = Some Types.Task_note }))

let test_diff () =
  Eio_main.run @@ fun env ->
  let unified ?(old_text = "one\ntwo\nthree\n") ?(new_text = "one\nTWO\nthree\n") () =
    Diff.unified ~env ~old_path:"a" ~new_path:"a" ~old_text ~new_text
  in
  (match unified () with
  | None -> fail "diff(1) produced no diff"
  | Some diff ->
      check bool "has headers" true (String.length diff > 0);
      check bool "has old label" true (contains_substring ~sub:"--- a/a" diff);
      check bool "has new label" true (contains_substring ~sub:"+++ b/a" diff);
      check bool "has hunk header" true (contains_substring ~sub:"@@" diff);
      check bool "has removal" true
        (List.exists
           (fun line ->
             String.length line > 0 && line.[0] = '-'
             && not (String.length line >= 3 && String.sub line 0 3 = "---"))
           (String.split_on_char '\n' diff));
      check bool "has addition" true
        (List.exists
           (fun line ->
             String.length line > 0 && line.[0] = '+'
             && not (String.length line >= 3 && String.sub line 0 3 = "+++"))
           (String.split_on_char '\n' diff)));
  check (option string) "identical yields empty" (Some "") (unified ~old_text:"x" ~new_text:"x" ());
  (* A missing diff(1) is reported as [None], not as an empty diff. *)
  with_env_var "PATH" "/nonexistent-path-for-diff" (fun () ->
      check (option string) "missing diff(1) yields none" None (unified ()))

let test_paths () =
  with_env_var "HOME" "/home/me" (fun () ->
      check string "normalize removes dot segments" "/a/b/c" (Paths.normalize "/a/./b/x/../c");
      check string "normalize keeps the root" "/" (Paths.normalize "/");
      check string "resolve relative to cwd" "/work/src/x.ml" (Paths.resolve ~cwd:"/work" "src/x.ml");
      check string "resolve climbs with .." "/work/x.ml" (Paths.resolve ~cwd:"/work/sub" "../x.ml");
      check string "resolve expands ~" "/home/me/notes.txt" (Paths.resolve ~cwd:"/work" "~/notes.txt");
      check string "resolve keeps absolute paths" "/etc/hosts"
        (Paths.resolve ~cwd:"/work" "/etc/hosts");
      check bool "subpath under root" true (Paths.is_subpath ~root:"/a/b" "/a/b/c");
      check bool "subpath of itself" true (Paths.is_subpath ~root:"/a/b" "/a/b");
      check bool "sibling prefix is not a subpath" false (Paths.is_subpath ~root:"/a/b" "/a/bc");
      check bool "trailing slash on root" true (Paths.is_subpath ~root:"/a/b/" "/a/b/c");
      check bool "expand_home lone tilde" true (Paths.expand_home "~" = "/home/me");
      check string "display shortens home" "~/x" (Paths.display_path "/home/me/x");
      check string "display home itself" "~" (Paths.display_path "/home/me");
      check string "display leaves others alone" "/tmp/x" (Paths.display_path "/tmp/x");
      check bool "slug replaces separators" true
        (String.starts_with ~prefix:"-home-me-proj-" (Paths.slug_of_path "/home/me/proj"));
      check string "slug is stable" (Paths.slug_of_path "/x/y") (Paths.slug_of_path "/x/y");
      check bool "slug is bounded" true
        (String.length (Paths.slug_of_path ("/" ^ String.make 200 'a')) <= 70);
      check int "md5 hex is 32 chars" 32 (String.length (Paths.md5_hex "anything"));
      let dir = temp_dir "agentd-paths" in
      Fun.protect
        ~finally:(fun () -> rm_rf dir)
        (fun () ->
          let path = Filename.concat dir "file.txt" in
          Paths.write_file path "one\ntwo";
          check (option string) "read_file_opt" (Some "one\ntwo") (Paths.read_file_opt path);
          check (option string) "missing file reads as none" None
            (Paths.read_file_opt (path ^ ".missing"));
          Paths.write_file_atomic path "atomic\n";
          check (option string) "atomic write replaces the file" (Some "atomic\n")
            (Paths.read_file_opt path);
          let nested = Filename.concat dir "a/b/c.txt" in
          Paths.write_file_atomic nested "deep";
          check (option string) "atomic write creates parent directories" (Some "deep")
            (Paths.read_file_opt nested)))

let test_text () =
  check bool "contains" true (Text.contains ~needle:"bc" "abcd");
  check bool "empty needle is contained" true (Text.contains ~needle:"" "abc");
  check bool "missing needle" false (Text.contains ~needle:"bd" "abcd");
  check string "replace_first" "aXbc" (Text.replace_first ~needle:"b" ~replacement:"X" "abbc");
  check string "replace_all" "aXXc" (Text.replace_all ~needle:"b" ~replacement:"X" "abbc");
  check string "replace limit zero" "abbc" (Text.replace ~limit:0 ~needle:"b" ~replacement:"X" "abbc");
  check string "empty needle is a no-op" "abbc"
    (Text.replace_all ~needle:"" ~replacement:"X" "abbc");
  check string "replacement can grow" "aBBBc"
    (Text.replace_first ~needle:"b" ~replacement:"BBB" "abc");
  check string "replacements do not overlap" "XX" (Text.replace_all ~needle:"aa" ~replacement:"X" "aaaa")

let test_protocol () =
  let request =
    Protocol.request ~id:7 ~method_name:"resolve"
      ~params:(Jsonu.obj [ Jsonu.field "cwd" (`String "/w") ])
      ()
  in
  check (option int) "request carries the id" (Some 7) (Jsonu.get_int "id" request);
  check (option string) "request carries the method" (Some "resolve")
    (Jsonu.get_string "method" request);
  check (option string) "request carries the params" (Some "/w")
    (Option.bind (Jsonu.get_obj "params" request) (fun p -> Jsonu.get_string "cwd" p));
  let cancel = Protocol.request ~method_name:"cancel" ~params:(Jsonu.obj []) () in
  check (option int) "an id-less request has no id field" None (Jsonu.get_int "id" cancel);
  let result = Protocol.result ~id:(Some 7) [ Jsonu.field "model" (`String "m") ] in
  check (option int) "result echoes the id" (Some 7) (Jsonu.get_int "id" result);
  check (option bool) "result is ok" (Some true) (Jsonu.get_bool "ok" result);
  check (option string) "result carries fields" (Some "m")
    (Option.bind (Jsonu.get_obj "result" result) (fun r -> Jsonu.get_string "model" r));
  check bool "result has no error field" true (Jsonu.member "error" result = None);
  let error = Protocol.error ~id:(Some 7) "boom" in
  check (option bool) "error is not ok" (Some false) (Jsonu.get_bool "ok" error);
  check (option string) "error carries the message" (Some "boom")
    (Jsonu.get_string "error" error);
  check bool "error has no result field" true (Jsonu.member "result" error = None);
  let event = Protocol.event ~id:(Some 3) [ Jsonu.field "kind" (`String "started") ] in
  check (option int) "event echoes the id" (Some 3) (Jsonu.get_int "id" event);
  check (option string) "event carries its fields" (Some "started")
    (Option.bind (Jsonu.get_obj "event" event) (fun e -> Jsonu.get_string "kind" e));
  check bool "protocol generation is a positive number" true (Protocol.version >= 1)

let test_selection () =
  with_isolated_xdg (fun ~dir:_ ~config ~state:_ ->
      write_file (Filename.concat config "agentd/config.json")
        {|{"provider":"cfgprov","model":"cfgmodel","effort":"low","preset":"fast",
           "presets":{"fast":{"provider":"presetprov","model":"presetmodel","effort":"high"}},
           "providers":{"cfgprov":{"base_url":"http://127.0.0.1:1/v1","default_model":"cfgdefault"}}}|};
      let cfg = Config.load () in
      let sel provider model effort preset =
        Selection.normalize { Selection.provider; model; effort; preset }
      in
      check (option string) "normalize drops empty strings" None
        (sel (Some "") None (Some "") None).Selection.provider;
      check (option string) "normalize turns empty effort into none" None
        (sel None None (Some "") None).Selection.effort;
      check (option string) "of_config reads the config selection" (Some "cfgprov")
        (Selection.of_config cfg).Selection.provider;
      check (option string) "of_config records the preset" (Some "fast")
        (Selection.of_config cfg).Selection.preset;
      (* Config settings win over the config preset it names. *)
      let from_config = Selection.resolve ~cfg ~session:Selection.empty ~requested:Selection.empty in
      check (option string) "config provider" (Some "cfgprov") from_config.Selection.provider;
      check (option string) "config model" (Some "cfgmodel") from_config.Selection.model;
      check (option string) "config effort" (Some "low") from_config.Selection.effort;
      (* A requested preset fills whatever the request leaves open. *)
      let fast =
        Selection.resolve ~cfg ~session:Selection.empty ~requested:(sel None None None (Some "fast"))
      in
      check (option string) "request preset provider" (Some "presetprov") fast.Selection.provider;
      check (option string) "request preset model" (Some "presetmodel") fast.Selection.model;
      check (option string) "request preset effort" (Some "high") fast.Selection.effort;
      (* An explicit field beats the preset it is requested with. *)
      let mixed =
        Selection.resolve ~cfg ~session:Selection.empty
          ~requested:(sel (Some "other") None (Some "max") (Some "fast"))
      in
      check (option string) "request provider beats preset" (Some "other") mixed.Selection.provider;
      check (option string) "request effort beats preset" (Some "max") mixed.Selection.effort;
      check (option string) "preset still fills the model" (Some "presetmodel")
        mixed.Selection.model;
      (* The resumed session beats config settings but not the request. *)
      let session = sel (Some "sessprov") (Some "sessmodel") None None in
      let resumed = Selection.resolve ~cfg ~session ~requested:Selection.empty in
      check (option string) "session provider" (Some "sessprov") resumed.Selection.provider;
      check (option string) "session model" (Some "sessmodel") resumed.Selection.model;
      check (option string) "config fills the missing effort" (Some "low") resumed.Selection.effort;
      let overridden =
        Selection.resolve ~cfg ~session ~requested:(sel None (Some "asked") None None)
      in
      check (option string) "request model beats session" (Some "asked")
        overridden.Selection.model;
      check (option string) "session provider survives" (Some "sessprov")
        overridden.Selection.provider;
      (* Layering and presets on their own. *)
      let base = sel (Some "p") (Some "m") None None in
      let top = sel None (Some "M") (Some "e") None in
      let layered = Selection.over top base in
      check (option string) "over keeps the base provider" (Some "p") layered.Selection.provider;
      check (option string) "over takes the top model" (Some "M") layered.Selection.model;
      check (option string) "over takes the top effort" (Some "e") layered.Selection.effort;
      check (option string) "apply_preset leaves unknown presets alone" (Some "p")
        (Selection.apply_preset cfg (sel (Some "p") None None (Some "nope"))).Selection.provider;
      let roundtrip = Selection.of_json (Selection.to_json fast) in
      check (option string) "json roundtrip provider" fast.Selection.provider
        roundtrip.Selection.provider;
      check (option string) "json roundtrip model" fast.Selection.model roundtrip.Selection.model;
      check (option string) "json roundtrip preset" fast.Selection.preset roundtrip.Selection.preset;
      (* Provider resolution: explicit id, default model, unknown id, missing credential. *)
      (match Selection.resolve_provider ~cfg (sel (Some "cfgprov") None None None) with
      | Error e -> fail ("expected the custom provider to resolve: " ^ e)
      | Ok resolved ->
          check (option string) "provider default model" (Some "cfgdefault") resolved.Selection.model);
      (match Selection.resolve_provider ~cfg (sel (Some "nope") None None None) with
      | Ok _ -> fail "an unknown provider must not resolve"
      | Error message -> check string "unknown provider error" "unknown provider nope" message);
      with_env_var "OPENAI_API_KEY" "" (fun () ->
          match Selection.resolve_provider ~cfg (sel (Some "openai") None None None) with
          | Ok _ -> fail "openai without a key must not resolve"
          | Error message ->
              check string "unavailable provider reason"
                "provider openai unavailable: OPENAI_API_KEY is not set" message))

let test_registry () =
  with_isolated_xdg (fun ~dir ~config:_ ~state:_ ->
      let root_a = Filename.concat dir "proj" in
      let root_b = Filename.concat root_a "sub" in
      let dead_pid =
        let pid = Unix.fork () in
        if pid = 0 then Unix._exit 0
        else begin
          ignore (Unix.waitpid [] pid);
          pid
        end
      in
      let mk id root pid =
        let socket = Registry.socket_for_root root in
        write_file socket "";
        { Registry.id; root; socket; pid; started = 0. }
      in
      let daemon_a = mk "a" root_a (Unix.getpid ()) in
      let daemon_b = mk "b" root_b (Unix.getpid ()) in
      (match Registry.register daemon_a with
      | Ok () -> ()
      | Error message -> fail ("registering a fresh root failed: " ^ message));
      (match Registry.register daemon_a with
      | Ok () -> fail "a duplicate root must be refused"
      | Error message ->
          check bool "duplicate refusal names the root" true
            (contains_substring ~sub:"already owns" message
            && contains_substring ~sub:root_a message));
      ignore (Registry.register daemon_b);
      check bool "the longest root wins" true
        (match Registry.owner_of (Filename.concat root_b "deep") with
        | Some d -> d.Registry.id = "b"
        | None -> false);
      check bool "the parent root owns its other files" true
        (match Registry.owner_of (Filename.concat root_a "other") with
        | Some d -> d.Registry.id = "a"
        | None -> false);
      check bool "an unrelated directory is unowned" true
        (Registry.owner_of (Filename.concat dir "elsewhere") = None);
      check bool "parent_of a nested root" true
        (match Registry.parent_of root_b with Some d -> d.Registry.id = "a" | None -> false);
      check bool "the top root has no parent" true (Registry.parent_of root_a = None);
      check int "children_of the top root" 1 (List.length (Registry.children_of root_a));
      check bool "find_by_root" true
        (match Registry.find_by_root root_b with Some d -> d.Registry.id = "b" | None -> false);
      check bool "find_by_id" true
        (match Registry.find_by_id "a" with
        | Some d -> d.Registry.root = root_a
        | None -> false);
      check bool "json roundtrip" true
        (match Registry.of_json (Registry.to_json daemon_a) with
        | Some d -> d.Registry.id = "a" && d.Registry.pid = daemon_a.Registry.pid
        | None -> false);
      check bool "a malformed entry does not parse" true
        (Registry.of_json (`Assoc [ ("id", `String "x") ]) = None);
      (* A daemon whose process is gone is cleaned up by the next registry read. *)
      let stale = mk "stale" (Filename.concat dir "gone") dead_pid in
      ignore (Registry.register stale);
      check bool "a dead daemon is dropped" true (Registry.find_by_id "stale" = None);
      check bool "its socket is removed" false (Sys.file_exists stale.Registry.socket);
      check int "live daemons survive the cleanup" 2 (List.length (Registry.list ()));
      Registry.unregister daemon_b;
      check bool "unregister removes the entry and the socket" true
        (Registry.find_by_id "b" = None && not (Sys.file_exists daemon_b.Registry.socket));
      Registry.unregister daemon_a;
      check int "all daemons unregistered" 0 (List.length (Registry.list ())))

let test_hooks_discovery () =
  with_isolated_xdg (fun ~dir:_ ~config ~state:_ ->
      let cwd = temp_dir "agentd-hooks-proj" in
      Fun.protect
        ~finally:(fun () -> rm_rf cwd)
        (fun () ->
          let global_dir = Filename.concat config "agentd/hooks" in
          let project_dir = Filename.concat cwd ".agentd/hooks" in
          write_exec (Filename.concat global_dir "after-prompt") "#!/bin/sh\nexit 0\n";
          write_exec (Filename.concat project_dir "after-prompt") "#!/bin/sh\nexit 0\n";
          write_file (Filename.concat project_dir "before-prompt") "#!/bin/sh\nexit 0\n";
          let found = Hooks.find_hooks cwd "after-prompt" in
          check int "global then project" 2 (List.length found);
          check string "global first" (Filename.concat global_dir "after-prompt")
            (List.hd found);
          check int "non-executable hook ignored" 0
            (List.length (Hooks.find_hooks cwd "before-prompt"))))

let test_config () =
  with_isolated_xdg (fun ~dir:_ ~config ~state:_ ->
      write_file (Filename.concat config "agentd/config.json")
        {|{"provider":"custom","model":"m1","compact":{"threshold":70},"presets":{"fast":{"provider":"openai","model":"gpt","description":"fast preset"}},"providers":{"custom":{"base_url":"http://127.0.0.1:1/v1","default_model":"def"}}}|};
      with_env_var "AGENTD_MODEL" "envmodel" (fun () ->
          let cfg = Config.load () in
          check string "env wins" "envmodel" (Config.string cfg "model");
          check int "nested key" 70 (Config.int cfg "compact.threshold");
          check bool "bool default" true (Config.bool cfg "compact.auto");
          check (option string) "missing stays unset" None (Config.string_opt cfg "effort");
          check (option int) "duration parse" (Some 120000) (Config.parse_duration_ms "2m");
          check (option int) "size parse" (Some 51200) (Config.parse_size "50k");
          check (option bool) "bool parse" (Some true) (Config.parse_bool "yes");
          let def = Option.get (Config.find_provider cfg "custom") in
          check string "custom base url" "http://127.0.0.1:1/v1" def.Config.base_url;
          check bool "custom available without key" true (Config.available def);
          let preset = Option.get (Config.find_preset cfg "fast") in
          check (option string) "preset provider" (Some "openai") preset.Config.provider;
          check string "provider display name" "custom"
            (Config.provider_display_name cfg "custom");
          let selection = Selection.resolve ~cfg ~session:Selection.empty ~requested:(Selection.normalize { Selection.provider = None; model = None; effort = Some "high"; preset = Some "fast" }) in
          check (option string) "preset fills provider" (Some "openai") selection.Selection.provider;
          check (option string) "preset fills model" (Some "gpt") selection.Selection.model;
          check (option string) "request effort wins" (Some "high") selection.Selection.effort;
          check string "config load persists" "custom"
            (Config.string (Config.load ()) "provider"));
      (* Environment overrides the config file, and flat dotted keys work like nested ones. *)
      with_isolated_xdg (fun ~dir:_ ~config ~state:_ ->
          write_file (Filename.concat config "agentd/config.json")
            {|{"compact.threshold":65,"bash.timeout":"90s","session_retention_days":7}|};
          let cfg = Config.load () in
          check int "flat dotted key" 65 (Config.int cfg "compact.threshold");
          check int "duration in a setting" 90000 (Config.duration_ms cfg "bash.timeout");
          check int "integer setting" 7 (Config.int cfg "session_retention_days");
          with_env_var "AGENTD_COMPACT_THRESHOLD" "90" (fun () ->
              check int "env beats config.json" 90 (Config.int (Config.load ()) "compact.threshold"));
          with_env_var "AGENTD_NO_SESSION" "yes" (fun () ->
              check bool "boolean env override" true (Config.bool (Config.load ()) "no_session"));
          check bool "default applies when unset" false (Config.bool cfg "no_session");
          check (option string) "unknown setting has no value" None
            (Config.string_opt cfg "no.such.setting")))

let test_sandbox () =
  with_isolated_xdg (fun ~dir:_ ~config:_ ~state:_ ->
      let root = temp_dir "agentd-sandbox" in
      let cwd = Filename.concat root "proj" in
      let outside = Filename.concat root "outside" in
      let bin = Filename.concat root "bin" in
      List.iter (fun d -> Unix.mkdir d 0o755) [ cwd; outside; bin ];
      Fun.protect
        ~finally:(fun () -> rm_rf root)
        (fun () ->
          let fake_bwrap = Filename.concat bin "bwrap" in
          write_exec fake_bwrap "#!/bin/sh\nexec \"$@\"\n";
          let cfg_of value =
            let fields = match value with Some v -> [ ("sandbox", `String v) ] | None -> [] in
            { Config.json = `Assoc fields }
          in
          let shell = "/bin/sh" in
          let argv = [ shell; "-c"; "echo hi" ] in
          (* With bwrap on PATH the sandbox is enabled by default. *)
          with_env_var "PATH" bin (fun () ->
              let cfg = cfg_of None in
              check bool "auto enabled when bwrap found" true (Sandbox.enabled cfg);
              (match Sandbox.command cfg ~cwd ~shell ~argv with
              | Ok (executable, args) ->
                  check string "runs bwrap" fake_bwrap executable;
                  check bool "root remounted read-only" true
                    (contains_substring ~sub:"--ro-bind" (String.concat " " args));
                  check bool "cwd bound writable" true
                    (contains_substring ~sub:("--bind " ^ Paths.canonical cwd)
                       (String.concat " " args));
                  check bool "command preserved after separator" true
                    (match List.rev args with
                    | "echo hi" :: "-c" :: s :: _ -> s = shell
                    | _ -> false)
              | Error e -> fail ("unexpected sandbox error: " ^ e));
              let off = cfg_of (Some "off") in
              check bool "off disables sandbox" false (Sandbox.enabled off);
              (match Sandbox.command off ~cwd ~shell ~argv with
              | Ok (executable, args) ->
                  check string "off keeps shell" shell executable;
                  check (list string) "off keeps argv" argv args
              | Error e -> fail ("unexpected off error: " ^ e));
              let on = cfg_of (Some "on") in
              check bool "on requires bwrap" true (Sandbox.enabled on));
          (* Without bwrap on PATH auto falls back and [on] reports an error. *)
          with_env_var "PATH" outside (fun () ->
              let auto = cfg_of None in
              check bool "auto disabled without bwrap" false (Sandbox.enabled auto);
              (match Sandbox.command auto ~cwd ~shell ~argv with
              | Ok (executable, args) ->
                  check string "auto keeps shell" shell executable;
                  check (list string) "auto unwrapped" argv args
              | Error e -> fail ("unexpected auto error: " ^ e));
              let on = cfg_of (Some "on") in
              check bool "on stays enabled without bwrap" true (Sandbox.enabled on);
              (match Sandbox.command on ~cwd ~shell ~argv with
              | Ok _ -> fail "expected missing bwrap error"
              | Error message ->
                  check bool "explains missing bwrap" true
                    (contains_substring ~sub:"bwrap" message)));
          (* An explicit sandbox.bwrap path is used without a PATH lookup. *)
          let explicit =
            { Config.json =
                `Assoc
                  [ ("sandbox", `String "on"); ("sandbox.bwrap", `String fake_bwrap) ]
            }
          in
          with_env_var "PATH" outside (fun () ->
              check bool "explicit bwrap path" true (Sandbox.enabled explicit);
              match Sandbox.command explicit ~cwd ~shell ~argv with
              | Ok (executable, _) -> check string "explicit binary" fake_bwrap executable
              | Error e -> fail ("unexpected explicit sandbox error: " ^ e));
          (* /tmp and directories in sandbox.writable stay writable inside the sandbox. *)
          let cache = Filename.concat outside "cache" in
          Unix.mkdir cache 0o755;
          let writable =
            { Config.json =
                `Assoc
                  [ ("sandbox", `String "on");
                    ("sandbox.bwrap", `String fake_bwrap);
                    ("sandbox.writable", `String cache) ]
            }
          in
          (match Sandbox.command writable ~cwd ~shell ~argv with
          | Ok (_, args) ->
              let joined = String.concat " " args in
              check bool "/tmp always writable" true
                (contains_substring ~sub:("--bind " ^ Paths.canonical "/tmp") joined);
              check bool "configured directory writable" true
                (contains_substring ~sub:("--bind " ^ Paths.canonical cache) joined)
          | Error e -> fail ("unexpected writable sandbox error: " ^ e));
          (* Native file tools may only write inside the session directory. *)
          let on = cfg_of (Some "on") in
          check bool "inside cwd allowed" true
            (Sandbox.write_allowed on ~cwd (Filename.concat cwd "nested/new.txt"));
          check bool "outside cwd denied" false
            (Sandbox.write_allowed on ~cwd (Filename.concat outside "x.txt"));
          check bool "parent traversal denied" false
            (Sandbox.write_allowed on ~cwd (Filename.concat cwd "../outside/x.txt"));
          let link = Filename.concat cwd "link" in
          Unix.symlink outside link;
          check bool "symlinked parent denied" false
            (Sandbox.write_allowed on ~cwd (Filename.concat link "x.txt"));
          let off = cfg_of (Some "off") in
          check bool "disabled allows outside" true
            (Sandbox.write_allowed off ~cwd (Filename.concat outside "x.txt"))))

let test_session () =
  with_isolated_xdg (fun ~dir:_ ~config:_ ~state:_ ->
      let cwd = temp_dir "agentd-session-proj" in
      Fun.protect
        ~finally:(fun () -> rm_rf cwd)
        (fun () ->
          let selection =
            Selection.normalize
              { Selection.provider = Some "mock"; model = Some "mock"; effort = None; preset = None }
          in
          let path, header = Session.create ~cwd ~selection in
          Session.append_record path (Session.Item (Types.user_text "hello"));
          Session.append_record path
            (Session.Item
               (Types.Turn_usage
                  {
                    usage =
                      {
                        Types.usage =
                          {
                            Types.input = Some 10;
                            output = Some 2;
                            cached = None;
                            cache_write = None;
                            cost = Some 0.5;
                          };
                        elapsed_ms = Some 5;
                        uncached_input = None;
                        cost_total = Some 0.5;
                        cost_estimated = false;
                        context_limit = Some 1000;
                        provenance = Types.empty_provenance;
                      };
                    origin = None;
                  }));
          Session.append_record path
            (Session.Selection_record
               {
                 selection with
                 model = Some "other";
               });
          let loaded = Option.get (Session.parse_file path) in
          check int "two items" 2 (List.length loaded.items);
          check (option string) "last selection" (Some "other") loaded.last_selection.Selection.model;
          check bool "find by prefix" true
            (match Session.find ~cwd (String.sub header.id 0 8) with
            | Some l -> l.header.id = header.id
            | None -> false);
          check string "newest" header.id (Option.get (Session.newest ~cwd)).header.id;
          let _, cost = Session.total_usage loaded.items in
          check (option (float 0.0001)) "cost total" (Some 0.5) cost))

let test_turn () =
  let turn = Turn.init () in
  let emit event = Turn.consume turn event in
  emit (Llm.Text_delta "Hello");
  emit (Llm.Tool_call_start { id = "c1"; name = "bash" });
  emit (Llm.Tool_call_delta { id = "c1"; args_delta = "{\"command\":" });
  emit (Llm.Tool_call_delta { id = "c1"; args_delta = "\"ls\"}" });
  emit (Llm.Tool_call_end { id = "c1" });
  emit
    (Llm.Done
       {
         stop_reason = Some "tool_calls";
         usage = Types.empty_usage;
         response_id = Some "r1";
         served_model = None;
         route = None;
       });
  let items = Turn.take_items turn in
  check int "assistant + tool call" 2 (List.length items);
  (match items with
  | [ Types.Assistant { text = "Hello"; _ }; Types.Tool_call { call_id = "c1"; arguments = "{\"command\":\"ls\"}"; tool_name = "bash" } ] -> ()
  | _ -> fail "unexpected turn items");
  let turn = Turn.init () in
  Turn.consume turn (Llm.Text_delta "partial");
  Turn.interrupt turn;
  let interrupted = Turn.take_items turn in
  (match interrupted with
  | [ Types.Assistant { text; origin = Some Types.Interrupted } ] ->
      check bool "interrupt marker" true
        (List.exists (fun line -> line = "[interrupted]") (String.split_on_char '\n' text))
  | _ -> fail "expected interrupted assistant item");
  (* Several tool calls in one turn keep their order and stream arguments independently. *)
  let turn = Turn.init () in
  Turn.consume turn (Llm.Tool_call_start { id = "a"; name = "read" });
  Turn.consume turn (Llm.Tool_call_start { id = "b"; name = "bash" });
  Turn.consume turn (Llm.Tool_call_delta { id = "a"; args_delta = "{\"path\":\"x\"}" });
  Turn.consume turn (Llm.Tool_call_delta { id = "b"; args_delta = "{\"command\":\"ls\"}" });
  Turn.consume turn (Llm.Tool_call_delta { id = "missing"; args_delta = "{}" });
  Turn.consume turn
    (Llm.Done
       {
         stop_reason = Some "tool_calls";
         usage = Types.empty_usage;
         response_id = None;
         served_model = None;
         route = None;
       });
  (match Turn.take_items turn with
  | [
   Types.Tool_call { call_id = "a"; tool_name = "read"; arguments = "{\"path\":\"x\"}" };
   Types.Tool_call { call_id = "b"; tool_name = "bash"; arguments = "{\"command\":\"ls\"}" };
  ] -> ()
  | _ -> fail "expected two tool calls in stream order");
  (* Text before and after a tool call becomes a separate assistant item on each side. *)
  let turn = Turn.init () in
  Turn.consume turn (Llm.Text_delta "thinking");
  Turn.consume turn (Llm.Tool_call_start { id = "c"; name = "write" });
  Turn.consume turn (Llm.Tool_call_delta { id = "c"; args_delta = "{}" });
  Turn.consume turn (Llm.Tool_call_end { id = "c" });
  Turn.consume turn (Llm.Text_delta " after");
  Turn.consume turn
    (Llm.Done
       {
         stop_reason = Some "stop";
         usage = Types.empty_usage;
         response_id = None;
         served_model = None;
         route = None;
       });
  Turn.consume turn (Llm.Text_delta "ignored after done");
  (match Turn.take_items turn with
  | [
   Types.Assistant { text = "thinking"; origin = None };
   Types.Tool_call { call_id = "c"; tool_name = "write"; arguments = "{}" };
   Types.Assistant { text = " after"; origin = None };
  ] -> ()
  | _ -> fail "expected assistant, tool call, and trailing assistant");
  (* An error stops the turn without inventing content. *)
  let turn = Turn.init () in
  Turn.consume turn (Llm.Error { message = "boom"; http_status = Some 500; usage = None });
  Turn.consume turn (Llm.Text_delta "never");
  check int "an error yields no items" 0 (List.length (Turn.take_items turn));
  check bool "an errored turn has no content" false (Turn.has_content turn);
  check bool "a fresh turn has no content" false (Turn.has_content (Turn.init ()));
  (* Reasoning flushes preceding text and is dropped when the turn is interrupted. *)
  let turn = Turn.init () in
  Turn.consume turn (Llm.Text_delta "before");
  Turn.consume turn (Llm.Reasoning_item {|{"summary":"step"}|});
  Turn.consume turn (Llm.Reasoning_delta (Some "partial"));
  Turn.consume turn (Llm.Text_delta "answer");
  Turn.interrupt turn;
  (match Turn.take_items turn with
  | [ Types.Assistant { text = "before"; origin = None };
      Types.Assistant { text = "answer\n[interrupted]"; origin = Some Types.Interrupted } ] -> ()
  | _ -> fail "expected interrupted text without the stored reasoning");
  (* Interrupting before any output still records an interrupted assistant item. *)
  let turn = Turn.init () in
  Turn.interrupt turn;
  check bool "unstarted turn interrupts with a marker" true
    (match Turn.take_items turn with
    | [ Types.Assistant { text = "[interrupted]"; origin = Some Types.Interrupted } ] -> true
    | _ -> false)

let test_style () =
  let env pairs name = List.assoc_opt name pairs in
  let xterm = [ ("TERM", "xterm-256color") ] in
  check bool "auto tty" true
    (Style.color_enabled ~setting:"auto" ~is_tty:true ~env:(env xterm));
  check bool "auto not tty" false
    (Style.color_enabled ~setting:"auto" ~is_tty:false ~env:(env xterm));
  check bool "auto dumb term" false
    (Style.color_enabled ~setting:"auto" ~is_tty:true ~env:(env [ ("TERM", "dumb") ]));
  check bool "auto NO_COLOR" false
    (Style.color_enabled ~setting:"auto" ~is_tty:true
       ~env:(env (("NO_COLOR", "1") :: xterm)));
  check bool "auto CLICOLOR=0" false
    (Style.color_enabled ~setting:"auto" ~is_tty:true
       ~env:(env (("CLICOLOR", "0") :: xterm)));
  check bool "auto CLICOLOR_FORCE off a tty" true
    (Style.color_enabled ~setting:"auto" ~is_tty:false
       ~env:(env [ ("CLICOLOR_FORCE", "1"); ("TERM", "dumb") ]));
  check bool "auto FORCE_COLOR off a tty" true
    (Style.color_enabled ~setting:"auto" ~is_tty:false
       ~env:(env [ ("FORCE_COLOR", "1") ]));
  check bool "auto NO_COLOR beats FORCE_COLOR" false
    (Style.color_enabled ~setting:"auto" ~is_tty:true
       ~env:(env [ ("NO_COLOR", "1"); ("FORCE_COLOR", "1"); ("CLICOLOR_FORCE", "1") ]));
  check bool "always ignores tty and NO_COLOR" true
    (Style.color_enabled ~setting:"always" ~is_tty:false
       ~env:(env [ ("NO_COLOR", "1") ]));
  check bool "never overrides tty" false
    (Style.color_enabled ~setting:"never" ~is_tty:true ~env:(env xterm));
  let styled = { Style.color = true; bell = true; notify = true } in
  check string "assistant styled" "\027[1;36mhello\027[0m" (Style.assistant styled "hello");
  check string "assistant plain when disabled" "hello" (Style.assistant Style.disabled "hello");
  check string "empty text unstyled" "" (Style.assistant styled "");
  check string "tool dimmed" "\027[2m[tool] x\027[0m" (Style.dim styled "[tool] x");
  check string "error red" "\027[31mboo\027[0m" (Style.error styled "boo");
  check string "bell on" "\007" (Style.bell_notice styled);
  check string "bell off" "" (Style.bell_notice Style.disabled);
  check string "notify osc9" "\027]9;done\007" (Style.notify styled "done");
  check string "notify empty message" "" (Style.notify styled "");
  check string "notify off when disabled" "" (Style.notify Style.disabled "done");
  check bool "bell tty xterm" true
    (Style.bell_enabled ~is_tty:true ~env:(env xterm));
  check bool "bell not tty" false
    (Style.bell_enabled ~is_tty:false ~env:(env xterm));
  check bool "bell dumb term" false
    (Style.bell_enabled ~is_tty:true ~env:(env [ ("TERM", "dumb") ]));
  check bool "bell no TERM" false
    (Style.bell_enabled ~is_tty:true ~env:(env []));
  let iterm = [ ("TERM", "xterm-256color"); ("TERM_PROGRAM", "iTerm.app") ] in
  check bool "notify auto iterm" true
    (Style.notify_enabled ~setting:"auto" ~is_tty:true ~env:(env iterm));
  check bool "notify auto wezterm" true
    (Style.notify_enabled ~setting:"auto" ~is_tty:true
       ~env:(env [ ("TERM", "xterm-256color"); ("TERM_PROGRAM", "WezTerm") ]));
  check bool "notify auto kitty term" true
    (Style.notify_enabled ~setting:"auto" ~is_tty:true ~env:(env [ ("TERM", "xterm-kitty") ]));
  check bool "notify auto plain xterm" false
    (Style.notify_enabled ~setting:"auto" ~is_tty:true ~env:(env xterm));
  check bool "notify auto not tty" false
    (Style.notify_enabled ~setting:"auto" ~is_tty:false ~env:(env iterm));
  check bool "notify on forces xterm" true
    (Style.notify_enabled ~setting:"on" ~is_tty:true ~env:(env xterm));
  check bool "notify on dumb term" false
    (Style.notify_enabled ~setting:"on" ~is_tty:true ~env:(env [ ("TERM", "dumb") ]));
  check bool "notify off overrides iterm" false
    (Style.notify_enabled ~setting:"off" ~is_tty:true ~env:(env iterm))

let test_tools () =
  Eio_main.run @@ fun env ->
  let dir = temp_dir "agentd-tools" in
  Fun.protect
    ~finally:(fun () -> rm_rf dir)
    (fun () ->
      let cfg = Config.load () in
      (* Run inside a switch so background fibers are scoped. *)
      Eio.Switch.run @@ fun sw ->
      let tasks = Task.create_registry ~max_running:2 in
      let ctx : Tools.ctx =
        {
          env;
          sw;
          cwd = dir;
          session_id = "test";
          tasks;
          cfg;
          cancel = Cancel.create ();
          remote = (fun ~path:_ ~tool:_ ~args:_ -> None);
        }
      in
      let output = Tools.run ctx ~name:"write" ~args:{|{"path":"a.txt","content":"one\ntwo\n"}|} in
      check bool "write said created" true (String.starts_with ~prefix:"created a.txt" output);
      check string "file written" "one\ntwo\n" (Option.get (Paths.read_file_opt (Filename.concat dir "a.txt")));
      let ambiguous =
        Tools.run ctx ~name:"edit" ~args:{|{"path":"a.txt","old_string":"o","new_string":"0"}|}
      in
      check bool "rejects ambiguous edit" true (String.starts_with ~prefix:"edit failed" ambiguous);
      let edit_out =
        Tools.run ctx ~name:"edit" ~args:{|{"path":"a.txt","old_string":"two","new_string":"TWO"}|}
      in
      ignore edit_out;
      check string "edited content" "one\nTWO\n"
        (Option.get (Paths.read_file_opt (Filename.concat dir "a.txt")));
      let replace_all =
        Tools.run ctx ~name:"edit"
          ~args:{|{"path":"a.txt","old_string":"o","new_string":"0","replace_all":true}|}
      in
      ignore replace_all;
      check string "replace all" "0ne\nTWO\n"
        (Option.get (Paths.read_file_opt (Filename.concat dir "a.txt")));
      let read_out = Tools.run ctx ~name:"read" ~args:{|{"path":"a.txt"}|} in
      check bool "read has line prefix" true (String.length read_out > 0);
      check bool "read shows line number" true
        (List.exists (fun line -> String.length line > 0)
           (String.split_on_char '\n' read_out));
      (* An edits array applies in order and reports a unified diff from diff(1). *)
      let multi =
        Tools.run ctx ~name:"edit"
          ~args:{|{"path":"a.txt","edits":[{"old_string":"0ne","new_string":"ONE"},{"old_string":"TWO","new_string":"TWO\nTHREE"}]}|}
      in
      check bool "multi edit succeeds" true (String.starts_with ~prefix:"edited a.txt" multi);
      check bool "multi edit shows a unified diff" true
        (contains_substring ~sub:"--- a/a.txt" multi
        && contains_substring ~sub:"+THREE" multi);
      check string "multi edit applied in order" "ONE\nTWO\nTHREE\n"
        (Option.get (Paths.read_file_opt (Filename.concat dir "a.txt")));
      (* A failing item leaves the file untouched. *)
      let failed =
        Tools.run ctx ~name:"edit"
          ~args:{|{"path":"a.txt","edits":[{"old_string":"ONE","new_string":"1"},{"old_string":"missing","new_string":"x"}]}|}
      in
      check bool "failed multi edit is reported" true
        (String.starts_with ~prefix:"edit failed (file unchanged)" failed);
      check string "failed multi edit leaves the file alone" "ONE\nTWO\nTHREE\n"
        (Option.get (Paths.read_file_opt (Filename.concat dir "a.txt")));
      check bool "edit of a missing file is reported" true
        (String.starts_with ~prefix:"edit: missing.txt: cannot read file"
           (Tools.run ctx ~name:"edit"
              ~args:{|{"path":"missing.txt","old_string":"a","new_string":"b"}|}));
      check bool "unknown tool is reported" true
        (Tools.run ctx ~name:"nope" ~args:"{}" = "unknown tool: nope");
      (* write creates parent directories and tells an unchanged rewrite apart from an edit. *)
      let nested = Tools.run ctx ~name:"write" ~args:{|{"path":"nested/dir/b.txt","content":"deep\n"}|} in
      check bool "write creates parent directories" true
        (String.starts_with ~prefix:"created nested/dir/b.txt" nested);
      check string "nested file written" "deep\n"
        (Option.get (Paths.read_file_opt (Filename.concat dir "nested/dir/b.txt")));
      let unchanged =
        Tools.run ctx ~name:"write" ~args:{|{"path":"nested/dir/b.txt","content":"deep\n"}|}
      in
      check bool "rewriting the same content reports unchanged" true
        (contains_substring ~sub:"(unchanged)" unchanged);
      let changed =
        Tools.run ctx ~name:"write" ~args:{|{"path":"nested/dir/b.txt","content":"deeper\n"}|}
      in
      check bool "a changed rewrite shows a diff" true
        (contains_substring ~sub:"--- a/nested/dir/b.txt" changed
        && contains_substring ~sub:"+deeper" changed);
      check bool "unknown task is reported" true
        (contains_substring ~sub:"no such task: nope"
           (Tools.run ctx ~name:"task_wait" ~args:{|{"id":"nope","timeout_seconds":0}|}));
      let remote_ctx = { ctx with remote = (fun ~path:_ ~tool:_ ~args:_ -> Some "forwarded output") } in
      check string "remote forwarding shortcut" "forwarded output"
        (Tools.run remote_ctx ~name:"read" ~args:{|{"path":"/elsewhere/x"}|}))

let test_runs () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let registry = Runs.create_registry ~keep:2 in
  let event kind = [ Jsonu.field "kind" (`String kind) ] in
  let run = Runs.create registry ~id:"r1" ~cwd:"/tmp" in
  check int "first seq" 1 (Runs.append run (event "started"));
  check int "second seq" 2 (Runs.append run (event "item"));
  check int "last seq" 2 (Runs.last_seq run);
  check int "all events" 2 (List.length (Runs.events_after run 0));
  check int "events after first" 1 (List.length (Runs.events_after run 1));
  check int "events after last" 0 (List.length (Runs.events_after run 2));
  check bool "journal keeps order" true
    (match Runs.events_after run 0 with
    | [ (1, first); (2, second) ] ->
        Jsonu.get_string "kind" (Jsonu.obj first) = Some "started"
        && Jsonu.get_string "kind" (Jsonu.obj second) = Some "item"
    | _ -> false);
  check bool "run starts unfinished" true (Runs.result_of run = None);
  Runs.finish run [ Jsonu.field "outcome" (`String "complete") ];
  Runs.finish run [ Jsonu.field "outcome" (`String "error") ];
  check bool "first result wins" true
    (match Runs.result_of run with
    | Some result -> Jsonu.get_string "outcome" (Jsonu.obj result) = Some "complete"
    | None -> false);
  check bool "summary reports finished" true
    (Runs.summary registry run).Runs.finished;
  (* Live runs are never pruned; finished ones are dropped oldest first. *)
  let finish id =
    let run = Runs.create registry ~id ~cwd:"/tmp" in
    ignore (Runs.append run (event "started"));
    Runs.finish run [ Jsonu.field "outcome" (`String "complete") ];
    run
  in
  ignore (finish "r2");
  ignore (finish "r3");
  ignore (finish "r4");
  check bool "oldest finished run pruned" true (Runs.find registry "r1" = None);
  check bool "newest finished run kept" true (Runs.find registry "r4" <> None);
  let live = Runs.create registry ~id:"r5" ~cwd:"/tmp" in
  ignore (finish "r6");
  ignore (finish "r7");
  check bool "live run survives pruning" true (Runs.find registry "r5" <> None);
  check int "runs list filtered by cwd" 0 (List.length (Runs.list registry ~cwd:"/elsewhere" ()));
  (* A follower blocks until a new event or the result arrives. *)
  Eio.Switch.run @@ fun sw ->
  let followed = Runs.create registry ~id:"r8" ~cwd:"/tmp" in
  Eio.Fiber.fork ~sw (fun () ->
      Eio.Time.sleep clock 0.05;
      ignore (Runs.append followed (event "late")));
  Runs.await_progress followed ~after:0;
  check int "follower sees the late event" 1 (List.length (Runs.events_after followed 0));
  Eio.Fiber.fork ~sw (fun () ->
      Eio.Time.sleep clock 0.05;
      Runs.finish followed [ Jsonu.field "outcome" (`String "complete") ]);
  Runs.await_progress followed ~after:1;
  check bool "follower sees the result" true (Runs.result_of followed <> None);
  ignore live;
  (* Runs for one directory queue FIFO; other directories start independently. *)
  let q = Runs.create_registry ~keep:4 in
  let mk id cwd = Runs.create q ~id ~cwd in
  let a = mk "a" "/one" in
  let b = mk "b" "/one" in
  let c = mk "c" "/two" in
  let ahead_a, spawn_a = Runs.enqueue q a in
  check int "first run has nobody ahead" 0 ahead_a;
  check bool "first run spawns a worker" true spawn_a;
  let ahead_b, spawn_b = Runs.enqueue q b in
  check int "second run queues behind the first" 1 ahead_b;
  check bool "second run shares the worker" false spawn_b;
  let ahead_c, spawn_c = Runs.enqueue q c in
  check int "other directory is independent" 0 ahead_c;
  check bool "other directory spawns its own worker" true spawn_c;
  let queued_summary = Runs.summary q b in
  check bool "queued status" true (queued_summary.Runs.status = Runs.Queued);
  check (option int) "queue position behind queued head" (Some 2)
    queued_summary.Runs.queue_position;
  (match Runs.next q ~cwd:"/one" with
  | `Run first -> check string "head runs first" "a" first.Runs.id
  | `Idle -> fail "expected a run");
  check bool "head is running" true ((Runs.summary q a).Runs.status = Runs.Running);
  check (option int) "queued run still waiting" (Some 1)
    (Runs.summary q b).Runs.queue_position;
  (* Cancelling a queued run removes it without disturbing its predecessor. *)
  (match Runs.take_queued q ~id:"b" with
  | Some taken -> check string "taken queued run" "b" taken.Runs.id
  | None -> fail "expected queued run");
  check bool "queue cancel is idempotent" true (Runs.take_queued q ~id:"b" = None);
  check bool "worker goes idle once the queue empties" true
    (match Runs.next q ~cwd:"/one" with `Idle -> true | `Run _ -> false);
  let d = mk "d" "/one" in
  let ahead_d, spawn_d = Runs.enqueue q d in
  check int "idle directory starts fresh" 0 ahead_d;
  check bool "fresh worker spawned" true spawn_d

let test_git_author_env () =
  with_isolated_xdg (fun ~dir:_ ~config:_ ~state:_ ->
      let cfg = Config.load () in
      check (list (pair string string)) "default agent author"
        [ ("GIT_AUTHOR_NAME", "agentd"); ("GIT_AUTHOR_EMAIL", "agentd@localhost") ]
        (Tools.git_author_env cfg);
      with_env_var "AGENTD_GIT_AUTHOR_NAME" "bot" (fun () ->
          with_env_var "AGENTD_GIT_AUTHOR_EMAIL" "bot@example.com" (fun () ->
              let cfg = Config.load () in
              check (list (pair string string)) "author overridden by env"
                [ ("GIT_AUTHOR_NAME", "bot"); ("GIT_AUTHOR_EMAIL", "bot@example.com") ]
                (Tools.git_author_env cfg))))

let test_provider_json () =
  let request : Llm.request =
    {
      cwd = "/tmp";
      system = Some "SYS";
      items =
        [
          Types.user_text "hi";
          Types.Turn_boundary;
          Types.Assistant { text = "calling"; origin = None };
          Types.Tool_call { call_id = "c1"; tool_name = "bash"; arguments = "{\"command\":\"true\"}" };
          Types.Tool_result { call_id = "c1"; output = "ok"; origin = None };
        ];
      tools =
        [
          {
            Llm.name = "bash";
            description = "run";
            schema = `Assoc [ ("type", `String "object") ];
          };
        ];
      effort = Some "high";
      session_id = Some "sid";
      max_tokens = Some 100;
    }
  in
  let def =
    {
      Config.id = "test";
      kind = Config.Openai;
      display_name = "Test";
      base_url = "http://127.0.0.1:1/v1";
      api_key_env = None;
      default_model = None;
      headers = [];
      extra_body = Some (`Assoc [ ("extra", `Bool true) ]);
      context_limit = None;
      max_tokens = None;
      local = false;
      internal = false;
    }
  in
  let json = Provider_openai.build_json request ~model:"m" def in
  let messages = Option.get (Jsonu.get_list "messages" json) in
  (match messages with
  | first :: _ ->
      check (option string) "system message first" (Some "system")
        (Jsonu.get_string "role" first)
  | [] -> fail "no messages");
  let assistant =
    List.find (fun m -> Jsonu.get_string "role" m = Some "assistant") messages
  in
  check string "assistant content" "calling" (Option.get (Jsonu.get_string "content" assistant));
  check bool "assistant has tool_calls" true (Jsonu.get_list "tool_calls" assistant <> None);
  let tool_msg = List.find (fun m -> Jsonu.get_string "role" m = Some "tool") messages in
  check (option string) "tool call id" (Some "c1") (Jsonu.get_string "tool_call_id" tool_msg);
  check string "effort sent" "high" (Option.get (Jsonu.get_string "reasoning_effort" json));
  check bool "extra body merged" true (Jsonu.get_bool "extra" json = Some true);
  let anthropic_json = Provider_anthropic.build_json request ~model:"m" in
  let msgs = Option.get (Jsonu.get_list "messages" anthropic_json) in
  check bool "anthropic merges roles" true (List.length msgs = 3);
  check (option string) "anthropic system" (Some "SYS")
    (Jsonu.get_string "system" anthropic_json);
  check bool "anthropic tools" true (Jsonu.get_list "tools" anthropic_json <> None)

let test_model_inference () =
  let choose kind ids = Option.value (Provider.choose_model ~kind ids) ~default:"(none)" in
  let openai_catalog =
    [ "text-embedding-3-small"; "whisper-1"; "dall-e-3"; "gpt-4o-mini"; "gpt-4.1"; "o3" ]
  in
  check string "openai picks newest chat model" "gpt-4.1" (choose Config.Openai openai_catalog);
  check string "stable preferred over preview" "gpt-4.1"
    (choose Config.Openai [ "gpt-5-preview"; "gpt-4.1" ]);
  check string "full size preferred over mini" "gpt-5"
    (choose Config.Openai [ "gpt-5-mini"; "gpt-5" ]);
  check string "anthropic prefers newest sonnet" "claude-sonnet-4-5-20250929"
    (choose Config.Anthropic
       [
         "claude-haiku-4-5-20251001";
         "claude-opus-4-1-20250805";
         "claude-sonnet-4-5-20250929";
       ]);
  check string "anthropic sonnet over opus at same version" "claude-sonnet-4-5-20250929"
    (choose Config.Anthropic [ "claude-opus-4-5-20251101"; "claude-sonnet-4-5-20250929" ]);
  check string "deepseek chat over reasoner" "deepseek-chat"
    (choose Config.Openai [ "deepseek-reasoner"; "deepseek-chat" ]);
  check string "non-chat fallback" "only-embedding-1"
    (choose Config.Openai [ "only-embedding-1" ]);
  check (option string) "empty catalog" None (Provider.choose_model ~kind:Config.Openai []);
  let def =
    {
      Config.id = "test";
      kind = Config.Anthropic;
      display_name = "Test";
      base_url = "https://api.example/v1/";
      api_key_env = Some "AGENTD_TEST_API_KEY";
      default_model = None;
      headers = [];
      extra_body = None;
      context_limit = None;
      max_tokens = None;
      local = false;
      internal = false;
    }
  in
  check string "models url trims slash" "https://api.example/v1/models" (Provider.models_url def);
  with_env_var "AGENTD_TEST_API_KEY" "k" (fun () ->
      let headers = Provider.discovery_headers def in
      check (option string) "anthropic discovery key header" (Some "k")
        (List.assoc_opt "x-api-key" headers);
      check bool "anthropic discovery version header" true
        (List.assoc_opt "anthropic-version" headers <> None);
      let openai_def = { def with kind = Config.Openai; base_url = "https://api.example/v1" } in
      check (option string) "openai discovery bearer header" (Some "Bearer k")
        (List.assoc_opt "authorization" (Provider.discovery_headers openai_def)))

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
  let agentctl, _agentd = find_binaries () in
  { root; proj; home; config; state; runtime; script; agentctl }

let env_of t extra =
  integration_env ~home:t.home ~config:t.config ~state:t.state ~runtime:t.runtime
    (("AGENTD_MOCK_SCRIPT", t.script) :: extra)

let agentctl ?stdin_path t args extra =
  run_proc ?stdin_path ~prog:t.agentctl ~args ~env:(env_of t extra) ~cwd:t.proj ()

let stop_daemons t =
  ignore (agentctl t [ "daemon"; "stop"; t.proj ] []);
  ()

let with_integration ?script_text name f =
  let t = make_integration ?script_text name in
  Fun.protect
    ~finally:(fun () ->
      stop_daemons t;
      rm_rf t.root)
    (fun () -> f t)

let test_e2e_oneshot () =
  with_integration ~script_text:"text hello from mock\nusage in=7 out=3\nend-turn\n" "oneshot"
    (fun t ->
      let result = agentctl t [ "do"; "--provider"; "mock"; "--json"; "hello" ] [] in
      check int "exit 0" 0 (exit_code result);
      let records = json_lines result.stdout in
      check bool "has session record" true
        (List.exists (fun j -> Jsonu.get_string "type" j = Some "session") records);
      let result_record = List.find (fun j -> Jsonu.get_string "type" j = Some "result") records in
      check (option string) "outcome" (Some "complete") (Jsonu.get_string "outcome" result_record);
      check (option string) "text" (Some "hello from mock") (Jsonu.get_string "text" result_record);
      check bool "session id present" true (Jsonu.get_string "session_id" result_record <> None);
      (* Plain one-shot prints final answer on stdout and diagnostics on stderr. *)
      let plain = agentctl t [ "do"; "--provider"; "mock"; "plain" ] [] in
      check int "plain exit 0" 0 (exit_code plain);
      check string "plain stdout" "hello from mock\n" plain.stdout;
      check bool "plain stderr banner" true
        (String.starts_with ~prefix:"agentctl: mock | mock" plain.stderr))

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
      let result = agentctl t [ "do"; "--provider"; "mock"; "--json"; "do it" ] [] in
      check int "exit 0" 0 (exit_code result);
      let file = Filename.concat t.proj "a.txt" in
      check string "file content" "one\nTWO\n" (Option.get (Paths.read_file_opt file));
      let records = json_lines result.stdout in
      let result_record = List.find (fun j -> Jsonu.get_string "type" j = Some "result") records in
      check (option string) "outcome" (Some "complete") (Jsonu.get_string "outcome" result_record);
      let tool_results =
        List.filter (fun j -> Jsonu.get_string "kind" j = Some "tool_result") records
      in
      check int "three tool results" 3 (List.length tool_results))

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
      let result = agentctl t [ "do"; "--provider"; "mock"; "--json"; "commit" ] [] in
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
      check bool "agent author, repo committer" true
        (List.exists
           (fun o ->
             contains_substring ~sub:"agentd|agentd@localhost|Repo User|repo@example.com" o)
           outputs))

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

(* Start a run whose client is killed while the daemon is still working, then attach from a
   second client. The run must finish in the daemon and the attached client must see its
   output. *)
let detached_run t script_name =
  let io_dir = temp_dir "agentd-int-io" in
  let out_path = Filename.concat io_dir "stdout" in
  let err_path = Filename.concat io_dir "stderr" in
  let pid =
    spawn_proc ~prog:t.agentctl
      ~args:[ "do"; "--provider"; "mock"; "--json"; "hello" ]
      ~env:(env_of t []) ~cwd:t.proj ~out_path ~err_path ()
  in
  check bool ("session created for " ^ script_name) true (wait_for_session t);
  Unix.sleepf 0.2;
  Unix.kill pid Sys.sigkill;
  ignore (Unix.waitpid [] pid);
  rm_rf io_dir

let test_e2e_attach_review () =
  let script = "text first\ndelay 2000\ntext second\nend-turn\n" in
  with_integration ~script_text:script "attach-review" (fun t ->
      detached_run t "attach-review";
      let result = agentctl t [ "--attach"; "--review" ] [] in
      check int "attach exit 0" 0 (exit_code result);
      check bool "review replays intermediate output" true
        (contains_substring ~sub:"first" result.stdout
        && contains_substring ~sub:"second" result.stdout);
      (* The run finished and persisted its assistant text despite the detached client. *)
      with_env_var "XDG_STATE_HOME" t.state (fun () ->
          let loaded = Option.get (Session.newest ~cwd:t.proj) in
          let assistant =
            List.filter_map
              (function Types.Assistant { text; _ } -> Some text | _ -> None)
              loaded.items
            |> String.concat ""
          in
          check bool "run completed in the daemon" true
            (contains_substring ~sub:"first" assistant
            && contains_substring ~sub:"second" assistant)))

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
      let io2, _out2, err2, pid2 = spawn "two" [ "--continue" ] "two" in
      check bool "second run reports queued" true
        (wait_for_contents err2 "queued" (Unix.gettimeofday () +. 5.));
      let io3, _out3, err3, pid3 = spawn "three" [ "--continue" ] "three" in
      check bool "third run reports queued" true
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
      check (option string) "cancelled queued outcome" (Some "interrupted")
        (outcome_of result3.stdout);
      (* Both executed prompts continued the same session in order; the cancelled request
         never started and left no trace. *)
      with_env_var "XDG_STATE_HOME" t.state (fun () ->
          let loaded = Option.get (Session.newest ~cwd:t.proj) in
          let user_texts =
            List.filter_map
              (function Types.User { text; origin = None } -> Some text | _ -> None)
              loaded.items
          in
          check (list string) "queued prompts ran in order" [ "one"; "two" ] user_texts))

let test_e2e_attach_follow () =
  let script = "text first\ndelay 2000\ntext second\nend-turn\n" in
  with_integration ~script_text:script "attach-follow" (fun t ->
      detached_run t "attach-follow";
      let result = agentctl t [ "--attach"; "--json" ] [] in
      check int "attach exit 0" 0 (exit_code result);
      let records = json_lines result.stdout in
      let result_record =
        List.find_opt (fun j -> Jsonu.get_string "type" j = Some "result") records
      in
      check (option string) "attach outcome" (Some "complete")
        (Option.bind result_record (fun j -> Jsonu.get_string "outcome" j));
      (* Without --review the output produced before attaching was not replayed. *)
      check bool "no backlog without --review" false
        (List.exists (fun j -> Jsonu.get_string "kind" j = Some "user") records);
      let run_id =
        Option.get
          (Option.bind result_record (fun j -> Jsonu.get_string "run_id" j))
      in
      (* A finished run can still be revisited by ID to review its journal. *)
      let replay = agentctl t [ "--attach=" ^ run_id; "--review"; "--json" ] [] in
      check int "attach to finished run exit 0" 0 (exit_code replay);
      let replayed = json_lines replay.stdout in
      check bool "review replays the journal" true
        (List.exists (fun j -> Jsonu.get_string "kind" j = Some "user") replayed));
  ()

let test_e2e_sandbox () =
  match Paths.which "bwrap" with
  | None -> ()
  | Some _ ->
      let agentctl_path, _ = find_binaries () in
      let script =
        Printf.sprintf
          "tool bash {\"command\": \"printf in > inside.txt; (printf out > ../outside.txt 2>/dev/null || echo write-denied); %s daemon status >/dev/null 2>&1 && echo ipc-ok || echo ipc-failed\"}\n\
           end-turn\n\
           tool write {\"path\": \"../outside-native.txt\", \"content\": \"no\"}\n\
           end-turn\n\
           text done\n\
           end-turn\n"
          agentctl_path
      in
      with_integration ~script_text:script "sandbox" (fun t ->
          let result = agentctl t [ "do"; "--provider"; "mock"; "--json"; "hello" ] [] in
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
          check bool "bash write outside denied" false
            (Sys.file_exists (Filename.concat t.root "outside.txt"));
          check bool "native write outside denied" false
            (Sys.file_exists (Filename.concat t.root "outside-native.txt"));
          check bool "outer write denied reported" true
            (contains_substring ~sub:"write-denied" combined);
          check bool "native write denied reported" true
            (contains_substring ~sub:"sandbox confines writes" combined);
          check bool "daemon communication works inside sandbox" true
            (contains_substring ~sub:"ipc-ok" combined));
      (* The sandbox can be disabled explicitly. *)
      let disabled_script =
        "tool bash {\"command\": \"printf out > ../escape.txt && echo escaped\"}\n\
         end-turn\n\
         text done\n\
         end-turn\n"
      in
      with_integration ~script_text:disabled_script "sandbox-off" (fun t ->
          write_file (Filename.concat t.config "agentd/config.json") {|{"sandbox":"off"}|};
          let result = agentctl t [ "do"; "--provider"; "mock"; "--json"; "hello" ] [] in
          check int "sandbox disabled exit 0" 0 (exit_code result);
          check bool "bash writes outside when disabled" true
            (Sys.file_exists (Filename.concat t.root "escape.txt")))

let test_e2e_resume () =
  let script =
    "text first answer\nusage in=4 out=1\nend-turn\n\
     text second answer\nusage in=5 out=2\nend-turn\n"
  in
  with_integration ~script_text:script "resume" (fun t ->
      let first = agentctl t [ "do"; "--provider"; "mock"; "--json"; "one" ] [] in
      check int "first exit 0" 0 (exit_code first);
      let records = json_lines first.stdout in
      let result_record = List.find (fun j -> Jsonu.get_string "type" j = Some "result") records in
      let sid = Option.get (Jsonu.get_string "session_id" result_record) in
      let second =
        agentctl t [ "do"; "--provider"; "mock"; "--json"; "--resume"; sid; "two" ] []
      in
      check int "second exit 0" 0 (exit_code second);
      let second_records = json_lines second.stdout in
      let second_result =
        List.find (fun j -> Jsonu.get_string "type" j = Some "result") second_records
      in
      check (option string) "second text" (Some "second answer")
        (Jsonu.get_string "text" second_result);
      check (option string) "same session" (Some sid)
        (Jsonu.get_string "session_id" second_result);
      (* --resume without an id lists this directory's sessions. *)
      let listed = agentctl t [ "--resume" ] [] in
      check int "resume listing exit 0" 0 (exit_code listed);
      check bool "listing shows the session" true (contains_substring ~sub:sid listed.stdout);
      (* Session file holds both prompts and both answers. *)
      with_env_var "XDG_STATE_HOME" t.state (fun () ->
          let loaded = Option.get (Session.find ~cwd:t.proj sid) in
          let user_texts =
            List.filter_map
              (function Types.User { text; origin = None } -> Some text | _ -> None)
              loaded.items
          in
          check (list string) "both user prompts" [ "one"; "two" ] user_texts))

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
  let run_in cwd script args =
    run_proc ~prog:agentctl ~args ~env:(base_env [ ("AGENTD_MOCK_SCRIPT", script) ]) ~cwd ()
  in
  Fun.protect
    ~finally:(fun () ->
      ignore (run_in parent parent_script [ "daemon"; "stop"; parent ]);
      ignore (run_in sub child_script [ "daemon"; "stop"; sub ]);
      rm_rf root)
    (fun () ->
      let child = run_in sub child_script [ "do"; "--provider"; "mock"; "child" ] in
      check int "child exit" 0 (exit_code child);
      let parent_run = run_in parent parent_script [ "do"; "--provider"; "mock"; "parent" ] in
      check int "parent exit" 0 (exit_code parent_run);
      check string "forwarded write" "forwarded\n"
        (Option.get (Paths.read_file_opt (Filename.concat sub "from-parent.txt")));
      let listed = run_in parent parent_script [ "daemon"; "list" ] in
      check bool "lists both daemons" true
        (String.contains listed.stdout '\n'
        && List.length (String.split_on_char '\n' (String.trim listed.stdout)) = 2);
      let status = run_in parent parent_script [ "daemon"; "status"; parent ] in
      check bool "parent reports child" true
        (String.contains status.stdout '1' && String.starts_with ~prefix:"root: " status.stdout))

let test_e2e_hooks () =
  let script =
    "tool bash {\"command\": \"echo allowed\"}\n\
     end-turn\n\
     tool bash {\"command\": \"echo forbidden\"}\n\
     end-turn\n\
     text done\n\
     end-turn\n"
  in
  with_integration ~script_text:script "hooks" (fun t ->
      let hooks = Filename.concat t.proj ".agentd/hooks" in
      write_exec (Filename.concat hooks "before-prompt")
        "#!/bin/sh\n\
         payload=$(cat)\n\
         printf '%s\\n' \"$payload\" > before-prompt.json\n\
         printf '%s|%s\\n' \"$AGENTD_HOOK\" \"$AGENTD_PROVIDER\" > before-prompt.env\n\
         pwd > hook.cwd\n";
      write_exec (Filename.concat hooks "after-prompt")
        "#!/bin/sh\n\
         payload=$(cat)\n\
         printf '%s\\n' \"$payload\" > after-prompt.json\n\
         printf '%s\\n' \"$AGENTD_OUTCOME\" > after-prompt.outcome\n\
         echo project >> order.log\n";
      write_exec (Filename.concat hooks "before-tool")
        "#!/bin/sh\n\
         payload=$(cat)\n\
         printf '%s\\n' \"$payload\" >> before-tool.log\n\
         case \"$payload\" in\n\
           *forbidden*) echo \"forbidden command\" >&2; exit 1;;\n\
         esac\n\
         exit 0\n";
      write_exec (Filename.concat hooks "after-tool")
        "#!/bin/sh\n\
         payload=$(cat)\n\
         printf '%s\\n' \"$payload\" >> after-tool.log\n";
      write_exec (Filename.concat t.config "agentd/hooks/after-prompt")
        "#!/bin/sh\necho global >> \"$AGENTD_CWD/order.log\"\n";
      let result = agentctl t [ "do"; "--provider"; "mock"; "--json"; "run hooks" ] [] in
      check int "hook run exit 0" 0 (exit_code result);
      let records = json_lines result.stdout in
      let result_record = List.find (fun j -> Jsonu.get_string "type" j = Some "result") records in
      check (option string) "hook run outcome" (Some "complete")
        (Jsonu.get_string "outcome" result_record);
      let session_id = Option.get (Jsonu.get_string "session_id" result_record) in
      let tool_results =
        List.filter (fun j -> Jsonu.get_string "kind" j = Some "tool_result") records
      in
      check int "two tool results" 2 (List.length tool_results);
      let outputs =
        List.map (fun j -> Option.value (Jsonu.get_string "output" j) ~default:"") tool_results
      in
      check bool "allowed command ran" true
        (List.exists (fun o -> String.contains o 'a' && String.starts_with ~prefix:"allowed" o) outputs);
      check bool "forbidden command blocked" true
        (List.exists
           (fun o ->
             String.starts_with ~prefix:"before-tool hook failed" o
             && String.contains o 'f')
           outputs);
      let before_prompt = Option.get (Paths.read_file_opt (Filename.concat t.proj "before-prompt.json")) in
      let before_json = Option.get (Jsonu.parse_opt (String.trim before_prompt)) in
      check (option string) "before-prompt payload prompt" (Some "run hooks")
        (Jsonu.get_string "prompt" before_json);
      check string "before-prompt env" "before-prompt|mock\n"
        (Option.get (Paths.read_file_opt (Filename.concat t.proj "before-prompt.env")));
      check string "hook cwd" (t.proj ^ "\n")
        (Option.get (Paths.read_file_opt (Filename.concat t.proj "hook.cwd")));
      let after_prompt = Option.get (Paths.read_file_opt (Filename.concat t.proj "after-prompt.json")) in
      let after_json = Option.get (Jsonu.parse_opt (String.trim after_prompt)) in
      check (option string) "after-prompt outcome" (Some "complete")
        (Jsonu.get_string "outcome" after_json);
      check (option string) "after-prompt session" (Some session_id)
        (Jsonu.get_string "session_id" after_json);
      check string "after-prompt env outcome" "complete\n"
        (Option.get (Paths.read_file_opt (Filename.concat t.proj "after-prompt.outcome")));
      check string "hooks run global then project" "global\nproject\n"
        (Option.get (Paths.read_file_opt (Filename.concat t.proj "order.log")));
      let before_tool_log =
        String.split_on_char '\n'
          (Option.value (Paths.read_file_opt (Filename.concat t.proj "before-tool.log")) ~default:"")
        |> List.filter (fun l -> l <> "")
      in
      check int "before-tool called for both" 2 (List.length before_tool_log);
      let after_tool_log =
        String.split_on_char '\n'
          (Option.value (Paths.read_file_opt (Filename.concat t.proj "after-tool.log")) ~default:"")
        |> List.filter (fun l -> l <> "")
      in
      check int "after-tool only for executed" 1 (List.length after_tool_log))

let test_e2e_hooks_control () =
  let script = "text hi\nend-turn\n" in
  with_integration ~script_text:script "hooks-abort" (fun t ->
      write_exec (Filename.concat t.proj ".agentd/hooks/before-prompt")
        "#!/bin/sh\necho \"not allowed now\" >&2\nexit 1\n";
      let result = agentctl t [ "do"; "--provider"; "mock"; "hi" ] [] in
      check int "aborted exit 1" 1 (exit_code result);
      check bool "hook stderr reported" true
        (String.starts_with ~prefix:"agentctl: before-prompt hook failed: not allowed now"
           result.stderr);
      check bool "aborted run records no session" false
        (Sys.file_exists (Filename.concat t.state "agentd/sessions")));
  with_integration ~script_text:script "hooks-disabled" (fun t ->
      write_exec (Filename.concat t.proj ".agentd/hooks/before-prompt")
        "#!/bin/sh\nexit 1\n";
      let result = agentctl t [ "do"; "--provider"; "mock"; "hi" ] [ ("AGENTD_NO_HOOKS", "1") ] in
      check int "no_hooks disables hooks" 0 (exit_code result);
      check string "no_hooks still answers" "hi\n" result.stdout);
  with_integration ~script_text:script "hooks-timeout" (fun t ->
      write_exec (Filename.concat t.proj ".agentd/hooks/before-prompt")
        "#!/bin/sh\nsleep 5\necho late >&2\nexit 1\n";
      let started = Unix.gettimeofday () in
      let result =
        agentctl t [ "do"; "--provider"; "mock"; "hi" ] [ ("AGENTD_HOOKS_TIMEOUT", "100ms") ]
      in
      let elapsed = Unix.gettimeofday () -. started in
      check int "timeout exit 1" 1 (exit_code result);
      check bool "timeout reported" true
        (String.starts_with ~prefix:"agentctl: before-prompt hook timed out" result.stderr);
      check bool "timeout fired promptly" true (elapsed < 3.0))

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
      let pid =
        spawn_proc ~new_session:true ~prog:t.agentctl
          ~args:[ "do"; "--provider"; "mock"; "--json"; "first" ]
          ~env:(env_of t []) ~cwd:t.proj ~out_path ~err_path ()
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
      let session_id =
        List.find_map
          (fun j ->
            if Jsonu.get_string "type" j = Some "session" then Jsonu.get_string "id" j
            else None)
          records
      in
      let follow =
        match session_id with
        | Some id ->
            agentctl t
              [ "do"; "--provider"; "mock"; "--resume"; id; "second" ]
              []
        | None -> fail "no session record in interrupt output"
      in
      check int "follow-up exit 0" 0 (exit_code follow);
      (* A fresh daemon would reset the mock script cursor and replay turn one instead. *)
      check string "same daemon answered follow-up" "second answer\n" follow.stdout)

(* A stand-in for a daemon from another build: it claims the root with its own socket and
   registry entry, reports [protocol] from [hello] (absent when the daemon predates the field),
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
                if method_name = "hello" then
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

(* A client must not fail with "unknown method" when the daemon owning its directory predates the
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
              let result = agentctl t [ "do"; "--provider"; "mock"; "hello" ] [] in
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
              check bool "a current daemon owns the root"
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
              let result = agentctl t [ "do"; "--provider"; "mock"; "hello" ] [] in
              check int "a newer daemon is refused" 1 (exit_code result);
              check bool "the error names both protocols" true
                (contains_substring ~sub:"speaks protocol 99" result.stderr
                && contains_substring ~sub:(Printf.sprintf "agentctl speaks %d" Protocol.version)
                     result.stderr);
              check bool "the error points at agentctl" true
                (contains_substring ~sub:"update agentctl" result.stderr);
              check bool "the newer daemon keeps running" true
                (try
                   Unix.kill newer_pid 0;
                   true
                 with Unix.Unix_error _ -> false))))

(* A piped prompt becomes the prompt, and --no-session keeps a run out of the session files.
   The mock provider keys its script cursor by session id, so the unrecorded run sees the first
   turn again. *)
let test_e2e_stdin_and_no_session () =
  with_integration ~script_text:"text stdin answer\nend-turn\n" "stdin" (fun t ->
      let prompt_file = Filename.concat t.root "prompt.txt" in
      write_file prompt_file "explain this\n";
      let piped = agentctl ~stdin_path:prompt_file t [ "do"; "--provider"; "mock"; "--json" ] [] in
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
      let quiet =
        agentctl t [ "do"; "--provider"; "mock"; "--json"; "--no-session"; "no record" ] []
      in
      check int "no-session exit 0" 0 (exit_code quiet);
      let quiet_records = json_lines quiet.stdout in
      let session_record =
        List.find (fun j -> Jsonu.get_string "type" j = Some "session") quiet_records
      in
      check (option string) "no session id in the session record" None
        (Jsonu.get_string "id" session_record);
      let quiet_result =
        List.find (fun j -> Jsonu.get_string "type" j = Some "result") quiet_records
      in
      check (option string) "no session id in the result" None
        (Jsonu.get_string "session_id" quiet_result);
      check (option string) "no-session still answers" (Some "stdin answer")
        (Jsonu.get_string "text" quiet_result);
      with_env_var "XDG_STATE_HOME" t.state (fun () ->
          check int "only the recorded run has a session file" 1
            (List.length (Session.list ~cwd:t.proj))))

(* A provider error ends the run with outcome=error and a nonzero exit status. *)
let test_e2e_error_outcome () =
  with_integration ~script_text:"error upstream is down\nend-turn\n" "error-outcome" (fun t ->
      let result = agentctl t [ "do"; "--provider"; "mock"; "--json"; "hi" ] [] in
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
      let plain = agentctl t [ "do"; "--provider"; "mock"; "hi" ] [] in
      check int "a plain error run exits 1" 1 (exit_code plain);
      check string "a failed plain run prints nothing on stdout" "" plain.stdout;
      check bool "stderr names the error" true
        (contains_substring ~sub:"agentctl: upstream is down" plain.stderr))

(* max_turns stops an unattended run: the outcome is max_turns and the exit status is 1. *)
let test_e2e_max_turns () =
  with_integration
    ~script_text:"tool bash {\"command\": \"echo hi\"}\nend-turn\ntext never\nend-turn\n"
    "max-turns" (fun t ->
      write_file (Filename.concat t.config "agentd/config.json") {|{"max_turns": 1}|};
      let result = agentctl t [ "do"; "--provider"; "mock"; "--json"; "loop" ] [] in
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

(* A first positional argument naming a preset selects it, and -c resumes the same session
   with the selection it recorded. *)
let test_e2e_preset_continue () =
  with_integration
    ~script_text:"text preset answer\nend-turn\ntext continued answer\nend-turn\n" "preset" (fun t ->
      write_file (Filename.concat t.config "agentd/config.json")
        {|{"presets":{"fast":{"provider":"mock","model":"fast-model","effort":"low"}}}|};
      let first = agentctl t [ "do"; "fast"; "--json"; "hi" ] [] in
      check int "preset run exit 0" 0 (exit_code first);
      let first_session =
        List.find (fun j -> Jsonu.get_string "type" j = Some "session") (json_lines first.stdout)
      in
      check (option string) "preset provider" (Some "mock")
        (Jsonu.get_string "provider" first_session);
      check (option string) "preset model" (Some "fast-model")
        (Jsonu.get_string "model" first_session);
      check (option string) "preset effort" (Some "low") (Jsonu.get_string "effort" first_session);
      check (option string) "preset recorded" (Some "fast") (Jsonu.get_string "preset" first_session);
      let session_id = Option.get (Jsonu.get_string "id" first_session) in
      let second = agentctl t [ "-c"; "--json"; "again" ] [] in
      check int "continue exit 0" 0 (exit_code second);
      let second_session =
        List.find (fun j -> Jsonu.get_string "type" j = Some "session") (json_lines second.stdout)
      in
      check (option string) "-c continues the same session" (Some session_id)
        (Jsonu.get_string "id" second_session);
      check (option string) "the resumed selection is kept" (Some "fast-model")
        (Jsonu.get_string "model" second_session);
      let second_result =
        List.find (fun j -> Jsonu.get_string "type" j = Some "result") (json_lines second.stdout)
      in
      check (option string) "the follow-up answered" (Some "continued answer")
        (Jsonu.get_string "text" second_result))

(* The daemon commands report the protocol generation, list the owner, and clean up on stop. *)
let test_e2e_daemon_lifecycle () =
  with_integration ~script_text:"text hi\nend-turn\n" "daemon-lifecycle" (fun t ->
      let root = Paths.canonical t.proj in
      check int "status without a daemon exits 1" 1
        (exit_code (agentctl t [ "daemon"; "status"; t.proj ] []));
      check int "the run starts a daemon" 0
        (exit_code (agentctl t [ "do"; "--provider"; "mock"; "hi" ] []));
      let status = agentctl t [ "daemon"; "status"; t.proj ] [] in
      check int "status exit 0" 0 (exit_code status);
      check bool "status reports the root" true (contains_substring ~sub:("root: " ^ root) status.stdout);
      check bool "status reports the protocol generation" true
        (contains_substring ~sub:(Printf.sprintf "protocol: %d" Protocol.version) status.stdout);
      check bool "status reports the version" true (contains_substring ~sub:"version: " status.stdout);
      let listed = agentctl t [ "daemon"; "list" ] [] in
      check bool "list has the daemon" true (contains_substring ~sub:root listed.stdout);
      let stopped = agentctl t [ "daemon"; "stop"; t.proj ] [] in
      check int "stop exit 0" 0 (exit_code stopped);
      check bool "stop names the daemon" true
        (contains_substring ~sub:("stopped daemon for " ^ root) stopped.stdout);
      check string "list is empty after stop" "no daemons running\n"
        (agentctl t [ "daemon"; "list" ] []).stdout;
      check int "a second stop finds nothing" 1
        (exit_code (agentctl t [ "daemon"; "stop"; t.proj ] [])))

(* ---- Suite ---- *)

let () =
  Random.self_init ();
  run "agentd"
    [
      ( "unit",
        [
          test_case "jsonu sanitizes invalid utf8" `Quick test_jsonu;
          test_case "types json roundtrip and context" `Quick test_types_roundtrip;
          test_case "paths" `Quick test_paths;
          test_case "text helpers" `Quick test_text;
          test_case "protocol messages" `Quick test_protocol;
          test_case "diff" `Quick test_diff;
          test_case "config and selection" `Quick test_config;
          test_case "selection resolution" `Quick test_selection;
          test_case "daemon registry" `Quick test_registry;
          test_case "sandbox" `Quick test_sandbox;
          test_case "session persistence" `Quick test_session;
          test_case "turn state machine" `Quick test_turn;
          test_case "tools" `Quick test_tools;
          test_case "terminal style" `Quick test_style;
          test_case "run journals" `Quick test_runs;
          test_case "git author env" `Quick test_git_author_env;
          test_case "provider request json" `Quick test_provider_json;
          test_case "model inference" `Quick test_model_inference;
          test_case "hook discovery" `Quick test_hooks_discovery;
        ] );
      ( "e2e",
        [
          test_case "one-shot output" `Quick test_e2e_oneshot;
          test_case "tool loop" `Quick test_e2e_tools;
          test_case "git identity" `Quick test_e2e_git_identity;
          test_case "attach review" `Quick test_e2e_attach_review;
          test_case "attach follow" `Quick test_e2e_attach_follow;
          test_case "queued requests" `Quick test_e2e_queue;
          test_case "sandbox" `Quick test_e2e_sandbox;
          test_case "resume" `Quick test_e2e_resume;
          test_case "stdin prompt and no-session" `Quick test_e2e_stdin_and_no_session;
          test_case "error outcome" `Quick test_e2e_error_outcome;
          test_case "max_turns" `Quick test_e2e_max_turns;
          test_case "preset and continue" `Quick test_e2e_preset_continue;
          test_case "daemon lifecycle" `Quick test_e2e_daemon_lifecycle;
          test_case "cross daemon" `Quick test_e2e_cross_daemon;
          test_case "stale daemon" `Quick test_e2e_stale_daemon;
          test_case "newer daemon" `Quick test_e2e_newer_daemon;
          test_case "hooks" `Quick test_e2e_hooks;
          test_case "hook control" `Quick test_e2e_hooks_control;
          test_case "interrupt" `Slow test_e2e_interrupt;
          test_case "interrupt process group" `Slow test_e2e_interrupt_group;
        ] );
    ]
