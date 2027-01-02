(* SPDX-License-Identifier: AGPL-3.0-or-later *)

open Agentd_lib
open Alcotest
open Helpers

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
      cost_total = Some 0.25;
      context_limit = Some 128000;
      provenance =
        {
          model_label = None;
          effort = Some "high";
          served_model = Some "served";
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
  let json item = Jsonu.to_string (Types.item_to_json item) in
  let check_window name expected actual =
    check bool name true
      (List.map (fun item -> json item) expected
      = List.map (fun item -> json item) (Types.context_window actual))
  in
  check_window "window without a seed" items items;
  let seed = Types.User { text = "summary"; origin = Some Types.Compact_seed } in
  let prompt = Types.User { text = "first"; origin = None } in
  let answer = Types.Assistant { text = "one"; origin = None } in
  let later_prompt = Types.User { text = "second"; origin = None } in
  let later_answer = Types.Assistant { text = "two"; origin = None } in
  let second_seed = Types.User { text = "summary two"; origin = Some Types.Compact_seed } in
  check_window "seed before the prompt" [ seed; prompt; answer ] [ seed; prompt; answer ];
  check_window "seed after the prompt keeps the prompt verbatim"
    [ seed; prompt ] [ prompt; answer; seed ];
  check_window "a newer prompt is kept after an older seed"
    [ seed; later_prompt; later_answer ]
    [ prompt; answer; seed; later_prompt; later_answer ];
  check_window "a mid-turn seed keeps the newest prompt"
    [ second_seed; later_prompt ]
    [ prompt; answer; seed; later_prompt; later_answer; second_seed ]

let test_diff () =
  Eio_main.run @@ fun env ->
  let unified ?(old_text = "one\ntwo\nthree\n") ?(new_text = "one\nTWO\nthree\n") () =
    Tools.unified ~env ~old_path:"a" ~new_path:"a" ~old_text ~new_text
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
      check bool "editor lock is recognized by name" true
        (Paths.editor_lock "/work/.#notes.txt");
      check bool "editor autosave is recognized by name" true
        (Paths.editor_lock "/work/#notes.txt#");
      check bool "editor backup is recognized by name" true
        (Paths.editor_lock "/work/notes.txt~");
      check bool "Vim swap is recognized by name" true
        (Paths.editor_lock "/work/.notes.txt.swp");
      check bool "Vim collision swap is recognized by name" true
        (Paths.editor_lock "/work/.notes.txt.swo");
      check bool "last Vim collision swap is recognized by name" true
        (Paths.editor_lock "/work/.notes.txt.saa");
      check bool "ordinary Vim suffix is not a swap" false
        (Paths.editor_lock "/work/.notes.txt.szz");
      check bool "ordinary path is not an editor lock" false
        (Paths.editor_lock "/work/notes.txt");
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
      let previous_umask = Unix.umask 0 in
      Fun.protect
        ~finally:(fun () ->
          ignore (Unix.umask previous_umask);
          rm_rf dir)
        (fun () ->
          let path = Filename.concat dir "file.txt" in
          Paths.write_file path "one\ntwo";
          check (option string) "read_file_opt" (Some "one\ntwo") (Paths.read_file_opt path);
          let lock = Filename.concat dir (".#" ^ Filename.basename path) in
          Unix.symlink "missing-editor-target" lock;
          check bool "dangling editor lock is detected" true (Paths.editor_lock path);
          Unix.unlink lock;
          check bool "ordinary file has no editor lock" false (Paths.editor_lock path);
          let swap = Filename.concat dir ("." ^ Filename.basename path ^ ".swp") in
          Paths.write_file swap "swap";
          check bool "Vim swap sibling is detected" true (Paths.editor_lock path);
          Unix.unlink swap;
          let collision = Filename.concat dir ("." ^ Filename.basename path ^ ".swo") in
          Unix.symlink "missing-editor-target" collision;
          check bool "dangling Vim collision swap is detected" true (Paths.editor_lock path);
          Unix.unlink collision;
          let hidden_swap =
            Filename.concat dir (".." ^ Filename.basename path ^ ".swp")
          in
          Paths.write_file hidden_swap "swap";
          check bool "Vim hidden-file swap sibling is detected" true
            (Paths.editor_lock (Filename.concat dir ".file.txt"));
          Unix.unlink hidden_swap;
          Paths.write_file (path ^ "~") "backup";
          check bool "Emacs backup sibling is detected" true (Paths.editor_lock path);
          Unix.unlink (path ^ "~");
          List.iter
            (fun suffix ->
              let backup = path ^ suffix in
              Paths.write_file backup "versioned backup";
              check bool ("Emacs versioned backup is detected: " ^ suffix) true
                (Paths.editor_lock path);
              Unix.unlink backup)
            [ ".~1~"; ".~HEAD~1~" ];
          Paths.write_file (path ^ ".~bad version~") "not a backup";
          check bool "ordinary Emacs-like filename is not a versioned backup" false
            (Paths.editor_lock path);
          Unix.unlink (path ^ ".~bad version~");
          check (option string) "missing file reads as none" None
            (Paths.read_file_opt (path ^ ".missing"));
          Paths.write_file_atomic path "atomic\n";
          check (option string) "atomic write replaces the file" (Some "atomic\n")
            (Paths.read_file_opt path);
          let nested = Filename.concat dir "a/b/c.txt" in
          Paths.write_file_atomic nested "deep";
          check (option string) "atomic write creates parent directories" (Some "deep")
            (Paths.read_file_opt nested);
          let private_file = Filename.concat dir "private" in
          Paths.write_file private_file "secret";
          check int "new files ignore a permissive umask" 0o600
            (Unix.stat private_file).st_perm;
          let shared = Filename.concat dir "shared/file" in
          Paths.write_file_atomic ~shared:true shared "public";
          check int "workspace files follow the umask" 0o666 (Unix.stat shared).st_perm;
          check int "workspace directories follow the umask" 0o777
            (Unix.stat (Filename.dirname shared)).st_perm;
          Unix.chmod path 0o755;
          Paths.write_file_atomic path "preserve\n";
          check int "atomic edits preserve executable files" 0o755 (Unix.stat path).st_perm;
          let planted = Printf.sprintf "%s.tmp.%d" path (Unix.getpid ()) in
          Paths.write_file planted "planted";
          Paths.write_file_atomic path "safe\n";
          check string "old predictable temporary names are untouched" "planted"
            (Option.value (Paths.read_file_opt planted) ~default:"");
          let private_dir = Filename.concat dir "new/private" in
          check (result unit string) "a new private directory is accepted" (Ok ())
            (Paths.ensure_private_dir private_dir);
          check int "a new private directory has mode 0700" 0o700
            (Unix.stat private_dir).st_perm;
          check (result unit string) "an existing private directory is accepted" (Ok ())
            (Paths.ensure_private_dir private_dir);
          Unix.chmod private_dir 0o755;
          (match Paths.ensure_private_dir private_dir with
          | Ok () -> fail "a permissive runtime directory must be rejected"
          | Error message ->
              check bool "the error explains the required mode" true
                (contains_substring ~sub:"has mode 0755; expected 0700" message));
          check int "rejection does not chmod the directory" 0o755
            (Unix.stat private_dir).st_perm;
          Unix.chmod private_dir 0o700;
          let link = Filename.concat dir "runtime-link" in
          Unix.symlink private_dir link;
          (match Paths.ensure_private_dir link with
          | Ok () -> fail "a runtime directory symlink must be rejected"
          | Error message ->
              check bool "the error rejects a non-directory" true
                (contains_substring ~sub:"is not a directory" message))))

let test_text () =
  check bool "contains" true (Text.contains ~needle:"bc" "abcd");
  check bool "empty needle is contained" true (Text.contains ~needle:"" "abc");
  check bool "missing needle" false (Text.contains ~needle:"bd" "abcd");
  check string "replace_all" "aXXc" (Text.replace_all ~needle:"b" ~replacement:"X" "abbc");
  check string "replace limit zero" "abbc" (Text.replace ~limit:0 ~needle:"b" ~replacement:"X" "abbc");
  check string "empty needle is a no-op" "abbc"
    (Text.replace_all ~needle:"" ~replacement:"X" "abbc");
  check string "replacement can grow" "aBBBc"
    (Text.replace ~limit:1 ~needle:"b" ~replacement:"BBB" "abc");
  check string "replacements do not overlap" "XX" (Text.replace_all ~needle:"aa" ~replacement:"X" "aaaa");
  check string "terminal controls are removed" "a b\tc\nd"
    (Text.sanitize_terminal_text "a\027]0;title\007 b\tc\001\127\r\nd");
  check string "ordinary text is unchanged" "plain text\n"
    (Text.sanitize_terminal_text "plain text\n");
  check string "styled text retains only its own SGR" "\027[1;36mhello\027[0m"
    (Style.assistant { Style.color = true; bell = false; notify = false } "hello\027[2J");
  check string "notification text is sanitized" "\027]9;done\007"
    (Style.notify { Style.color = false; bell = false; notify = true } "done\027]0;x\007");
  check string "unicode and whitespace are preserved" "h\195\169llo\tworld\n"
    (Text.sanitize_terminal_text "h\195\169llo\tworld\n");
  check string "raw C1 controls are removed" "ab"
    (Text.sanitize_terminal_text "a\15532Jb");
  check string "C1 CSI in UTF-8 is removed" "ab"
    (Text.sanitize_terminal_text "a\194\15532Jb");
  check string "incomplete escape is discarded" "before" (Text.sanitize_terminal_text "before\027");
  let split_chunks input =
    let rec splits prefix rest =
      check string ("split at " ^ string_of_int (String.length prefix))
        (Text.sanitize_terminal_text input)
        (let sanitizer = Text.terminal_sanitizer () in
         let first = Text.sanitize_terminal_chunk sanitizer prefix in
         let second = Text.sanitize_terminal_chunk sanitizer rest in
         Text.finish_terminal_text sanitizer;
         first ^ second);
      if rest <> "" then
        splits (prefix ^ String.sub rest 0 1) (String.sub rest 1 (String.length rest - 1))
    in
    splits "" input
  in
  split_chunks "a\027[31mred\027[0mb";
  split_chunks "a\027]0;title\007b";
  split_chunks "a\027Pprivate\027\\b";
  split_chunks "a\194\169b";
  split_chunks "a\240\159\152\128b";
  check string "overlong UTF-8 is discarded" "ab"
    (Text.sanitize_terminal_text "a\192\175b");
  check string "UTF-8 surrogates are discarded" "ab"
    (Text.sanitize_terminal_text "a\237\160\200b");
  check string "invalid UTF-8 continuations are discarded" "axb"
    (Text.sanitize_terminal_text "a\226x\200b");
  check string "incomplete UTF-8 is discarded at EOF" "a"
    (Text.sanitize_terminal_text "a\240\159\152")

let test_request_credentials () =
  let cfg =
    { Config.env = [ ("OPENROUTER_API_KEY", "stale"); ("UNRELATED", "kept") ] }
  in
  let params =
    Jsonu.obj
      [
        Jsonu.field "api_key_env" (`String "OPENROUTER_API_KEY");
        Jsonu.field "api_key" (`String "current");
      ]
  in
  let updated = Daemon.with_request_credentials ~cfg params in
  check (option string) "current key overrides the daemon key" (Some "current")
    (Config.getenv updated "OPENROUTER_API_KEY");
  check (option string) "other settings are retained" (Some "kept")
    (Config.getenv updated "UNRELATED");
  check (option string) "the original configuration is unchanged" (Some "stale")
    (Config.getenv cfg "OPENROUTER_API_KEY");
  let missing_key =
    Jsonu.obj [ Jsonu.field "api_key_env" (`String "OPENROUTER_API_KEY") ]
  in
  check (option string) "older requests keep the daemon key" (Some "stale")
    (Config.getenv (Daemon.with_request_credentials ~cfg missing_key) "OPENROUTER_API_KEY");
  let empty_key =
    Jsonu.obj
      [
        Jsonu.field "api_key_env" (`String "OPENROUTER_API_KEY");
        Jsonu.field "api_key" (`String "");
      ]
  in
  check (option string) "an empty key does not erase the daemon key" (Some "stale")
    (Config.getenv (Daemon.with_request_credentials ~cfg empty_key) "OPENROUTER_API_KEY")

(* A prompt client's --no-network denies network access to shell commands and background tasks
   for its own request without touching the configuration the daemon keeps for other requests. *)
let test_request_no_network () =
  let cfg = { Config.env = [ ("AGENTD_NO_NETWORK", "0"); ("UNRELATED", "kept") ] } in
  let params = Jsonu.obj [ Jsonu.field "no_network" (`Bool true) ] in
  let updated = Daemon.with_request_no_network ~cfg params in
  check bool "the request denies network access" true (Sandbox.network_disabled updated);
  check (option string) "other settings are retained" (Some "kept")
    (Config.getenv updated "UNRELATED");
  check bool "the daemon configuration is unchanged" false (Sandbox.network_disabled cfg);
  let absent = Jsonu.obj [ Jsonu.field "prompt" (`String "hello") ] in
  check bool "a request without the field keeps the daemon setting" false
    (Sandbox.network_disabled (Daemon.with_request_no_network ~cfg absent));
  let disabled = Jsonu.obj [ Jsonu.field "no_network" (`Bool false) ] in
  check bool "a false field keeps the daemon setting" false
    (Sandbox.network_disabled (Daemon.with_request_no_network ~cfg disabled))

(* A subagent inherits the parent run's network restriction through its request. *)
let test_subagent_request_no_network () =
  let cfg = { Config.env = [ ("AGENTD_NO_NETWORK", "1") ] } in
  let params =
    Daemon.subagent_request_params cfg Selection.empty ~cwd:"/work" ~prompt:"hi" ~run_id:"r"
  in
  check (option bool) "subagent request denies network access" (Some true)
    (Jsonu.get_bool "no_network" params);
  let open_cfg = { Config.env = [ ("AGENTD_NO_NETWORK", "0") ] } in
  let open_params =
    Daemon.subagent_request_params open_cfg Selection.empty ~cwd:"/work" ~prompt:"hi"
      ~run_id:"r"
  in
  check (option bool) "subagent request keeps network access by default" None
    (Jsonu.get_bool "no_network" open_params)

(* A prompt client's --no-sandbox overrides the sandbox setting for its own request without
   touching the configuration the daemon keeps for other requests. *)
let test_request_sandbox () =
  let cfg = { Config.env = [ ("AGENTD_SANDBOX", "auto"); ("UNRELATED", "kept") ] } in
  let params = Jsonu.obj [ Jsonu.field "sandbox" (`String "off") ] in
  let updated = Daemon.with_request_sandbox ~cfg params in
  check string "the request disables the sandbox" "off" (Config.string updated "sandbox");
  check (option string) "other settings are retained" (Some "kept")
    (Config.getenv updated "UNRELATED");
  check string "the daemon configuration is unchanged" "auto" (Config.string cfg "sandbox");
  let absent = Jsonu.obj [ Jsonu.field "prompt" (`String "hello") ] in
  check string "a request without the field keeps the daemon setting" "auto"
    (Config.string (Daemon.with_request_sandbox ~cfg absent) "sandbox");
  let blank = Jsonu.obj [ Jsonu.field "sandbox" (`String "  ") ] in
  check string "a blank field keeps the daemon setting" "auto"
    (Config.string (Daemon.with_request_sandbox ~cfg blank) "sandbox")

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
      write_file (Filename.concat config "agentd/config.sh")
        "export AGENTD_PROVIDER=cfgprov\n\
         export AGENTD_MODEL=cfgmodel\n\
         export AGENTD_EFFORT=low\n\
         export AGENTD_PROVIDERS_CFGPROV_BASE_URL=http://127.0.0.1:1/v1\n\
         export AGENTD_PROVIDERS_CFGPROV_DEFAULT_MODEL=cfgdefault\n";
      let cfg = Config.load () in
      let sel provider model effort =
        Selection.normalize { Selection.provider; model; effort }
      in
      check (option string) "normalize drops empty strings" None
        (sel (Some "") None (Some "")).Selection.provider;
      check (option string) "normalize turns empty effort into none" None
        (sel None None (Some "")).Selection.effort;
      check (option string) "of_config reads the config selection" (Some "cfgprov")
        (Selection.of_config cfg).Selection.provider;
      let from_config = Selection.resolve ~cfg ~session:Selection.empty ~requested:Selection.empty in
      check (option string) "config provider" (Some "cfgprov") from_config.Selection.provider;
      check (option string) "config model" (Some "cfgmodel") from_config.Selection.model;
      check (option string) "config effort" (Some "low") from_config.Selection.effort;
      (* The resumed session beats config settings but not the request. *)
      let session = sel (Some "sessprov") (Some "sessmodel") None in
      let resumed = Selection.resolve ~cfg ~session ~requested:Selection.empty in
      check (option string) "session provider" (Some "sessprov") resumed.Selection.provider;
      check (option string) "session model" (Some "sessmodel") resumed.Selection.model;
      check (option string) "config fills the missing effort" (Some "low") resumed.Selection.effort;
      let overridden =
        Selection.resolve ~cfg ~session ~requested:(sel None (Some "asked") None)
      in
      check (option string) "request model beats session" (Some "asked")
        overridden.Selection.model;
      check (option string) "session provider survives" (Some "sessprov")
        overridden.Selection.provider;
      let base = sel (Some "p") (Some "m") None in
      let top = sel None (Some "M") (Some "e") in
      let layered = Selection.over top base in
      check (option string) "over keeps the base provider" (Some "p") layered.Selection.provider;
      check (option string) "over takes the top model" (Some "M") layered.Selection.model;
      check (option string) "over takes the top effort" (Some "e") layered.Selection.effort;
      let roundtrip = Selection.of_json (Selection.to_json top) in
      check (option string) "json roundtrip provider" top.Selection.provider
        roundtrip.Selection.provider;
      check (option string) "json roundtrip model" top.Selection.model roundtrip.Selection.model;
      check (option string) "json roundtrip effort" top.Selection.effort roundtrip.Selection.effort;
      check (list (pair string string)) "selection env entries"
        [ ("AGENTD_MODEL", "M"); ("AGENTD_EFFORT", "e") ]
        (Selection.env_entries top);
      let overridden = { Config.env = Selection.env_entries top @ cfg.Config.env } in
      check (option string) "prepended env entries override the config script" (Some "M")
        (Config.string_opt overridden "model");
      check (option string) "unset selection fields keep the config script" (Some "cfgprov")
        (Config.string_opt overridden "provider");
      (* Provider resolution: explicit id, default model, unknown id, missing credential. *)
      (match Selection.resolve_provider ~cfg (sel (Some "cfgprov") None None) with
      | Error e -> fail ("expected the custom provider to resolve: " ^ e)
      | Ok resolved ->
          check (option string) "provider default model" (Some "cfgdefault") resolved.Selection.model);
      (match Selection.resolve_provider ~cfg (sel (Some "nope") None None) with
      | Ok _ -> fail "an unknown provider must not resolve"
      | Error message -> check string "unknown provider error" "unknown provider nope" message);
      with_env_var "OPENAI_API_KEY" "" (fun () ->
          match Selection.resolve_provider ~cfg (sel (Some "openai") None None) with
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
        { Registry.id; root; socket; pid; started = 0.; name = None }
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
            (contains_substring ~sub:"already inhabits" message
            && contains_substring ~sub:root_a message));
      ignore (Registry.register daemon_b);
      check bool "the longest root wins" true
        (match Registry.owner_of (Filename.concat root_b "deep") with
        | Some d -> d.Registry.id = "b"
        | None -> false);
      check bool "the parent root still sees its other files" true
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

let test_config () =
  with_isolated_xdg (fun ~dir:_ ~config ~state:_ ->
      write_file (Filename.concat config "agentd/config.sh")
        "export AGENTD_PROVIDER=custom\n\
         export AGENTD_MODEL=m1\n\
         export AGENTD_COMPACT_THRESHOLD=70\n\
         export AGENTD_PROVIDERS_CUSTOM_BASE_URL=http://127.0.0.1:1/v1\n\
         export AGENTD_PROVIDERS_CUSTOM_DEFAULT_MODEL=def\n";
      with_env_var "AGENTD_MODEL" "envmodel" (fun () ->
          let cfg = Config.load () in
          check string "env wins" "envmodel" (Config.string cfg "model");
          check int "config script setting" 70 (Config.int cfg "compact.threshold");
          check bool "bool default" true (Config.bool cfg "compact.auto");
          check (option string) "missing stays unset" None (Config.string_opt cfg "effort");
          check (option int) "duration parse" (Some 120000) (Config.parse_duration_ms "2m");
          check (option int) "size parse" (Some 51200) (Config.parse_size "50k");
          check (option bool) "bool parse" (Some true) (Config.parse_bool "yes");
          let def = Option.get (Config.find_provider cfg "custom") in
          check string "custom base url" "http://127.0.0.1:1/v1" def.Config.base_url;
          check bool "custom available without key" true (Config.available cfg def);
          let selection =
            Selection.resolve ~cfg ~session:Selection.empty
              ~requested:(Selection.normalize { Selection.provider = None; model = None; effort = Some "high" })
          in
          check (option string) "config fills the provider" (Some "custom") selection.Selection.provider;
          check (option string) "config fills the model" (Some "envmodel") selection.Selection.model;
          check (option string) "request effort wins" (Some "high") selection.Selection.effort;
          check string "config load persists" "custom"
            (Config.string (Config.load ()) "provider"));
      (* Explicit environment variables override the config script. *)
      with_isolated_xdg (fun ~dir:_ ~config ~state:_ ->
          write_file (Filename.concat config "agentd/config.sh")
            "export AGENTD_COMPACT_THRESHOLD=65\n\
             export AGENTD_BASH_TIMEOUT=90s\n\
             export AGENTD_SESSION_RETENTION_DAYS=7\n";
          let cfg = Config.load () in
          check int "script setting" 65 (Config.int cfg "compact.threshold");
          check int "duration in a setting" 90000 (Config.duration_ms cfg "bash.timeout");
          check int "integer setting" 7 (Config.int cfg "session_retention_days");
          with_env_var "AGENTD_COMPACT_THRESHOLD" "90" (fun () ->
              check int "env beats the config script" 90
                (Config.int (Config.load ()) "compact.threshold"));
          with_env_var "AGENTD_COMPACT_AUTO" "no" (fun () ->
              check bool "boolean env override" false (Config.bool (Config.load ()) "compact.auto"));
          check bool "default applies when unset" true (Config.bool cfg "compact.auto");
          check (option string) "unknown setting has no value" None
            (Config.string_opt cfg "no.such.setting"));
      (* Overlay names map between hyphens and underscores, and plain script assignments count. *)
      with_isolated_xdg (fun ~dir:_ ~config ~state:_ ->
          write_file (Filename.concat config "agentd/config.sh")
            "AGENTD_PROVIDERS_MY_SERVER_BASE_URL=http://127.0.0.1:2/v1\n\
             AGENTD_PROVIDERS_MY_SERVER_API_KEY_ENV=MY_KEY\n";
          let cfg = Config.load () in
          let def = Option.get (Config.find_provider cfg "my-server") in
          check string "provider name reads back with a hyphen" "http://127.0.0.1:2/v1"
            def.Config.base_url;
          check (option string) "no key in the configuration" None (Config.api_key cfg def);
          check (option string) "unavailable reason names the key variable"
            (Some "MY_KEY is not set")
            (Config.unavailable_reason cfg def);
          let keyed = { Config.env = [ ("MY_KEY", "secret") ] } in
          check (option string) "api key read from the environment" (Some "secret")
            (Config.api_key keyed def);
          check bool "provider available with the key" true (Config.available keyed def)))

let test_sandbox () =
  with_isolated_xdg (fun ~dir ~config:_ ~state:_ ->
      let root = temp_dir "agentd-sandbox" in
      let cwd = Filename.concat root "proj" in
      let outside = Filename.concat root "outside" in
      let bin = Filename.concat root "bin" in
      let seatbelt_bin = Filename.concat root "seatbelt-bin" in
      List.iter (fun d -> Unix.mkdir d 0o755) [ cwd; outside; bin; seatbelt_bin ];
      Fun.protect
        ~finally:(fun () -> rm_rf root)
        (fun () ->
          let fake_bwrap = Filename.concat bin "bwrap" in
          write_exec fake_bwrap "#!/bin/sh\nexec \"$@\"\n";
          let fake_sandbox_exec = Filename.concat bin "sandbox-exec" in
          write_exec fake_sandbox_exec "#!/bin/sh\nexec \"$@\"\n";
          let only_sandbox_exec = Filename.concat seatbelt_bin "sandbox-exec" in
          write_exec only_sandbox_exec "#!/bin/sh\nexec \"$@\"\n";
          let cfg_of value =
            let env = match value with Some v -> [ ("AGENTD_SANDBOX", v) ] | None -> [] in
            { Config.env }
          in
          let shell = "/bin/sh" in
          let argv = [ shell; "-c"; "echo hi" ] in
          (* With bwrap on PATH the sandbox is enabled by default, and auto prefers it over
             sandbox-exec when both are installed. *)
          with_env_var "PATH" bin (fun () ->
              let cfg = cfg_of None in
              check bool "auto enabled when bwrap found" true (Sandbox.enabled cfg);
              (match Sandbox.resolve cfg with
              | Some (mechanism, program) ->
                  check string "auto chooses bwrap" "bwrap" (Sandbox.mechanism_name mechanism);
                  check string "auto resolves bwrap" fake_bwrap program
              | None -> fail "expected a resolved mechanism");
              (match Sandbox.command cfg ~cwd ~shell ~argv with
              | Ok (executable, args) ->
                  let joined = String.concat " " args in
                  check string "runs bwrap" fake_bwrap executable;
                  check bool "system directories read-only" true
                    (contains_substring ~sub:"--ro-bind /usr /usr" joined);
                  check bool "root remounted read-only" true
                    (contains_substring ~sub:"--remount-ro /" joined);
                  check bool "network allowed by default" false
                    (contains_substring ~sub:"--unshare-net" joined);
                  check bool "cwd bound writable" true
                    (contains_substring ~sub:("--bind " ^ Paths.canonical cwd) joined);
                  (match Sandbox.command cfg ~root ~cwd ~shell ~argv with
                  | Ok (_, root_args) ->
                      let root_joined = String.concat " " root_args in
                      check bool "daemon root bound writable" true
                        (contains_substring ~sub:("--bind " ^ Paths.canonical root)
                           root_joined);
                      check bool "session cwd still bound" true
                        (contains_substring ~sub:("--bind " ^ Paths.canonical cwd)
                           root_joined);
                      check bool "command still chdirs to session cwd" true
                        (contains_substring
                           ~sub:("--chdir " ^ Paths.canonical cwd)
                           root_joined)
                  | Error e -> fail ("unexpected rooted bwrap error: " ^ e));
                  check bool "command preserved after separator" true
                    (match List.rev args with
                    | "echo hi" :: "-c" :: s :: _ -> s = shell
                    | _ -> false)
              | Error e -> fail ("unexpected sandbox error: " ^ e));
              let docs_cache = Option.get (Paths.ensure_docs_cache_dir ()) in
              check bool "documentation cache lives under the XDG cache" true
                (docs_cache = Filename.concat dir "cache/agentd/docs"
                && Sys.file_exists docs_cache && Sys.is_directory docs_cache);
              (match Sandbox.command cfg ~cwd ~shell ~argv with
              | Ok (_, args) ->
                  let joined = String.concat " " args in
                  let docs = Paths.normalize docs_cache in
                  check bool "documentation cache bound writable under bwrap" true
                    (contains_substring ~sub:("--bind " ^ docs ^ " " ^ docs) joined)
              | Error e -> fail ("unexpected docs cache sandbox error: " ^ e));
              let off = cfg_of (Some "off") in
              check bool "off disables sandbox" false (Sandbox.enabled off);
              (match Sandbox.command off ~cwd ~shell ~argv with
              | Ok (executable, args) ->
                  check string "off keeps shell" shell executable;
                  check (list string) "off keeps argv" argv args
              | Error e -> fail ("unexpected off error: " ^ e));
              let on = cfg_of (Some "on") in
              check bool "on requires a mechanism" true (Sandbox.enabled on));
          (* Without a mechanism on PATH auto falls back and [on] reports an error. *)
          with_env_var "PATH" outside (fun () ->
              let auto = cfg_of None in
              check bool "auto disabled without a mechanism" false (Sandbox.enabled auto);
              (match Sandbox.command auto ~cwd ~shell ~argv with
              | Ok (executable, args) ->
                  check string "auto keeps shell" shell executable;
                  check (list string) "auto unwrapped" argv args
              | Error e -> fail ("unexpected auto error: " ^ e));
              let on = cfg_of (Some "on") in
              check bool "on stays enabled without a mechanism" true (Sandbox.enabled on);
              (match Sandbox.command on ~cwd ~shell ~argv with
              | Ok _ -> fail "expected missing sandbox error"
              | Error message ->
                  check bool "explains missing mechanisms" true
                    (contains_substring ~sub:"bwrap" message
                    && contains_substring ~sub:"sandbox-exec" message)));
          (* An explicit sandbox.bwrap path is used without a PATH lookup. *)
          let explicit =
            {
              Config.env =
                [
                  ("AGENTD_SANDBOX", "on");
                  ("AGENTD_SANDBOX_BWRAP", fake_bwrap);
                ];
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
            {
              Config.env =
                [
                  ("AGENTD_SANDBOX", "on");
                  ("AGENTD_SANDBOX_BWRAP", fake_bwrap);
                  ("AGENTD_SANDBOX_WRITABLE", cache);
                ];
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
          (* sandbox.unveil exposes additional directories read-only. *)
          let data = Filename.concat outside "data" in
          Unix.mkdir data 0o755;
          let unveil =
            {
              Config.env =
                [
                  ("AGENTD_SANDBOX", "on");
                  ("AGENTD_SANDBOX_BWRAP", fake_bwrap);
                  ("AGENTD_SANDBOX_UNVEIL", data);
                ];
            }
          in
          (match Sandbox.command unveil ~cwd ~shell ~argv with
          | Ok (_, args) ->
              let joined = String.concat " " args in
              check bool "unveiled directory readable" true
                (contains_substring ~sub:("--ro-bind " ^ Paths.canonical data ^ " "
                                          ^ Paths.canonical data)
                   joined);
              check bool "symlinked system directories keep their path" true
                (if Sys.file_exists "/bin" && Sys.is_directory "/bin" then
                   contains_substring ~sub:"--ro-bind /bin /bin" joined
                 else true)
          | Error e -> fail ("unexpected unveil sandbox error: " ^ e));
          (* A linked worktree can reach its Git metadata: the per-worktree directory named by
             its .git file and the common repository directory named by commondir. *)
          let repo = Filename.concat outside "repo" in
          let common = Filename.concat repo ".git" in
          let gitdir = Filename.concat common "worktrees/wt" in
          let wt = Filename.concat outside "wt" in
          Unix.mkdir wt 0o755;
          write_file (Filename.concat gitdir "commondir") "../..\n";
          write_file (Filename.concat wt ".git") (Printf.sprintf "gitdir: %s\n" gitdir);
          (match Sandbox.command explicit ~cwd:wt ~shell ~argv with
          | Ok (_, args) ->
              let joined = String.concat " " args in
              check bool "worktree git directory writable" true
                (contains_substring ~sub:("--bind " ^ Paths.canonical gitdir) joined);
              check bool "worktree common git directory writable" true
                (contains_substring ~sub:("--bind " ^ Paths.canonical common) joined)
          | Error e -> fail ("unexpected worktree sandbox error: " ^ e));
          (* The seatbelt mechanism wraps commands in sandbox-exec with an inline profile. It is
             selected automatically when it is the only mechanism installed. *)
          with_env_var "PATH" seatbelt_bin (fun () ->
              let auto = cfg_of None in
              check bool "auto enabled with sandbox-exec" true (Sandbox.enabled auto);
              match Sandbox.resolve auto with
              | Some (mechanism, program) ->
                  check string "auto chooses seatbelt" "seatbelt" (Sandbox.mechanism_name mechanism);
                  check string "auto resolves sandbox-exec" only_sandbox_exec program
              | None -> fail "expected a resolved mechanism");
          let seatbelt env =
            {
              Config.env =
                ("AGENTD_SANDBOX", "on") :: ("AGENTD_SANDBOX_MECHANISM", "seatbelt") :: env;
            }
          in
          with_env_var "PATH" bin (fun () ->
              let cfg = seatbelt [] in
              match Sandbox.command cfg ~cwd ~shell ~argv with
              | Ok (executable, args) -> (
                  check string "runs sandbox-exec" fake_sandbox_exec executable;
                  match args with
                  | _ :: "-p" :: profile :: rest ->
                      check bool "command follows the profile" true
                        (match rest with
                        | s :: "-c" :: _ -> s = shell
                        | _ -> false);
                      check bool "profile denies file reads" true
                        (contains_substring ~sub:"(deny file-read*)" profile);
                      check bool "profile denies file writes" true
                        (contains_substring ~sub:"(deny file-write*)" profile);
                      check bool "profile allows metadata checks" true
                        (contains_substring ~sub:"(allow file-read-metadata)" profile);
                      check bool "system directories readable" true
                        (contains_substring ~sub:"(subpath \"/usr\")" profile);
                      check bool "cwd readable" true
                        (contains_substring
                           ~sub:("(allow file-read*\n  (subpath "
                                 ^ Sandbox.Seatbelt.sbpl_literal (Paths.canonical cwd))
                           profile);
                      check bool "cwd writable" true
                        (contains_substring
                           ~sub:("(allow file-write*\n  (subpath "
                                 ^ Sandbox.Seatbelt.sbpl_literal (Paths.canonical cwd))
                           profile);
                      (match Sandbox.command cfg ~root ~cwd ~shell ~argv with
                      | Ok (_, root_args) -> (
                          match root_args with
                          | _ :: "-p" :: rooted_profile :: _ ->
                              check bool "daemon root readable under seatbelt" true
                                (contains_substring
                                   ~sub:("(subpath "
                                         ^ Sandbox.Seatbelt.sbpl_literal (Paths.canonical root)
                                         ^ ")")
                                   rooted_profile);
                              check bool "daemon root writable under seatbelt" true
                                (contains_substring
                                   ~sub:("(subpath "
                                         ^ Sandbox.Seatbelt.sbpl_literal (Paths.canonical root)
                                         ^ ")")
                                   rooted_profile)
                          | _ -> fail "expected sandbox-exec -p PROFILE COMMAND")
                      | Error e -> fail ("unexpected rooted seatbelt error: " ^ e));
                      check bool "device writes allowed" true
                        (contains_substring ~sub:"(literal \"/dev/null\")" profile)
                  | _ -> fail "expected sandbox-exec -p PROFILE COMMAND")
              | Error e -> fail ("unexpected seatbelt sandbox error: " ^ e));
          (* no_network blocks network access through the mechanism, both alongside filesystem
             confinement and on its own when sandbox is off. *)
          let network_bwrap =
            {
              Config.env =
                [
                  ("AGENTD_SANDBOX", "on");
                  ("AGENTD_SANDBOX_BWRAP", fake_bwrap);
                  ("AGENTD_NO_NETWORK", "1");
                ];
            }
          in
          check bool "no_network detected" true (Sandbox.network_disabled network_bwrap);
          with_env_var "PATH" outside (fun () ->
              match Sandbox.command network_bwrap ~cwd ~shell ~argv with
              | Ok (_, args) ->
                  let joined = String.concat " " args in
                  check bool "confined command gets a private network namespace" true
                    (contains_substring ~sub:"--unshare-net" joined);
                  check bool "confined command still remounts root read-only" true
                    (contains_substring ~sub:"--remount-ro /" joined)
              | Error e -> fail ("unexpected network bwrap error: " ^ e));
          let network_only_bwrap =
            {
              Config.env =
                [ ("AGENTD_SANDBOX", "off"); ("AGENTD_NO_NETWORK", "1") ];
            }
          in
          check bool "network-only does not confine files" false
            (Sandbox.enabled network_only_bwrap);
          with_env_var "PATH" bin (fun () ->
              match Sandbox.command network_only_bwrap ~cwd ~shell ~argv with
              | Ok (executable, args) ->
                  let joined = String.concat " " args in
                  check string "network-only runs bwrap" fake_bwrap executable;
                  check bool "network-only unshares the network" true
                    (contains_substring ~sub:"--unshare-net" joined);
                  check bool "network-only leaves the filesystem alone" true
                    (contains_substring ~sub:"--bind / /" joined
                    && not (contains_substring ~sub:"--remount-ro" joined))
              | Error e -> fail ("unexpected network-only bwrap error: " ^ e));
          with_env_var "PATH" outside (fun () ->
              match Sandbox.command network_only_bwrap ~cwd ~shell ~argv with
              | Ok _ -> fail "expected missing mechanism for no_network"
              | Error message ->
                  check bool "no_network reports the missing mechanism" true
                    (contains_substring ~sub:"no_network" message
                    && contains_substring ~sub:"bwrap" message));
          with_env_var "PATH" bin (fun () ->
              let confined = seatbelt [ ("AGENTD_NO_NETWORK", "1") ] in
              (match Sandbox.command confined ~cwd ~shell ~argv with
              | Ok (_, args) -> (
                  match args with
                  | _ :: "-p" :: profile :: _ ->
                      check bool "seatbelt denies the network" true
                        (contains_substring ~sub:"(deny network*)" profile);
                      check bool "seatbelt still confines files" true
                        (contains_substring ~sub:"(deny file-read*)" profile)
                  | _ -> fail "expected sandbox-exec -p PROFILE COMMAND")
              | Error e -> fail ("unexpected network seatbelt error: " ^ e));
              let network_only =
                {
                  Config.env =
                    [
                      ("AGENTD_SANDBOX", "off");
                      ("AGENTD_SANDBOX_MECHANISM", "seatbelt");
                      ("AGENTD_NO_NETWORK", "1");
                    ];
                }
              in
              match Sandbox.command network_only ~cwd ~shell ~argv with
              | Ok (_, args) -> (
                  match args with
                  | _ :: "-p" :: profile :: _ ->
                      check bool "seatbelt network-only denies the network" true
                        (contains_substring ~sub:"(deny network*)" profile);
                      check bool "seatbelt network-only allows files" false
                        (contains_substring ~sub:"(deny file-read*)" profile)
                  | _ -> fail "expected sandbox-exec -p PROFILE COMMAND")
              | Error e -> fail ("unexpected network-only seatbelt error: " ^ e));
          (* sandbox.seatbelt names the binary without a PATH lookup. *)
          with_env_var "PATH" outside (fun () ->
              let configured = seatbelt [ ("AGENTD_SANDBOX_SEATBELT", fake_sandbox_exec) ] in
              check bool "explicit seatbelt path" true (Sandbox.enabled configured);
              match Sandbox.command configured ~cwd ~shell ~argv with
              | Ok (executable, _) ->
                  check string "explicit seatbelt binary" fake_sandbox_exec executable
              | Error e -> fail ("unexpected explicit seatbelt error: " ^ e));
          (* Forcing a mechanism that is not installed reports an error. *)
          let forced_bwrap =
            {
              Config.env =
                [ ("AGENTD_SANDBOX", "on"); ("AGENTD_SANDBOX_MECHANISM", "bwrap") ];
            }
          in
          with_env_var "PATH" seatbelt_bin (fun () ->
              match Sandbox.command forced_bwrap ~cwd ~shell ~argv with
              | Ok _ -> fail "expected missing bwrap error"
              | Error message ->
                  check bool "forced bwrap reports the missing binary" true
                    (contains_substring ~sub:"bwrap was not found" message));
          let forced_seatbelt =
            {
              Config.env =
                [ ("AGENTD_SANDBOX", "on"); ("AGENTD_SANDBOX_MECHANISM", "seatbelt") ];
            }
          in
          with_env_var "PATH" outside (fun () ->
              match Sandbox.command forced_seatbelt ~cwd ~shell ~argv with
              | Ok _ -> fail "expected missing sandbox-exec error"
              | Error message ->
                  check bool "forced seatbelt reports the missing binary" true
                    (contains_substring ~sub:"sandbox-exec was not found" message));
          (* The seatbelt profile keeps the configured writable, unveiled, worktree, and TMPDIR
             directories accessible and escapes paths in its string literals. *)
          let tmpdir = Filename.concat outside "tmpdir" in
          let weird = Filename.concat outside "weird\"dir" in
          Unix.mkdir tmpdir 0o755;
          Unix.mkdir weird 0o755;
          let full =
            seatbelt
              [
                ("AGENTD_SANDBOX_WRITABLE", cache);
                ("AGENTD_SANDBOX_UNVEIL", data ^ ":" ^ weird);
              ]
          in
          with_env_var "TMPDIR" tmpdir (fun () ->
              with_env_var "PATH" bin (fun () ->
                  match Sandbox.command full ~cwd:wt ~shell ~argv with
                  | Ok (_, args) -> (
                      match args with
                      | _ :: "-p" :: profile :: _ ->
                          check bool "configured directory writable" true
                            (contains_substring
                               ~sub:("(subpath " ^ Sandbox.Seatbelt.sbpl_literal (Paths.canonical cache) ^ ")")
                               profile);
                          check bool "unveiled directory readable" true
                            (contains_substring
                               ~sub:("(subpath " ^ Sandbox.Seatbelt.sbpl_literal (Paths.canonical data) ^ ")")
                               profile);
                          check bool "quoted directory escaped" true
                            (contains_substring
                               ~sub:("(subpath "
                                     ^ Sandbox.Seatbelt.sbpl_literal (Paths.canonical weird) ^ ")")
                               profile);
                          check bool "TMPDIR writable under seatbelt" true
                            (contains_substring
                               ~sub:("(subpath " ^ Sandbox.Seatbelt.sbpl_literal (Paths.canonical tmpdir) ^ ")")
                               profile);
                          check bool "worktree git directory writable under seatbelt" true
                            (contains_substring
                               ~sub:("(subpath " ^ Sandbox.Seatbelt.sbpl_literal (Paths.canonical gitdir) ^ ")")
                               profile);
                          let docs = Paths.canonical (Paths.docs_cache_dir ()) in
                          let docs_literal =
                            Printf.sprintf "(subpath %s)" (Sandbox.Seatbelt.sbpl_literal docs)
                          in
                          let read_region =
                            match
                              ( index_substring ~sub:"(allow file-read*" profile,
                                index_substring ~sub:"(allow file-write*" profile )
                            with
                            | Some start, Some stop when stop > start ->
                                String.sub profile start (stop - start)
                            | _ -> ""
                          in
                          check bool "documentation cache readable under seatbelt" true
                            (contains_substring ~sub:docs_literal read_region);
                          check bool "documentation cache writable under seatbelt" true
                            (contains_substring ~sub:docs_literal profile)
                      | _ -> fail "expected sandbox-exec -p PROFILE COMMAND")
                  | Error e -> fail ("unexpected full seatbelt error: " ^ e)));
          (* Native file tools may only write inside the session directory. *)
          let on = cfg_of (Some "on") in
          check bool "inside cwd allowed" true
            (Sandbox.write_allowed on ~cwd (Filename.concat cwd "nested/new.txt"));
          check bool "outside cwd denied" false
            (Sandbox.write_allowed on ~cwd (Filename.concat outside "x.txt"));
          check bool "parent traversal denied" false
            (Sandbox.write_allowed on ~cwd (Filename.concat cwd "../outside/x.txt"));
          (* Wider daemon root allows writes elsewhere under that root. *)
          check bool "sibling under root allowed" true
            (Sandbox.write_allowed on ~root ~cwd (Filename.concat outside "x.txt"));
          check bool "outside root denied" false
            (Sandbox.write_allowed on ~root:(Filename.concat cwd "sub") ~cwd
               (Filename.concat outside "x.txt"));
          let link = Filename.concat cwd "link" in
          Unix.symlink outside link;
          check bool "symlinked parent denied" false
            (Sandbox.write_allowed on ~cwd (Filename.concat link "x.txt"));
          let docs_cache = Option.get (Paths.ensure_docs_cache_dir ()) in
          check bool "documentation cache writable natively" true
            (Sandbox.write_allowed on ~cwd (Filename.concat docs_cache "manual.txt"));
          check bool "outside root and documentation cache denied" false
            (Sandbox.write_allowed on ~cwd (Filename.concat outside "manual.txt"));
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
              { Selection.provider = Some "mock"; model = Some "mock"; effort = None }
          in
          let path, header = Session.create ~cwd ~selection in
          check int "session files are private" 0o600 (Unix.stat path).st_perm;
          check int "session directories are private" 0o700
            (Unix.stat (Filename.dirname path)).st_perm;
          Session.append_record path (Session.Item (Types.User { text = "hello"; origin = None }));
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
                        cost_total = Some 0.5;
                        context_limit = Some 1000;
                        provenance =
                          { Types.model_label = None; effort = None; served_model = None;
                            response_id = None };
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
          check bool "lookup by exact id" true
            (match Session.by_id ~cwd header.id with
            | Some l -> l.header.id = header.id
            | None -> false);
          check bool "lookup by a prefix does not match" true
            (Session.by_id ~cwd (String.sub header.id 0 8) = None);
          check string "newest" header.id (Option.get (Session.newest ~cwd)).header.id;
          (* A record appended after a crash left a partial line starts on a fresh line, so it
             is not glued onto the fragment and lost. *)
          let partial_path = Filename.concat cwd "partial.jsonl" in
          let open_out = open_out_gen [ Open_append; Open_creat; Open_binary ] 0o600 partial_path in
          output_string open_out (Jsonu.to_string (Session.header_to_json header) ^ "\n{\"kind\":");
          close_out open_out;
          Session.append_record partial_path
            (Session.Item (Types.User { text = "after crash"; origin = None }));
          let repaired = Option.get (Session.parse_file partial_path) in
          check (list string) "record after a partial line survived" [ "after crash" ]
            (List.filter_map
               (function Types.User { text; _ } -> Some text | _ -> None)
               repaired.items)))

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

let test_repl () =
  (match Repl.shell_escape "  !echo hi  " with
  | Some { command = "echo hi"; keep_output = true } -> ()
  | _ -> fail "expected kept shell escape");
  (match Repl.shell_escape "!!printf x" with
  | Some { command = "printf x"; keep_output = false } -> ()
  | _ -> fail "expected unkept shell escape");
  (match Repl.shell_escape "!" with
  | Some { command = ""; keep_output = true } -> ()
  | _ -> fail "expected empty shell escape command");
  check bool "no escape without bang" true (Repl.shell_escape "echo hi" = None);
  check bool "no escape for empty line" true (Repl.shell_escape "" = None);
  check (option string) "exit 0 has no note" None (Repl.status_text (Repl.Exited 0));
  check (option string) "nonzero exit note" (Some "[exit 2]")
    (Repl.status_text (Repl.Exited 2));
  check (option string) "signal note" (Some "[signal KILL]")
    (Repl.status_text (Repl.Signaled Sys.sigkill));
  check (option string) "unknown signal keeps its number" (Some "[signal 42]")
    (Repl.status_text (Repl.Signaled 42));
  check string "no context leaves prompt unchanged" "hello"
    (Repl.with_context ~prompt:"hello" []);
  let context =
    Repl.with_context ~prompt:"hello"
      [
        { Repl.command = "printf 'a\\n'"; output = "a\n"; status = Repl.Exited 0 };
        { Repl.command = "false"; output = ""; status = Repl.Exited 1 };
      ]
  in
  check bool "prompt comes first" true (String.starts_with ~prefix:"hello\n\n" context);
  check bool "kept command and output" true
    (contains_substring ~sub:"$ printf 'a\\n'\na" context);
  check bool "empty output and status note" true
    (contains_substring ~sub:"$ false\n(no output)\n[exit 1]" context);
  with_isolated_xdg (fun ~dir ~config:_ ~state:_ ->
      let cwd = Filename.concat dir "proj" in
      let other = Filename.concat dir "other" in
      List.iter (fun d -> Unix.mkdir d 0o755) [ cwd; other ];
      Repl.add_detached_run ~cwd ~daemon:"d1" ~run_id:"r1";
      Repl.add_detached_run ~cwd ~daemon:"d1" ~run_id:"r2";
      Repl.add_detached_run ~cwd ~daemon:"d1" ~run_id:"r2";
      Repl.add_detached_run ~cwd ~daemon:"d2" ~run_id:"r3";
      Repl.add_detached_run ~cwd:other ~daemon:"d1" ~run_id:"r4";
      check (list string) "detached runs are grouped by directory and daemon" [ "r1"; "r2" ]
        (Repl.detached_runs ~cwd ~daemon:"d1");
      check (list string) "another daemon keeps its own entry" [ "r3" ]
        (Repl.detached_runs ~cwd ~daemon:"d2");
      Repl.forget_detached_run ~cwd ~daemon:"d1" ~run_id:"r1";
      check (list string) "forgetting one leaves the rest" [ "r2" ]
        (Repl.detached_runs ~cwd ~daemon:"d1");
      check (list string) "forgetting in one directory keeps another" [ "r4" ]
        (Repl.detached_runs ~cwd:other ~daemon:"d1");
      List.iter
        (fun (cwd, daemon, run_id) ->
          Repl.forget_detached_run ~cwd ~daemon ~run_id)
        [ (cwd, "d1", "r2"); (cwd, "d2", "r3"); (other, "d1", "r4") ];
      let path =
        Filename.concat (Filename.concat (Filename.concat dir "state") "agentd") "detached_runs"
      in
      check bool "the record disappears when its last entry is forgotten" false
        (Sys.file_exists path))

(* Every rendered record is one bracketed lowercase label naming its kind, a one-line summary,
   and tab-indented detail, so output rows can never be read as annotations. *)
let test_registry_groups () =
  with_isolated_xdg (fun ~dir ~config:_ ~state:_ ->
      let root = Filename.concat dir "proj" in
      let sub = Filename.concat root "sub" in
      let deep = Filename.concat sub "deep" in
      List.iter (fun d -> Unix.mkdir d 0o755) [ root; sub; deep ];
      let mk id root name =
        let socket = Registry.socket_for_root root in
        write_file socket "";
        { Registry.id; root; socket; pid = Unix.getpid (); started = 0.; name }
      in
      let top = mk "top" root None in
      let middle = mk "middle" sub (Some "helper") in
      let bottom = mk "bottom" deep None in
      List.iter (fun d -> ignore (Registry.register d)) [ top; middle; bottom ];
      let entries = Registry.list () in
      let leader, members = Registry.group_members_for entries bottom in
      check string "the topmost daemon leads the group" "top" leader.Registry.id;
      check int "the group includes every nested daemon" 3 (List.length members);
      check (option string) "the nearest parent is the containing daemon"
        (Some "middle")
        (Option.map (fun (d : Registry.daemon) -> d.id) (Registry.parent_of_entries entries deep));
      check string "explicit names win" "helper"
        (Registry.agent_name ~leader middle);
      check string "unnamed agents use their path relative to the leader" "sub/deep"
        (Registry.agent_name ~leader bottom);
      check string "the leader uses its directory name" "proj"
        (Registry.agent_name ~leader top);
      let other_root = Filename.concat dir "other" in
      Unix.mkdir other_root 0o755;
      let other = mk "other" other_root None in
      ignore (Registry.register other);
      let entries = Registry.list () in
      let other_leader, other_members = Registry.group_members_for entries other in
      check string "a separate tree has its own leader" "other" other_leader.Registry.id;
      check int "a separate tree has its own group" 1 (List.length other_members);
      Registry.unregister bottom;
      Registry.unregister middle;
      Registry.unregister top;
      Registry.unregister other)

let test_group () =
  Eio_main.run @@ fun _ ->
  let group = Group.create () in
  let members : Group.member list =
    [
      { Group.id = "root-id"; name = "root"; root = "/proj"; parent_id = None };
      { Group.id = "child-id"; name = "child"; root = "/proj/sub"; parent_id = Some "root-id" };
      { Group.id = "other-id"; name = "other"; root = "/proj/other"; parent_id = Some "root-id" };
      { Group.id = "child2-id"; name = "child2"; root = "/proj/sub2"; parent_id = Some "root-id" };
    ]
  in
  let recipient_names ~sender_id to_ =
    match Group.resolve_target ~members ~sender_id ~to_ with
    | Ok recipients -> Some (List.map (fun (m : Group.member) -> m.Group.name) recipients)
    | Error _ -> None
  in
  check (option (list string)) "an exact name resolves" (Some [ "child" ])
    (recipient_names ~sender_id:"root-id" "child");
  check (option (list string)) "an id prefix resolves" (Some [ "other" ])
    (recipient_names ~sender_id:"root-id" "other");
  check (option (list string)) "parent resolves to the parent daemon" (Some [ "root" ])
    (recipient_names ~sender_id:"child-id" "parent");
  check (option (list string)) "the leader has no parent" None
    (recipient_names ~sender_id:"root-id" "parent");
  check (option (list string)) "broadcast reaches every other agent"
    (Some [ "root"; "other"; "child2" ])
    (recipient_names ~sender_id:"child-id" "all");
  check (option (list string)) "an unknown recipient is an error" None
    (recipient_names ~sender_id:"root-id" "missing");
  check (option (list string)) "an unknown sender is an error" None
    (recipient_names ~sender_id:"missing" "child");
  ignore
    (Group.deliver group ~from_id:"root-id" ~from_name:"root" ~to_id:"child-id"
       ~text:"hello");
  ignore
    (Group.deliver group ~from_id:"other-id" ~from_name:"other" ~to_id:"child-id"
       ~text:"second");
  let messages = Group.drain group ~agent_id:"child-id" in
  check int "drain returns all pending messages" 2 (List.length messages);
  check (list string) "messages keep their order"
    [ "from root: hello"; "from other: second" ]
    (List.map Group.format_message messages);
  check int "drain clears the mailbox" 0 (List.length (Group.drain group ~agent_id:"child-id"));
  let json = Group.to_json (List.hd messages) in
  (match Group.of_json json with
  | Some decoded ->
      check string "message json roundtrip" (Group.format_message (List.hd messages))
        (Group.format_message decoded)
  | None -> fail "group message did not decode")

let test_subagents () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let registry = Subagent.create_registry ~max_running:2 ~keep:1 () in
  let child =
    {
      Registry.id = "child-daemon";
      root = "/tmp/proj/sub";
      socket = "/tmp/sub.sock";
      pid = Unix.getpid ();
      started = 0.;
      name = Some "sub";
    }
  in
  let handle =
    Subagent.create registry ~name:"sub" ~session_id:"session" ~root:"/tmp/proj/sub"
      ~child ~run_id:"run-1" ~prompt:"work"
  in
  check string "first subagent id" "a1" handle.Subagent.id;
  check int "one running subagent" 1 (Subagent.running_count registry);
  check bool "lookup by id" true (Subagent.lookup registry "a1" <> None);
  check bool "lookup by name" true (Subagent.lookup registry "sub" <> None);
  check bool "unknown lookup" true (Subagent.lookup registry "nope" = None);
  check string "running report" "a1 (sub): running" (Subagent.format_report handle);
  check int "a running subagent is not drained" 0
    (List.length (Subagent.drain_finished registry ~session_id:"session"));
  Subagent.finish handle
    {
      Subagent.outcome = "complete";
      text = Some "child answer";
      error = None;
      session_id = Some "child-session";
      turns = Some 2;
      elapsed_ms = Some 10;
    };
  Subagent.finish handle
    {
      Subagent.outcome = "error";
      text = None;
      error = Some "late error";
      session_id = None;
      turns = None;
      elapsed_ms = None;
    };
  check string "first result wins" "a1 (sub): complete\nchild answer"
    (Subagent.format_report handle);
  check bool "a finished subagent is pending until drained" true
    (Subagent.has_pending_report registry ~session_id:"session");
  check int "a finished subagent is drained once" 1
    (List.length (Subagent.drain_finished registry ~session_id:"session"));
  check bool "a drained subagent is no longer pending" false
    (Subagent.has_pending_report registry ~session_id:"session");
  check int "its report is announced only once" 0
    (List.length (Subagent.drain_finished registry ~session_id:"session"));
  check int "another session does not consume it" 0
    (List.length (Subagent.drain_finished registry ~session_id:"other"));
  check int "no running subagents after completion" 0 (Subagent.running_count registry);
  Subagent.wait_until ~clock ~cancel:(Cancel.create ())
    ~deadline:(Eio.Time.now clock) handle;
  (* Pruning drops finished handles beyond keep while keeping live ones. *)
  let second =
    Subagent.create registry ~name:"second" ~session_id:"session" ~root:"/tmp/proj/second"
      ~child ~run_id:"run-2" ~prompt:"more"
  in
  Subagent.finish second
    {
      Subagent.outcome = "complete";
      text = Some "second answer";
      error = None;
      session_id = None;
      turns = Some 1;
      elapsed_ms = Some 1;
    };
  let third =
    Subagent.create registry ~name:"third" ~session_id:"session" ~root:"/tmp/proj/third"
      ~child ~run_id:"run-3" ~prompt:"third"
  in
  check bool "oldest finished handle is pruned" true (Subagent.lookup registry "a1" = None);
  check bool "newest finished handle is kept" true (Subagent.lookup registry "a2" <> None);
  check bool "a live handle survives pruning" true (Subagent.lookup registry "a3" <> None);
  ignore third;
  check bool "another finished subagent is pending" true
    (Subagent.has_pending_report registry ~session_id:"session");
  (* wait_until stops early when another subagent's report is ready to announce. *)
  let start = Eio.Time.now clock in
  Subagent.wait_until ~clock ~cancel:(Cancel.create ())
    ~deadline:(start +. 5.0)
    ~stop:(fun () -> Subagent.has_pending_report registry ~session_id:"session")
    third;
  check bool "wait stops for another finished subagent" true
    (Eio.Time.now clock -. start < 1.0);
  (* wait_until stops when the deadline passes even while running. *)
  Subagent.wait_until ~clock ~cancel:(Cancel.create ()) ~deadline:(start +. 0.05) third;
  check bool "wait returns on timeout" true (Eio.Time.now clock >= start)

let test_subagent_tools () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let cfg = Config.load () in
  let spawned = ref None in
  let sent = ref None in
  let pending = ref [ "from helper: hi" ] in
  let cluster : Tools.cluster =
    {
      self_id = "self";
      self_name = "root";
      spawn =
        (fun ~cwd ~cfg:_ ~selection:_ ~session_id:_ ~path ~prompt ~name ->
          spawned := Some (cwd, path, prompt, name);
          Ok ("a1", "started subagent sub (a1) in sub"));
      wait =
        (fun ~cancel:_ ~id ~timeout_ms:_ ~slice_ms:_ ~kill:_ ->
          if id = "a1" then Some "a1 (sub): complete\nchild answer" else None);
      send =
        (fun ~to_ ~text ->
          sent := Some (to_, text);
          Ok ("sent message to " ^ to_));
      receive =
        (fun ~session_id:_ ->
          let messages = !pending in
          pending := [];
          messages);
      members = (fun () -> "* root (self)");
    }
  in
  let ctx : Tools.ctx =
    {
      env;
      sw;
      cwd = "/tmp/proj";
      root = "/tmp/proj";
      session_id = "session";
      tasks = Task.create_registry ~max_running:1;
      cfg;
      selection = Selection.empty;
      model = "mock";
      cancel = Cancel.create ();
      remote = (fun ~path:_ ~tool:_ ~args:_ -> None);
      cluster = Some cluster;
    }
  in
  let subagent = Tools.run ctx ~name:"subagent"
      ~args:{|{"path":"sub","prompt":"do it"}|} in
  check string "foreground spawn returns the child report" "a1 (sub): complete\nchild answer"
    subagent;
  (match !spawned with
  | Some ("/tmp/proj", "sub", "do it", None) -> ()
  | _ -> fail "subagent spawn did not receive its arguments");
  let background = Tools.run ctx ~name:"subagent"
      ~args:{|{"path":"sub","prompt":"do it","background":true,"name":"helper"}|} in
  check bool "background spawn returns the id hint" true
    (contains_substring ~sub:"use wait with id \"a1\"" background);
  check bool "named spawn passes the name" true
    (match !spawned with Some (_, _, _, Some "helper") -> true | _ -> false);
  check string "message tool sends" "sent message to helper"
    (Tools.run ctx ~name:"message" ~args:{|{"to":"helper","text":"hello"}|});
  check (option (pair string string)) "message arguments" (Some ("helper", "hello")) !sent;
  check string "messages tool drains" "from helper: hi"
    (Tools.run ctx ~name:"messages" ~args:"{}");
  check string "messages tool reports empty" "no messages"
    (Tools.run ctx ~name:"messages" ~args:{|{"timeout_seconds":0}|});
  check string "agents tool lists members" "* root (self)"
    (Tools.run ctx ~name:"agents" ~args:"{}");
  check string "wait tool resolves subagents" "a1 (sub): complete\nchild answer"
    (Tools.run ctx ~name:"wait" ~args:{|{"id":"a1","timeout_seconds":0}|});
  check string "wait tool reports unknown ids" "no such task: nope"
    (Tools.run ctx ~name:"wait" ~args:{|{"id":"nope","timeout_seconds":0}|});
  check bool "messaging without a cluster is reported" true
    (contains_substring ~sub:"subagents are not available"
       (Tools.run { ctx with cluster = None } ~name:"message"
          ~args:{|{"to":"x","text":"y"}|}));
  check bool "subagent tool refuses an empty prompt" true
    (contains_substring ~sub:"must not be empty"
       (Tools.run ctx ~name:"subagent" ~args:{|{"path":"sub","prompt":"  "}|}));
  let disabled = { Config.env = [ ("AGENTD_NO_SUBAGENTS", "1") ] } in
  let names = List.map (fun (tool : Tools.t) -> tool.name) (Tools.definitions disabled) in
  check bool "no_subagents hides every agent tool" false
    (List.exists
       (fun name -> List.mem name [ "subagent"; "message"; "messages"; "agents" ])
       names);
  check bool "no_subagents keeps wait for tasks" true (List.mem "wait" names)

(* A wait returns as soon as there is something to report (new output, another finished
   task, or the configured wait slice) instead of blocking silently until the timeout, and it
   only marks a task announced once that task actually finished. *)
let test_task_waiting () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let dir = temp_dir "agentd-task-wait" in
  Fun.protect
    ~finally:(fun () -> rm_rf dir)
    (fun () ->
      let clock = Eio.Stdenv.clock env in
      let base = Config.load () in
      let cfg_with extra = { Config.env = extra @ base.Config.env } in
      let make_ctx ?(extra = []) tasks : Tools.ctx =
        {
          env;
          sw;
          cwd = dir;
          root = dir;
          session_id = "session";
          tasks;
          cfg = cfg_with extra;
          selection = Selection.empty;
          model = "mock";
          cancel = Cancel.create ();
          remote = (fun ~path:_ ~tool:_ ~args:_ -> None);
          cluster = None;
        }
      in
      let finish task status =
        Eio.Mutex.use_rw ~protect:false task.Task.mutex (fun () -> task.Task.status <- status);
        Eio.Condition.broadcast task.Task.cond
      in
      let add_output task text =
        Eio.Mutex.use_rw ~protect:false task.Task.mutex (fun () ->
            Buffer.add_string task.Task.output text)
      in
      (* New output wakes the wait while the task keeps running; the task stays unannounced so
         its completion is still reported at the next turn boundary. *)
      let tasks = Task.create_registry ~max_running:2 in
      let ctx = make_ctx tasks in
      let tests_task =
        Task.create_task ~registry:tasks ~session_id:"session" ~command:"tests" ()
      in
      Task.register tasks tests_task;
      add_output tests_task "compiling\n";
      let start = Eio.Time.now clock in
      let report =
        Tools.run ctx ~name:"wait" ~args:{|{"id":"t1","timeout_seconds":10}|}
      in
      check bool "wait returns early on new output" true
        (Eio.Time.now clock -. start < 2.0);
      check string "wait reports running output" "t1: running\ncompiling\n" report;
      check bool "a running wait leaves the task unannounced" false
        tests_task.Task.announced;
      add_output tests_task "done\n";
      finish tests_task (Task.Exited 0);
      let notes = Task.drain_finished ~session_id:"session" tasks in
      check bool "the completion report still arrives" true
        (List.exists
           (fun note ->
             contains_substring ~sub:"t1: exited 0" note
             && contains_substring ~sub:"done" note)
           notes);
      (* Finishing another task of the same session wakes a wait on a quiet task. *)
      let quiet = Task.create_task ~registry:tasks ~session_id:"session" ~command:"quiet" () in
      Task.register tasks quiet;
      let other = Task.create_task ~registry:tasks ~session_id:"session" ~command:"other" () in
      Task.register tasks other;
      let woke = ref None in
      Eio.Fiber.fork ~sw (fun () ->
          woke := Some (Tools.run ctx ~name:"wait" ~args:{|{"id":"t2","timeout_seconds":10}|}));
      Eio.Time.sleep clock 0.1;
      finish other (Task.Exited 0);
      let deadline = Eio.Time.now clock +. 2.0 in
      while !woke = None && Eio.Time.now clock < deadline do
        Eio.Time.sleep clock 0.02
      done;
      check bool "another finished task wakes the wait" true (!woke <> None);
      check string "the quiet task is still running" "t2: running"
        (Option.value !woke ~default:"");
      ignore (Task.drain_finished ~session_id:"session" tasks);
      (* A single wait blocks for at most the configured slice when nothing happens. *)
      let silent_tasks = Task.create_registry ~max_running:1 in
      let silent =
        Task.create_task ~registry:silent_tasks ~session_id:"session" ~command:"silent" ()
      in
      Task.register silent_tasks silent;
      let slice_ctx = make_ctx ~extra:[ ("AGENTD_WAIT_SLICE", "100ms") ] silent_tasks in
      let start = Eio.Time.now clock in
      let report =
        Tools.run slice_ctx ~name:"wait" ~args:{|{"id":"t1","timeout_seconds":10}|}
      in
      let elapsed = Eio.Time.now clock -. start in
      check bool "wait returns after the slice" true (elapsed >= 0.09 && elapsed < 2.0);
      check string "a sliced wait reports the running status" "t1: running" report;
      check bool "a sliced task stays unannounced" false silent.Task.announced;
      finish silent (Task.Exited 0);
      check string "wait reports a finished task"
        "t1: exited 0"
        (Tools.run slice_ctx ~name:"wait" ~args:{|{"id":"t1","timeout_seconds":0}|});
      check bool "a finished wait marks the task announced" true silent.Task.announced;
      (* A command that outlives its timeout detaches with the output it already produced. *)
      let bash_tasks = Task.create_registry ~max_running:1 in
      let bash_ctx = make_ctx ~extra:[ ("AGENTD_SANDBOX", "off") ] bash_tasks in
      let detached =
        Tools.run bash_ctx ~name:"bash"
          ~args:{|{"command":"printf partial; sleep 5","timeout_seconds":1}|}
      in
      check bool "a detached command keeps its partial output" true
        (contains_substring ~sub:"partial" detached
        && contains_substring ~sub:"started background task t1" detached);
      (match Task.lookup bash_tasks "t1" with
      | Some task -> Task.signal_group task Sys.sigkill
      | None -> fail "the detached bash task was not registered"))

let test_render () =
  let item json = Render.render_item (Option.get (Jsonu.parse_opt json)) in
  check (option string) "bash call" (Some "[bash] ls -la")
    (item {|{"kind":"tool_call","tool_name":"bash","arguments":"{\"command\":\"ls -la\"}"}|});
  check (option string) "read call" (Some "[read] lib/render.ml")
    (item {|{"kind":"tool_call","tool_name":"read","arguments":"{\"path\":\"lib/render.ml\"}"}|});
  check (option string) "wait call" (Some "[wait] t1")
    (item {|{"kind":"tool_call","tool_name":"wait","arguments":"{\"id\":\"t1\"}"}|});
  check (option string) "tool result rows are indented" (Some "\tone\n\ttwo")
    (item {|{"kind":"tool_result","output":"one\ntwo\n"}|});
  check (option string) "task report" (Some "[task] t1: exited 0\n\tbuild ok")
    (item {|{"kind":"user","origin":"task_note","text":"t1: exited 0\nbuild ok"}|});
  check (option string) "task report without output" (Some "[task] t1: exited 3")
    (item {|{"kind":"user","origin":"task_note","text":"t1: exited 3"}|});
  check (option string) "agent note" (Some "[agent] from helper: done")
    (item {|{"kind":"user","origin":"agent_note","text":"from helper: done"}|});
  check (option string) "subagent call" (Some "[subagent] sub")
    (item {|{"kind":"tool_call","tool_name":"subagent","arguments":"{\"path\":\"sub\",\"prompt\":\"x\"}"}|});
  check (option string) "message call" (Some "[message] parent")
    (item {|{"kind":"tool_call","tool_name":"message","arguments":"{\"to\":\"parent\",\"text\":\"x\"}"}|});
  check (option string) "agents call has no arguments" (Some "[agents]")
    (item {|{"kind":"tool_call","tool_name":"agents","arguments":"{}"}|});
  check (option string) "compaction seed" (Some "[compacted]")
    (item
       {|{"kind":"user","origin":"compact_seed","text":"Summary of earlier conversation:\n\nstuff"}|});
  check (option string) "continuation draws nothing" None
    (item {|{"kind":"user","origin":"continuation","text":"continue"}|});
  check (option string) "assistant text is streamed instead" None
    (item {|{"kind":"assistant","text":"hi"}|});
  check (option string) "tool output controls are removed" (Some "\tplain")
    (item {|{"kind":"tool_result","output":"plain\u001b[2J\u0007"}|});
  check (option string) "task output controls are removed" (Some "[task] done\n\tplain")
    (item {|{"kind":"user","origin":"task_note","text":"done\u001b[2J\nplain\u0007"}|})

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
          root = dir;
          session_id = "test";
          tasks;
          cfg;
          selection = Selection.empty;
          model = "mock";
          cancel = Cancel.create ();
          remote = (fun ~path:_ ~tool:_ ~args:_ -> None);
          cluster = None;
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
      (* The read tool slices by line number and reports its own failures. *)
      check string "read slice" "     2->TWO\n"
        (Tools.run ctx ~name:"read" ~args:{|{"path":"a.txt","offset":2,"limit":1}|});
      check string "offset must be positive" "'offset' must be >= 1"
        (Tools.run ctx ~name:"read" ~args:{|{"path":"a.txt","offset":0}|});
      check string "limit must be positive" "'limit' must be >= 1"
        (Tools.run ctx ~name:"read" ~args:{|{"path":"a.txt","limit":0}|});
      check string "offset past the end" "a.txt has 3 lines; offset 9 is past the end"
        (Tools.run ctx ~name:"read" ~args:{|{"path":"a.txt","offset":9}|});
      check string "missing file" "read: missing.txt: cannot read file"
        (Tools.run ctx ~name:"read" ~args:{|{"path":"missing.txt"}|});
      Unix.mkdir (Filename.concat dir "subdir") 0o755;
      check string "directory" "read: subdir: is a directory"
        (Tools.run ctx ~name:"read" ~args:{|{"path":"subdir"}|});
      Paths.write_file (Filename.concat dir "bin.dat") "a\000b";
      check string "binary file" "read: bin.dat: binary file (not shown)"
        (Tools.run ctx ~name:"read" ~args:{|{"path":"bin.dat"}|});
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
           (Tools.run ctx ~name:"wait" ~args:{|{"id":"nope","timeout_seconds":0}|}));
      let confined =
        { ctx with
          cfg = { Config.env = [ ("AGENTD_SANDBOX", "on") ] };
          remote = (fun ~path:_ ~tool:_ ~args:_ -> Some "forwarded output") }
      in
      check bool "sandbox applies before a write is forwarded" true
        (contains_substring ~sub:"write denied"
           (Tools.run confined ~name:"write" ~args:{|{"path":"/elsewhere/x","content":""}|}));
      let remote_ctx = { ctx with remote = (fun ~path:_ ~tool:_ ~args:_ -> Some "forwarded output") } in
      check string "remote forwarding shortcut" "forwarded output"
        (Tools.run remote_ctx ~name:"read" ~args:{|{"path":"/elsewhere/x"}|});
      let forwarded = ref 0 in
      let guarded_ctx =
        { ctx with
          remote =
            (fun ~path:_ ~tool:_ ~args:_ ->
              incr forwarded;
              Some "forwarded output") }
      in
      let lock = Filename.concat dir ".#locked.txt" in
      Unix.symlink "missing-editor-target" lock;
      check bool "write refuses an editor lock before forwarding" true
        (contains_substring ~sub:"editor lock or swap file"
           (Tools.run guarded_ctx ~name:"write"
              ~args:{|{"path":"locked.txt","content":"new"}|}));
      check bool "edit refuses an editor lock before forwarding" true
        (contains_substring ~sub:"editor lock or swap file"
           (Tools.run guarded_ctx ~name:"edit"
              ~args:{|{"path":"locked.txt","old_string":"old","new_string":"new"}|}));
      check int "editor locks are not forwarded" 0 !forwarded)

let test_runs () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let registry = Runs.create_registry ~keep:2 in
  let event kind = [ Jsonu.field "kind" (`String kind) ] in
  let run = Runs.create registry ~id:"r1" ~cwd:"/tmp" in
  check int "first seq" 1 (Runs.append run (event "started"));
  check int "second seq" 2 (Runs.append run (event "item"));
  check int "summary reports last seq" 2 (Runs.summary registry run).Runs.last_seq;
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
    ((Runs.summary registry run).Runs.status = Runs.Finished);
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
  Runs.set_started a ~session_id:(Some "session-a") ~provider:"mock" ~model:"mock";
  check (option string) "queued run inherits its active predecessor" (Some "session-a")
    (Runs.inherited_session_id b);
  check (option string) "independent directory has no predecessor session" None
    (Runs.inherited_session_id c);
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
  check bool "fresh worker spawned" true spawn_d;
  check (option string) "a fresh run has no inherited session" None (Runs.inherited_session_id d);
  let inheritance = Runs.create_registry ~keep:4 in
  let first = Runs.create inheritance ~id:"first" ~cwd:"/inherit" in
  let cancelled = Runs.create inheritance ~id:"cancelled" ~cwd:"/inherit" in
  let successor = Runs.create inheritance ~id:"successor" ~cwd:"/inherit" in
  ignore (Runs.enqueue inheritance first);
  ignore (Runs.enqueue inheritance cancelled);
  ignore (Runs.enqueue inheritance successor);
  Runs.set_started first ~session_id:(Some "session-a") ~provider:"mock" ~model:"mock";
  check (option string) "a queued predecessor retains its session" (Some "session-a")
    (Runs.inherited_session_id successor);
  ignore (Runs.take_queued inheritance ~id:"cancelled");
  Runs.finish cancelled [ Jsonu.field "outcome" (`String "interrupted") ];
  check (option string) "a cancelled predecessor does not break inheritance" (Some "session-a")
    (Runs.inherited_session_id successor);
  (* Deleting a queued run addresses it by run id and refuses anything that is not waiting. *)
  let deletion = Runs.create_registry ~keep:4 in
  let head = Runs.create deletion ~id:"head" ~cwd:"/delete" in
  let tail = Runs.create deletion ~id:"tail" ~cwd:"/delete" in
  ignore (Runs.enqueue deletion head);
  ignore (Runs.enqueue deletion tail);
  (match Runs.delete_queued deletion ~id:"head" with
  | Runs.Deleted run -> check string "deleted queued run" "head" run.Runs.id
  | Runs.Missing | Runs.Not_queued -> fail "expected the queued run to be deleted");
  check bool "the deleted run left the queue" true (Runs.take_queued deletion ~id:"head" = None);
  check bool "an unknown id is missing" true
    (match Runs.delete_queued deletion ~id:"nope" with
    | Runs.Missing -> true
    | Runs.Deleted _ | Runs.Not_queued -> false);
  check bool "deleting again reports the run is no longer queued" true
    (match Runs.delete_queued deletion ~id:"head" with
    | Runs.Not_queued -> true
    | Runs.Deleted _ | Runs.Missing -> false);
  (match Runs.next deletion ~cwd:"/delete" with
  | `Run next -> check string "the run behind it starts" "tail" next.Runs.id
  | `Idle -> fail "expected a run");
  check bool "a running run is not deleted" true
    (match Runs.delete_queued deletion ~id:"tail" with
    | Runs.Not_queued -> true
    | Runs.Deleted _ | Runs.Missing -> false);
  Runs.finish tail [ Jsonu.field "outcome" (`String "complete") ];
  Runs.forget deletion ~id:"tail";
  check bool "a forgotten run leaves the listing" true
    (List.for_all (fun (summary : Runs.summary) -> summary.Runs.id <> "tail")
       (Runs.list deletion ()))

let test_git_author_env () =
  with_isolated_xdg (fun ~dir:_ ~config:_ ~state:_ ->
      let cfg = Config.load () in
      check (list (pair string string)) "default author is the model"
        [ ("GIT_AUTHOR_NAME", "deepseek-flash"); ("GIT_AUTHOR_EMAIL", "deepseek-flash@localhost") ]
        (Tools.git_author_env ~model:"deepseek-flash" cfg);
      check (list (pair string string)) "no model and no setting names nobody" []
        (Tools.git_author_env ~model:"" cfg);
      with_env_var "AGENTD_GIT_AUTHOR_NAME" "bot" (fun () ->
          let cfg = Config.load () in
          check (list (pair string string)) "name overridden by env, email follows it"
            [ ("GIT_AUTHOR_NAME", "bot"); ("GIT_AUTHOR_EMAIL", "bot@localhost") ]
            (Tools.git_author_env ~model:"deepseek-flash" cfg));
      with_env_var "AGENTD_GIT_AUTHOR_NAME" "bot" (fun () ->
          with_env_var "AGENTD_GIT_AUTHOR_EMAIL" "bot@example.com" (fun () ->
              let cfg = Config.load () in
              check (list (pair string string)) "author overridden by env"
                [ ("GIT_AUTHOR_NAME", "bot"); ("GIT_AUTHOR_EMAIL", "bot@example.com") ]
                (Tools.git_author_env ~model:"deepseek-flash" cfg))))

(* The sandbox hides the user's Git configuration, so confined commands receive the resolved
   committer identity in their environment; unconfined commands let Git read the configuration
   itself. *)
let test_git_committer_env () =
  with_isolated_xdg (fun ~dir:_ ~config:_ ~state:_ ->
      let cwd = temp_dir "agentd-git-committer" in
      Fun.protect
        ~finally:(fun () -> rm_rf cwd)
        (fun () ->
          List.iter
            (fun d -> Unix.mkdir (Filename.concat cwd d) 0o755)
            [ ".git"; ".git/objects"; ".git/refs" ];
          write_file (Filename.concat cwd ".git/HEAD") "ref: refs/heads/main\n";
          write_file (Filename.concat cwd ".git/config")
            "[user]\n\tname = Repo User\n\temail = repo@example.com\n";
          let sandboxed = { Config.env = [ ("AGENTD_SANDBOX", "on") ] } in
          check (list (pair string string)) "confined commands get the committer identity"
            [ ("GIT_COMMITTER_NAME", "Repo User"); ("GIT_COMMITTER_EMAIL", "repo@example.com") ]
            (Tools.git_committer_env ~cwd sandboxed);
          let plain = { Config.env = [ ("AGENTD_SANDBOX", "off") ] } in
          check (list (pair string string)) "unconfined commands keep Git's own resolution" []
            (Tools.git_committer_env ~cwd plain);
          let outside = Filename.concat cwd "sub" in
          Unix.mkdir outside 0o755;
          rm_rf (Filename.concat cwd ".git");
          check (list (pair string string)) "a directory outside a repository keeps Git's own resolution"
            [] (Tools.git_committer_env ~cwd:outside sandboxed)))

let test_task_environment () =
  let cfg = { Config.env = [ ("AGENTD_PROVIDERS_CUSTOM_API_KEY_ENV", "CUSTOM_KEY") ] } in
  List.iter (fun name ->
      with_env_var name "fixture" (fun () ->
          let env = Task.environment_with ~cfg [] in
          check bool name false (Array.mem (name ^ "=fixture") env)))
    [ "OPENAI_API_KEY"; "CUSTOM_KEY"; "AGENTD_PROVIDERS_CUSTOM_HEADERS" ]

let test_child_wrap () =
  let self = Paths.canonical Sys.executable_name in
  let executable, argv =
    Child.wrap ~executable:"/opt/tool" ~argv:[ "/opt/tool"; "--flag" ]
  in
  check string "the helper is our own executable" self executable;
  check (list string) "the helper knows the target and its argument vector"
    [ self; Child.helper_argument; "/opt/tool"; "/opt/tool"; "--flag" ]
    argv

(* The default prompt tells the model to commit often and name both the model and the user,
   and the Environment section carries the identities it needs to do so. *)
let test_prompt_commit_guidance () =
  with_isolated_xdg (fun ~dir ~config:_ ~state:_ ->
      let cwd = temp_dir "agentd-prompt-proj" in
      Fun.protect
        ~finally:(fun () -> rm_rf cwd)
        (fun () ->
          List.iter
            (fun d -> Unix.mkdir (Filename.concat cwd d) 0o755)
            [ ".git"; ".git/objects"; ".git/refs" ];
          write_file (Filename.concat cwd ".git/HEAD") "ref: refs/heads/main\n";
          write_file (Filename.concat cwd ".git/config")
            "[user]\n\tname = Repo User\n\temail = repo@example.com\n";
          with_env_var "HOME" dir (fun () ->
              with_env_var "AGENTD_NO_AGENTS_MD" "1" (fun () ->
                  with_env_var "AGENTD_NO_SKILLS" "1" (fun () ->
                      let cfg = Config.load () in
                      check bool "default prompt requires eager commits" true
                        (contains_substring ~sub:"always commit eagerly"
                           Prompt.default_system_prompt
                        && contains_substring ~sub:"as soon as a small, self-contained change is ready"
                             Prompt.default_system_prompt
                        && contains_substring ~sub:"rather than waiting for the whole task to finish"
                             Prompt.default_system_prompt
                        && contains_substring ~sub:"follow progress alongside the session output log"
                             Prompt.default_system_prompt
                        && contains_substring ~sub:"Co-authored-by"
                             Prompt.default_system_prompt);
                      check bool "default prompt wraps commit messages at 80 columns" true
                        (contains_substring
                           ~sub:"Wrap commit message text at 80 columns, including the subject and body"
                           Prompt.default_system_prompt
                        && contains_substring ~sub:"but leave trailer lines intact"
                             Prompt.default_system_prompt);
                      let prompt =
                        Option.value
                          (Prompt.build ~cfg ~cwd ~model:"deepseek-flash" ())
                          ~default:""
                      in
                      check bool "commit author is the model" true
                        (contains_substring ~sub:"deepseek-flash <deepseek-flash@localhost>"
                           prompt);
                      check bool "co-author trailer names the user" true
                        (contains_substring
                           ~sub:"Co-authored-by: Repo User <repo@example.com>" prompt);
                      (* Without user.name, the trailer uses the name Git itself would give
                         the committer instead of repeating the email. *)
                      write_file (Filename.concat cwd ".git/config")
                        "[user]\n\temail = only@example.com\n";
                      with_env_var "GIT_COMMITTER_NAME" "Account Name" (fun () ->
                          let prompt =
                            Option.value
                              (Prompt.build ~cfg ~cwd ~model:"deepseek-flash" ())
                              ~default:""
                          in
                          check bool "co-author trailer keeps the Git committer name" true
                            (contains_substring
                               ~sub:"Co-authored-by: Account Name <only@example.com>" prompt);
                          check bool "co-author trailer doesn't repeat the email" false
                            (contains_substring
                               ~sub:"Co-authored-by: only@example.com <only@example.com>"
                               prompt));
                      (* The Environment section stamps the local time as HH:MM. *)
                      let tm = Unix.localtime (Unix.time ()) in
                      let hhmm = Printf.sprintf "%02d:%02d" tm.Unix.tm_hour tm.Unix.tm_min in
                      check bool "environment carries the local HH:MM time" true
                        (contains_substring ~sub:("- Current time: " ^ hhmm) prompt))))))

(* The base prompt prefers locally available documentation and a shared cache, and the
   Environment section names the cache directory the model should consult and update. *)
let test_prompt_docs_guidance () =
  with_isolated_xdg (fun ~dir ~config:_ ~state:_ ->
      with_env_var "HOME" dir (fun () ->
          let cwd = temp_dir "agentd-prompt-docs" in
          Fun.protect
            ~finally:(fun () -> rm_rf cwd)
            (fun () ->
              let cfg = Config.load () in
              let prompt = Option.value (Prompt.build ~cfg ~cwd ~model:"m" ()) ~default:"" in
              let cache = Filename.concat dir "cache/agentd/docs" in
              check bool "default prompt prefers local documentation" true
                (contains_substring ~sub:"already available locally"
                   Prompt.default_system_prompt
                && contains_substring ~sub:"shared documentation cache"
                     Prompt.default_system_prompt
                && contains_substring ~sub:"save what you download there"
                     Prompt.default_system_prompt);
              check bool "documentation cache directory is created" true
                (Sys.file_exists cache && Sys.is_directory cache);
              check bool "environment names the documentation cache" true
                (contains_substring ~sub:("- Documentation cache: ~/cache/agentd/docs") prompt))))

let test_provider_json () =
  let request : Llm.request =
    {
      cwd = "/tmp";
      system = Some "SYS";
      items =
        [
          Types.User { text = "hi"; origin = None };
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
  let family_score = Provider.family_score in
  let choose kind ids =
    Option.value (Model_catalog.choose_model ~family_score:(family_score kind) ids)
      ~default:"(none)"
  in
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
  let hinted hint preferred =
    Model_catalog.select_catalog_model ~family_score:(family_score Config.Openai) ~hint
      ~requested:preferred
      [ "gpt-9"; "deepseek/embed"; "deepseek/v4-flash"; "deepseek/v4-pro" ]
    |> Result.get_ok
  in
  check string "family over unrelated default" "deepseek/v4-pro"
    (hinted "DeepSeek" (Some "gpt-9"));
  check string "partial variant over family default" "deepseek/v4-flash"
    (hinted "deepseek-fla" (Some "deepseek/v4-pro"));
  check string "context breaks ties" "deepseek/v4-flash"
    (hinted "deepseek" (Some "deepseek/v4-flash"));
  check string "unknown alias keeps default" "deepseek/v4-pro"
    (hinted "unknown" (Some "deepseek/v4-pro"));
  check string "stale context falls back to listed chat models" "deepseek/v4-pro"
    (hinted "deepseek" (Some "deepseek/obsolete"));
  check bool "unlisted model" true
    (Result.is_error
       (Model_catalog.select_catalog_model ~family_score:(family_score Config.Openai)
          ~requested:(Some "missing") openai_catalog));
  check string "non-chat catalog" "(none)"
    (choose Config.Openai [ "only-embedding-1" ]);
  check (option string) "empty catalog" None
    (Model_catalog.choose_model ~family_score:(family_score Config.Openai) []);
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
  check string "models url trims slash" "https://api.example/v1/models" (Adapter.models_url def);
  let cfg = { Config.env = [ ("AGENTD_TEST_API_KEY", "k") ] } in
  let headers = Provider_anthropic.discovery_headers ~cfg def in
  check (option string) "anthropic discovery key header" (Some "k")
    (List.assoc_opt "x-api-key" headers);
  check bool "anthropic discovery version header" true
    (List.assoc_opt "anthropic-version" headers <> None);
  let openai_def = { def with kind = Config.Openai; base_url = "https://api.example/v1" } in
  check (option string) "openai discovery bearer header" (Some "Bearer k")
    (List.assoc_opt "authorization" (Provider_openai.discovery_headers ~cfg openai_def));
  check bool "OpenRouter auto is a router alias" true
    (Model_catalog.openrouter_auto_alias ~provider:"openrouter" ~model:"openrouter/auto");
  check bool "the alias is provider-specific" false
    (Model_catalog.openrouter_auto_alias ~provider:"other" ~model:"openrouter/auto");
  Eio_main.run @@ fun env ->
  let openrouter_def = { openai_def with Config.id = "openrouter"; base_url = "http://127.0.0.1:1/v1" } in
  check string "OpenRouter auto passes preflight without a catalog lookup" "openrouter/auto"
    (Result.get_ok
       (Provider.resolve_model ~preflight:true ~env ~cfg ~def:openrouter_def
          ~cancel:(Cancel.create ()) (Some "openrouter/auto")));
  check bool "the alias is absent from an ordinary catalog" true
    (Result.is_error
       (Model_catalog.select_catalog_model ~family_score:(family_score Config.Openai)
          ~requested:(Some "openrouter/auto") [ "test-model" ]))


(* The client preflight must stay offline: it checks the session and provider but never asks
   /models. An unreachable base URL with an unset model proves no network call happens. *)
let test_resolve_cheap () =
  with_isolated_xdg (fun ~dir ~config ~state:_ ->
      write_file (Filename.concat config "agentd/config.sh")
        "export AGENTD_PROVIDERS_CFGPROV_BASE_URL=http://127.0.0.1:1/v1\n";
      let cfg = Config.load () in
      let requested = Selection.normalize { Selection.provider = Some "cfgprov"; model = None; effort = None } in
      (match
         Agent.resolve_cheap ~cfg ~requested ~cwd:dir ~resume:false
           ~inherited_session_id:None
       with
      | Error e -> fail ("expected the offline preflight to succeed: " ^ e)
      | Ok resolved ->
          check string "offline preflight keeps the provider" "cfgprov"
            resolved.Agent.provider_def.Config.id;
          check string "offline preflight leaves model inference to the daemon" ""
            resolved.model);
      let unknown = Selection.normalize { Selection.provider = Some "nope"; model = None; effort = None } in
      match
        Agent.resolve_cheap ~cfg ~requested:unknown ~cwd:dir ~resume:false
          ~inherited_session_id:None
      with
      | Ok _ -> fail "an unknown provider must not pass the offline preflight"
      | Error message -> check string "offline preflight reports unknown provider" "unknown provider nope" message)

let test_cancel () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let cancel = Cancel.create () in
  let woke, resolve_woke = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
      Cancel.await cancel;
      Eio.Promise.resolve resolve_woke ());
  Eio.Fiber.fork ~sw (fun () ->
      Eio.Time.sleep (Eio.Stdenv.clock env) 0.01;
      Cancel.cancel cancel;
      Cancel.cancel cancel);
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 1.0 (fun () ->
      Eio.Promise.await woke);
  check bool "cancel wakes waiters" true (Cancel.is_cancelled cancel);
  check bool "repeated cancel is idempotent" true
    (try Cancel.check cancel; false with Cancel.Cancelled -> true)

(* A client that stops reading and disconnects must let the connection handler unwind. A send
   blocked in [flush] on a full write buffer used to mask cancellation while holding the
   connection's write mutex, so closing the connection's switch waited forever for it and the
   daemon could no longer stop once such a client had gone. *)
let test_protocol_send_cancellation () =
  Eio_main.run @@ fun (env : Eio_unix.Stdenv.base) ->
  let clock = Eio.Stdenv.clock env in
  let unwound, resolve_unwound = Eio.Promise.create () in
  Eio.Switch.run @@ fun sw ->
  let server_flow, client_flow = Eio_unix.Net.socketpair_stream ~sw () in
  Eio.Fiber.fork ~sw (fun () ->
      (try
         Protocol.with_connection server_flow (fun conn ->
             Eio.Switch.run @@ fun conn_sw ->
             Eio.Fiber.fork ~sw:conn_sw (fun () ->
                 try
                   Protocol.send conn
                     (Jsonu.obj
                        [ Jsonu.field "blob" (`String (String.make 1_000_000 'x')) ])
                 with Eio.Cancel.Cancelled _ -> ());
             ignore (Protocol.recv conn))
       with Eio.Cancel.Cancelled _ | Eio.Io _ -> ());
      Eio.Promise.resolve resolve_unwound ());
  Eio.Time.sleep clock 0.1;
  Eio.Flow.close client_flow;
  Eio.Time.with_timeout_exn clock 2.0 (fun () -> Eio.Promise.await unwound);
  check bool "the connection handler unwinds after the peer disconnects" true true

let test_http_cancellation () =
  Eio_main.run @@ fun (env : Eio_unix.Stdenv.base) ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let listener =
    Eio.Net.listen ~sw ~backlog:2 net
      (`Tcp (Eio_unix.Net.Ipaddr.of_unix Unix.inet_addr_loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr listener with
    | `Tcp (_, port) -> port
    | `Unix _ -> failwith "expected a TCP listener"
  in
  let url = Printf.sprintf "http://127.0.0.1:%d/" port in
  let first_line, resolve_first_line = Eio.Promise.create () in
  let release, resolve_release = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
      let client, _ = Eio.Net.accept ~sw listener in
      let request = Eio.Buf_read.of_flow client ~max_size:65536 in
      let rec read_head () =
        match Eio.Buf_read.line request with
        | "" -> ()
        | _ -> read_head ()
        | exception End_of_file -> ()
      in
      read_head ();
      Eio.Flow.copy_string
        "HTTP/1.1 200 OK\r\nContent-Length: 100\r\nConnection: close\r\n\r\ndata: first\n"
        client;
      Eio.Promise.await release;
      Eio.Net.close client);
  let cancel = Cancel.create () in
  let result, resolve_result = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
      let value =
        try
          let response =
            Http_client.post_stream ~env ~cancel ~url ~headers:[] ~body:"{}"
              ~timeout_s:30.0
              ~on_line:(fun line ->
                if line = "data: first" then Eio.Promise.resolve resolve_first_line ())
          in
          `Completed response
        with Cancel.Cancelled -> `Cancelled
      in
      Eio.Promise.resolve resolve_result value);
  Eio.Time.with_timeout_exn clock 2.0 (fun () -> Eio.Promise.await first_line);
  Cancel.cancel cancel;
  let outcome =
    Eio.Time.with_timeout_exn clock 2.0 (fun () -> Eio.Promise.await result)
  in
  check bool "a stalled response body is cancelled" true (outcome = `Cancelled);
  Eio.Promise.resolve resolve_release ();
  let listener =
    Eio.Net.listen ~sw ~backlog:1 net
      (`Tcp (Eio_unix.Net.Ipaddr.of_unix Unix.inet_addr_loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr listener with
    | `Tcp (_, port) -> port
    | `Unix _ -> failwith "expected a TCP listener"
  in
  Eio.Fiber.fork ~sw (fun () ->
      let client, _ = Eio.Net.accept ~sw listener in
      let request = Eio.Buf_read.of_flow client ~max_size:65536 in
      let rec read_head () =
        match Eio.Buf_read.line request with
        | "" -> ()
        | _ -> read_head ()
        | exception End_of_file -> ()
      in
      read_head ();
      Eio.Flow.copy_string
        "HTTP/1.1 200 OK\r\nContent-Length: 11\r\nConnection: close\r\n\r\ndata: done\n"
        client);
  let lines = ref [] in
  let result =
    Eio.Time.with_timeout_exn clock 2.0 (fun () ->
        Http_client.post_stream ~env ~cancel:(Cancel.create ())
          ~url:(Printf.sprintf "http://127.0.0.1:%d/" port) ~headers:[] ~body:"{}"
          ~timeout_s:2.0 ~on_line:(fun line -> lines := line :: !lines))
  in
  check bool "an uncancelled response still completes" true
    (result = Ok (200, ""));
  check (list string) "response lines are preserved" [ "data: done" ] (List.rev !lines);
  Eio.Net.close listener

let test_discovery_cancellation () =
  with_isolated_xdg (fun ~dir ~config:_ ~state:_ ->
      Eio_main.run @@ fun (env : Eio_unix.Stdenv.base) ->
      Eio.Switch.run @@ fun sw ->
      let net = Eio.Stdenv.net env in
      let clock = Eio.Stdenv.clock env in
      let listener =
        Eio.Net.listen ~sw ~backlog:1 net
          (`Tcp (Eio_unix.Net.Ipaddr.of_unix Unix.inet_addr_loopback, 0))
      in
      let port =
        match Eio.Net.listening_addr listener with
        | `Tcp (_, port) -> port
        | `Unix _ -> failwith "expected a TCP listener"
      in
      let accepted, resolve_accepted = Eio.Promise.create () in
      let release, resolve_release = Eio.Promise.create () in
      Eio.Fiber.fork ~sw (fun () ->
          let client, _ = Eio.Net.accept ~sw listener in
          let request = Eio.Buf_read.of_flow client ~max_size:65536 in
          let rec read_head () =
            match Eio.Buf_read.line request with
            | "" -> ()
            | _ -> read_head ()
            | exception End_of_file -> ()
          in
          read_head ();
          Eio.Promise.resolve resolve_accepted ();
          Eio.Promise.await release;
          Eio.Net.close client);
      let cfg =
        {
          Config.env =
            [
              ( "AGENTD_PROVIDERS_OLLAMA_BASE_URL",
                Printf.sprintf "http://127.0.0.1:%d/v1" port );
            ];
        }
      in
      let cancel = Cancel.create () in
      let done_events = ref [] in
      let request : Agent.run_request =
        {
          cwd = dir;
          root = dir;
          prompt = "hello";
          selection =
            Selection.normalize
              { Selection.provider = Some "ollama"; model = None; effort = None };
          resume = false;
          inherited_session_id = None;
          on_event =
            (fun (event : Agent.event) ->
              match event with Done result -> done_events := result :: !done_events | _ -> ());
          cancel;
          remote = (fun ~path:_ ~tool:_ ~args:_ -> None);
          cluster = None;
        }
      in
      let result, resolve_result = Eio.Promise.create () in
      Eio.Fiber.fork ~sw (fun () ->
          let value = Agent.run ~env ~sw ~cfg ~tasks:(Task.create_registry ~max_running:1) request in
          Eio.Promise.resolve resolve_result value);
      Eio.Time.with_timeout_exn clock 2.0 (fun () -> Eio.Promise.await accepted);
      Cancel.cancel cancel;
      let result =
        Eio.Time.with_timeout_exn clock 2.0 (fun () -> Eio.Promise.await result)
      in
      Eio.Promise.resolve resolve_release ();
      check bool "cancelled discovery interrupts the run" true (result.Agent.outcome = `Interrupted);
      check int "cancelled discovery emits one done event" 1 (List.length !done_events);
      check bool "the done event reports interruption" true
        (match !done_events with [ done_result ] -> done_result.Agent.outcome = `Interrupted | _ -> false);
      check int "cancelled discovery creates no session" 0 (List.length (Session.list ~cwd:dir));
      Eio.Net.close listener)

let test_http_error_classification () =
  let wrapped code = Eio.Exn.create (Eio.Exn.X (Eio_unix.Unix_error (code, "read", ""))) in
  let check_exn name ~retryable ~sub exn =
    let err = Http_client.error_of_exn exn in
    check bool (name ^ " is retryable") retryable err.Wire.retryable;
    check bool (name ^ " message names " ^ sub) true
      (contains_substring ~sub err.Wire.message)
  in
  check_exn "raw EAGAIN" ~retryable:true ~sub:"EAGAIN"
    (Unix.Unix_error (Unix.EAGAIN, "read", ""));
  check_exn "wrapped EAGAIN" ~retryable:true ~sub:"EAGAIN" (wrapped Unix.EAGAIN);
  check_exn "wrapped ECONNRESET" ~retryable:true ~sub:"reset" (wrapped Unix.ECONNRESET);
  check_exn "wrapped EPIPE" ~retryable:true ~sub:"broken pipe" (wrapped Unix.EPIPE);
  check_exn "connection refused" ~retryable:true ~sub:"connection refused"
    (Eio.Net.err
       (Eio.Net.Connection_failure
          (Eio.Net.Refused (Eio_unix.Unix_error (Unix.ECONNREFUSED, "connect", "")))));
  check_exn "connection reset" ~retryable:true ~sub:"broken pipe"
    (Eio.Net.err
       (Eio.Net.Connection_reset (Eio_unix.Unix_error (Unix.EPIPE, "write", ""))));
  check_exn "temporary address lookup" ~retryable:true ~sub:"address lookup failed"
    (Eio.Net.err (Eio.Net.Address_lookup_failed Eio.Net.Getaddrinfo_error.AGAIN));
  check_exn "permanent address lookup" ~retryable:false ~sub:"address lookup failed"
    (Eio.Net.err (Eio.Net.Address_lookup_failed Eio.Net.Getaddrinfo_error.NONAME));
  check_exn "closed by peer" ~retryable:true ~sub:"connection closed by peer"
    (Failure "connection closed by peer");
  check_exn "configuration failure" ~retryable:false ~sub:"no host"
    (Failure "HTTPS URL has no host");
  check_exn "timeout" ~retryable:true ~sub:"timed out" Eio.Time.Timeout;
  check_exn "unexpected eof" ~retryable:true ~sub:"closed" End_of_file

let test_http_network_errors () =
  Eio_main.run @@ fun (env : Eio_unix.Stdenv.base) ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let loopback = Eio_unix.Net.Ipaddr.of_unix Unix.inet_addr_loopback in
  let listen () =
    let listener = Eio.Net.listen ~sw ~backlog:1 net (`Tcp (loopback, 0)) in
    let port =
      match Eio.Net.listening_addr listener with
      | `Tcp (_, port) -> port
      | `Unix _ -> failwith "expected a TCP listener"
    in
    (listener, port)
  in
  let post ~port =
    let url = Printf.sprintf "http://127.0.0.1:%d/" port in
    Eio.Time.with_timeout_exn clock 2.0 (fun () ->
        Http_client.post_stream ~env ~cancel:(Cancel.create ()) ~url ~headers:[] ~body:"{}"
          ~timeout_s:2.0 ~on_line:(fun _ -> ()))
  in
  let listener, port = listen () in
  Eio.Net.close listener;
  (match post ~port with
  | Error err ->
      check bool "a refused connection is retryable" true err.Wire.retryable;
      check bool "a refused connection is described" true
        (contains_substring ~sub:"connection refused" err.Wire.message)
  | Ok _ -> fail "a closed port must not succeed");
  let listener, port = listen () in
  Eio.Fiber.fork ~sw (fun () ->
      let client, _ = Eio.Net.accept ~sw listener in
      let request = Eio.Buf_read.of_flow client ~max_size:65536 in
      let rec read_head () =
        match Eio.Buf_read.line request with
        | "" -> ()
        | _ -> read_head ()
        | exception End_of_file -> ()
      in
      read_head ();
      Eio.Net.close client);
  (match post ~port with
  | Error err ->
      check bool "a dropped connection is retryable" true err.Wire.retryable;
      check bool "a dropped connection is described" true
        (contains_substring ~sub:"connection" err.Wire.message)
  | Ok _ -> fail "a dropped connection must not succeed");
  Eio.Net.close listener;
  let listener, port = listen () in
  Eio.Fiber.fork ~sw (fun () ->
      let client, _ = Eio.Net.accept ~sw listener in
      let request = Eio.Buf_read.of_flow client ~max_size:65536 in
      let rec read_head () =
        match Eio.Buf_read.line request with
        | "" -> ()
        | _ -> read_head ()
        | exception End_of_file -> ()
      in
      read_head ();
      Eio.Flow.copy_string
        "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nContent-Length: 100\r\nConnection: close\r\n\r\ndata: partial\n"
        client;
      Eio.Net.close client);
  (match post ~port with
  | Error err ->
      check bool "a truncated stream is retryable" true err.Wire.retryable
  | Ok _ -> fail "a truncated stream must not succeed");
  Eio.Net.close listener

let test_ids () =
  let id = Ids.uuid () in
  check int "uuid length" 36 (String.length id);
  List.iter (fun i -> check char "dash" '-' id.[i]) [ 8; 13; 18; 23 ];
  check char "version 4" '4' id.[14];
  check bool "variant" true (List.mem id.[19] [ '8'; '9'; 'a'; 'b' ]);
  String.iteri
    (fun i c ->
      if not (List.mem i [ 8; 13; 18; 23 ]) then
        check bool "hex digit" true
          (match c with '0' .. '9' | 'a' .. 'f' -> true | _ -> false))
    id;
  let ids = List.init 100 (fun _ -> Ids.uuid ()) in
  check int "uuids are distinct" 100 (List.length (List.sort_uniq compare ids))

let tests =
  [
    test_case "jsonu sanitizes invalid utf8" `Quick test_jsonu;
    test_case "uuids" `Quick test_ids;
    test_case "types json roundtrip and context" `Quick test_types_roundtrip;
    test_case "paths" `Quick test_paths;
    test_case "text helpers" `Quick test_text;
    test_case "protocol messages" `Quick test_protocol;
    test_case "request credentials" `Quick test_request_credentials;
    test_case "request no network" `Quick test_request_no_network;
    test_case "subagent request no network" `Quick test_subagent_request_no_network;
    test_case "request sandbox" `Quick test_request_sandbox;
    test_case "diff" `Quick test_diff;
    test_case "config and selection" `Quick test_config;
    test_case "selection resolution" `Quick test_selection;
    test_case "daemon registry" `Quick test_registry;
    test_case "daemon groups" `Quick test_registry_groups;
    test_case "group messages" `Quick test_group;
    test_case "subagent registry" `Quick test_subagents;
    test_case "subagent tools" `Quick test_subagent_tools;
    test_case "task waiting" `Quick test_task_waiting;
    test_case "sandbox" `Quick test_sandbox;
    test_case "session persistence" `Quick test_session;
    test_case "turn state machine" `Quick test_turn;
    test_case "tools" `Quick test_tools;
    test_case "terminal style" `Quick test_style;
    test_case "repl shell escapes" `Quick test_repl;
    test_case "record rendering" `Quick test_render;
    test_case "run journals" `Quick test_runs;
    test_case "git author env" `Quick test_git_author_env;
    test_case "git committer env" `Quick test_git_committer_env;
    test_case "task environment" `Quick test_task_environment;
    test_case "child helper" `Quick test_child_wrap;
    test_case "prompt commit guidance" `Quick test_prompt_commit_guidance;
    test_case "prompt documentation guidance" `Quick test_prompt_docs_guidance;
    test_case "provider request json" `Quick test_provider_json;
    test_case "model inference" `Quick test_model_inference;
    test_case "offline preflight resolution" `Quick test_resolve_cheap;
    test_case "cooperative cancellation" `Quick test_cancel;
    test_case "protocol send cancellation" `Quick test_protocol_send_cancellation;
    test_case "HTTP transport error classification" `Quick test_http_error_classification;
    test_case "HTTP network errors" `Quick test_http_network_errors;
    test_case "HTTP cancellation" `Quick test_http_cancellation;
    test_case "discovery cancellation" `Quick test_discovery_cancellation;
  ]

let () =
  Child.handle_helper_mode ();
  without_git_identity ();
  Random.self_init ();
  Alcotest.run "agentd" [ ("unit", tests) ]
