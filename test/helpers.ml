(* SPDX-License-Identifier: AGPL-3.0-or-later *)

open Agentd_lib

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

let index_substring ~sub s =
  let n = String.length sub in
  let m = String.length s in
  let rec go i = if i + n > m then None else if String.sub s i n = sub then Some i else go (i + 1) in
  go 0

let with_env_var name value f =
  let previous = Sys.getenv_opt name in
  Unix.putenv name value;
  Fun.protect
    ~finally:(fun () ->
      Unix.putenv name (Option.value previous ~default:""))
    f

(* An enclosing sandbox hands the process it runs a Git identity through the environment:
   agentd exports GIT_COMMITTER_NAME and GIT_COMMITTER_EMAIL for confined commands and the
   task environment adds GIT_AUTHOR_NAME and GIT_AUTHOR_EMAIL for the model. Git prefers those
   over the repository's configuration, so a test that checks which identity Git resolves for
   a repository would see the enclosing identity instead. OCaml cannot unset a variable, so
   the test executables re-execute themselves once with the identity variables filtered out. *)
let without_git_identity () =
  let identity_vars =
    [
      "EMAIL";
      "GIT_AUTHOR_NAME";
      "GIT_AUTHOR_EMAIL";
      "GIT_COMMITTER_NAME";
      "GIT_COMMITTER_EMAIL";
    ]
  in
  let name_of entry =
    match String.index_opt entry '=' with
    | Some at -> String.sub entry 0 at
    | None -> entry
  in
  let env = Unix.environment () in
  let kept =
    Array.to_list env
    |> List.filter (fun entry -> not (List.mem (name_of entry) identity_vars))
  in
  if List.length kept <> Array.length env then
    Unix.execve Sys.executable_name Sys.argv (Array.of_list kept)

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
      (match Sys.getenv_opt "AGENTD_TEST_BIN" with
      | Some d -> Some (Filename.concat d "agentctl.exe")
      | None -> None);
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
  | None -> failwith "agentctl.exe not found for integration tests"
  | Some agentctl ->
      let dir = Filename.dirname agentctl in
      let agentd = Filename.concat dir "agentd.exe" in
      if Sys.file_exists agentd then (agentctl, agentd)
      else failwith ("agentd.exe not found next to " ^ agentctl)

type proc_result = { status : Unix.process_status; stdout : string; stderr : string }

let env_array pairs =
  Array.of_list (List.map (fun (k, v) -> k ^ "=" ^ v) pairs)

let spawn_proc ?(new_session = false) ?(stdin_path = "/dev/null") ?(closed_stdout = false) ~prog
    ~args ~env ~cwd ~out_path ~err_path () =
  let devnull = Unix.openfile stdin_path [ Unix.O_RDONLY ] 0 in
  let out_fd = Unix.openfile out_path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o600 in
  let err_fd = Unix.openfile err_path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o600 in
  (* A pipe whose read end is already closed gives the child [EPIPE] on its first write to
     standard output, the same failure a consumer exiting early causes. *)
  let closed = if closed_stdout then Some (Unix.pipe ()) else None in
  let pid = Unix.fork () in
  if pid = 0 then begin
    (try Unix.chdir cwd with Unix.Unix_error _ -> exit 127);
    if new_session then (try ignore (Unix.setsid ()) with Unix.Unix_error _ -> ());
    Unix.dup2 devnull Unix.stdin;
    (match closed with
    | Some (r, w) ->
        Unix.close r;
        Unix.dup2 w Unix.stdout;
        Unix.close w
    | None -> Unix.dup2 out_fd Unix.stdout);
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
    Option.iter (fun (r, w) -> Unix.close r; Unix.close w) closed;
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

let run_proc ?(timeout = 30.) ?stdin_path ?(closed_stdout = false) ~prog ~args ~env ~cwd () =
  let io_dir = temp_dir "agentd-proc" in
  let out_path = Filename.concat io_dir "stdout" in
  let err_path = Filename.concat io_dir "stderr" in
  let pid = spawn_proc ?stdin_path ~closed_stdout ~prog ~args ~env ~cwd ~out_path ~err_path () in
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
