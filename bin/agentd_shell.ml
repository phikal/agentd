(* SPDX-License-Identifier: AGPL-3.0-or-later *)

open Agentd_lib
open Agentd_client
open Cmdliner

let make_opts verbose new_daemon resume provider model effort =
  Client_options.make_opts false verbose new_daemon resume provider model effort []

(* rlwrap gives the plain line reader arrow-key editing and a persistent history. The child
   sees [rlwrap_marker] and keeps its plain reader instead of wrapping itself again. *)
let rlwrap_marker = "AGENTD_SHELL_RLWRAP"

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

let reexec_under_rlwrap () =
  if
    Sys.getenv_opt rlwrap_marker = None && rlwrap_terminal_ok ()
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

let cmd =
  let info =
    Cmd.info "agentd-shell" ~version:Version.version
      ~doc:"run the interactive line-oriented read-eval-print loop"
      ~man:
        [
          `S Manpage.s_description;
          `P
            "Reads complete lines as prompts or !/!! shell escapes. Input is processed line \
             by line when standard input is not a terminal. The session can be resumed with \
             --resume=ID or --resume=latest.";
          `S Manpage.s_see_also;
          `P "agentd-do(1), agentd-todo(1), agentctl(1), agentd(1)";
        ]
  in
  let opts_term =
    Term.(
      const make_opts $ Client_options.verbose_term $ Client_options.new_term
      $ Client_options.resume_term $ Client_options.provider_term
      $ Client_options.model_term $ Client_options.effort_term)
  in
  let term =
    Term.(
      const
        (fun opts ->
          Client_options.protect (fun () -> Client_ui.shell_main opts))
      $ opts_term)
  in
  Cmd.v info term

let () =
  Child.handle_helper_mode ();
  reexec_under_rlwrap ();
  exit (Client_options.eval cmd)
