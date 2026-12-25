(* SPDX-License-Identifier: AGPL-3.0-or-later *)

open Agentd_lib
open Agentd_client
open Cmdliner

let make_opts verbose new_daemon resume provider model effort =
  Client_options.make_opts false verbose new_daemon resume provider model effort []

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

let () = exit (Client_options.eval cmd)
