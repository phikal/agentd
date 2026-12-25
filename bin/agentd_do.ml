(* SPDX-License-Identifier: AGPL-3.0-or-later *)

open Agentd_lib
open Agentd_client
open Cmdliner

let prompt_args_term =
  let doc =
    "Prompt text. Piped or redirected standard input is appended as context; with no \
     arguments, standard input becomes the prompt. With neither, resume the newest session \
     when one exists. Use -- before a prompt beginning with a dash."
  in
  Arg.(value & pos_all string [] & info [] ~docv:"PROMPT" ~doc)

let cmd =
  let info =
    Cmd.info "agentd-do" ~version:Version.version
      ~doc:"run one prompt to completion and exit"
      ~man:
        [
          `S Manpage.s_description;
          `P
            "Talks to the closest agentd daemon owning the current directory, starting one \
             when needed. --new instead starts a sub-agent rooted at the current directory. \
             Use --resume=latest to continue the newest session, and agentctl attach ID to \
             replay a run.";
          `S Manpage.s_see_also;
          `P "agentd-shell(1), agentd-todo(1), agentctl(1), agentd(1)";
        ]
  in
  let term =
    Term.(
      const
        (fun opts ->
          Client_options.protect (fun () ->
              Client_ui.do_main ~todo:false ~continue:false opts opts.Client_ui.prompt_args))
      $ Client_options.opts_term prompt_args_term)
  in
  Cmd.v info term

let () = exit (Client_options.eval cmd)
