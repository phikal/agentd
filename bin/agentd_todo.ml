(* SPDX-License-Identifier: AGPL-3.0-or-later *)

open Agentd_lib
open Agentd_client
open Cmdliner

let make_opts json verbose new_daemon provider model effort =
  Client_options.make_opts json verbose new_daemon None provider model effort []

let cmd =
  let info =
    Cmd.info "agentd-todo" ~version:Version.version
      ~doc:"process TODO notes and watch for changes"
      ~man:
        [
          `S Manpage.s_description;
          `P
            "Scans TODO files and comments under the current directory, submits new or \
             changed notes in one session, and waits for file changes while idle. Use only \
             in trusted trees: the agent can edit files, run commands, and commit changes.";
          `S Manpage.s_see_also;
          `P "agentd-do(1), agentd-shell(1), agentctl(1), agentd(1)";
        ]
  in
  let opts_term =
    Term.(
      const make_opts $ Client_options.json_term $ Client_options.verbose_term
      $ Client_options.new_term $ Client_options.provider_term
      $ Client_options.model_term $ Client_options.effort_term)
  in
  let term =
    Term.(
      const
        (fun opts ->
          Client_options.protect (fun () ->
              Client_ui.do_main ~todo:true ~continue:false opts []))
      $ opts_term)
  in
  Cmd.v info term

let () = exit (Client_options.eval cmd)
