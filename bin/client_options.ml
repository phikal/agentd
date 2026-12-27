(* SPDX-License-Identifier: AGPL-3.0-or-later *)

open Cmdliner

let json_doc =
  "Write a JSONL stream of conversation and result records instead of plain text."

let verbose_doc =
  "Show the provider and model on separate lines, along with other diagnostics, on standard error."

let new_doc =
  "Start a sub-agent in the current directory instead of using the closest inhabiting daemon."

let resume_doc =
  "Resume a session by ID or unique prefix, or 'latest' for the most recent session. Use \
   'agentctl sessions' to list recorded sessions."

let provider_doc = "Select the provider for this run."

let model_doc =
  "Select the model (default: AGENTD_MODEL). Use 'auto' to infer one from the provider's \
   /models listing."

let effort_doc = "Select reasoning effort for this run."

let json_term = Arg.(value & flag & info [ "json" ] ~doc:json_doc)
let verbose_term = Arg.(value & flag & info [ "v"; "verbose" ] ~doc:verbose_doc)
let new_term = Arg.(value & flag & info [ "new" ] ~doc:new_doc)

let resume_term =
  Arg.(
    value & opt (some string) None & info [ "r"; "resume" ] ~docv:"ID" ~doc:resume_doc)

let provider_term =
  Arg.(
    value & opt (some string) None
    & info [ "p"; "provider" ] ~docv:"NAME" ~doc:provider_doc)

let model_term =
  Arg.(value & opt (some string) None & info [ "m"; "model" ] ~docv:"ID" ~doc:model_doc)

let effort_term =
  Arg.(
    value & opt (some string) None
    & info [ "e"; "effort" ] ~docv:"LEVEL" ~doc:effort_doc)

let make_opts json verbose new_daemon resume provider model effort prompt_args =
  {
    Client_ui.json = json;
    verbose;
    new_daemon;
    resume;
    provider;
    model;
    effort;
    prompt_args;
  }

let opts_term prompt_args_term =
  Term.(
    const make_opts $ json_term $ verbose_term $ new_term $ resume_term $ provider_term
    $ model_term $ effort_term $ prompt_args_term)

let protect f = try f () with Sys_error message when message = "Broken pipe" -> 0

(* Cmdliner provides --help; accept -h too, except after -- where it is prompt text. *)
let argv_with_short_help argv =
  let rec rewrite i acc =
    if i >= Array.length argv then Array.of_list (List.rev acc)
    else if argv.(i) = "--" then
      Array.of_list (List.rev_append acc (Array.to_list (Array.sub argv i (Array.length argv - i))))
    else
      let arg = if argv.(i) = "-h" then "--help" else argv.(i) in
      rewrite (i + 1) (arg :: acc)
  in
  rewrite 0 []

let eval cmd =
  Agentd_lib.Child.handle_helper_mode ();
  let code = Cmd.eval' ~argv:(argv_with_short_help Sys.argv) cmd in
  (* Command-line usage errors are documented to exit 2, not cmdliner's internal status. *)
  if code = Cmd.Exit.cli_error then 2 else code
