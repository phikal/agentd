(* SPDX-License-Identifier: AGPL-3.0-or-later *)

open Agentd_lib
open Agentd_client
open Cmdliner

(* Agentctl is deliberately limited to inspecting and administering existing state. Prompting
   lives in agentd-do, agentd-shell, and agentd-todo. *)

let subcommands =
  [
    ("attach", "follow a run already executing in the daemon");
    ("sessions", "list recorded sessions for a directory");
    ("list", "list running daemons");
    ("status", "show the daemon owning a directory");
    ("queue", "list the runs a daemon knows about");
    ("providers", "list configured providers");
    ("models", "list a provider's available models");
    ("stop", "gracefully stop a daemon and its sub-daemons");
    ("kill", "forcefully stop a daemon and its sub-daemons");
    ("help", "show help for agentctl or one subcommand");
    ("version", "print the version");
  ]

let allowed_options = function
  | "attach" -> [ "json"; "verbose" ]
  | "sessions" | "list" | "status" | "queue" | "providers" | "models" | "stop" | "kill" -> [ "json" ]
  | "help" | "version" -> []
  | _ -> []

let supplied_options (opts : Client_ui.opts) =
  List.filter_map
    (fun (name, given) -> if given then Some name else None)
    [ ("--json", opts.json); ("--verbose", opts.verbose) ]

let validate_options ~command ~(opts : Client_ui.opts) =
  let rejected =
    supplied_options opts
    |> List.filter (fun name ->
           let bare = String.sub name 2 (String.length name - 2) in
           not (List.mem bare (allowed_options command)))
  in
  match rejected with
  | [] -> Ok ()
  | [ one ] ->
      prerr_endline
        (Printf.sprintf "agentctl: %s is not valid with 'agentctl %s'" one command);
      Error 2
  | many ->
      prerr_endline
        (Printf.sprintf "agentctl: %s are not valid with 'agentctl %s'"
           (String.concat ", " many) command);
      Error 2

let json_doc =
  "With 'attach', write a JSONL stream of conversation and result records; with 'sessions', \
   'list', 'status', 'queue', 'providers', 'models', 'stop', and 'kill', write one JSON object per line."

let verbose_doc =
  "Show the provider and model on separate lines, along with other diagnostics, on standard error."

let json_term = Arg.(value & flag & info [ "json" ] ~doc:json_doc)
let verbose_term = Arg.(value & flag & info [ "v"; "verbose" ] ~doc:verbose_doc)

let print_command_help command =
  let description =
    match List.assoc_opt command subcommands with Some description -> description | None -> ""
  in
  Client_ui.print_plain_line (Printf.sprintf "agentctl %s - %s" command description);
  Client_ui.print_plain_line "";
  let synopsis =
    match command with
    | "attach" -> "agentctl attach [OPTIONS] [ID]"
    | "sessions" | "status" | "queue" | "stop" | "kill" ->
        Printf.sprintf "agentctl %s [OPTIONS] [DIR]" command
    | "providers" -> "agentctl providers [OPTIONS]"
    | "models" -> "agentctl models [OPTIONS] [PROVIDER]"
    | "list" -> "agentctl list [OPTIONS]"
    | "help" -> "agentctl help [COMMAND]"
    | "version" -> "agentctl version"
    | _ -> Printf.sprintf "agentctl %s" command
  in
  Client_ui.print_plain_line ("Usage: " ^ synopsis);
  let option_docs =
    [
      ("json", "--json", json_doc);
      ("verbose", "-v, --verbose", verbose_doc);
    ]
  in
  let applicable =
    List.filter
      (fun (key, _, _) -> List.mem key (allowed_options command))
      option_docs
  in
  if applicable <> [] then begin
    Client_ui.print_plain_line "";
    Client_ui.print_plain_line "Options:";
    List.iter
      (fun (_, label, doc) ->
        Client_ui.print_plain_line (Printf.sprintf "  %-22s %s" label doc))
      applicable
  end

let replacement_command = function
  | "shell" -> Some "agentd-shell"
  | "do" -> Some "agentd-do"
  | "todo" -> Some "agentd-todo"
  | "continue" -> Some "agentd-do --resume=latest"
  | _ -> None

let unknown_command name =
  match replacement_command name with
  | Some replacement ->
      prerr_endline
        (Printf.sprintf "agentctl: %s moved to %s; agentctl is for administration only"
           name replacement)
  | None ->
      prerr_endline
        (Printf.sprintf "agentctl: unknown command: %s (try 'agentctl --help')" name)

let print_top_help = ref (fun () -> ())

let help_command rest =
  match rest with
  | [] ->
      !print_top_help ();
      0
  | [ name ] when List.mem_assoc name subcommands ->
      print_command_help name;
      0
  | [ name ] ->
      unknown_command name;
      2
  | _ ->
      prerr_endline "usage: agentctl help [COMMAND]";
      2

let version_command rest =
  match rest with
  | [] ->
      Client_ui.print_plain_line Version.version;
      0
  | _ ->
      prerr_endline "usage: agentctl version";
      2

(* Rewrite -h to --help. When it follows a subcommand, show that subcommand's short help. *)
let argv_with_short_help argv =
  let n = Array.length argv in
  let rec scan i subcommand help_requested =
    if i >= n || argv.(i) = "--" then (subcommand, help_requested)
    else if argv.(i) = "-h" || argv.(i) = "--help" then
      scan (i + 1) subcommand true
    else if argv.(i) = "--version" then scan (i + 1) subcommand help_requested
    else if String.length argv.(i) > 0 && argv.(i).[0] = '-' then
      scan (i + 1) subcommand help_requested
    else
      let subcommand =
        match subcommand with Some _ -> subcommand | None -> Some argv.(i)
      in
      scan (i + 1) subcommand help_requested
  in
  let subcommand, help_requested = scan 1 None false in
  match (subcommand, help_requested) with
  | Some name, true when List.mem_assoc name subcommands && name <> "help" ->
      [| argv.(0); "help"; name |]
  | _ -> Client_options.argv_with_short_help argv

let run (opts : Client_ui.opts) =
  match opts.prompt_args with
  | [] ->
      !print_top_help ();
      0
  | subcommand :: rest ->
      if not (List.mem_assoc subcommand subcommands) then begin
        unknown_command subcommand;
        2
      end
      else
        match validate_options ~command:subcommand ~opts with
        | Error code -> code
        | Ok () -> (
            match subcommand with
            | "attach" -> Client_ui.attach_main opts rest
            | "sessions" -> Client_ui.sessions_command ~opts rest
            | "list" -> Client_ui.list_command ~opts rest
            | "status" -> Client_ui.status_command ~opts rest
            | "queue" -> Client_ui.runs_command ~opts rest
            | "providers" -> Client_ui.providers_command ~opts rest
            | "models" -> Client_ui.models_command ~opts rest
            | "stop" -> Client_ui.tree_stop_command ~opts ~action:"stop" rest
            | "kill" -> Client_ui.tree_stop_command ~opts ~action:"kill" rest
            | "help" -> help_command rest
            | "version" -> version_command rest
            | other ->
                unknown_command other;
                2)

let make_opts json verbose prompt_args =
  Client_options.make_opts json verbose false None None None None prompt_args

let prompt_args_term =
  let doc =
    "An administration command (attach, sessions, list, status, queue, providers, models, stop, \
     kill, help, or version) followed by its arguments. Prompting is provided by agentd-do, agentd-shell, and \
     agentd-todo."
  in
  Arg.(value & pos_all string [] & info [] ~docv:"COMMAND" ~doc)

let cmd =
  let info =
    Cmd.info "agentctl" ~version:Version.version ~doc:"administer agentd daemons, sessions, and runs"
      ~man:
        [
          `S Manpage.s_description;
          `P
            "Inspects and controls the closest agentd daemon and its recorded state. 'agentctl \
             attach [ID]' follows a run, 'agentctl sessions [DIR]' lists sessions, and 'agentctl \
             list' / 'status [DIR]' / 'queue [DIR]' inspect daemons and runs. 'agentctl stop' and \
             'kill' shut down a daemon tree. Use agentd-do, agentd-shell, or agentd-todo to submit \
             work.";
          `S Manpage.s_see_also;
          `P "agentd-do(1), agentd-shell(1), agentd-todo(1), agentd(1)";
        ]
  in
  let opts_term =
    Term.(const make_opts $ json_term $ verbose_term $ prompt_args_term)
  in
  let term =
    Term.(const (fun opts -> Client_options.protect (fun () -> run opts)) $ opts_term)
  in
  Cmd.v info term

let () = print_top_help := (fun () -> ignore (Cmd.eval' ~argv:[| "agentctl"; "--help" |] cmd))

let () =
  let code = Cmd.eval' ~argv:(argv_with_short_help Sys.argv) cmd in
  exit (if code = Cmd.Exit.cli_error then 2 else code)
