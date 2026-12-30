(* SPDX-License-Identifier: AGPL-3.0-or-later *)

open Agentd_lib
open Cmdliner

(* Agentctl is the single user interface: it runs prompts one-shot ('do'), continues the
   newest session ('continue'), starts the interactive REPL ('shell'), and administers daemons,
   sessions, and runs. Invoking it through a symlink under another name suggests a provider or
   model for a new session. *)

let subcommands =
  [
    ("do", "run one prompt to completion and exit");
    ("continue", "resume the most recent session for this directory");
    ("shell", "run the interactive line-oriented read-eval-print loop ('repl' is an alias)");
    ("attach", "follow a run already executing in the daemon");
    ("sessions", "list recorded sessions for a directory");
    ("list", "list running daemons");
    ("status", "show the daemon inhabiting a directory");
    ("queue", "list the runs a daemon knows about");
    ("providers", "list configured providers");
    ("models", "list a provider's available models");
    ("stop", "gracefully stop a daemon and its sub-daemons");
    ("kill", "forcefully stop a daemon and its sub-daemons");
    ("help", "show help for agentctl or one subcommand");
    ("version", "print the version");
  ]

(* Subcommand aliases, accepted anywhere the canonical name is. *)
let command_aliases = [ ("repl", "shell") ]

let canonical_command name =
  match List.assoc_opt name command_aliases with Some name -> name | None -> name

let allowed_options = function
  | "do" ->
      [ "json"; "verbose"; "new"; "no-sandbox"; "no-compact"; "resume"; "provider"; "model";
        "effort" ]
  | "continue" ->
      [ "json"; "verbose"; "new"; "no-sandbox"; "no-compact"; "provider"; "model"; "effort" ]
  | "shell" ->
      [ "verbose"; "new"; "in-process"; "no-sandbox"; "no-compact"; "resume"; "provider";
        "model"; "effort" ]
  | "attach" -> [ "json"; "verbose" ]
  | "sessions" | "list" | "status" | "queue" | "providers" | "models" | "stop" | "kill" ->
      [ "json" ]
  | "help" | "version" -> []
  | _ -> []

let supplied_options (opts : Client_ui.opts) =
  List.filter_map
    (fun (name, given) -> if given then Some name else None)
    [
      ("--json", opts.json);
      ("--verbose", opts.verbose);
      ("--new", opts.new_daemon);
      ("--in-process", opts.in_process);
      ("--no-sandbox", opts.no_sandbox);
      ("--no-compact", opts.no_compact);
      ("--resume", opts.resume <> None);
      ("--provider", opts.provider <> None);
      ("--model", opts.model <> None);
      ("--effort", opts.effort <> None);
    ]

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
  "Write JSON output: with 'do', 'continue', and 'attach', a JSONL stream of conversation and \
   result records; with the inspection subcommands, one JSON object per line."

let verbose_doc =
  "Show the provider and model on separate lines, along with other diagnostics, on standard error."

let new_doc =
  "Start a sub-agent in the current directory instead of using the closest inhabiting daemon."

let in_process_doc =
  "With 'shell', run the daemon in the shell process instead of spawning a separate one, so it \
   exits when the shell does."

let no_sandbox_doc =
  "Disable the filesystem sandbox for the runs this client starts, without changing the \
   configuration of the daemon serving other clients."

let no_compact_doc =
  "Disable automatic compaction for the runs this client starts, without changing the \
   configuration of the daemon serving other clients."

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
let in_process_term = Arg.(value & flag & info [ "in-process" ] ~doc:in_process_doc)
let no_sandbox_term = Arg.(value & flag & info [ "no-sandbox" ] ~doc:no_sandbox_doc)
let no_compact_term = Arg.(value & flag & info [ "no-compact" ] ~doc:no_compact_doc)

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
    value & opt (some string) None & info [ "e"; "effort" ] ~docv:"LEVEL" ~doc:effort_doc)

(* ---- Invocation name and argv rewriting ---- *)

let value_options = [ "-r"; "--resume"; "-p"; "--provider"; "-m"; "--model"; "-e"; "--effort" ]

(* Return the requested subcommand, if the first positional argument names one, and whether
   help or version output was requested. Options that take a separate value are skipped
   together with that value. *)
let scan_argv argv =
  let n = Array.length argv in
  let rec go i subcommand wants_help =
    if i >= n || argv.(i) = "--" then (subcommand, wants_help)
    else
      match argv.(i) with
      | "-h" | "--help" -> go (i + 1) subcommand true
      | arg when List.mem arg value_options -> go (i + 2) subcommand wants_help
      | arg when String.length arg > 0 && arg.[0] = '-' -> go (i + 1) subcommand wants_help
      | arg ->
          let subcommand =
            match subcommand with Some _ -> subcommand | None -> Some arg
          in
          go (i + 1) subcommand wants_help
  in
  let subcommand, wants_help = go 1 None false in
  (Option.map canonical_command subcommand, wants_help)

(* Rewrite -h to --help. When it follows a subcommand, show that subcommand's short help. *)
let argv_with_short_help argv =
  let subcommand, wants_help = scan_argv argv in
  let translate () =
    let rec rewrite i acc =
      if i >= Array.length argv then Array.of_list (List.rev acc)
      else if argv.(i) = "--" then
        Array.of_list
          (List.rev_append acc (Array.to_list (Array.sub argv i (Array.length argv - i))))
      else
        let arg = if argv.(i) = "-h" then "--help" else argv.(i) in
        rewrite (i + 1) (arg :: acc)
    in
    rewrite 0 []
  in
  match (subcommand, wants_help) with
  | Some name, true when List.mem_assoc name subcommands && name <> "help" ->
      [| argv.(0); "help"; name |]
  | _ -> translate ()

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

let print_command_help command =
  let description =
    match List.assoc_opt command subcommands with Some description -> description | None -> ""
  in
  Client_ui.print_plain_line (Printf.sprintf "agentctl %s - %s" command description);
  Client_ui.print_plain_line "";
  let synopsis =
    match command with
    | "do" -> "agentctl do [OPTIONS] [PROMPT...]"
    | "continue" -> "agentctl continue [OPTIONS] [PROMPT...]"
    | "shell" -> "agentctl shell [OPTIONS]"
    | "attach" -> "agentctl attach [OPTIONS] [ID]"
    | "queue" -> "agentctl queue [OPTIONS] [DIR]"
    | "sessions" | "status" | "stop" | "kill" ->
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
      ("new", "--new", new_doc);
      ("in-process", "--in-process", in_process_doc);
      ("no-sandbox", "--no-sandbox", no_sandbox_doc);
      ("no-compact", "--no-compact", no_compact_doc);
      ("resume", "-r, --resume=ID", resume_doc);
      ("provider", "-p, --provider=NAME", provider_doc);
      ("model", "-m, --model=ID", model_doc);
      ("effort", "-e, --effort=LEVEL", effort_doc);
    ]
  in
  let applicable =
    List.filter (fun (key, _, _) -> List.mem key (allowed_options command)) option_docs
  in
  if applicable <> [] then begin
    Client_ui.print_plain_line "";
    Client_ui.print_plain_line "Options:";
    List.iter
      (fun (_, label, doc) ->
        Client_ui.print_plain_line (Printf.sprintf "  %-22s %s" label doc))
      applicable
  end

let unknown_command name =
  prerr_endline
    (Printf.sprintf "agentctl: unknown command: %s (try 'agentctl --help')" name)

let print_top_help = ref (fun () -> ())

let help_command rest =
  match rest with
  | [] ->
      !print_top_help ();
      0
  | [ name ] when List.mem_assoc (canonical_command name) subcommands ->
      print_command_help (canonical_command name);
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

let run (opts : Client_ui.opts) =
  match opts.prompt_args with
  | [] ->
      !print_top_help ();
      0
  | subcommand :: rest ->
      let subcommand = canonical_command subcommand in
      if not (List.mem_assoc subcommand subcommands) then begin
        unknown_command subcommand;
        2
      end
      else
        match validate_options ~command:subcommand ~opts with
        | Error code -> code
        | Ok () -> (
            match subcommand with
            | "do" -> Client_ui.do_main opts rest
            | "continue" -> Client_ui.do_main { opts with resume = Some "latest" } rest
            | "shell" when rest = [] -> Client_ui.shell_main opts
            | "shell" ->
                prerr_endline "agentctl: shell takes no arguments";
                2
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

(* rlwrap gives the plain line reader arrow-key editing and a persistent history. The child
   sees [rlwrap_marker] and keeps its plain reader instead of wrapping itself again. *)
let rlwrap_marker = "AGENTD_SHELL_RLWRAP"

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

let wants_shell () =
  match fst (scan_argv Sys.argv) with Some "shell" -> true | _ -> false

let reexec_under_rlwrap () =
  if
    wants_shell () && Sys.getenv_opt rlwrap_marker = None && rlwrap_terminal_ok ()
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

let make_opts json verbose new_daemon in_process no_sandbox no_compact resume provider model effort
    prompt_args =
  Client_ui.
    {
      json;
      verbose;
      new_daemon;
      in_process;
      no_sandbox;
      no_compact;
      resume;
      provider;
      model;
      effort;
      prompt_args;
    }

let prompt_args_term =
  let doc =
    "A subcommand (do, shell, continue, attach, sessions, list, status, queue, providers, \
     models, stop, kill, help, or version; 'repl' is an alias for 'shell') followed by its \
     arguments. 'do' and 'continue' take \
     the prompt text as their arguments (or on standard input); with no subcommand, agentctl \
     prints help."
  in
  Arg.(value & pos_all string [] & info [] ~docv:"COMMAND" ~doc)

let cmd =
  let info =
    Cmd.info "agentctl" ~version:Version.version
      ~doc:"administer agentd daemons, sessions, and runs, and run prompts"
      ~man:
        [
          `S Manpage.s_description;
          `P
            "Runs prompts (one-shot with 'do', continuing the newest session with 'continue', \
             and interactively with 'shell') and administers the closest agentd daemon. \
             'agentctl attach [ID]' follows a run, 'agentctl sessions [DIR]' lists sessions, \
             and 'agentctl list' / 'status [DIR]' / 'queue [DIR]' inspect daemons and runs. \
             'agentctl providers' and 'models' inspect configuration. 'agentctl stop' and \
             'kill' shut down a daemon tree.";
          `S Manpage.s_see_also;
          `P "agentd(1)";
        ]
  in
  let opts_term =
    Term.(
      const make_opts $ json_term $ verbose_term $ new_term $ in_process_term
      $ no_sandbox_term $ no_compact_term $ resume_term $ provider_term $ model_term $ effort_term
      $ prompt_args_term)
  in
  let protect f = try f () with Sys_error message when message = "Broken pipe" -> 0 in
  let term = Term.(const (fun opts -> protect (fun () -> run opts)) $ opts_term) in
  Cmd.v info term

(* The manual page that 'man agentctl' shows replaces the generated top-level summary; the
   summary remains the fallback when no man renderer is installed. *)
let () =
  print_top_help :=
    fun () ->
      if not (Man_page.show "agentctl") then
        ignore (Cmd.eval' ~argv:[| "agentctl"; "--help" |] cmd)

let () =
  Child.handle_helper_mode ();
  reexec_under_rlwrap ();
  (* Without a subcommand there is no short help, so '-h' and '--help' show the manual. *)
  (match scan_argv Sys.argv with
  | None, true ->
      !print_top_help ();
      exit 0
  | _ -> ());
  let code = Cmd.eval' ~argv:(argv_with_short_help Sys.argv) cmd in
  exit (if code = Cmd.Exit.cli_error then 2 else code)
