(* SPDX-License-Identifier: AGPL-3.0-or-later *)

open Agentd_lib
open Cmdliner

let provider_term =
  let doc =
    "Select the provider for runs this daemon serves, overriding AGENTD_PROVIDER and the \
     configuration script."
  in
  Arg.(value & opt (some string) None & info [ "p"; "provider" ] ~docv:"NAME" ~doc)

let model_term =
  let doc =
    "Select the model for runs this daemon serves, overriding AGENTD_MODEL. Use 'auto' to infer \
     one from the provider's /models listing."
  in
  Arg.(value & opt (some string) None & info [ "m"; "model" ] ~docv:"ID" ~doc)

let effort_term =
  let doc =
    "Select reasoning effort for runs this daemon serves, overriding AGENTD_EFFORT."
  in
  Arg.(value & opt (some string) None & info [ "e"; "effort" ] ~docv:"LEVEL" ~doc)

let no_sandbox_term =
  let doc =
    "Disable the filesystem sandbox for runs this daemon serves, overriding AGENTD_SANDBOX and \
     the configuration script."
  in
  Arg.(value & flag & info [ "no-sandbox" ] ~doc)

let no_network_term =
  let doc =
    "Deny shell commands and background tasks network access for runs this daemon serves, \
     overriding AGENTD_NO_NETWORK and the configuration script."
  in
  Arg.(value & flag & info [ "no-network" ] ~doc)

let no_compact_term =
  let doc =
    "Disable automatic compaction for runs this daemon serves, overriding AGENTD_COMPACT_AUTO \
     and the configuration script."
  in
  Arg.(value & flag & info [ "no-compact" ] ~doc)

let root_term =
  let doc =
    "Directory this daemon inhabits, including subdirectories without a daemon of their own. \
     Defaults to the current working directory."
  in
  Arg.(value & pos 0 string "" & info [] ~docv:"DIRECTORY" ~doc)

let fail error_fd message =
  let message = "agentd: " ^ message ^ "\n" in
  let rec write offset =
    if offset < String.length message then
      let written = Unix.write_substring error_fd message offset (String.length message - offset) in
      write (offset + written)
  in
  (try write 0 with Unix.Unix_error _ -> ());
  Unix._exit 1

let without_daemonize =
  Array.of_list
    (List.filter_map
       (fun entry ->
         match String.index_opt entry '=' with
         | Some i when String.sub entry 0 i = "AGENTD_DAEMONIZE" -> None
         | _ -> Some entry)
       (Array.to_list (Unix.environment ())))

let daemonize () =
  (* Keep a separate descriptor for startup errors while stderr is redirected. *)
  let error_fd = Unix.dup ~cloexec:false Unix.stderr in
  let pid = Unix.fork () in
  if pid <> 0 then begin
    Unix.close error_fd;
    Unix._exit 0
  end;
  try
    ignore (Unix.setsid ());
    let null_fd = Unix.openfile "/dev/null" [ Unix.O_RDWR ] 0 in
    Unix.dup2 null_fd Unix.stdin;
    Unix.dup2 null_fd Unix.stdout;
    Unix.dup2 null_fd Unix.stderr;
    Unix.close null_fd;
    (* The client waits for EOF. Keep the error descriptor open until this exec succeeds. *)
    Unix.set_close_on_exec error_fd;
    Unix.execve (Paths.canonical Sys.executable_name) Sys.argv without_daemonize
  with Unix.Unix_error (error, operation, path) ->
    fail error_fd (Printf.sprintf "%s %s: %s" operation path (Unix.error_message error))

let run provider model effort no_sandbox no_network no_compact root =
  if Sys.getenv_opt "AGENTD_DAEMONIZE" = Some "1" then daemonize ();
  let root = if root = "" then Sys.getcwd () else root in
  let selection = Selection.normalize { Selection.provider; model; effort } in
  let sandbox = if no_sandbox then Some "off" else None in
  Mirage_crypto_rng_unix.use_default ();
  Eio_main.run @@ fun env ->
  match Daemon.run ~env ~root ~selection ?sandbox ~no_network ~no_compact () with
  | Ok () -> 0
  | Error message ->
      prerr_endline ("agentd: " ^ message);
      1

let cmd =
  let doc = "line-oriented multi-agent coding assistant server" in
  let info =
    Cmd.info "agentd" ~version:Version.version ~doc
      ~man:
        [
          `S Manpage.s_see_also;
          `P "agentctl(1)";
          `P "The project's website is at https://phikal.github.io/agentd/.";
        ]
  in
  Cmd.v info
    Term.(
      const run $ provider_term $ model_term $ effort_term $ no_sandbox_term $ no_network_term
      $ no_compact_term $ root_term)

(* Whether the command line asks for help with -h or --help, before any "--". *)
let wants_help argv =
  let rec scan i =
    i < Array.length argv
    && match argv.(i) with
       | "--" -> false
       | "-h" | "--help" -> true
       | _ -> scan (i + 1)
  in
  scan 1

let () =
  Child.handle_helper_mode ();
  (* '-h' and '--help' show the manual page that 'man agentd' shows, rather than the generated
     summary, which stays the fallback when no man renderer is installed. *)
  if wants_help Sys.argv && Man_page.show "agentd" then exit 0;
  exit (Cmd.eval' cmd)
