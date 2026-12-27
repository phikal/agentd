(* SPDX-License-Identifier: AGPL-3.0-or-later *)

open Agentd_lib
open Cmdliner

let () = Child.handle_helper_mode ()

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

let run root =
  if Sys.getenv_opt "AGENTD_DAEMONIZE" = Some "1" then daemonize ();
  let root = if root = "" then Sys.getcwd () else root in
  Mirage_crypto_rng_unix.use_default ();
  Eio_main.run @@ fun env ->
  match Daemon.run ~env ~root with
  | Ok () -> 0
  | Error message ->
      prerr_endline ("agentd: " ^ message);
      1

let cmd =
  let doc = "line-oriented multi-agent coding assistant server" in
  let info = Cmd.info "agentd" ~version:Version.version ~doc in
  Cmd.v info Term.(const run $ root_term)

let () = exit (Cmd.eval' cmd)
