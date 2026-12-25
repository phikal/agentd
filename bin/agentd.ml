(* SPDX-License-Identifier: AGPL-3.0-or-later *)

open Agentd_lib
open Cmdliner

let root_term =
  let doc =
    "Directory this daemon owns, including subdirectories without their own daemon. \
     Defaults to the current working directory."
  in
  Arg.(value & pos 0 string "" & info [] ~docv:"DIRECTORY" ~doc)

let run root =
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
