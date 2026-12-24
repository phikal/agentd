(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Portable signal names.

   OCaml 5 numbers the standard signals with the portable constants in [Sys] (negative values)
   and reports a signalled child with the same encoding, so a signal number taken from
   [Unix.waitpid] or Eio cannot be printed as a signal(7) number; it would show up as a
   meaningless negative number. Name the signal instead, which is the same on every platform.
   Anything outside the standard set keeps its number. *)

let names =
  [
    (Sys.sighup, "HUP");
    (Sys.sigint, "INT");
    (Sys.sigquit, "QUIT");
    (Sys.sigill, "ILL");
    (Sys.sigabrt, "ABRT");
    (Sys.sigfpe, "FPE");
    (Sys.sigkill, "KILL");
    (Sys.sigsegv, "SEGV");
    (Sys.sigpipe, "PIPE");
    (Sys.sigalrm, "ALRM");
    (Sys.sigterm, "TERM");
    (Sys.sigusr1, "USR1");
    (Sys.sigusr2, "USR2");
    (Sys.sigchld, "CHLD");
    (Sys.sigcont, "CONT");
    (Sys.sigstop, "STOP");
    (Sys.sigtstp, "TSTP");
    (Sys.sigttin, "TTIN");
    (Sys.sigttou, "TTOU");
  ]

let name signum =
  match List.assoc_opt signum names with
  | Some name -> name
  | None -> string_of_int signum
