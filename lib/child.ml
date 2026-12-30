(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Child processes start with the default signal dispositions.

   Eio ignores SIGPIPE in the process that runs the event loop, and POSIX leaves an ignored
   disposition in place across execve. A shell cannot undo it for its children either: POSIX
   forbids a non-interactive shell from resetting a signal that was ignored on entry, so
   `yes hello | head -1` reports "Broken pipe" instead of dying quietly and programs that check
   write errors dump tracebacks. The daemon cannot restore the default disposition for itself,
   because its own socket and pipe writes rely on EPIPE errors rather than termination.

   Eio 1.4 fork actions have no action for resetting a signal, so the child first execs this
   binary in helper mode, which restores SIGPIPE to its default and then execs the real
   command. The helper is argv-based, so it needs no shell or extra executable, and it works
   through a sandbox wrapper because the wrapper is itself exec'd by the helper. *)

(* Passed as the first argument to the re-executed binary to select helper mode. The spelling
   is not a valid option of any client, so a user cannot select it by accident. *)
let helper_argument = "--agentd-restore-signal-dispositions"

(* True when the current process was started as the helper. The remaining arguments are the
   target executable followed by its full argument vector. *)
let invoked_as_helper () =
  Array.length Sys.argv > 3 && Sys.argv.(1) = helper_argument

(* Restore SIGPIPE to its default disposition and exec EXECUTABLE with ARGV. Never returns. *)
let restore_and_exec () =
  Sys.set_signal Sys.sigpipe Sys.Signal_default;
  let executable = Sys.argv.(2) in
  let argv = Array.sub Sys.argv 3 (Array.length Sys.argv - 3) in
  try Unix.execvp executable argv
  with Unix.Unix_error (error, operation, path) ->
    Printf.eprintf "agentd: %s %s: %s\n%!" operation path (Unix.error_message error);
    Unix._exit 127

(* Wrap a spawn request so the child restores SIGPIPE before exec'ing EXECUTABLE. ARGV is the
   full argument vector, starting with the program name as [execve] expects, and the returned
   pair is passed to [spawn_unix] as its [~executable] and argument list. *)
let wrap ~executable ~argv =
  let self = Paths.canonical Sys.executable_name in
  (self, self :: helper_argument :: executable :: argv)

(* Handle helper mode when the current process was started for it. Call this before parsing
   command-line arguments. *)
let handle_helper_mode () =
  if invoked_as_helper () then restore_and_exec ()

(* Portable signal names.

   OCaml 5 numbers the standard signals with the portable constants in [Sys] (negative values)
   and reports a signalled child with the same encoding, so a signal number taken from
   [Unix.waitpid] or Eio cannot be printed as a signal(7) number; it would show up as a
   meaningless negative number. Name the signal instead, which is the same on every platform.
   Anything outside the standard set keeps its number. *)

let signal_names =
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

let signal_name signum =
  match List.assoc_opt signum signal_names with
  | Some name -> name
  | None -> string_of_int signum
