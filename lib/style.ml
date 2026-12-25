(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Optional terminal styling and notification for the interactive client.

   Everything the daemon serves, session files, one-shot runs, --json output, and piped output
   stay plain text. SGR color attributes, the BEL character, and OSC 9 notifications are emitted
   only by the interactive REPL, and whether color is used at all is left to the environment
   variables that exist for the purpose instead of a policy of our own: NO_COLOR (set to anything
   non-empty), CLICOLOR=0, and TERM=dumb turn it off, CLICOLOR_FORCE and FORCE_COLOR turn it on
   even when output is not a terminal, and otherwise it follows the terminal. [ui.color] (always
   or never) overrides that decision, [ui.bell] controls the completion bell, and [ui.notify]
   controls OSC 9 job-finished notifications. The bell and notifications are only emitted on a
   real terminal whose TERM is not the featureless dumb terminal; notifications additionally
   require a terminal known to support OSC 9 (or an explicit [ui.notify]=on). Only whole-line
   color attributes are used — never cursor movement, carriage returns, or raw terminal mode —
   so output remains line-oriented. *)

type t = { color : bool; bell : bool; notify : bool }

let disabled = { color = false; bell = false; notify = false }

(* [env name] is the value of an environment variable, or [None] when it is unset or empty. *)
let color_enabled ~setting ~is_tty ~env =
  match String.lowercase_ascii (String.trim setting) with
  | "always" | "yes" | "true" | "on" | "1" -> true
  | "never" | "no" | "false" | "off" | "0" -> false
  | _ -> (
      match env "NO_COLOR" with
      | Some _ -> false
      | None -> (
          match (env "CLICOLOR_FORCE", env "FORCE_COLOR") with
          | Some value, _ when value <> "0" -> true
          | _, Some value when value <> "0" -> true
          | _ ->
              if env "CLICOLOR" = Some "0" then false
              else if env "TERM" = Some "dumb" then false
              else is_tty))

(* Whether the terminal can ring a bell or show an OSC 9 notification: it must be a real
   terminal, and its TERM must not be the featureless dumb entry; without TERM at all nothing is
   assumed supported, so both are refused. *)
let terminal_usable ~is_tty ~env =
  is_tty
  && match env "TERM" with Some "dumb" | None -> false | Some _ -> true

let bell_enabled ~is_tty ~env = terminal_usable ~is_tty ~env

(* Terminals known to support OSC 9 job-finished notifications. iTerm2, WezTerm, and kitty
   identify themselves through TERM_PROGRAM; iTerm2 also sets ITERM_SESSION_ID, and kitty may
   only expose TERM=xterm-kitty. *)
let osc9_supported ~env =
  match env "TERM_PROGRAM" with
  | Some "iTerm.app" | Some "WezTerm" | Some "kitty" -> true
  | _ -> (
      match env "TERM" with
      | Some "xterm-kitty" | Some "wezterm" -> true
      | _ -> env "ITERM_SESSION_ID" <> None)

(* Whether to emit OSC 9 when a job finishes: [on] always emits on a usable terminal, [off]
   never, and [auto] only when the terminal declares OSC 9 support. *)
let notify_enabled ~setting ~is_tty ~env =
  match String.lowercase_ascii (String.trim setting) with
  | "on" | "yes" | "true" | "1" -> terminal_usable ~is_tty ~env
  | "off" | "no" | "false" | "0" | "never" -> false
  | _ -> terminal_usable ~is_tty ~env && osc9_supported ~env

let for_interactive (cfg : Config.t) =
  let setting = Config.string cfg "ui.color" in
  (* Color, bell, and notifications are all written to standard output by the REPL, so a
     redirected standard output must stay free of escape sequences even when standard error is
     still a terminal. *)
  let is_tty = Unix.isatty Unix.stdout in
  let color = color_enabled ~setting ~is_tty ~env:Paths.getenv_nonempty in
  let bell =
    Config.bool cfg "ui.bell" && bell_enabled ~is_tty ~env:Paths.getenv_nonempty
  in
  let notify =
    notify_enabled ~setting:(Config.string cfg "ui.notify") ~is_tty
      ~env:Paths.getenv_nonempty
  in
  { color; bell; notify }

let sgr t code text =
  let text = Text.sanitize_terminal_text text in
  if t.color && text <> "" then "\027[" ^ code ^ "m" ^ text ^ "\027[0m" else text

let assistant t text = sgr t "1;36" text
let dim t text = sgr t "2" text
let warning t text = sgr t "33" text
let error t text = sgr t "31" text
let bell_notice t = if t.bell then "\007" else ""

(* OSC 9 notification ([ESC ] 9 ; <message> BEL), the iTerm2 extension that several other
   terminals also support; returns nothing when notifications are disabled. *)
let notify t message =
  let message = Text.sanitize_terminal_text message in
  if t.notify && message <> "" then "\027]9;" ^ message ^ "\007" else ""
