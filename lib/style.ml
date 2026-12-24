(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Optional terminal styling and notification for the interactive client.

   Everything the daemon serves, session files, one-shot runs, --json output, and piped output
   stay plain text. SGR color attributes and the BEL character are emitted only by the
   interactive REPL, and whether color is used at all is left to the environment variables that
   exist for the purpose instead of a policy of our own: NO_COLOR (set to anything non-empty),
   CLICOLOR=0, and TERM=dumb turn it off, CLICOLOR_FORCE and FORCE_COLOR turn it on even when
   output is not a terminal, and otherwise it follows the terminal. [ui.color] (always or
   never) overrides that decision, and [ui.bell] controls the completion bell, which is only
   emitted on a real terminal whose TERM is not the featureless dumb terminal. Only whole-line
   color attributes are used — never cursor movement, carriage returns, or raw terminal mode —
   so output remains line-oriented. *)

type t = { color : bool; bell : bool }

let disabled = { color = false; bell = false }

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

(* Whether the terminal can ring a bell: it must be a real terminal, and its TERM must not be
   the featureless dumb entry; without TERM at all nothing is assumed supported, so both are
   refused. *)
let bell_enabled ~is_tty ~env =
  is_tty
  && match env "TERM" with Some "dumb" | None -> false | Some _ -> true

let for_interactive (cfg : Config.t) =
  let setting = Config.string cfg "ui.color" in
  let color =
    color_enabled ~setting
      ~is_tty:(Unix.isatty Unix.stdout || Unix.isatty Unix.stderr)
      ~env:Paths.getenv_nonempty
  in
  let bell =
    Config.bool cfg "ui.bell"
    && bell_enabled
         ~is_tty:(Unix.isatty Unix.stdout || Unix.isatty Unix.stderr)
         ~env:Paths.getenv_nonempty
  in
  { color; bell }

let sgr t code text =
  if t.color && text <> "" then "\027[" ^ code ^ "m" ^ text ^ "\027[0m" else text

let assistant t text = sgr t "1;36" text
let dim t text = sgr t "2" text
let warning t text = sgr t "33" text
let error t text = sgr t "31" text
let bell_notice t = if t.bell then "\007" else ""
