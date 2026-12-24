(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Optional terminal styling and notification for the interactive client.

   Everything the daemon serves, session files, one-shot runs, --json output, and piped output
   stay plain text. SGR color attributes and the BEL character are emitted only by the
   interactive REPL when it is attached to a terminal: [ui.color] selects auto (default: a TTY
   with a capable TERM and no NO_COLOR), always, or never, and [ui.bell] controls the completion
   bell. Only whole-line color attributes are used — never cursor movement, carriage returns, or
   raw terminal mode — so output remains line-oriented. *)

type t = { color : bool; bell : bool }

let disabled = { color = false; bell = false }

let color_enabled ~setting ~is_tty ~term ~no_color =
  match String.lowercase_ascii (String.trim setting) with
  | "always" | "yes" | "true" | "on" | "1" -> true
  | "never" | "no" | "false" | "off" | "0" -> false
  | _ -> is_tty && term <> Some "dumb" && no_color = None

let for_interactive (cfg : Config.t) =
  let setting = Config.string cfg "ui.color" in
  let term = Sys.getenv_opt "TERM" in
  let color =
    color_enabled ~setting ~is_tty:(Unix.isatty Unix.stdout || Unix.isatty Unix.stderr) ~term
      ~no_color:(Paths.getenv_nonempty "NO_COLOR")
  in
  let bell =
    Config.bool cfg "ui.bell" && (Unix.isatty Unix.stdout || Unix.isatty Unix.stderr)
  in
  { color; bell }

let sgr t code text =
  if t.color && text <> "" then "\027[" ^ code ^ "m" ^ text ^ "\027[0m" else text

let assistant t text = sgr t "1;36" text
let dim t text = sgr t "2" text
let warning t text = sgr t "33" text
let error t text = sgr t "31" text
let bell_notice t = if t.bell then "\007" else ""
