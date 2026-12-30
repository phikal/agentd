(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* The manual pages live only in docs/man/ and are embedded here at build time, so '--help'
   shows the same text as 'man'. Rendering is left to man(1), which pages, colors, and folds the
   page the way the user configured it; mandoc(1) serves systems without man. *)

(* dune writes the page between two marker lines, so the newlines that separate it from those
   markers are trimmed off: an empty roff line at the end makes mandoc warn, and one at the
   start shows up as a blank line above the title. *)
let source = function
  | "agentctl" -> String.trim Man_pages.agentctl ^ "\n"
  | "agentd" -> String.trim Man_pages.agentd ^ "\n"
  | name -> invalid_arg ("Man_page.source: " ^ name)

(* man(1) treats an argument containing a slash as a file name, so the page is written under a
   temporary name ending in .1 and removed after the renderer exits. *)
let renderer () =
  match Paths.which "man" with
  | Some man -> Some (fun path -> (man, [| man; path |]))
  | None -> (
      match Paths.which "mandoc" with
      | Some mandoc -> Some (fun path -> (mandoc, [| mandoc; "-Tutf8"; path |]))
      | None -> None)

let show name =
  match renderer () with
  | None -> false
  | Some command ->
      let path = Filename.temp_file ("agentd-" ^ name ^ "-") ".1" in
      Fun.protect
        ~finally:(fun () -> try Sys.remove path with Sys_error _ -> ())
        (fun () ->
          try
            Paths.write_file path (source name);
            let program, argv = command path in
            let pid = Unix.create_process program argv Unix.stdin Unix.stdout Unix.stderr in
            (* The renderer's exit status does not fall back to the generated summary: the
               page and the renderer are the ones 'man' uses, and a second rendering would
               duplicate what a partially written page already showed. *)
            ignore (Unix.waitpid [] pid);
            true
          with Unix.Unix_error _ | Sys_error _ -> false)
