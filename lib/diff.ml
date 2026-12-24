(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Unified diffs for the file tools, produced by diff(1) rather than by a diff of our own.

   The old and new contents are written to two temporary files and handed to
   [diff -u -a -L a/<path> -L b/<path>], whose output is the result; no shell is involved.
   [Some ""] means the contents are identical, and [None] means diff(1) could not be run, so
   callers can tell "nothing changed" apart from "no diff to show". *)

let with_temp_file ~content f =
  let path = Filename.temp_file "agentd-diff-" ".txt" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove path with Sys_error _ -> ())
    (fun () ->
      Paths.write_file path content;
      f path)

let unified ~(env : Eio_unix.Stdenv.base) ~old_path ~new_path ~old_text ~new_text =
  if old_text = new_text then Some ""
  else
    with_temp_file ~content:old_text (fun old_file ->
        with_temp_file ~content:new_text (fun new_file ->
            let args =
              [
                "diff";
                "-u";
                "-a";
                "-L";
                "a/" ^ old_path;
                "-L";
                "b/" ^ new_path;
                old_file;
                new_file;
              ]
            in
            try
              (* diff(1) exits 1 when the files differ, which is the ordinary case here. *)
              Some
                (Eio.Process.parse_out (Eio.Stdenv.process_mgr env) Eio.Buf_read.take_all
                   ~stderr:Eio.Flow.null ~is_success:(fun code -> code <= 1) args)
            with
            | Eio.Cancel.Cancelled _ as exn -> raise exn
            | _ -> None))
