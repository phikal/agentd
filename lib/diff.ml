(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Minimal unified-diff generation: common prefix/suffix trimming around one change region. *)

let split_lines s =
  let s =
    if s <> "" && s.[String.length s - 1] = '\n' then String.sub s 0 (String.length s - 1) else s
  in
  if s = "" then [||] else Array.of_list (String.split_on_char '\n' s)

let unified ~old_path ~new_path ~old_text ~new_text =
  if old_text = new_text then ""
  else
    let a = split_lines old_text in
    let b = split_lines new_text in
    let n = Array.length a and m = Array.length b in
    let prefix = ref 0 in
    while !prefix < n && !prefix < m && a.(!prefix) = b.(!prefix) do
      incr prefix
    done;
    let suffix = ref 0 in
    let max_suffix = min (n - !prefix) (m - !prefix) in
    while !suffix < max_suffix && a.(n - 1 - !suffix) = b.(m - 1 - !suffix) do
      incr suffix
    done;
    let context = 3 in
    let old_start = max 0 (!prefix - context) in
    let old_end = min n (n - !suffix + context) in
    let new_start = max 0 (!prefix - context) in
    let new_end = min m (m - !suffix + context) in
    let old_count = old_end - old_start in
    let new_count = new_end - new_start in
    let old_hunk_start = if old_count = 0 then old_start else old_start + 1 in
    let new_hunk_start = if new_count = 0 then new_start else new_start + 1 in
    let buf = Buffer.create 256 in
    Buffer.add_string buf (Printf.sprintf "--- a/%s\n" old_path);
    Buffer.add_string buf (Printf.sprintf "+++ b/%s\n" new_path);
    Buffer.add_string buf
      (Printf.sprintf "@@ -%d,%d +%d,%d @@\n" old_hunk_start old_count new_hunk_start new_count);
    for i = old_start to !prefix - 1 do
      Buffer.add_string buf (" " ^ a.(i) ^ "\n")
    done;
    for i = !prefix to n - !suffix - 1 do
      Buffer.add_string buf ("-" ^ a.(i) ^ "\n")
    done;
    for i = !prefix to m - !suffix - 1 do
      Buffer.add_string buf ("+" ^ b.(i) ^ "\n")
    done;
    for i = n - !suffix to old_end - 1 do
      Buffer.add_string buf (" " ^ a.(i) ^ "\n")
    done;
    Buffer.contents buf
