(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* String helpers shared by tools, providers, and path handling. *)

let contains ~needle haystack =
  let n = String.length needle in
  let rec go i =
    i + n <= String.length haystack
    && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let replace ~limit ~needle ~replacement text =
  if needle = "" then text
  else
    let n = String.length needle and len = String.length text in
    let buf = Buffer.create len in
    let i = ref 0 in
    let replaced = ref 0 in
    while !i < len do
      if !replaced < limit && !i + n <= len && String.sub text !i n = needle then begin
        Buffer.add_string buf replacement;
        i := !i + n;
        incr replaced
      end
      else begin
        Buffer.add_char buf text.[!i];
        incr i
      end
    done;
    Buffer.contents buf

let replace_all ~needle ~replacement text = replace ~limit:max_int ~needle ~replacement text

let replace_first ~needle ~replacement text = replace ~limit:1 ~needle ~replacement text
