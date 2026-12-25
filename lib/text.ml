(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* String helpers shared by tools, providers, path handling, and plain-text output. *)

type terminal_state = Ground | Escape | Csi | Osc | String | St

type terminal_sanitizer = {
  mutable state : terminal_state;
  mutable pending : string;
}

let terminal_sanitizer () = { state = Ground; pending = "" }

(* Decode one scalar explicitly so malformed input never depends on Stdlib's error convention.
   [`Incomplete] means that the sequence must be buffered; [`Error] discards the lead byte and
   lets a following valid character be considered again. *)
let utf8_decode input i =
  let len = String.length input in
  let code = Char.code input.[i] in
  let continuation j =
    j < len &&
    let next = Char.code input.[j] in
    next >= 0x80 && next <= 0xbf
  in
  let invalid_lead () =
    if code >= 0xc2 && code <= 0xdf then `Length 2
    else if code >= 0xe0 && code <= 0xef then `Length 3
    else if code >= 0xf0 && code <= 0xf4 then `Length 4
    else `Invalid
  in
  match invalid_lead () with
  | `Invalid -> `Error
  | `Length length when i + length > len ->
      let rec only_continuations j =
        j = len || (continuation j && only_continuations (j + 1))
      in
      if only_continuations (i + 1) then `Incomplete else `Error
  | `Length 2 ->
      if not (continuation (i + 1)) then `Error
      else `Code (((code land 0x1f) lsl 6 lor (Char.code input.[i + 1] land 0x3f)), 2)
  | `Length 3 ->
      if not (continuation (i + 1) && continuation (i + 2)) then `Error
      else
        let second = Char.code input.[i + 1] in
        let code =
          ((code land 0x0f) lsl 12)
          lor ((second land 0x3f) lsl 6)
          lor (Char.code input.[i + 2] land 0x3f)
        in
        if code < 0x800 || (code >= 0xd800 && code <= 0xdfff) then `Error
        else `Code (code, 3)
  | `Length 4 ->
      if not (continuation (i + 1) && continuation (i + 2) && continuation (i + 3)) then `Error
      else
        let code =
          ((code land 0x07) lsl 18)
          lor ((Char.code input.[i + 1] land 0x3f) lsl 12)
          lor ((Char.code input.[i + 2] land 0x3f) lsl 6)
          lor (Char.code input.[i + 3] land 0x3f)
        in
        if code < 0x10000 || code > 0x10ffff then `Error
        else `Code (code, 4)
  | `Length _ -> `Error

let is_c1 code = code >= 128 && code <= 159

let string_intro code = code = 80 || code = 88 || code = 94 || code = 95

let sanitize_terminal_chunk sanitizer text =
  let input = sanitizer.pending ^ text in
  sanitizer.pending <- "";
  let len = String.length input in
  let output = Buffer.create len in
  let rec loop state i =
    sanitizer.state <- state;
    if i >= len then ()
    else
      let code = Char.code input.[i] in
      if code < 128 then handle state code (i + 1)
      else
        match utf8_decode input i with
        | `Incomplete -> sanitizer.pending <- String.sub input i (len - i)
        | `Error ->
            (* Raw C1 bytes are controls; other invalid bytes are discarded. *)
            if is_c1 code then handle state code (i + 1) else loop state (i + 1)
        | `Code (decoded, length) -> handle state decoded (i + length)
  and handle state code next =
    if code = 9 || code = 10 then begin
      Buffer.add_char output (Char.chr code);
      loop state next
    end
    else
    match state with
    | Ground ->
        if code = 27 then loop Escape next
        else if code = 155 then loop Csi next
        else if code = 157 then loop Osc next
        else if code = 144 || code = 152 || code = 158 || code = 159 then loop String next
        else if code < 32 || code = 127 || is_c1 code then loop Ground next
        else begin
          Buffer.add_utf_8_uchar output (Uchar.unsafe_of_int code);
          loop Ground next
        end
    | Escape ->
        if code = 27 then loop Escape next
        else if code = 91 then loop Csi next
        else if code = 93 then loop Osc next
        else if string_intro code then loop String next
        else if is_c1 code then handle Ground code next
        else loop Ground next
    | Csi ->
        if code >= 64 && code <= 126 then loop Ground next
        else if code = 27 then loop Escape next
        else if code = 10 || code = 13 || is_c1 code then handle Ground code next
        else loop Csi next
    | Osc ->
        if code = 7 || code = 156 then loop Ground next
        else if code = 27 then loop St next
        else if is_c1 code then handle Ground code next
        else loop Osc next
    | String ->
        if code = 156 then loop Ground next
        else if code = 27 then loop St next
        else if is_c1 code then handle Ground code next
        else loop String next
    | St ->
        if code = 92 then loop Ground next
        else if code = 27 then loop St next
        else if code = 91 then loop Csi next
        else if code = 93 then loop Osc next
        else if string_intro code then loop String next
        else if is_c1 code then handle Ground code next
        else loop Ground next
  in
  loop sanitizer.state 0;
  Buffer.contents output

let finish_terminal_text sanitizer =
  sanitizer.state <- Ground;
  sanitizer.pending <- ""

(* Sanitize a complete string. Incomplete sequences at end-of-input are discarded. *)
let sanitize_terminal_text text =
  let sanitizer = terminal_sanitizer () in
  let output = sanitize_terminal_chunk sanitizer text in
  finish_terminal_text sanitizer;
  output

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

(* Collapse newlines and carriage returns to single spaces for one-line summaries. *)
let one_line text =
  let buf = Buffer.create (String.length text) in
  String.iter
    (fun c -> if c = '\n' || c = '\r' then Buffer.add_char buf ' ' else Buffer.add_char buf c)
    text;
  Buffer.contents buf

(* Truncate [text] to at most [width] bytes, ending with an ellipsis when shortened. Invalid
   UTF-8 is replaced first so a cut cannot split a character. *)
let elide ~width text =
  let text = sanitize_terminal_text text in
  let text = one_line text in
  if width <= 0 then ""
  else if String.length text <= width then text
  else if width <= 3 then String.sub text 0 width
  else String.sub text 0 (width - 3) ^ "..."
