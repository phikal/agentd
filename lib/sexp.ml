(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* S-expression output for clients that read with an s-expression reader, such as the Emacs
   front end in etc/emacs/. Every record is one keyword plist on its own line: object keys
   become keywords, JSON null and false are nil, true is t, arrays are lists, and strings are
   double-quoted with backslash, double quote, newline, tab, and carriage return escaped and
   every other control character written as a two-digit hex escape, which both OCaml and Emacs
   Lisp read back. Floats always carry a decimal point so they read back as floats rather than
   as integers. *)

type t =
  | Atom of string
  | Str of string
  | Int of int
  | Float of float
  | Bool of bool
  | Null
  | List of t list
  | Pairs of (string * t) list

let escape s =
  let buf = Buffer.create (String.length s + 2) in
  Buffer.add_char buf '"';
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\t' -> Buffer.add_string buf "\\t"
      | '\r' -> Buffer.add_string buf "\\r"
      | c when Char.code c < 0x20 || Char.code c = 0x7f ->
          Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.add_char buf '"';
  Buffer.contents buf

(* OCaml's shortest round-trip float text reads back identically in Emacs; it only needs a
   fractional digit or digit after the point so the reader sees a float, not a symbol. *)
let float_text f =
  if not (Float.is_finite f) then "0.0"
  else
    let s = Float.to_string f in
    let s = if String.ends_with ~suffix:"." s then s ^ "0" else s in
    if String.contains s '.' then s
    else
      match String.index_opt s 'e' with
      | Some i -> String.sub s 0 i ^ ".0" ^ String.sub s i (String.length s - i)
      | None -> s ^ ".0"

let rec to_string = function
  | Atom s -> s
  | Str s -> escape s
  | Int n -> string_of_int n
  | Float f -> float_text f
  | Bool true -> "t"
  | Bool false -> "nil"
  | Null -> "nil"
  | List items -> "(" ^ String.concat " " (List.map to_string items) ^ ")"
  | Pairs fields ->
      "("
      ^ String.concat " " (List.map (fun (k, v) -> ":" ^ k ^ " " ^ to_string v) fields)
      ^ ")"

let rec of_json = function
  | `Null -> Null
  | `Bool b -> Bool b
  | `Int n -> Int n
  | `Intlit s -> Atom s
  | `Float f -> Float f
  | `String s -> Str s
  | `List items -> List (List.map of_json items)
  | `Assoc fields -> Pairs (List.map (fun (k, v) -> (k, of_json v)) fields)
  | `Tuple items -> List (List.map of_json items)
  | `Variant (name, None) -> Atom name
  | `Variant (name, Some v) -> List [ Atom name; of_json v ]

let of_json_line json = to_string (of_json json)
