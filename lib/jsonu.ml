(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Small JSON helpers shared by the session format, the protocol, and provider wire code. *)

type t = Yojson.Safe.t

let member key = function
  | `Assoc fields -> List.assoc_opt key fields
  | _ -> None

let string = function `String s -> Some s | _ -> None

let int = function
  | `Int i -> Some i
  | `Intlit s -> (match int_of_string_opt s with Some i -> Some i | None -> None)
  | `Float f when Float.is_integer f -> Some (int_of_float f)
  | _ -> None

let float = function
  | `Float f -> Some f
  | `Int i -> Some (float_of_int i)
  | `Intlit s -> float_of_string_opt s
  | _ -> None

let bool = function `Bool b -> Some b | _ -> None

let list = function `List items -> Some items | _ -> None

let get_string key json = Option.bind (member key json) string
let get_int key json = Option.bind (member key json) int
let get_float key json = Option.bind (member key json) float
let get_bool key json = Option.bind (member key json) bool
let get_list key json = Option.bind (member key json) list
let get_obj key json = Option.bind (member key json) (function `Assoc _ as o -> Some o | _ -> None)

(* Field builders return field lists so callers can splice optional fields with [@] or pass
   them to [obj], which accepts a list of field groups. *)
let field key json = [ (key, json) ]
let f_string key = function None -> [] | Some s -> [ (key, `String s) ]
let f_int key = function None -> [] | Some i -> [ (key, `Int i) ]
let f_float key = function None -> [] | Some f -> [ (key, `Float f) ]
let f_bool key = function None -> [] | Some b -> [ (key, `Bool b) ]

let obj (groups : (string * t) list list) : t = `Assoc (List.concat groups)

(* Replace invalid UTF-8 sequences with U+FFFD so every JSON we emit is valid. *)
let utf8_seq_length s i =
  let len = String.length s in
  let b0 = Char.code s.[i] in
  let continuation j = j < len && Char.code s.[j] land 0xC0 = 0x80 in
  if b0 < 0x80 then 1
  else if b0 >= 0xC2 && b0 <= 0xDF then if continuation (i + 1) then 2 else 0
  else if b0 >= 0xE0 && b0 <= 0xEF then
    if continuation (i + 1) && continuation (i + 2) then
      let b1 = Char.code s.[i + 1] in
      if (b0 = 0xE0 && b1 < 0xA0) || (b0 = 0xED && b1 >= 0xA0) then 0 else 3
    else 0
  else if b0 >= 0xF0 && b0 <= 0xF4 then
    if continuation (i + 1) && continuation (i + 2) && continuation (i + 3) then
      let b1 = Char.code s.[i + 1] in
      if (b0 = 0xF0 && b1 < 0x90) || (b0 = 0xF4 && b1 >= 0x90) then 0 else 4
    else 0
  else 0

let utf8_valid s =
  let len = String.length s in
  let rec loop i =
    if i >= len then true
    else
      let n = utf8_seq_length s i in
      n > 0 && loop (i + n)
  in
  loop 0

let sanitize_utf8 s =
  if utf8_valid s then s
  else begin
    let len = String.length s in
    let buf = Buffer.create len in
    let rec loop i =
      if i < len then
        let n = utf8_seq_length s i in
        if n > 0 then begin
          Buffer.add_substring buf s i n;
          loop (i + n)
        end
        else begin
          Buffer.add_utf_8_uchar buf Uchar.rep;
          loop (i + 1)
        end
      else Buffer.contents buf
    in
    loop 0
  end

let rec sanitize_json (json : t) : t =
  match json with
  | `String s -> `String (sanitize_utf8 s)
  | `Assoc fields -> `Assoc (List.map (fun (k, v) -> (k, sanitize_json v)) fields)
  | `List items -> `List (List.map sanitize_json items)
  | other -> other

(* Check that every string in [json] is already valid UTF-8 before copying anything: emitting a
   JSON value is common (every protocol message and session record), and the deep copy
   [sanitize_json] allocates is only needed when something actually has to be repaired. *)
let rec json_utf8_valid (json : t) =
  match json with
  | `String s -> utf8_valid s
  | `Assoc fields -> List.for_all (fun (_, v) -> json_utf8_valid v) fields
  | `List items -> List.for_all json_utf8_valid items
  | _ -> true

let to_string json =
  Yojson.Safe.to_string (if json_utf8_valid json then json else sanitize_json json)

let parse_opt s = try Some (Yojson.Safe.from_string s) with _ -> None
