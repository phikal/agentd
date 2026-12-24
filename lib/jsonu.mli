(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Small JSON helpers shared by the session format, the protocol, and provider wire code. *)

type t = Yojson.Safe.t

val member : string -> t -> t option
val string : t -> string option
val int : t -> int option
val float : t -> float option
val bool : t -> bool option
val list : t -> t list option

val get_string : string -> t -> string option
val get_int : string -> t -> int option
val get_float : string -> t -> float option
val get_bool : string -> t -> bool option
val get_list : string -> t -> t list option
val get_obj : string -> t -> t option

(* Field builders return field lists so callers can splice optional fields with [@] or pass
   them to [obj], which accepts a list of field groups. *)
val field : string -> t -> (string * t) list
val f_string : string -> string option -> (string * t) list
val f_int : string -> int option -> (string * t) list
val f_float : string -> float option -> (string * t) list
val f_bool : string -> bool option -> (string * t) list

val obj : (string * t) list list -> t

(* Replace invalid UTF-8 sequences with U+FFFD so every JSON we emit is valid. *)
val sanitize_utf8 : string -> string
val sanitize_json : t -> t

val to_string : t -> string
val parse_opt : string -> t option
