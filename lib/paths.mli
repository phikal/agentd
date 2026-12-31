(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Filesystem paths, XDG directories, and small file helpers. *)

val getenv : string -> string option
val getenv_nonempty : string -> string option

val home : unit -> string
val xdg : var:string -> fallback:string -> string

val config_dir : unit -> string
val cache_dir : unit -> string
val state_dir : unit -> string
val runtime_dir : unit -> string
val config_script : unit -> string

(* Shared documentation cache for reference material fetched from the network, used by every
   local agentd agent. [ensure_docs_cache_dir] creates the directory when missing. *)
val docs_cache_dir : unit -> string
val ensure_docs_cache_dir : unit -> string option

val mkdir_p : ?shared:bool -> string -> unit
val ensure_private_dir : string -> (unit, string) result

val read_file : string -> string
val read_file_opt : string -> string option
val write_file : string -> string -> unit
val write_file_atomic : ?shared:bool -> string -> string -> unit

(* Resolve symlinks when possible, and normalize lexically otherwise. *)
val canonical : string -> string
val normalize : string -> string

val is_subpath : root:string -> string -> bool

(* Whether a path is an Emacs/Vim lock, autosave, backup, or swap file. *)
val editor_lock : string -> bool

val expand_home : string -> string

(* Resolve a user-supplied path against a working directory. *)
val resolve : cwd:string -> string -> string

val display_path : string -> string

val md5_hex : string -> string
val slug_of_path : string -> string

val sessions_dir : cwd:string -> string

val prune_old_files : days:int -> string -> unit

val which : string -> string option
val shell : unit -> string
