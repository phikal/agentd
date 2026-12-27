(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Optional filesystem sandbox for tool execution. When active, shell commands and background
   tasks run with most of the filesystem inaccessible except the session working directory, so
   the agent cannot read or write outside the directory it was started in. Only a small default
   set of system directories is exposed read-only; everything else, including /home, is
   inaccessible unless listed in [sandbox.unveil]. The daemon itself, its provider connections,
   and the client/daemon Unix sockets stay outside the sandbox. [sandbox] (AGENTD_SANDBOX)
   controls whether confinement is wanted: auto enables it when a mechanism is available, on
   requires one, and off disables it. See sandbox.ml for the full description. *)

(* One confinement mechanism: the program implementing it, the settings naming it, the
   directories it exposes by default, and how it wraps one shell command. *)
module type MECHANISM = sig
  (* The canonical [sandbox.mechanism] spelling of this mechanism. *)
  val name : string

  (* All config spellings accepted for this mechanism, including [name]. *)
  val aliases : string list

  (* The program looked up on PATH, the setting naming an explicit binary, and the error reported
     when the mechanism is required but its program is missing. *)
  val program_name : string
  val program_setting : string
  val missing : string

  (* Whether the sandbox matches resolved targets rather than paths as named. *)
  val canonical_paths : bool

  (* System directories programs typically need to run, exposed read-only by default. *)
  val system_read_only_dirs : string list

  (* Directories outside /tmp and [sandbox.writable] the mechanism needs writable. *)
  val extra_writable_dirs : unit -> string list

  (* The executable and argv that run [argv] confined, given the resolved read-only and writable
     directories. *)
  val command :
    program:string ->
    cwd:string ->
    read_only:string list ->
    writable:string list ->
    argv:string list ->
    string * string list
end

module Bwrap : MECHANISM

module Seatbelt : sig
  include MECHANISM

  (* Quote a path as an SBPL string literal. *)
  val sbpl_literal : string -> string
end

type mechanism

val mechanism_name : mechanism -> string

(* The mechanism and program chosen for the current configuration; [None] when no program is
   available. *)
val resolve : Config.t -> (mechanism * string) option

(* True when tool reads and writes should be confined to the session directory. *)
val enabled : Config.t -> bool

(* Build the executable and argv for one shell command, wrapping it in the configured sandbox
   when a mechanism is available. *)
val command :
  Config.t ->
  cwd:string ->
  shell:string ->
  argv:string list ->
  (string * string list, string) result

(* Whether the native write and edit tools may write [path] under [cwd]. *)
val write_allowed : Config.t -> cwd:string -> string -> bool
