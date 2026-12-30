(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Optional filesystem sandbox for tool execution. When active, shell commands and background
   tasks run with most of the filesystem inaccessible except the directory inhabited by the
   daemon serving the run, so the agent cannot read or write outside that directory tree even
   when the session working directory is a subdirectory of it. Only a small default
   set of system directories and the user's Git configuration files are exposed read-only;
   everything else, including /home, is inaccessible unless listed in [sandbox.unveil]. The
   daemon itself, its provider connections,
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
     directories and the read-only files given as source and sandbox-path pairs. [root] is the
     directory tree kept accessible; [cwd] is where it starts.
     [deny_network] blocks network access, and [confine_files] limits filesystem accesses to the
     listed directories. *)
  val command :
    program:string ->
    cwd:string ->
    root:string ->
    deny_network:bool ->
    confine_files:bool ->
    read_only:string list ->
    read_only_files:(string * string) list ->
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

(* True when shell commands and background tasks must not access the network. *)
val network_disabled : Config.t -> bool

(* Build the executable and argv for one shell command, wrapping it in the configured sandbox
   when a mechanism is available. [root] defaults to [cwd] and names the directory whose tree
   stays accessible inside the sandbox. *)
val command :
  ?root:string ->
  Config.t ->
  cwd:string ->
  shell:string ->
  argv:string list ->
  (string * string list, string) result

(* Whether the native write and edit tools may write [path], resolving relative paths against
   [cwd] and confining writes to [root] (which defaults to [cwd]). *)
val write_allowed : ?root:string -> Config.t -> cwd:string -> string -> bool
