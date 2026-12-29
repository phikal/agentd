(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* The agent turn loop: session loading, provider resolution, provider round-trips, tool
   dispatch, compaction, and event emission. The daemon owns the Eio environment; this module
   owns conversation semantics. *)

type result = {
  outcome : Types.outcome;
  text : string option;
  error : string option;
  session_id : string option;
  turns : int;
  elapsed_ms : int;
  usage : Types.usage;
  cost : float option;
  context_tokens : int option;
  provider : string;
  model : string;
  served_model : string option;
  effort : string option;
}

type event =
  | Started of {
      session_id : string option;
      provider : string;
      model : string;
      effort : string option;
      auto_selected : bool;
      resumed : bool;
    }
  | Text_delta of string
  | Item of Jsonu.t
  | Retry of {
      attempt : int;
      max_attempts : int;
      delay_ms : int;
      http_status : int;
      message : string;
    }
  | Done of result

type run_request = {
  cwd : string;
  root : string;
  prompt : string;
  selection : Selection.t;
  resume_id : string option;
  continue_session : bool;
  inherited_session_id : string option;
  on_event : event -> unit;
  cancel : Cancel.t;
  remote : path:string -> tool:string -> args:string -> string option;
}

(* A result for a run that ended before a provider was contacted, such as a queued run
   cancelled before it started. *)
val empty_result :
  provider:string ->
  model:string ->
  effort:string option ->
  outcome:Types.outcome ->
  ?error:string ->
  ?session_id:string ->
  unit ->
  result

type resolution = {
  existing : Session.loaded option;
  selection : Selection.t;
  provider_def : Config.provider_def;
  model : string;
  effort : string option;
  auto_selected : bool;
}

(* Cheap local half of [resolve]: load the session, layer the selection, and check the
   provider. No network access. *)
val resolve_cheap :
  cfg:Config.t ->
  requested:Selection.t ->
  cwd:string ->
  resume_id:string option ->
  continue_session:bool ->
  inherited_session_id:string option ->
  (resolution, string) Stdlib.result

(* Fully resolve provider and model for a request, running model inference when needed. Shared
   by the run loop and the [resolve] protocol method so clients can fail before a prompt. *)
val resolve :
  model_hint:string option ->
  preflight:bool ->
  env:Eio_unix.Stdenv.base ->
  cfg:Config.t ->
  requested:Selection.t ->
  cwd:string ->
  resume_id:string option ->
  continue_session:bool ->
  inherited_session_id:string option ->
  cancel:Cancel.t ->
  (resolution, string) Stdlib.result

(* Run one prompt to completion: stream provider turns, dispatch tool calls, persist items to
   the session, and emit events to [run_request.on_event]. *)
val run :
  env:Eio_unix.Stdenv.base ->
  sw:Eio.Switch.t ->
  cfg:Config.t ->
  tasks:Task.registry ->
  run_request ->
  result

(* Compact a recorded session in place, appending the summary seed and its usage record. *)
val compact_session :
  env:Eio_unix.Stdenv.base ->
  cfg:Config.t ->
  requested:Selection.t ->
  cwd:string ->
  session_id:string ->
  focus:string option ->
  on_event:(event -> unit) ->
  (unit, string) Stdlib.result
