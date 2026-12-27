(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Provider/model/effort selection and its resolution order. *)

type t = {
  provider : string option;
  model : string option;
  effort : string option;
}

let empty = { provider = None; model = None; effort = None }

let nonempty = function Some "" | None -> None | Some v -> Some v

let normalize t =
  {
    provider = nonempty t.provider;
    model = nonempty t.model;
    effort = nonempty t.effort;
  }

(* Layer a higher-priority selection over a lower one: fields present in [over] win. *)
let over (over : t) (base : t) : t =
  {
    provider = (match over.provider with Some _ -> over.provider | None -> base.provider);
    model = (match over.model with Some _ -> over.model | None -> base.model);
    effort = (match over.effort with Some _ -> over.effort | None -> base.effort);
  }

let of_config cfg =
  let provider, model, effort = Config.resolved_selection cfg in
  normalize { provider; model; effort }

(* Environment-style entries for the fields of [t] that are set. Callers layer them over a
   [Config.t]: prepended entries override environment and script settings (daemon startup
   flags), appended entries fill fields the configuration leaves unset (client defaults). *)
let env_entries (selection : t) : (string * string) list =
  List.filter_map
    (fun (key, value) ->
      match nonempty value with
      | None -> None
      | Some value -> (
          match Config.env_binding key with
          | name :: _ -> Some (name, value)
          | [] -> None))
    [ ("provider", selection.provider); ("model", selection.model); ("effort", selection.effort) ]

let to_json t : Jsonu.t =
  Jsonu.obj
    [
      Jsonu.f_string "provider" (nonempty t.provider);
      Jsonu.f_string "model" (nonempty t.model);
      Jsonu.f_string "effort" (nonempty t.effort);
    ]

let of_json json =
  normalize
    {
      provider = Jsonu.get_string "provider" json;
      model = Jsonu.get_string "model" json;
      effort = Jsonu.get_string "effort" json;
    }

(* Resolve the effective selection. Fields layer as: explicit request, then the resumed
   session, then config settings. *)
let resolve ~cfg ~session ~requested =
  let config_selection =
    normalize
      {
        provider = Config.string_opt cfg "provider";
        model = Config.string_opt cfg "model";
        effort = Config.string_opt cfg "effort";
      }
  in
  let session_selection = over (normalize session) config_selection in
  over (normalize requested) session_selection

type resolved = {
  provider_def : Config.provider_def;
  model : string option;
  effort : string option;
}

(* Resolve to a concrete provider and model, autoselecting a provider and its default model when
   nothing names one. Returns an error when no provider is usable. *)
let resolve_provider ~cfg selection =
  let provider_def =
    match selection.provider with
    | Some id -> (
        match Config.find_provider cfg id with
        | Some def -> Ok def
        | None -> Error (Printf.sprintf "unknown provider %s" id))
    | None -> (
        match Config.autoselect cfg with
        | Some def -> Ok def
        | None ->
            Error
              (Printf.sprintf
                 "no provider configured or available; export a provider API key (for example \
                  OPENAI_API_KEY) or set AGENTD_PROVIDER"))
  in
  match provider_def with
  | Error e -> Error e
  | Ok def -> (
      match Config.unavailable_reason cfg def with
      | Some reason -> Error (Printf.sprintf "provider %s unavailable: %s" def.id reason)
      | None ->
          let model =
            match selection.model with
            | Some m -> Some m
            | None -> def.default_model
          in
          Ok { provider_def = def; model; effort = selection.effort })
