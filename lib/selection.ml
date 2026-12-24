(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Provider/model/effort/preset selection and its resolution order. *)

type t = {
  provider : string option;
  model : string option;
  effort : string option;
  preset : string option;
}

let empty = { provider = None; model = None; effort = None; preset = None }

let nonempty = function Some "" | None -> None | Some v -> Some v

let normalize t =
  {
    provider = nonempty t.provider;
    model = nonempty t.model;
    effort = nonempty t.effort;
    preset = nonempty t.preset;
  }

let apply_preset cfg t =
  match t.preset with
  | None -> t
  | Some name -> (
      match Config.find_preset cfg name with
      | None -> t
      | Some p ->
          {
            provider = (match t.provider with Some _ -> t.provider | None -> p.provider);
            model = (match t.model with Some _ -> t.model | None -> p.model);
            effort = (match t.effort with Some _ -> t.effort | None -> p.effort);
            preset = Some name;
          })

(* Layer a higher-priority selection over a lower one: fields present in [over] win. *)
let over (over : t) (base : t) : t =
  {
    provider = (match over.provider with Some _ -> over.provider | None -> base.provider);
    model = (match over.model with Some _ -> over.model | None -> base.model);
    effort = (match over.effort with Some _ -> over.effort | None -> base.effort);
    preset = (match over.preset with Some _ -> over.preset | None -> base.preset);
  }

let of_config cfg =
  let preset, provider, model, effort = Config.resolved_selection cfg in
  normalize
    {
      provider;
      model;
      effort;
      preset = Option.map (fun (p : Config.preset) -> p.name) preset;
    }

let to_json t : Jsonu.t =
  Jsonu.obj
    [
      Jsonu.f_string "provider" (nonempty t.provider);
      Jsonu.f_string "model" (nonempty t.model);
      Jsonu.f_string "effort" (nonempty t.effort);
      Jsonu.f_string "preset" (nonempty t.preset);
    ]

let of_json json =
  normalize
    {
      provider = Jsonu.get_string "provider" json;
      model = Jsonu.get_string "model" json;
      effort = Jsonu.get_string "effort" json;
      preset = Jsonu.get_string "preset" json;
    }

(* Resolve the effective selection. Fields layer as: explicit request, then the requested
   preset, then the resumed session, then config settings, then the config preset. *)
let resolve ~cfg ~session ~requested =
  let config_fields =
    normalize
      {
        provider = Config.string_opt cfg "provider";
        model = Config.string_opt cfg "model";
        effort = Config.string_opt cfg "effort";
        preset = Config.string_opt cfg "preset";
      }
  in
  let config_selection = apply_preset cfg config_fields in
  let session_selection = apply_preset cfg (over (normalize session) config_selection) in
  let requested_selection = apply_preset cfg (normalize requested) in
  over requested_selection session_selection

type resolved = {
  provider_def : Config.provider_def;
  model : string option;
  effort : string option;
  preset : string option;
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
        | None -> Error (Printf.sprintf "no provider configured or available"))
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
          Ok { provider_def = def; model; effort = selection.effort; preset = selection.preset })
