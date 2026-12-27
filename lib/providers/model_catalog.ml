(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Pure model catalog ranking: which listed model a provider should use by default or for a
   remembered hint. Callers pass the provider's family preference through [family_score] (larger
   is better). Candidates are ranked: chat models only, stable releases over previews, newer
   versions, the preferred family, and full-sized over mini/nano tiers. *)

let contains_substring needle haystack =
  let n = String.length needle in
  let rec go i =
    i + n <= String.length haystack
    && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let model_tokens id =
  let lower = String.lowercase_ascii id in
  let is_alnum c = (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') in
  let rec go i acc =
    if i >= String.length lower then List.rev acc
    else if is_alnum lower.[i] then begin
      let j = ref i in
      while !j < String.length lower && is_alnum lower.[!j] do
        incr j
      done;
      go !j (String.sub lower i (!j - i) :: acc)
    end
    else go (i + 1) acc
  in
  go 0 []

(* Models that cannot hold a chat conversation. *)
let non_chat_markers =
  [
    "embed"; "tts"; "whisper"; "audio"; "image"; "dall-e"; "moderation"; "transcribe";
    "realtime"; "rerank"; "speech"; "sora"; "guard"; "search"; "davinci"; "babbage"; "ocr";
  ]

let unstable_tokens =
  [ "preview"; "beta"; "experimental"; "alpha"; "deprecated"; "rc"; "dev" ]

let small_tokens =
  [ "mini"; "nano"; "lite"; "light"; "small"; "tiny"; "micro"; "flash"; "haiku" ]

(* Single-digit numeric components of the model id, so dates and parameter counts are ignored.
   A digit directly followed by [b] is a parameter size (e.g. [70b]), not a version. *)
let version_of tokens =
  let digits_of_token token =
    let rec go i acc =
      if i >= String.length token then List.rev acc
      else if token.[i] >= '0' && token.[i] <= '9' then begin
        let j = ref i in
        while !j < String.length token && token.[!j] >= '0' && token.[!j] <= '9' do
          incr j
        done;
        let run = String.sub token i (!j - i) in
        let param_size = !j < String.length token && token.[!j] = 'b' in
        let acc =
          if String.length run = 1 && not param_size then int_of_string run :: acc else acc
        in
        go !j acc
      end
      else go (i + 1) acc
    in
    go 0 []
  in
  List.concat_map digits_of_token tokens

(* Larger tuples are better defaults: stable over preview, newer version, preferred family,
   and full-sized over mini/nano tiers. *)
let model_rank ~family_score id =
  let tokens = model_tokens id in
  ( (not (List.exists (fun t -> List.mem t tokens) unstable_tokens)),
    version_of tokens,
    family_score tokens,
    not (List.exists (fun t -> List.mem t tokens) small_tokens) )

let compare_candidates ~family_score a b =
  match compare (model_rank ~family_score b) (model_rank ~family_score a) with
  | 0 -> String.compare a b
  | c -> c

(* Pick the most suitable chat model out of a provider's [GET /models] catalog. *)
let chat_candidate id =
  let lower = String.lowercase_ascii id in
  String.trim id <> "" && not (List.exists (fun m -> contains_substring m lower) non_chat_markers)

let choose_model ~family_score (ids : string list) =
  let pool = List.filter chat_candidate ids in
  match List.sort (compare_candidates ~family_score) pool with id :: _ -> Some id | [] -> None

(* A short alias can omit a namespace, version or intervening words. Match whole components or
   prefixes, not arbitrary fragments inside words. *)
let hint_score hint id =
  let words = model_tokens hint and tokens = model_tokens id in
  let compact = String.concat "" in
  if words = [] then 0
  else if compact words = compact tokens then 3
  else if List.for_all (fun word -> List.mem word tokens) words then 2
  else if List.for_all (fun word -> List.exists (String.starts_with ~prefix:word) tokens) words
          || String.starts_with ~prefix:(compact words) (compact tokens) then 1
  else 0

let select_catalog_model ?hint ~family_score ~requested ids =
  match (hint, requested) with
  | Some hint, _ ->
      (* A remembered model is a tie-breaker, not a requirement: the catalog
         may have changed since the run that supplied it. *)
      let rank id = (hint_score hint id, Some id = requested, model_rank ~family_score id) in
      let candidates = List.filter chat_candidate ids |> List.map (fun id -> (rank id, id)) in
      let order (a, x) (b, y) =
        match compare b a with 0 -> String.compare x y | c -> c
      in
      (match List.sort order candidates with
      | (_, id) :: _ -> Ok id
      | [] -> Error "no chat models listed")
  | None, Some id when not (List.mem id ids) -> Error ("model not listed: " ^ id)
  | None, Some id when not (chat_candidate id) -> Error ("not a chat model: " ^ id)
  | None, Some id -> Ok id
  | None, None -> (
      match choose_model ~family_score ids with
      | Some id -> Ok id
      | None -> Error "no chat models listed")

let openrouter_auto_alias ~provider ~model =
  provider = "openrouter" && model = "openrouter/auto"
