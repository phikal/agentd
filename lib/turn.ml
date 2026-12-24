(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Pure state machine assembling one provider stream into conversation items. *)

type pending = { id : string; name : string; mutable args : string; mutable ended : bool }

type t = {
  mutable items_rev : Types.item list;
  mutable text : Buffer.t;
  mutable has_text : bool;
  pending : (string, pending) Hashtbl.t;
  mutable order : string list;
  mutable saw_done : bool;
  mutable saw_error : bool;
}

let init () =
  {
    items_rev = [];
    text = Buffer.create 256;
    has_text = false;
    pending = Hashtbl.create 4;
    order = [];
    saw_done = false;
    saw_error = false;
  }

let append_item t item = t.items_rev <- item :: t.items_rev

let flush_text t =
  if t.has_text then begin
    let text = Buffer.contents t.text in
    Buffer.clear t.text;
    t.has_text <- false;
    if text <> "" then append_item t (Types.Assistant { text; origin = None })
  end

let finish_pending t =
  let ids = List.rev t.order in
  List.iter
    (fun id ->
      match Hashtbl.find_opt t.pending id with
      | Some p when not p.ended ->
          p.ended <- true;
          append_item t
            (Types.Tool_call { call_id = p.id; tool_name = p.name; arguments = p.args })
      | _ -> ())
    ids;
  t.order <- [];
  Hashtbl.clear t.pending

(* Commit buffered assistant text, appending a non-empty suffix first when provided. *)
let flush_text_with_suffix t suffix =
  if t.has_text then begin
    if suffix <> "" then Buffer.add_string t.text suffix;
    flush_text t
  end

let consume t (event : Llm.event) =
  if not (t.saw_done || t.saw_error) then
    match event with
    | Text_delta text ->
        Buffer.add_string t.text text;
        t.has_text <- true
    | Tool_call_start { id; name } ->
        flush_text t;
        if not (Hashtbl.mem t.pending id) then begin
          Hashtbl.add t.pending id { id; name; args = ""; ended = false };
          t.order <- id :: t.order
        end
    | Tool_call_delta { id; args_delta } -> (
        match Hashtbl.find_opt t.pending id with
        | Some p when not p.ended -> p.args <- p.args ^ args_delta
        | _ -> ())
    | Tool_call_end { id } -> (
        match Hashtbl.find_opt t.pending id with
        | Some p when not p.ended ->
            p.ended <- true;
            append_item t
              (Types.Tool_call { call_id = p.id; tool_name = p.name; arguments = p.args })
        | _ -> ())
    | Reasoning_item json ->
        flush_text t;
        append_item t
          (Types.Reasoning
             { reasoning_json = Some json; reasoning_text = None; provider = None; model = None })
    | Reasoning_delta _ -> ()
    | Retry _ | Progress _ -> ()
    | Done _ ->
        flush_text t;
        finish_pending t;
        t.saw_done <- true
    | Error _ ->
        t.saw_error <- true

(* Interrupt repair: keep assistant text (with an optional suffix) as interrupted, discard
   incomplete tool calls and stored reasoning, and return the items assembled so far. *)
let interrupt t =
  let suffix = "\n[interrupted]" in
  if t.has_text then begin
    Buffer.add_string t.text suffix;
    let text = Buffer.contents t.text in
    Buffer.clear t.text;
    t.has_text <- false;
    append_item t (Types.Assistant { text; origin = Some Types.Interrupted })
  end
  else if t.items_rev = [] || (match t.items_rev with Types.Assistant _ :: _ -> false | _ -> true)
  then append_item t (Types.Assistant { text = "[interrupted]"; origin = Some Types.Interrupted });
  Hashtbl.clear t.pending;
  t.order <- [];
  (* Stored reasoning from a cut attempt would mislead a resumed model; drop it. *)
  t.items_rev <-
    List.filter
      (fun item -> match item with Types.Reasoning _ -> false | _ -> true)
      t.items_rev

let take_items t =
  flush_text t;
  List.rev t.items_rev

let has_content t =
  t.items_rev <> [] || t.has_text || Hashtbl.length t.pending > 0

let reset t =
  t.items_rev <- [];
  Buffer.clear t.text;
  t.has_text <- false;
  Hashtbl.clear t.pending;
  t.order <- [];
  t.saw_done <- false;
  t.saw_error <- false
