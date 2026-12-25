(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* JSONL session files: append-only conversation records with a session header.

   Sessions live under $XDG_STATE_HOME/agentd/sessions/<encoded-cwd>/ and are named
   <timestamp>_<uuid>.jsonl; the UUID is the session id shown by the banner and accepted by
   --resume. Files are append-only and flushed at each newline.

   The first line is the header: [type] = session, [version] (record format, currently 1),
   agentd_version, id, timestamp (UTC), cwd, and the selection at session creation (provider,
   model, effort). Later lines are either control records carrying [type] or
   conversation items carrying [kind] (see Types): selection (a snapshot appended when the
   selection changes mid-session; missing fields are unset) and user_turn (elapsed_ms, appended
   when a user turn finishes). *)

type header = {
  version : int;
  agentd_version : string;
  id : string;
  timestamp : string;
  cwd : string;
  selection : Selection.t;
}

type record = Item of Types.item | Selection_record of Selection.t | User_turn of { elapsed_ms : int }

let now_timestamp () =
  let tm = Unix.gmtime (Unix.gettimeofday ()) in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02dZ" (tm.Unix.tm_year + 1900)
    (tm.Unix.tm_mon + 1) tm.Unix.tm_mday tm.Unix.tm_hour tm.Unix.tm_min tm.Unix.tm_sec

let new_id = Ids.uuid

let header_to_json h : Jsonu.t =
  let selection_fields =
    [
      Jsonu.f_string "provider" (Selection.nonempty h.selection.provider);
      Jsonu.f_string "model" (Selection.nonempty h.selection.model);
      Jsonu.f_string "effort" (Selection.nonempty h.selection.effort);
    ]
  in
  Jsonu.obj
    ([
       Jsonu.field "type" (`String "session");
       Jsonu.field "version" (`Int h.version);
       Jsonu.field "agentd_version" (`String h.agentd_version);
       Jsonu.field "id" (`String h.id);
       Jsonu.field "timestamp" (`String h.timestamp);
       Jsonu.field "cwd" (`String h.cwd);
     ]
    @ selection_fields)

let header_of_json json =
  match Jsonu.get_string "id" json with
  | None -> None
  | Some id ->
      Some
        {
          version = Option.value (Jsonu.get_int "version" json) ~default:1;
          agentd_version = Option.value (Jsonu.get_string "agentd_version" json) ~default:"";
          id;
          timestamp = Option.value (Jsonu.get_string "timestamp" json) ~default:"";
          cwd = Option.value (Jsonu.get_string "cwd" json) ~default:"";
          selection =
            Selection.normalize
              {
                provider = Jsonu.get_string "provider" json;
                model = Jsonu.get_string "model" json;
                effort = Jsonu.get_string "effort" json;
              };
        }

let record_to_json = function
  | Item item -> Types.item_to_json item
  | Selection_record selection ->
      let fields = match Selection.to_json selection with `Assoc f -> f | _ -> [] in
      `Assoc (("type", `String "selection") :: fields)
  | User_turn { elapsed_ms } ->
      Jsonu.obj
        [
          Jsonu.field "type" (`String "user_turn");
          Jsonu.field "elapsed_ms" (`Int elapsed_ms);
        ]

let parse_record json =
  match Jsonu.get_string "type" json with
  | Some "selection" -> Some (Selection_record (Selection.of_json json))
  | Some "user_turn" ->
      Some (User_turn { elapsed_ms = Option.value (Jsonu.get_int "elapsed_ms" json) ~default:0 })
  | Some "session" -> None
  | _ -> Option.map (fun item -> Item item) (Types.item_of_json json)

type loaded = {
  path : string;
  header : header;
  records : record list;
  items : Types.item list;
  last_selection : Selection.t;
}

let parse_file path =
  match Paths.read_file_opt path with
  | None -> None
  | Some content ->
      let lines = String.split_on_char '\n' content in
      let header = ref None in
      let records = ref [] in
      List.iter
        (fun line ->
          if String.trim line <> "" then
            match Jsonu.parse_opt line with
            | None -> ()
            | Some json -> (
                match !header with
                | None -> header := header_of_json json
                | Some _ -> ( match parse_record json with Some r -> records := r :: !records | None -> ())))
        lines;
      Option.map
        (fun header ->
          let records = List.rev !records in
          let items =
            List.filter_map (function Item i -> Some i | _ -> None) records
          in
          let last_selection =
            List.fold_left
              (fun acc -> function Selection_record s -> s | _ -> acc)
              header.selection records
          in
          { path; header; records; items; last_selection })
        !header

(* Whether [path] ends with a newline. A daemon that dies mid-write can leave a partial line, and
   a record appended after it would be glued onto the fragment and lost, so [append_line] starts a
   fresh line first. A missing or unreadable file counts as newline-terminated. *)
let ends_with_newline path =
  match (try Some (Unix.openfile path [ Unix.O_RDONLY ] 0) with Unix.Unix_error _ -> None) with
  | None -> true
  | Some fd ->
      Fun.protect
        ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
        (fun () ->
          try
            let size = (Unix.fstat fd).Unix.st_size in
            if size = 0 then true
            else begin
              ignore (Unix.lseek fd (size - 1) Unix.SEEK_SET);
              let byte = Bytes.create 1 in
              Unix.read fd byte 0 1 = 1 && Bytes.get byte 0 = '\n'
            end
          with Unix.Unix_error _ -> true)

let append_line path json =
  let line = Jsonu.to_string json ^ "\n" in
  let fd = Unix.openfile path [ Unix.O_WRONLY; Unix.O_APPEND; Unix.O_CREAT ] 0o600 in
  Fun.protect
    ~finally:(fun () -> try Unix.close fd with Unix.Unix_error _ -> ())
    (fun () ->
      Unix.fchmod fd 0o600;
      let oc = Unix.out_channel_of_descr fd in
      set_binary_mode_out oc true;
      if not (ends_with_newline path) then output_char oc '\n';
      output_string oc line;
      flush oc;
      close_out oc)

let create ~cwd ~selection =
  let dir = Paths.sessions_dir ~cwd in
  Paths.mkdir_p dir;
  (try Unix.chmod dir 0o700 with Unix.Unix_error _ -> ());
  let retained = Config.int (Config.load ()) "session_retention_days" in
  if retained > 0 then Paths.prune_old_files ~days:retained dir;
  let id = new_id () in
  let timestamp = now_timestamp () in
  let header =
    {
      version = 1;
      agentd_version = Version.version;
      id;
      timestamp;
      cwd;
      selection = Selection.normalize selection;
    }
  in
  let path = Filename.concat dir (Printf.sprintf "%s_%s.jsonl" timestamp id) in
  append_line path (header_to_json header);
  (path, header)

let append_record path record = append_line path (record_to_json record)

let is_uuid_prefix prefix id =
  String.length prefix <= String.length id && String.sub id 0 (String.length prefix) = prefix

let session_files ~cwd =
  let dir = Paths.sessions_dir ~cwd in
  match (try Some (Sys.readdir dir) with Sys_error _ -> None) with
  | None -> []
  | Some names ->
      Array.to_list names
      |> List.filter (fun n -> Filename.check_suffix n ".jsonl")
      |> List.map (fun n -> Filename.concat dir n)

let list ~cwd =
  session_files ~cwd
  |> List.filter_map parse_file
  |> List.sort (fun a b ->
         let ta = (try (Unix.stat a.path).Unix.st_mtime with _ -> 0.) in
         let tb = (try (Unix.stat b.path).Unix.st_mtime with _ -> 0.) in
         if ta <> tb then compare tb ta else compare b.header.timestamp a.header.timestamp)

let find ~cwd prefix =
  let matches =
    List.filter
      (fun loaded -> is_uuid_prefix prefix loaded.header.id)
      (list ~cwd)
  in
  match matches with [ one ] -> Some one | first :: _ -> Some first | [] -> None

let newest ~cwd = match list ~cwd with first :: _ -> Some first | [] -> None

(* The first prompt the user typed in a session, skipping synthetic records such as compaction
   seeds and task notes. *)
let first_prompt (items : Types.item list) =
  List.find_map
    (function Types.User { text; origin = None } -> Some text | _ -> None)
    items

(* How many prompts the user typed in a session. *)
let user_turns (items : Types.item list) =
  List.length
    (List.filter (function Types.User { origin = None; _ } -> true | _ -> false) items)

let total_usage (items : Types.item list) : Types.usage * float option =
  let usage =
    List.fold_left
      (fun acc -> function
        | Types.Turn_usage { usage; _ } -> Types.add_usage acc usage.usage
        | _ -> acc)
      Types.empty_usage items
  in
  let cost =
    List.fold_left
      (fun acc -> function
        | Types.Turn_usage { usage; _ } ->
            Types.add_opt ( +. ) acc
              (match usage.Types.cost_total with
               | Some _ as c -> c
               | None -> usage.Types.usage.cost)
        | _ -> acc)
      None items
  in
  (usage, cost)
