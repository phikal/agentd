(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Tool definitions and local execution: read, write, edit, bash, wait, subagent, message,
   messages, and agents.

   File tools resolve relative paths against the session directory; when another daemon inhabits the
   target path, the serving daemon forwards the call to that daemon instead of touching the file
   itself. [bash] runs commands in the session directory with combined stdout and stderr. A
   command that outlives its timeout detaches into a background task rather than being killed;
   [wait] collects its output or kills it, and background
   tasks are bound to the session that started them. [no_tasks] disables background tasks and
   wait. The subagent tools delegate work to temporary daemons rooted at subdirectories and
   exchange messages between agents in the same group; [no_subagents] disables them. *)

type param_kind = String | Integer | Boolean | Array of param list

and param = {
  name : string;
  kind : param_kind;
  required : bool;
  description : string;
  minimum : int option;
}

type cluster = {
  self_id : string;
  self_name : string;
  (* Spawn a temporary subagent rooted at [path]. Returns its id and a one-line description. *)
  spawn :
    cwd:string ->
    cfg:Config.t ->
    selection:Selection.t ->
    session_id:string ->
    path:string ->
    prompt:string ->
    name:string option ->
    (string * string, string) result;
  (* Wait on a subagent by id or name; [None] means no such subagent. *)
  wait :
    cancel:Cancel.t -> id:string -> timeout_ms:int -> slice_ms:int -> kill:bool -> string option;
  send : to_:string -> text:string -> (string, string) result;
  (* Pending messages and finished-subagent reports, as formatted lines. *)
  receive : session_id:string -> string list;
  members : unit -> string;
}

type t = {
  name : string;
  description : string;
  params : param list;
  run : ctx -> string -> string;
}

and ctx = {
  env : Eio_unix.Stdenv.base;
  sw : Eio.Switch.t;
  cwd : string;
  root : string;
  session_id : string;
  tasks : Task.registry;
  cfg : Config.t;
  selection : Selection.t;
  model : string;
  cancel : Cancel.t;
  remote : path:string -> tool:string -> args:string -> string option;
  cluster : cluster option;
}

let param ?minimum ?(required = false) name kind description =
  { name; kind; required; description; minimum }

let rec param_schema param : Jsonu.t =
  let type_field =
    match param.kind with
    | String -> "string"
    | Integer -> "integer"
    | Boolean -> "boolean"
    | Array _ -> "array"
  in
  let items_field =
    match param.kind with
    | Array items ->
        let required =
          if List.exists (fun p -> p.required) items then
            Jsonu.field "required"
              (`List
                 (List.filter_map
                    (fun p -> if p.required then Some (`String p.name) else None)
                    items))
          else []
        in
        [
          Jsonu.field "items"
            (Jsonu.obj
               ([
                  Jsonu.field "type" (`String "object");
                  Jsonu.field "properties" (properties_of_params items);
                ]
               @ [ required ]));
        ]
    | _ -> []
  in
  Jsonu.obj
    ([ Jsonu.field "type" (`String type_field) ]
    @ items_field
    @ [ Jsonu.field "description" (`String param.description) ]
    @ match param.minimum with Some m -> [ Jsonu.field "minimum" (`Int m) ] | None -> [])

and properties_of_params (params : param list) : Jsonu.t =
  Jsonu.obj (List.map (fun (p : param) -> Jsonu.field p.name (param_schema p)) params)

let schema_of_tool (tool : t) : Jsonu.t =
  let required =
    if List.exists (fun p -> p.required) tool.params then
      Jsonu.field "required"
        (`List
           (List.filter_map (fun (p : param) -> if p.required then Some (`String p.name) else None) tool.params))
    else []
  in
  Jsonu.obj
    ([
       Jsonu.field "type" (`String "object");
       Jsonu.field "properties" (properties_of_params tool.params);
     ]
    @ [ required ])

(* ---- Argument helpers ---- *)

let parse_args args =
  match Jsonu.parse_opt args with
  | Some (`Assoc _ as json) -> Ok json
  | Some _ -> Error "arguments must be a JSON object"
  | None -> if String.trim args = "" then Ok (`Assoc []) else Error "invalid JSON arguments"

let get_string_arg name json =
  match Jsonu.get_string name json with
  | Some s -> Ok s
  | None -> Error (Printf.sprintf "missing '%s' argument" name)

let get_optional_int name json =
  match Jsonu.member name json with
  | None -> Ok None
  | Some value -> (
      match Jsonu.int value with
      | Some i -> Ok (Some i)
      | None -> Error (Printf.sprintf "'%s' must be an integer" name))

let get_optional_bool name json =
  match Jsonu.member name json with
  | None -> Ok None
  | Some value -> (
      match Jsonu.bool value with
      | Some b -> Ok (Some b)
      | None -> Error (Printf.sprintf "'%s' must be a boolean" name))

let get_optional_string name json =
  match Jsonu.member name json with
  | None | Some `Null -> Ok None
  | Some value -> (
      match Jsonu.string value with
      | Some s -> Ok (Some s)
      | None -> Error (Printf.sprintf "'%s' must be a string" name))

let display_tool_path ctx path =
  if Paths.is_subpath ~root:ctx.cwd path then
    let rel =
      let root =
        if String.length ctx.cwd > 1 && ctx.cwd.[String.length ctx.cwd - 1] = '/' then
          String.sub ctx.cwd 0 (String.length ctx.cwd - 1)
        else ctx.cwd
      in
      String.sub path (String.length root) (String.length path - String.length root)
    in
    if rel = "" then "." else if rel.[0] = '/' then String.sub rel 1 (String.length rel - 1) else rel
  else Paths.display_path path

let text_stats content =
  let len = String.length content in
  let lines =
    if len = 0 then 0
    else
      let count = ref 1 in
      String.iter (fun c -> if c = '\n' then incr count) content;
      if content.[len - 1] = '\n' then !count - 1 else !count
  in
  (lines, len)

(* ---- read ---- *)

let is_binary content =
  let limit = min (String.length content) 8000 in
  let found = ref false in
  let i = ref 0 in
  while !i < limit && not !found do
    if content.[!i] = '\000' then found := true;
    incr i
  done;
  !found

let read_tool ctx args =
  match parse_args args with
  | Error e -> e
  | Ok json -> (
      match (get_string_arg "path" json, get_optional_int "offset" json, get_optional_int "limit" json) with
      | Error e, _, _ | _, Error e, _ | _, _, Error e -> e
      | Ok raw_path, Ok offset, Ok limit -> (
          match ctx.remote ~path:(Paths.resolve ~cwd:ctx.cwd raw_path) ~tool:"read" ~args with
          | Some output -> output
          | None -> (
              let path = Paths.resolve ~cwd:ctx.cwd raw_path in
              let display = display_tool_path ctx path in
              (* Check before reading: opening a directory succeeds on Linux, but reading it fails,
                 so [read_file_opt] would report a directory as an unreadable file. *)
              if (try Sys.is_directory path with Sys_error _ -> false) then
                Printf.sprintf "read: %s: is a directory" display
              else
                match Paths.read_file_opt path with
                | None -> Printf.sprintf "read: %s: cannot read file" display
                | Some content ->
                    if is_binary content then
                      Printf.sprintf "read: %s: binary file (not shown)" display
                    else
                      let lines = String.split_on_char '\n' content in
                      let lines =
                        if content <> "" && content.[String.length content - 1] = '\n' then
                          List.rev (List.tl (List.rev lines))
                        else lines
                      in
                      let total = List.length lines in
                      let start =
                        match offset with
                        | Some o when o >= 1 -> o - 1
                        | Some _ -> max_int (* invalid handled below *)
                        | None -> 0
                      in
                      if (match offset with Some o when o < 1 -> true | _ -> false) then
                        "'offset' must be >= 1"
                      else if (match limit with Some l when l < 1 -> true | _ -> false) then
                        "'limit' must be >= 1"
                      else if start >= total && total > 0 then
                        Printf.sprintf "%s has %d lines; offset %d is past the end" display total
                          (start + 1)
                      else
                        let selected =
                          match limit with
                          | Some l -> List.filteri (fun i _ -> i >= start && i < start + l) lines
                          | None -> List.filteri (fun i _ -> i >= start) lines
                        in
                        let buf = Buffer.create 4096 in
                        List.iteri
                          (fun i line ->
                            Buffer.add_string buf
                              (Printf.sprintf "%6d->%s\n" (start + i + 1) line))
                          selected;
                        if Buffer.length buf = 0 && total = 0 then ""
                        else Buffer.contents buf)))

let read_description =
  "Read a file from disk and return its contents in `cat -n` style: each line is prefixed with \
   its 1-indexed line number, a -> arrow, then the line's content. The prefix is presentation \
   only - it is NOT part of the file on disk; do not include it in `edit` tool \
   `old_string`/`new_string` arguments. Optional 1-indexed line `offset` and `limit` slice a \
   range; without them, the whole file is returned."

let read_params =
  [
    param ~required:true "path" String "Path to the file.";
    param ~minimum:1 "offset" Integer "1-indexed first line to return. Default 1.";
    param ~minimum:1 "limit" Integer "Maximum number of lines to return. Default: to EOF.";
  ]

(* ---- diffs ---- *)

(* Unified diffs come from diff(1) rather than from a diff of our own. The old and new contents
   are written to two temporary files and handed to [diff -u -a -L a/<path> -L b/<path>], whose
   output is the result; no shell is involved. [Some ""] means the contents are identical, and
   [None] means diff(1) could not be run, so callers can tell "nothing changed" apart from "no
   diff to show". *)

let with_temp_file ~content f =
  let path = Filename.temp_file "agentd-diff-" ".txt" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove path with Sys_error _ -> ())
    (fun () ->
      Paths.write_file path content;
      f path)

let unified ~(env : Eio_unix.Stdenv.base) ~old_path ~new_path ~old_text ~new_text =
  if old_text = new_text then Some ""
  else
    with_temp_file ~content:old_text (fun old_file ->
        with_temp_file ~content:new_text (fun new_file ->
            let args =
              [
                "diff";
                "-u";
                "-a";
                "-L";
                "a/" ^ old_path;
                "-L";
                "b/" ^ new_path;
                old_file;
                new_file;
              ]
            in
            try
              (* diff(1) exits 1 when the files differ, which is the ordinary case here. *)
              Some
                (Eio.Process.parse_out (Eio.Stdenv.process_mgr env) Eio.Buf_read.take_all
                   ~stderr:Eio.Flow.null ~is_success:(fun code -> code <= 1) args)
            with
            | Eio.Cancel.Cancelled _ as exn -> raise exn
            | _ -> None))

(* ---- write ---- *)

let sandbox_write_denied ctx action path =
  if Sandbox.write_allowed ctx.cfg ~root:ctx.root ~cwd:ctx.cwd path then None
  else
    let cache =
      match Paths.ensure_docs_cache_dir () with
      | Some dir ->
          Printf.sprintf " and the documentation cache %s"
            (display_tool_path ctx (Paths.canonical dir))
      | None -> ""
    in
    Some
      (Printf.sprintf "%s: %s: write denied: sandbox confines writes to %s%s" action
         (display_tool_path ctx path)
         (display_tool_path ctx (Paths.canonical ctx.root))
         cache)

let write_denied ctx action path =
  match sandbox_write_denied ctx action path with
  | Some denied -> Some denied
  | None when Paths.editor_lock path ->
      Some
        (Printf.sprintf "%s: %s: write denied: editor lock or swap file" action
           (display_tool_path ctx path))
  | None -> None

let write_tool ctx args =
  match parse_args args with
  | Error e -> e
  | Ok json -> (
      match (get_string_arg "path" json, get_string_arg "content" json) with
      | Error e, _ | _, Error e -> e
      | Ok raw_path, Ok content -> (
          let path = Paths.resolve ~cwd:ctx.cwd raw_path in
          (* Check before forwarding: the inhabiting daemon only confines writes to its root. *)
          match write_denied ctx "write" path with
          | Some denied -> denied
          | None -> (
              match ctx.remote ~path ~tool:"write" ~args with
              | Some output -> output
              | None -> (
              let existed = Sys.file_exists path in
              let old = if existed then Option.value (Paths.read_file_opt path) ~default:"" else "" in
              let failure =
                try
                  Paths.write_file_atomic ~shared:true path content;
                  None
                with Sys_error _ | Unix.Unix_error _ ->
                  Some (Printf.sprintf "write: %s: cannot write file" (display_tool_path ctx path))
              in
              match failure with
              | Some e -> e
              | None ->
                  let lines, bytes = text_stats content in
                  let shown = display_tool_path ctx path in
                  if not existed then
                    Printf.sprintf "created %s (%d line%s, %d byte%s)" shown lines
                      (if lines = 1 then "" else "s") bytes
                      (if bytes = 1 then "" else "s")
                  else
                    let summary =
                      Printf.sprintf "%d line%s, %d byte%s" lines
                        (if lines = 1 then "" else "s")
                        bytes
                        (if bytes = 1 then "" else "s")
                    in
                    match
                      unified ~env:ctx.env ~old_path:shown ~new_path:shown ~old_text:old
                        ~new_text:content
                    with
                    | Some "" -> Printf.sprintf "wrote %s (unchanged)" shown
                    | Some diff -> Printf.sprintf "wrote %s (%s)\n%s" shown summary diff
                    (* diff(1) unavailable: the summary line still reports the write. *)
                    | None -> Printf.sprintf "wrote %s (%s)" shown summary))))

let write_description =
  "Write a file, replacing it entirely (creating it if needed). Parent directories are created \
   automatically."

let write_params =
  [
    param ~required:true "path" String "Path to the file.";
    param ~required:true "content" String "Full new contents of the file.";
  ]

(* ---- edit ---- *)

let count_occurrences content search =
  let n = String.length content and m = String.length search in
  if m = 0 || m > n then 0
  else
    let count = ref 0 in
    let offset = ref 0 in
    while !offset + m <= n do
      if String.sub content !offset m = search then begin
        incr count;
        offset := !offset + m
      end
      else incr offset
    done;
    !count

let replace_occurrences content search replacement =
  let n = String.length content and m = String.length search in
  let buf = Buffer.create n in
  let offset = ref 0 in
  while !offset + m <= n do
    if String.sub content !offset m = search then begin
      Buffer.add_string buf replacement;
      offset := !offset + m
    end
    else begin
      Buffer.add_char buf content.[!offset];
      incr offset
    end
  done;
  if !offset < n then Buffer.add_substring buf content !offset (n - !offset);
  Buffer.contents buf

let apply_single_edit content ~old_string ~new_string ~replace_all =
  if old_string = "" then Error "old_string must not be empty"
  else
    let count = count_occurrences content old_string in
    if count = 0 then Error "old_string was not found in the file"
    else if count > 1 && not replace_all then
      Error
        (Printf.sprintf
           "old_string matched %d times; make it unique or set replace_all to true" count)
    else if replace_all then Ok (replace_occurrences content old_string new_string)
    else
      let replacement =
        let buf = Buffer.create (String.length content) in
        let n = String.length content and m = String.length old_string in
        let offset = ref 0 in
        let done_ = ref false in
        while !offset + m <= n do
          if (not !done_) && String.sub content !offset m = old_string then begin
            Buffer.add_string buf new_string;
            offset := !offset + m;
            done_ := true
          end
          else begin
            Buffer.add_char buf content.[!offset];
            incr offset
          end
        done;
        if !offset < n then Buffer.add_substring buf content !offset (n - !offset);
        Buffer.contents buf
      in
      Ok replacement

let edit_items json =
  match Jsonu.get_list "edits" json with
  | Some items ->
      let parsed =
        List.map
          (fun item ->
            match
              ( Jsonu.get_string "old_string" item,
                Jsonu.get_string "new_string" item,
                Jsonu.get_bool "replace_all" item )
            with
            | Some old_string, Some new_string, replace_all ->
                Ok (old_string, new_string, Option.value replace_all ~default:false)
            | _ -> Error "each edit must have old_string and new_string strings")
          items
      in
      (match List.find_opt (function Error _ -> true | Ok _ -> false) parsed with
       | Some (Error e) -> Error e
       | _ -> Ok (List.filter_map (function Ok x -> Some x | Error _ -> None) parsed))
  | None -> (
      match (Jsonu.get_string "old_string" json, Jsonu.get_string "new_string" json) with
      | Some old_string, Some new_string ->
          Ok [ (old_string, new_string, Option.value (Jsonu.get_bool "replace_all" json) ~default:false) ]
      | _ -> Error "provide old_string and new_string, or an edits array")

let edit_tool ctx args =
  match parse_args args with
  | Error e -> e
  | Ok json -> (
      match (get_string_arg "path" json, edit_items json) with
      | Error e, _ | _, Error e -> e
      | Ok raw_path, Ok edits -> (
          let path = Paths.resolve ~cwd:ctx.cwd raw_path in
          (* Check before forwarding: the inhabiting daemon only confines writes to its root. *)
          match write_denied ctx "edit" path with
          | Some denied -> denied
          | None -> (
              match ctx.remote ~path ~tool:"edit" ~args with
              | Some output -> output
              | None -> (
              match Paths.read_file_opt path with
              | None -> Printf.sprintf "edit: %s: cannot read file" (display_tool_path ctx path)
              | Some old ->
                  if String.length old > 4 * 1024 * 1024 then
                    Printf.sprintf "edit: %s: file is too large to edit" (display_tool_path ctx path)
                  else
                    let rec apply content = function
                      | [] -> Ok content
                      | (old_string, new_string, replace_all) :: rest -> (
                          match apply_single_edit content ~old_string ~new_string ~replace_all with
                          | Error e -> Error e
                          | Ok next -> apply next rest)
                    in
                    match apply old edits with
                    | Error e -> Printf.sprintf "edit failed (file unchanged): %s" e
                    | Ok updated -> (
                        let failure =
                          try
                            Paths.write_file_atomic ~shared:true path updated;
                            None
                          with Sys_error _ | Unix.Unix_error _ ->
                            Some
                              (Printf.sprintf "edit: %s: cannot write file"
                                 (display_tool_path ctx path))
                        in
                        match failure with
                        | Some e -> e
                        | None ->
                            let shown = display_tool_path ctx path in
                            (match
                               unified ~env:ctx.env ~old_path:shown ~new_path:shown
                                 ~old_text:old ~new_text:updated
                             with
                            | Some "" -> Printf.sprintf "edited %s (no change)" shown
                            | Some diff -> Printf.sprintf "edited %s\n%s" shown diff
                            (* diff(1) unavailable: the file was still edited. *)
                            | None -> Printf.sprintf "edited %s" shown))))))

let edit_description =
  "Replace exact strings in a file: one with `old_string` and `new_string`, or several with \
   `edits`, which apply in order, each to the result of the ones before it, and together: if any \
   fails, the file is left unchanged. Make every change to one file in one call. Each \
   `old_string` must match a byte sequence in the file exactly once unless its `replace_all` is \
   true; keep it short but unique, and merge changes to nearby lines into one edit. The `read` \
   tool prefixes each line with a line number and a -> arrow for display; that prefix is NOT \
   part of the file on disk, so do not include it in `old_string` or `new_string`. Returns a \
   unified diff of the change."

let edit_item_params =
  [
    param ~required:true "old_string" String "Exact text to find. Must be unique unless replace_all is set.";
    param ~required:true "new_string" String "Replacement text.";
    param "replace_all" Boolean "Replace every occurrence instead of requiring uniqueness.";
  ]

let edit_params =
  [
    param ~required:true "path" String "Path to the file.";
    param "old_string" String "Exact text to find, for a single edit. Must be unique unless replace_all is set.";
    param "new_string" String "Replacement text, for a single edit.";
    param "replace_all" Boolean "Replace every occurrence instead of requiring uniqueness.";
    param "edits" (Array edit_item_params)
      "Several replacements to make in order, instead of old_string and new_string.";
  ]

(* ---- bash ---- *)

let format_bash_result task =
  let output = Task.take_output task in
  let status = Eio.Mutex.use_ro task.mutex (fun () -> task.status) in
  match status with
  | Task.Running -> if output = "" then "" else output
  | Task.Exited 0 -> if output = "" then "(no output)" else output
  | Task.Exited n ->
      let prefix = if output = "" then "" else output ^ "\n" in
      Printf.sprintf "%s[exit %d]" prefix n
  | Task.Signaled s ->
      let prefix = if output = "" then "" else output ^ "\n" in
      Printf.sprintf "%s[signal %s]" prefix (Child.signal_name s)

let wait_with_cancel ~ctx ~deadline task =
  try
    Task.wait_until ~clock:(Eio.Stdenv.clock ctx.env) ~cancel:ctx.cancel ~deadline task
  with Cancel.Cancelled ->
    Task.signal_group task Sys.sigkill;
    raise Cancel.Cancelled

(* Commits made through the bash tool are authored by the model that made them, so history
   names the model the same way the session file does, never the daemon that ran it; the
   committer stays the repository's configured Git user. [git.author_name] and
   [git.author_email] override the author when set. *)
let git_author_env ~model cfg =
  match Config.git_commit_author ~model cfg with
  | Some (name, email) -> [ ("GIT_AUTHOR_NAME", name); ("GIT_AUTHOR_EMAIL", email) ]
  | None -> []

(* When the sandbox confines the filesystem it hides the user's Git configuration, so Git would
   fall back to the account database for the committer. Resolve the identity outside the sandbox
   and pass it in as GIT_COMMITTER_NAME and GIT_COMMITTER_EMAIL; the daemon reads the same
   configuration for the prompt's Co-authored-by trailer. Outside a repository the command may
   initialize one and configure its own user, which the environment would take precedence over,
   and the prompt does not name the co-author there either. *)
let git_committer_env ~cwd cfg =
  if (not (Sandbox.enabled cfg)) || Prompt.git_root cwd = None then []
  else
    match Prompt.git_user_identity ~cwd with
    | Some (name, email) -> [ ("GIT_COMMITTER_NAME", name); ("GIT_COMMITTER_EMAIL", email) ]
    | None -> []

let bash_tool ctx args =
  match parse_args args with
  | Error e -> e
  | Ok json -> (
      match
        ( get_string_arg "command" json,
          get_optional_int "timeout_seconds" json,
          get_optional_bool "background" json,
          get_optional_string "name" json )
      with
      | Error e, _, _, _ | _, Error e, _, _ | _, _, Error e, _ | _, _, _, Error e -> e
      | Ok command, Ok timeout_seconds, Ok background, Ok name ->
          if String.trim command = "" then "missing 'command' argument"
          else
            let no_tasks = Config.bool ctx.cfg "no_tasks" in
            let background = Option.value background ~default:false in
            let name = match name with Some "" -> None | other -> other in
            let name =
              if no_tasks then None
              else name
            in
            let error =
              if no_tasks && background then Some "background tasks are disabled; run the command synchronously"
              else if background && Task.running_count ctx.tasks >= ctx.tasks.max_running then
                Some (Printf.sprintf "too many running tasks (max %d): wait on or kill one first" ctx.tasks.max_running)
              else
                match (match name with Some n -> (match Task.validate_name ctx.tasks n with Error e -> Some e | Ok () -> None) | None -> None) with
                | Some e -> Some e
                | None -> (
                    match timeout_seconds with
                    | Some s when s < 1 -> Some "'timeout_seconds' must be >= 1"
                    | Some s -> (
                        let requested = s * 1000 in
                        let max_ms = Config.duration_ms ctx.cfg "bash.timeout_max" in
                        if max_ms > 0 && requested > max_ms then None else None)
                    | None -> None)
            in
            match error with
            | Some e -> e
            | None ->
                let timeout_ms =
                  match timeout_seconds with
                  | Some s ->
                      let requested = s * 1000 in
                      let max_ms = Config.duration_ms ctx.cfg "bash.timeout_max" in
                      if max_ms > 0 && requested > max_ms then max_ms else requested
                  | None -> Config.duration_ms ctx.cfg "bash.timeout"
                in
                (match Task.prepare_command ~root:ctx.root ~cfg:ctx.cfg ~cwd:ctx.cwd ~command with
                | Error message -> message
                | Ok (executable, argv) ->
                let task = Task.create_task ~registry:ctx.tasks ~session_id:ctx.session_id ?name ~command () in
                Task.launch ~cfg:ctx.cfg ~executable ~argv
                  ~env_overrides:
                    (git_author_env ~model:ctx.model ctx.cfg
                    @ git_committer_env ~cwd:ctx.cwd ctx.cfg)
                  ~env:ctx.env ~daemon_sw:ctx.sw ~cwd:ctx.cwd ~task;
                let registered = ref false in
                let register () =
                  if not !registered then begin
                    Task.register ctx.tasks task;
                    registered := true
                  end
                in
                let clock = Eio.Stdenv.clock ctx.env in
                if background then begin
                  register ();
                  let deadline = Eio.Time.now clock +. 0.3 in
                  wait_with_cancel ~ctx ~deadline task;
                  if Task.is_running task then
                    let label =
                      match task.name with
                      | Some n -> Printf.sprintf "%s (%s)" n task.id
                      | None -> task.id
                    in
                    let output = Task.take_output task in
                    let notice =
                      Printf.sprintf "started background task %s; use wait to collect output" label
                    in
                    if output = "" then notice else notice ^ "\n" ^ output
                  else begin
                    let result = format_bash_result task in
                    Task.unregister ctx.tasks task;
                    registered := false;
                    result
                  end
                end
                else begin
                  let deadline = Eio.Time.now clock +. (float_of_int timeout_ms /. 1000.) in
                  (try wait_with_cancel ~ctx ~deadline task with Cancel.Cancelled ->
                     Task.unregister ctx.tasks task;
                     raise Cancel.Cancelled);
                  if Task.is_running task then begin
                    register ();
                    let seconds = Printf.sprintf "%.0fs" (float_of_int timeout_ms /. 1000.) in
                    let output = Task.take_output task in
                    let notice =
                      Printf.sprintf
                        "command still running after %s; started background task %s (use wait to collect output)"
                        seconds task.id
                    in
                    if output = "" then notice else notice ^ "\n" ^ output
                  end
                  else format_bash_result task
                end))

let bash_description ?(sandbox = false) ?(network_disabled = false) ~tasks () =
  let common =
    "Run a shell command via bash -c (POSIX sh -c where bash is unavailable). Returns combined \
     stdout+stderr plus exit code. Prefer the native read/edit/write tools for ordinary file \
     reads and edits.\n\nRules:\n- Each call starts in the working directory listed under `# \
     Environment`; `cd` does not persist across calls.\n"
  in
  let body =
    if tasks then
      common
      ^ "- Usually omit `timeout_seconds`: a command that outlives the default timeout is not \
         killed - it detaches into a background task, and its output so far is returned with the \
         wait hint.\n\
         - Prefer synchronous calls when you need the result before doing anything else, including \
         builds and tests. Use `background` for work you can overlap with other work or persistent \
         processes such as servers and watchers: the call returns the output produced during a \
         brief initial window and the command continues as a task. If you would immediately wait \
         for it, leaving `background` unset is simpler. No trailing `&`: the task tracks the shell, and \
         processes orphaned by an exited shell are killed."
    else
      common
      ^ "- Default timeout is 120s; pass `timeout_seconds` for slow commands (test suites, \
         builds). The harness enforces a hard ceiling."
  in
  let body =
    if sandbox then
      body
      ^ "\n- The filesystem sandbox keeps the directory tree inhabited by the daemon (which \
         contains the session working directory), /tmp, any directories listed in \
         `sandbox.writable`, and the shared documentation cache named in the Environment section \
         writable; only system directories and any listed in `sandbox.unveil` are readable, so \
         commands that read or write elsewhere fail."
    else body
  in
  if network_disabled then
    body
    ^ "\n- Network access is disabled: commands that reach the network fail."
  else body

let bash_params ~tasks =
  [
    param ~required:true "command" String "Shell command to run.";
    param ~minimum:1 "timeout_seconds" Integer
      ("Optional override of the default timeout; on expiry the command detaches into a \
        background task instead of dying. The harness clamps to a configured maximum.");
  ]
  @ (if tasks then
       [
         param "background" Boolean
           "Run as a background task; usually leave unset if you would wait immediately. Returns \
            after a brief initial-output window while the command keeps running; \
            `timeout_seconds` is ignored. A command that finishes within the window returns \
            synchronously and creates no task.";
         param "name" String
           "Optional short task name used instead of the automatic id if the command detaches \
            (letters/digits/-/_, max 32 chars, e.g. \"tests\").";
       ]
     else [])

(* ---- subagents and agent messages ---- *)

let subagent_description =
  "Delegate a task to a temporary subagent: a daemon rooted at a subdirectory of this agent's \
   root that receives [prompt] with the same provider/model selection. It shares the agent group \
   with this agent and its siblings, so it can use the message, messages, and agents tools and \
   receives messages at turn boundaries. By default the call waits for the subagent to finish \
   and returns its final report; with background=true it returns immediately with an id for \
   wait. The temporary daemon is stopped when its delegated prompt finishes. The path must be an \
   existing subdirectory of this daemon's root that no other daemon inhabits."

let subagent_params =
  [
    param ~required:true "path" String
      "Existing subdirectory to delegate, relative to the current working directory.";
    param ~required:true "prompt" String "Task instructions for the subagent.";
    param "name" String
      "Short agent name used to address it in messages; defaults to its path relative to the \
       group leader.";
    param "background" Boolean
      "Return after starting the subagent instead of waiting for it; collect its result with \
       wait.";
    param ~minimum:1 "timeout_seconds" Integer
      "For a foreground subagent, how long to wait before returning its running status; default \
       is the subagent.wait_timeout setting.";
  ]

let subagent_tool ctx args =
  match parse_args args with
  | Error e -> e
  | Ok json -> (
      match
        ( get_string_arg "path" json,
          get_string_arg "prompt" json,
          get_optional_string "name" json,
          get_optional_bool "background" json,
          get_optional_int "timeout_seconds" json )
      with
      | Error e, _, _, _, _
      | _, Error e, _, _, _
      | _, _, Error e, _, _
      | _, _, _, Error e, _
      | _, _, _, _, Error e -> e
      | Ok path, Ok prompt, Ok name, Ok background, Ok timeout_seconds ->
          if String.trim prompt = "" then "'prompt' must not be empty"
          else if match timeout_seconds with Some s when s < 1 -> true | _ -> false then
            "'timeout_seconds' must be >= 1"
          else
            let name =
              match name with Some n when String.trim n = "" -> None | other -> other
            in
            match ctx.cluster with
            | None -> "subagents are not available"
            | Some cluster -> (
                match
                  cluster.spawn ~cwd:ctx.cwd ~cfg:ctx.cfg ~selection:ctx.selection
                    ~session_id:ctx.session_id ~path ~prompt ~name
                with
                | Error message -> "subagent failed: " ^ message
                | Ok (id, description) ->
                    if Option.value background ~default:false then
                      Printf.sprintf "%s; use wait with id \"%s\" to collect its result"
                        description id
                    else
                      let timeout_ms =
                        match timeout_seconds with
                        | Some seconds -> seconds * 1000
                        | None -> Config.duration_ms ctx.cfg "subagent.wait_timeout"
                      in
                      (match
                         cluster.wait ~cancel:ctx.cancel ~id ~timeout_ms ~slice_ms:0 ~kill:false
                       with
                      | Some report -> report
                      | None -> "no such subagent: " ^ id)))

let message_description =
  "Send a message to another agent in the same group of daemons rooted at a common ancestor. \
   [to] is an agent name or id (a unique id prefix works), \"parent\" for the daemon that \
   spawned or contains this one, or \"all\" (or \"*\") to broadcast to every other agent. The \
   recipient reads the message with the messages tool or receives it as an agent note at its \
   next turn boundary."

let message_params =
  [
    param ~required:true "to" String
      "Recipient agent name or id, \"parent\", or \"all\" for the whole group.";
    param ~required:true "text" String "Message text.";
  ]

let message_tool ctx args =
  match parse_args args with
  | Error e -> e
  | Ok json -> (
      match (get_string_arg "to" json, get_string_arg "text" json) with
      | Error e, _ | _, Error e -> e
      | Ok to_, Ok text ->
          if String.trim text = "" then "'text' must not be empty"
          else
            match ctx.cluster with
            | None -> "subagents are not available"
            | Some cluster -> (
                match cluster.send ~to_ ~text with
                | Ok confirmation -> confirmation
                | Error message -> "message failed: " ^ message))

let messages_description =
  "Read and clear pending messages and finished-subagent reports for this agent. Messages from \
   other agents in the group are also injected automatically as agent notes at turn boundaries; \
   use this tool to collect a reply without ending the turn. With timeout_seconds, wait that \
   long for a message to arrive instead of returning immediately."

let messages_params =
  [
    param ~minimum:0 "timeout_seconds" Integer
      "Maximum seconds to wait for a message; default 0 checks without waiting.";
  ]

let messages_tool ctx args =
  match parse_args args with
  | Error e -> e
  | Ok json -> (
      match get_optional_int "timeout_seconds" json with
      | Error e -> e
      | Ok timeout_seconds ->
          let timeout_ms =
            match timeout_seconds with Some s when s < 0 -> -1 | Some s -> s * 1000 | None -> 0
          in
          if timeout_ms < 0 then "'timeout_seconds' must be an integer >= 0"
          else
            match ctx.cluster with
            | None -> "subagents are not available"
            | Some cluster ->
                let clock = Eio.Stdenv.clock ctx.env in
                let deadline = Eio.Time.now clock +. (float_of_int timeout_ms /. 1000.) in
                let rec loop () =
                  Cancel.check ctx.cancel;
                  let received = cluster.receive ~session_id:ctx.session_id in
                  if received <> [] then received
                  else if Eio.Time.now clock >= deadline then []
                  else begin
                    Eio.Time.sleep clock 0.1;
                    loop ()
                  end
                in
                (match loop () with
                | [] -> "no messages"
                | messages -> String.concat "\n" messages))

let agents_description =
  "List the agents in this agent's group: the daemons rooted at the group leader and at nested \
   subdirectories, including spawned subagents. Each entry shows whether it is this agent, its \
   name, its daemon id, its directory root, and its parent agent."

let agents_tool ctx _args =
  match ctx.cluster with
  | None -> "subagents are not available"
  | Some cluster -> cluster.members ()

(* ---- wait ---- *)

let wait_description =
  "Wait on one background task or subagent; returns the output it produced since you last saw \
   it plus its status.\n\nReturns immediately for an already-finished task or subagent (this is \
   also how you collect one announced as finished). While the target is still running, the call \
   returns early when the task produces new output, when a different task or subagent finishes, \
   or after a short wait slice so you can check that it is still making progress; call wait \
   again to keep waiting. Wait on the one whose result you need next; do not poll in a loop of \
   short waits.\n\nWith `kill`, the task is stopped (SIGTERM, then SIGKILL after a \
   grace period) and its final output is returned; for a subagent its cancellation is requested \
   and its temporary daemon stopped. Add `timeout_seconds` to first give it that long to finish \
   on its own."

let wait_params =
  [
    param ~required:true "id" String "Task or subagent id or name (e.g. \"t1\" or \"a1\").";
    param ~minimum:0 "timeout_seconds" Integer
      "How long to block waiting for it to finish; 0 does not block. A call returns earlier with \
       the current status when there is progress to report; defaults to a configured value (10 \
       minutes unless changed); with `kill` it defaults to 0 (kill immediately).";
    param "kill" Boolean
      "Kill the task or subagent and report its final output. With `timeout_seconds`, it first \
       gets that window to finish on its own; the kill fires only if it is still running when \
       the timeout elapses.";
  ]

let wait_tool ctx args =
  let tasks_enabled = not (Config.bool ctx.cfg "no_tasks") in
  let subagents_enabled =
    (not (Config.bool ctx.cfg "no_subagents")) && ctx.cluster <> None
  in
  if (not tasks_enabled) && not subagents_enabled then "background tasks are disabled"
  else
    match parse_args args with
    | Error e -> e
    | Ok json -> (
        match
          ( get_string_arg "id" json,
            get_optional_int "timeout_seconds" json,
            get_optional_bool "kill" json )
        with
        | Error e, _, _ | _, Error e, _ | _, _, Error e -> e
        | Ok id, Ok timeout_seconds, Ok kill -> (
            let timeout_seconds =
              match timeout_seconds with
              | Some s when s < 0 -> Error "'timeout_seconds' must be an integer >= 0"
              | other -> Ok other
            in
            match timeout_seconds with
            | Error e -> e
            | Ok timeout_seconds -> (
                let kill = Option.value kill ~default:false in
                let clock = Eio.Stdenv.clock ctx.env in
                let timeout_ms default =
                  match timeout_seconds with
                  | Some s -> s * 1000
                  | None -> if kill then 0 else default
                in
                match if tasks_enabled then Task.lookup ctx.tasks id else None with
                | Some task ->
                    let timeout_ms = timeout_ms (Config.duration_ms ctx.cfg "task.wait_timeout") in
                    let now = Eio.Time.now clock in
                    let deadline = now +. (float_of_int timeout_ms /. 1000.) in
                    (if kill then begin
                       Task.kill ~env:ctx.env ~daemon_sw:ctx.sw task;
                       let grace =
                         Eio.Time.now clock +. (float_of_int timeout_ms /. 1000.) +. 0.5
                       in
                       (try Task.wait_until ~clock ~cancel:ctx.cancel ~deadline:grace task
                        with Cancel.Cancelled -> raise Cancel.Cancelled);
                       if Task.is_running task then Task.signal_group task Sys.sigkill;
                       (try
                          Task.wait_until ~clock ~cancel:ctx.cancel
                            ~deadline:(Eio.Time.now clock +. 2.0) task
                        with Cancel.Cancelled -> raise Cancel.Cancelled)
                     end
                     else begin
                       let slice_ms = Config.duration_ms ctx.cfg "task.wait_slice" in
                       let window =
                         if slice_ms > 0 then
                           Float.min deadline (now +. (float_of_int slice_ms /. 1000.))
                         else deadline
                       in
                       let stop () =
                         Task.has_output task
                         || Task.has_pending_report ~session_id:ctx.session_id ctx.tasks
                       in
                       try Task.wait_until ~stop ~clock ~cancel:ctx.cancel ~deadline:window task
                       with Cancel.Cancelled -> raise Cancel.Cancelled
                     end);
                    (* A task still running after the wait keeps its pending report, so its
                       completion is announced at the next turn boundary. *)
                    if not (Task.is_running task) then task.announced <- true;
                    let output = Task.take_output task in
                    Task.format_report task output
                | None -> (
                    match
                      if subagents_enabled then
                        match ctx.cluster with
                        | Some cluster ->
                            let timeout_ms =
                              timeout_ms (Config.duration_ms ctx.cfg "subagent.wait_timeout")
                            in
                            let slice_ms =
                              if kill then 0 else Config.duration_ms ctx.cfg "subagent.wait_slice"
                            in
                            cluster.wait ~cancel:ctx.cancel ~id ~timeout_ms ~slice_ms ~kill
                        | None -> None
                      else None
                    with
                    | Some report -> report
                    | None -> "no such task: " ^ id))))

(* ---- definitions and dispatch ---- *)

let definitions cfg =
  let tasks = not (Config.bool cfg "no_tasks") in
  let subagents = not (Config.bool cfg "no_subagents") in
  let base =
    [
      { name = "read"; description = read_description; params = read_params; run = read_tool };
      { name = "edit"; description = edit_description; params = edit_params; run = edit_tool };
      { name = "write"; description = write_description; params = write_params; run = write_tool };
      {
        name = "bash";
        description =
          bash_description ~sandbox:(Sandbox.enabled cfg)
            ~network_disabled:(Sandbox.network_disabled cfg) ~tasks ();
        params = bash_params ~tasks;
        run = bash_tool;
      };
    ]
  in
  let with_wait =
    if tasks || subagents then
      base
      @ [
          {
            name = "wait";
            description = wait_description;
            params = wait_params;
            run = wait_tool;
          };
        ]
    else base
  in
  if subagents then
    with_wait
    @ [
        {
          name = "subagent";
          description = subagent_description;
          params = subagent_params;
          run = subagent_tool;
        };
        {
          name = "message";
          description = message_description;
          params = message_params;
          run = message_tool;
        };
        {
          name = "messages";
          description = messages_description;
          params = messages_params;
          run = messages_tool;
        };
        { name = "agents"; description = agents_description; params = []; run = agents_tool };
      ]
  else with_wait

let truncate_output cap output =
  if cap <= 0 || String.length output <= cap then output
  else
    let omitted = String.length output - cap in
    let head = cap * 2 / 3 in
    let tail = cap - head in
    let head_str = String.sub output 0 head in
    let tail_str = String.sub output (String.length output - tail) tail in
    Printf.sprintf "%s\n[... %d bytes omitted ...]\n%s" head_str omitted tail_str

let run ctx ~name ~args =
  match List.find_opt (fun t -> t.name = name) (definitions ctx.cfg) with
  | None -> Printf.sprintf "unknown tool: %s" name
  | Some tool ->
      let output = tool.run ctx args in
      truncate_output (Config.size ctx.cfg "tool_output_cap") output
