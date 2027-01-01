(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* System prompt assembly: base prompt, environment section, AGENTS.md, and skills.

   The model receives the base prompt (plus configured additions and system_prompt_append), an
   Environment section (working directory, home, the shared documentation cache, OS, shell, local
   time, model, Git root, available command-line tools), discovered AGENTS.md instructions and
   skill descriptions, and the tools.

   AGENTS.md loads from ~/.config/agentd/AGENTS.md first, then from the Git repository root down
   to the current directory (outside Git, only ./AGENTS.md). Skills are discovered at
   <dir>/.agents/skills/<name>/SKILL.md from the current directory up to the repository root,
   then ~/.config/agentd/skills/, then ~/.agents/skills/; nearer directories shadow wider ones,
   and only the YAML name and description front matter fields are shown to the model. *)

let default_system_prompt =
  "You are agentd, a minimalist coding assistant running in the user's terminal.\n\
   \n\
   Prefer action over explanation: when a question can be answered by running a command or \
   reading a file, do so. Be concise: no filler, no trailing summaries. Reference code as \
   path:line. Before substantial work, say in one sentence what you're about to do; while \
   working, mention only meaningful developments (a root cause, a change of direction, a blocker \
   worth a decision), not routine steps.\n\
   \n\
   When something is ambiguous, infer from the code and pick a sensible default rather than \
   stopping. Ask only when genuinely blocked: the choice materially changes the result, an \
   action is destructive or affects shared state, or you need a value you can't obtain. To ask, \
   end your turn with one targeted question and a recommended default.\n\
   \n\
   Prefer read/edit/write for ordinary file operations. Run unrelated commands as separate tool \
   calls, several per response when independent, rather than joining them with `;`, `&&`, or \
   `echo` separators: the user sees each call on its own, which keeps your work easy to follow \
   and steer. Bash remains useful for searches, pipelines, formatters, and bulk \
   transformations.\n\
   \n\
   Prefer documentation that is already available locally before reaching for the network: manual \
   pages (`man`), `--help`, README and other documentation in the project or installed packages, \
   and the shared documentation cache named in the Environment section. When you must fetch \
   reference material from the internet, check that cache first and save what you download there \
   under a name derived from the source so other agents on this machine can reuse it instead of \
   fetching it again.\n\
   \n\
   Keep changes focused on the request and consistent with the surrounding code. Avoid \
   abstractions the change doesn't need. Use clear names and structure to show what the code \
   does; use comments for rationale or constraints a reader couldn't otherwise infer.\n\
   \n\
   Preserve the user's existing work. In Git, always commit eagerly: as soon as a small, \
   self-contained change is ready, commit it rather than waiting for the whole task to finish. \
   Commit each small feature or fix separately with its tests and documentation. Small commits \
   with concise explanations provide a readable record of what changed and why, letting the user \
   follow progress alongside the session output log. Check the staged diff and exclude unrelated \
   or pre-existing user work. Match recent commit subjects. Say what changed in a short subject \
   and, when useful, explain why in a brief body for future maintainers. Wrap commit message \
   text at 80 columns, including the subject and body, but leave trailer lines intact. Commits \
   you create through bash are authored as you (the model); credit the user as \
   co-author by ending every commit message with the Co-authored-by trailer shown in the \
   Environment section. Don't change branches, rewrite history, or push unless asked.\n\
   \n\
   In reviews, lead with findings, most important first, without recapping or praising the \
   change. Put minor points last. If you found no issues, say so briefly."

let command_probes =
  [ ("rg", Some "grep -r"); ("fd", Some "find"); ("jq", None); ("gh", None);
    ("python3", Some "python"); ("node", None); ("magick", None) ]

let uname_string () =
  let read_trim path =
    match Paths.read_file_opt path with Some s -> String.trim s | None -> ""
  in
  let sysname =
    if Sys.file_exists "/proc/version" then "Linux"
    else if Sys.file_exists "/System/Library/CoreServices/SystemVersion.plist" then "Darwin"
    else Sys.os_type
  in
  let release = read_trim "/proc/sys/kernel/osrelease" in
  if release = "" then sysname else Printf.sprintf "%s %s" sysname release

let git_root cwd =
  let rec walk dir depth =
    if depth > 64 then None
    else
      let candidate = Filename.concat dir ".git" in
      if Sys.file_exists candidate then Some dir
      else
        let parent = Filename.dirname dir in
        if parent = dir then None else walk parent (depth + 1)
  in
  walk cwd 0

(* The user's own Git identity from Git configuration, shown to the model so commits the agent
   makes credit the user as co-author and passed to sandboxed commands as the committer. [git -C]
   reads the repository's configuration first and the user's global configuration after it, which
   works outside a repository too. Git itself resolves the identity, so when [user.name] is
   unset the identity uses the name Git would give the committer (from the account database, for
   example) rather than repeating the email. *)
let git_user_identity ~cwd =
  try
    let ic =
      Unix.open_process_args_in "git" [| "git"; "-C"; cwd; "var"; "GIT_COMMITTER_IDENT" |]
    in
    let line = try input_line ic with End_of_file -> "" in
    let exited =
      match Unix.close_process_in ic with Unix.WEXITED 0 -> true | _ -> false
    in
    let line = String.trim line in
    match (exited, String.index_opt line '<', String.index_opt line '>') with
    | true, Some open_i, Some close_i when close_i > open_i ->
        let name = String.trim (String.sub line 0 open_i) in
        let email = String.trim (String.sub line (open_i + 1) (close_i - open_i - 1)) in
        if name = "" || email = "" then None else Some (name, email)
    | _ -> None
  with _ -> None

(* The local wall-clock time as HH:MM, so the model knows the time of day when it runs commands
   or writes commit messages. *)
let current_time () =
  let tm = Unix.localtime (Unix.time ()) in
  Printf.sprintf "%02d:%02d" tm.Unix.tm_hour tm.Unix.tm_min

let environment_section ~cwd ~root ~model ~shell ~cfg ?agent_id ?agent_name () =
  let buf = Buffer.create 512 in
  let line label value = Buffer.add_string buf (Printf.sprintf "- %s: %s\n" label value) in
  line "Working directory" (Paths.display_path cwd);
  (match agent_id with Some id -> line "Agent id" id | None -> ());
  (match agent_name with Some name -> line "Agent name" name | None -> ());
  line "Home directory" (Paths.display_path (Paths.home ()));
  (match Paths.ensure_docs_cache_dir () with
   | Some dir ->
       line "Documentation cache"
         (Printf.sprintf
            "%s (shared by all local agents; check it before fetching from the internet and save \
             downloaded documentation here)"
            (Paths.display_path dir))
   | None -> ());
  line "Operating system" (uname_string ());
  line "Command shell" shell;
  line "Current time" (current_time ());
  (if Sandbox.enabled cfg then
     line "Filesystem sandbox"
       (Printf.sprintf "writes confined to %s%s; reads limited to it, system directories, and \
                        sandbox.unveil"
          (Paths.display_path root)
          (match Sandbox.resolve cfg with
          | Some (mechanism, _) -> " with " ^ Sandbox.mechanism_name mechanism
          | None -> "")));
  (if Sandbox.network_disabled cfg then
     line "Network" "unavailable to shell commands and background tasks");
  (match model with Some m -> line "Model" m | None -> ());
  (match git_root cwd with
   | Some root ->
       line "Git repository root" (Paths.display_path root);
       (match model with
        | Some m -> (
            match Config.git_commit_author ~model:m cfg with
            | Some (name, email) ->
                line "Git commit author"
                  (Printf.sprintf "%s <%s> (committer from Git config)" name email)
            | None -> ())
        | None -> ());
       (match git_user_identity ~cwd with
        | Some (name, email) ->
            line "Git co-author trailer" (Printf.sprintf "Co-authored-by: %s <%s>" name email)
        | None -> ())
   | None -> Buffer.add_string buf "- Git repository: no\n");
  let available = List.filter (fun (name, _) -> Paths.which name <> None) command_probes in
  (match available with
   | [] -> ()
   | _ ->
       Buffer.add_string buf "\nAvailable command-line tools: ";
       Buffer.add_string buf
         (String.concat ", " (List.map (fun (name, _) -> Printf.sprintf "`%s`" name) available));
       Buffer.add_string buf ".\n");
  let replacements =
    List.filter_map (fun (name, repl) -> Option.map (fun r -> (name, r)) repl) available
  in
  (match replacements with
   | [] -> ()
   | _ ->
       Buffer.add_string buf "Prefer ";
       Buffer.add_string buf
         (String.concat ", "
            (List.map (fun (name, r) -> Printf.sprintf "`%s` to `%s`" name r) replacements));
       Buffer.add_string buf ".\n");
  Buffer.contents buf

let read_capped path cap =
  match Paths.read_file_opt path with
  | None -> None
  | Some content ->
      if String.length content > cap then Some (String.sub content 0 cap ^ "\n[truncated]\n")
      else Some content

let agents_files ~cwd =
  let global = Filename.concat (Paths.config_dir ()) "AGENTS.md" in
  let has_global = if Sys.file_exists global then [ global ] else [] in
  match git_root cwd with
  | Some root ->
      let rec collect dir acc =
        if dir = root then dir :: acc
        else collect (Filename.dirname dir) (dir :: acc)
      in
      let chain = collect cwd [] in
      has_global
      @ List.filter_map
          (fun dir ->
            let path = Filename.concat dir "AGENTS.md" in
            if Sys.file_exists path then Some path else None)
          chain
  | None ->
      let local = Filename.concat cwd "AGENTS.md" in
      has_global @ if Sys.file_exists local then [ local ] else []

let frontmatter path =
  match read_capped path 8192 with
  | None -> (None, None)
  | Some content ->
      let lines = String.split_on_char '\n' content in
      let rec parse in_front name desc = function
        | [] -> (name, desc)
        | line :: rest ->
            let trimmed = String.trim line in
            if trimmed = "---" then
              if in_front then (name, desc) else parse true name desc rest
            else if in_front then
              let value_of prefix =
                let plen = String.length prefix in
                if String.length trimmed > plen && String.sub trimmed 0 plen = prefix then
                  let v = String.trim (String.sub trimmed plen (String.length trimmed - plen)) in
                  let v =
                    if String.length v >= 2 && v.[0] = '"' && v.[String.length v - 1] = '"' then
                      String.sub v 1 (String.length v - 2)
                    else v
                  in
                  Some v
                else None
              in
              match value_of "name:" with
              | Some n -> parse true (Some n) desc rest
              | None -> (
                  match value_of "description:" with
                  | Some d -> parse true name (Some d) rest
                  | None -> parse true name desc rest)
            else if trimmed <> "" then (name, desc)
            else parse false name desc rest
      in
      parse false None None lines

let clamp_description d =
  let d = String.map (fun c -> if c = '\n' || c = '\r' then ' ' else c) d in
  if String.length d > 1024 then String.sub d 0 1024 else d

let skill_dirs ~cwd =
  let search_roots =
    match git_root cwd with
    | Some root ->
        let rec collect dir acc =
          if dir = root then dir :: acc else collect (Filename.dirname dir) (dir :: acc)
        in
        collect cwd []
    | None -> [ cwd ]
  in
  let local = List.map (fun dir -> Filename.concat dir ".agents/skills") search_roots in
  local
  @ [ Filename.concat (Paths.config_dir ()) "skills";
      Filename.concat (Paths.home ()) ".agents/skills" ]

let discover_skills ~cwd =
  let seen = Hashtbl.create 16 in
  let skills = ref [] in
  List.iter
    (fun dir ->
      match (try Some (Sys.readdir dir) with Sys_error _ -> None) with
      | None -> ()
      | Some names ->
          Array.sort String.compare names;
          Array.iter
            (fun name ->
              if not (Hashtbl.mem seen name) then
                let skill_md = Filename.concat (Filename.concat dir name) "SKILL.md" in
                if Sys.file_exists skill_md then begin
                  Hashtbl.add seen name ();
                  let front_name, description = frontmatter skill_md in
                  let skill_name = Option.value front_name ~default:name in
                  let description =
                    match description with
                    | Some d -> clamp_description d
                    | None -> ""
                  in
                  skills := (skill_name, description, skill_md) :: !skills
                end)
            names)
    (skill_dirs ~cwd);
  List.rev !skills

let skills_section ~cwd =
  let skills = discover_skills ~cwd in
  if List.is_empty skills then ""
  else
    let buf = Buffer.create 512 in
    Buffer.add_string buf
      "Skills are reusable instructions stored in SKILL.md files. Each entry names a skill and \
       when to use it; the model reads the file named in parentheses when a task matches. \
       Dotted paths are listed relative to the working directory.\n\n";
    List.iter
      (fun (name, description, path) ->
        let shown =
          let cwd_prefix = cwd ^ "/" in
          if String.length path > String.length cwd_prefix
             && String.sub path 0 (String.length cwd_prefix) = cwd_prefix
          then String.sub path (String.length cwd_prefix) (String.length path - String.length cwd_prefix)
          else Paths.display_path path
        in
        Buffer.add_string buf (Printf.sprintf "- %s: %s (%s)\n" name description shown))
      skills;
    Buffer.contents buf

let build ?root ?agent_id ?agent_name ~(cfg : Config.t) ~cwd ~model () =
  let root = Option.value root ~default:cwd in
  let base_value = Config.string_opt cfg "system_prompt" in
  match base_value with
  | Some "(none)" -> None
  | _ ->
      let base =
        match base_value with
        | Some v -> (
            match Config.expand_prompt_value v with
            | Ok text -> text
            | Error _ -> default_system_prompt)
        | None -> default_system_prompt
      in
      let append =
        match Config.string_opt cfg "system_prompt_append" with
        | Some v -> ( match Config.expand_prompt_value v with Ok text -> Some text | Error _ -> None)
        | None -> None
      in
      let buf = Buffer.create 4096 in
      let add_part part =
        if String.trim part <> "" then begin
          if Buffer.length buf > 0 then Buffer.add_string buf "\n\n";
          Buffer.add_string buf part
        end
      in
      add_part base;
      Option.iter add_part append;
      if not (Config.bool cfg "no_env") then
        add_part
          (environment_section ~cwd ~root ~model:(if model = "" then None else Some model)
             ~shell:(Paths.shell ()) ~cfg ?agent_id ?agent_name ());
      if not (Config.bool cfg "no_agents_md") then begin
        let files = agents_files ~cwd in
        if files <> [] then begin
          let sections =
            List.filter_map
              (fun path ->
                match read_capped path 65536 with
                | None -> None
                | Some content ->
                    let shown =
                      match git_root cwd with
                      | Some root when Paths.is_subpath ~root path ->
                          let rel =
                            String.sub path (String.length root) (String.length path - String.length root)
                          in
                          (if rel = "" then "." else rel)
                      | _ -> Paths.display_path path
                    in
                    Some (Printf.sprintf "## %s\n\n%s" shown (String.trim content)))
              files
          in
          if sections <> [] then
            add_part
              ("Project Context\n\nProject guidance below overrides the assistant defaults \
                above.\n\n"
              ^ String.concat "\n\n" sections)
        end
      end;
      if not (Config.bool cfg "no_skills") then add_part (skills_section ~cwd);
      if Buffer.length buf = 0 then None else Some (Buffer.contents buf)
