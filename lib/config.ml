(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Configuration settings, provider definitions, and presets. Options come from environment
   variables. A shell script at ~/.config/agentd/config.sh (or
   $XDG_CONFIG_HOME/agentd/config.sh), when present, is sourced in a shell inheriting the
   process environment and the variables it exports are used as configuration. Explicit
   process environment variables override the script, and the script overrides compiled-in
   defaults. Explicit selection flags and resumed session headers are layered above by
   [Selection].

   Provider, model, and effort selection resolves field by field from, highest first: the
   explicit request (--provider/--model/--effort), the requested preset, the resumed session's
   recorded selection, environment and script settings, then the configured preset.

   Dotted keys map to AGENTD_<KEY> environment variables: settings such as compact.threshold
   use AGENTD_COMPACT_THRESHOLD, a provider overlay field uses
   AGENTD_PROVIDERS_<ID>_<FIELD> (for example AGENTD_PROVIDERS_VLLM_BASE_URL), and a preset
   field uses AGENTD_PRESETS_<NAME>_<FIELD>. Provider and preset names are uppercased as they
   appear in a variable name, with hyphens written as underscores, and are lowercased again
   with underscores turned into hyphens when read back. Durations take ms/s/m/h suffixes, byte
   sizes k and m (1024-based), and booleans 1/0, true/false, yes/no, or on/off. The [settings]
   list below is the authoritative key, environment variable, default, and description
   registry.

   A provider overlay (type, base_url, display_name, api_key_env, default_model, headers as
   newline-separated "Name: value" lines, extra_body as a JSON object string, context_limit,
   max_tokens, port, local) overlays a built-in provider or defines a custom one. A preset
   overlay names a provider/model/effort selection plus description, system_prompt, and
   system_prompt_append overrides. *)


type provider_kind = Openai | Anthropic | Mock

type provider_def = {
  id : string;
  kind : provider_kind;
  display_name : string;
  base_url : string;
  api_key_env : string option;
  default_model : string option;
  headers : (string * string) list;
  extra_body : Jsonu.t option;
  context_limit : int option;
  max_tokens : int option;
  local : bool;
  internal : bool;
}

type preset = {
  name : string;
  provider : string option;
  model : string option;
  effort : string option;
  description : string option;
  system_prompt : string option;
  system_prompt_append : string option;
}

type setting_kind = [`String | `Bool | `Int | `Duration | `Size]

type setting = {
  key : string;
  env : string;
  default : string;
  value_kind : setting_kind;
  description : string;
}

let settings : setting list =
  [
    { key = "provider"; env = "AGENTD_PROVIDER"; default = ""; value_kind = `String;
      description = "Selected provider" };
    { key = "model"; env = "AGENTD_MODEL"; default = ""; value_kind = `String;
      description = "Selected model" };
    { key = "effort"; env = "AGENTD_EFFORT"; default = ""; value_kind = `String;
      description = "Reasoning effort level" };
    { key = "preset"; env = "AGENTD_PRESET"; default = ""; value_kind = `String;
      description = "Selected preset" };
    { key = "system_prompt"; env = "AGENTD_SYSTEM_PROMPT"; default = ""; value_kind = `String;
      description = "Base system prompt (or @path; (none) disables)" };
    { key = "system_prompt_append"; env = "AGENTD_SYSTEM_PROMPT_APPEND"; default = ""; value_kind = `String;
      description = "Text appended to the system prompt (or @path)" };
    { key = "max_turns"; env = "AGENTD_MAX_TURNS"; default = "0"; value_kind = `Int;
      description = "Abort after this many provider round-trips; 0 is unlimited" };
    { key = "compact.auto"; env = "AGENTD_COMPACT_AUTO"; default = "1"; value_kind = `Bool;
      description = "Compact automatically when context usage crosses the threshold" };
    { key = "compact.threshold"; env = "AGENTD_COMPACT_THRESHOLD"; default = "85"; value_kind = `Int;
      description = "Context usage percentage that triggers auto compaction" };
    { key = "context_limit"; env = "AGENTD_CONTEXT_LIMIT"; default = "128000"; value_kind = `Int;
      description = "Context window in tokens used for compaction decisions" };
    { key = "no_session"; env = "AGENTD_NO_SESSION"; default = "0"; value_kind = `Bool;
      description = "Do not record conversations" };
    { key = "session_retention_days"; env = "AGENTD_SESSION_RETENTION_DAYS"; default = "30";
      value_kind = `Int; description = "Delete sessions idle for this many days" };
    { key = "no_agents_md"; env = "AGENTD_NO_AGENTS_MD"; default = "0"; value_kind = `Bool;
      description = "Do not load AGENTS.md project instructions" };
    { key = "no_env"; env = "AGENTD_NO_ENV"; default = "0"; value_kind = `Bool;
      description = "Do not include the Environment system prompt section" };
    { key = "no_skills"; env = "AGENTD_NO_SKILLS"; default = "0"; value_kind = `Bool;
      description = "Do not advertise skills" };
    { key = "no_tasks"; env = "AGENTD_NO_TASKS"; default = "0"; value_kind = `Bool;
      description = "Disable background tasks" };
    { key = "no_hooks"; env = "AGENTD_NO_HOOKS"; default = "0"; value_kind = `Bool;
      description = "Do not run executable hooks" };
    { key = "hooks.timeout"; env = "AGENTD_HOOKS_TIMEOUT"; default = "30s";
      value_kind = `Duration; description = "Timeout for each executable hook" };
    { key = "tool_output_cap"; env = "AGENTD_TOOL_OUTPUT_CAP"; default = "50k"; value_kind = `Size;
      description = "Maximum tool output bytes returned to the model" };
    { key = "bash.timeout"; env = "AGENTD_BASH_TIMEOUT"; default = "2m"; value_kind = `Duration;
      description = "Default bash timeout; on expiry the command detaches as a background task" };
    { key = "bash.timeout_max"; env = "AGENTD_BASH_TIMEOUT_MAX"; default = "30m"; value_kind = `Duration;
      description = "Upper bound for a requested bash timeout" };
    { key = "bash.shell"; env = "AGENTD_BASH_SHELL"; default = ""; value_kind = `String;
      description = "Shell for the bash tool (default: bash, else sh)" };
    { key = "sandbox"; env = "AGENTD_SANDBOX"; default = "auto"; value_kind = `String;
      description =
        "Confine tool writes to the session directory with bwrap (auto uses bwrap when available; \
         on requires it; off disables)" };
    { key = "sandbox.bwrap"; env = "AGENTD_SANDBOX_BWRAP"; default = ""; value_kind = `String;
      description = "Path to the bubblewrap binary (default: bwrap on PATH)" };
    { key = "sandbox.writable"; env = "AGENTD_SANDBOX_WRITABLE"; default = "/tmp";
      value_kind = `String;
      description =
        "Colon-separated directories kept writable inside the sandbox in addition to the \
         session directory; /tmp is always included" };
    { key = "git.author_name"; env = "AGENTD_GIT_AUTHOR_NAME"; default = "";
      value_kind = `String;
      description =
        "Author name for Git commits created by tools (default: the model that made them)" };
    { key = "git.author_email"; env = "AGENTD_GIT_AUTHOR_EMAIL"; default = "";
      value_kind = `String;
      description =
        "Author email for Git commits created by tools (default: <author name>@localhost)" };
    { key = "task.wait_timeout"; env = "AGENTD_TASK_WAIT_TIMEOUT"; default = "10m";
      value_kind = `Duration; description = "Default task_wait timeout" };
    { key = "task.max_running"; env = "AGENTD_TASK_MAX_RUNNING"; default = "32"; value_kind = `Int;
      description = "Maximum concurrently running background tasks" };
    { key = "http.max_retries"; env = "AGENTD_HTTP_MAX_RETRIES"; default = "4"; value_kind = `Int;
      description = "Attempts for transient HTTP failures" };
    { key = "http.retry_base"; env = "AGENTD_HTTP_RETRY_BASE"; default = "1s"; value_kind = `Duration;
      description = "Base delay between HTTP retries" };
    { key = "http.timeout"; env = "AGENTD_HTTP_TIMEOUT"; default = "10m"; value_kind = `Duration;
      description = "HTTP idle/read timeout" };
    { key = "transcript"; env = "AGENTD_TRANSCRIPT"; default = ""; value_kind = `String;
      description = "Append the model-facing transcript to this file" };
    { key = "trace"; env = "AGENTD_TRACE"; default = ""; value_kind = `String;
      description = "Append redacted HTTP/SSE traffic to this file" };
    { key = "ui.color"; env = "AGENTD_UI_COLOR"; default = "auto"; value_kind = `String;
      description =
        "Color interactive REPL output: auto (NO_COLOR, CLICOLOR, TERM, CLICOLOR_FORCE, \
         FORCE_COLOR, and the terminal decide), always, or never" };
    { key = "ui.bell"; env = "AGENTD_UI_BELL"; default = "1"; value_kind = `Bool;
      description = "Ring the terminal bell when an interactive prompt finishes (not on dumb terminals)" };
    { key = "ui.notify"; env = "AGENTD_UI_NOTIFY"; default = "auto"; value_kind = `String;
      description =
        "OSC 9 notification when a job finishes: auto (terminals known to support OSC 9, such \
         as iTerm2, WezTerm, and kitty), on, or off" };
  ]

let setting_of_key key = List.find_opt (fun s -> s.key = key) settings

let parse_bool s =
  match String.lowercase_ascii (String.trim s) with
  | "1" | "true" | "yes" | "on" -> Some true
  | "0" | "false" | "no" | "off" -> Some false
  | _ -> None

let parse_duration_ms s =
  let s = String.trim s in
  let len = String.length s in
  let number_part, multiplier =
    if len >= 2 && String.sub s (len - 2) 2 = "ms" then (String.sub s 0 (len - 2), 1.)
    else if len >= 1 && s.[len - 1] = 's' then (String.sub s 0 (len - 1), 1000.)
    else if len >= 1 && s.[len - 1] = 'm' then (String.sub s 0 (len - 1), 60000.)
    else if len >= 1 && s.[len - 1] = 'h' then (String.sub s 0 (len - 1), 3600000.)
    else (s, 1000.)
  in
  match float_of_string_opt (String.trim number_part) with
  | Some v -> Some (int_of_float (v *. multiplier))
  | None -> None

let parse_size s =
  let s = String.trim s in
  let len = String.length s in
  let number_part, multiplier =
    if len >= 1 && (s.[len - 1] = 'k' || s.[len - 1] = 'K') then (String.sub s 0 (len - 1), 1024)
    else if len >= 1 && (s.[len - 1] = 'm' || s.[len - 1] = 'M') then (String.sub s 0 (len - 1), 1024 * 1024)
    else (s, 1)
  in
  match int_of_string_opt (String.trim number_part) with
  | Some v -> Some (v * multiplier)
  | None -> None

type t = { env : (string * string) list }

(* Uppercase [value] for use inside a shell variable name; characters that cannot appear in
   one become underscores. *)
let env_token value =
  String.map
    (fun c ->
      match c with
      | 'a' .. 'z' -> Char.uppercase_ascii c
      | 'A' .. 'Z' | '0' .. '9' | '_' -> c
      | _ -> '_')
    value

(* Inverse of [env_token] for a provider id or preset name segment. *)
let env_token_name token =
  String.map
    (fun c -> if c = '_' then '-' else Char.lowercase_ascii c)
    token

let read_all_channel ic =
  let buf = Buffer.create 4096 in
  let chunk = Bytes.create 4096 in
  let rec loop () =
    let n = input ic chunk 0 (Bytes.length chunk) in
    if n > 0 then begin
      Buffer.add_subbytes buf chunk 0 n;
      loop ()
    end
  in
  (try loop () with End_of_file -> ());
  Buffer.contents buf

let parse_env_block text =
  String.split_on_char '\000' text
  |> List.filter_map (fun entry ->
         if entry = "" then None
         else
           match String.index_opt entry '=' with
           | Some i ->
               Some
                 ( String.sub entry 0 i,
                   String.sub entry (i + 1) (String.length entry - i - 1) )
           | None -> None)

(* Source [path] in a shell inheriting the current environment and return the variables the
   shell ends up with. The script's own output is discarded and its standard input is not
   shared with the caller, so loading configuration never writes to the client or consumes
   its input. [set -a] makes plain assignments in the script exported as well. *)
let script_environment path =
  let shell = Paths.shell () in
  let command = "set -a; . \"$1\" >/dev/null 2>&1; env -0" in
  try
    let ic =
      Unix.open_process_args_in shell
        [| shell; "-c"; command; "agentd-config"; path |]
    in
    let output = read_all_channel ic in
    ignore (Unix.close_process_in ic);
    parse_env_block output
  with _ -> []

let process_environment () =
  Array.to_list (Unix.environment ())
  |> List.filter_map (fun entry ->
         match String.index_opt entry '=' with
         | Some i ->
             let value =
               String.sub entry (i + 1) (String.length entry - i - 1)
             in
             if value = "" then None
             else Some (String.sub entry 0 i, value)
         | None -> None)

let load () =
  let script =
    let path = Paths.config_script () in
    if Sys.file_exists path then script_environment path else []
  in
  (* Process variables come first so [List.assoc_opt] sees them before the script's: an
     explicit environment variable overrides the configuration script. *)
  { env = process_environment () @ script }

let getenv cfg name =
  match List.assoc_opt name cfg.env with
  | Some "" | None -> None
  | Some v -> Some v

let provider_env_prefix = "AGENTD_PROVIDERS_"
let preset_env_prefix = "AGENTD_PRESETS_"

(* Candidate environment variables for a dotted key: registered settings use their own
   variable, provider and preset overlays synthesize one, and a few historical aliases stay
   readable. *)
let env_binding key =
  match setting_of_key key with
  | Some s -> [ s.env ]
  | None -> (
      match String.split_on_char '.' key with
      | [ "providers"; id; field ] ->
          [ provider_env_prefix ^ env_token id ^ "_" ^ env_token field ]
          @ (match (id, field) with
             | "mock", "script" -> [ "AGENTD_MOCK_SCRIPT" ]
             | "llamacpp", "port" -> [ "AGENTD_LLAMACPP_PORT" ]
             | "ollama", "port" -> [ "AGENTD_OLLAMA_PORT" ]
             | _ -> [])
      | [ "presets"; name; field ] ->
          [ preset_env_prefix ^ env_token name ^ "_" ^ env_token field ]
      | _ -> [])

let raw_value cfg key =
  match List.find_map (fun name -> getenv cfg name) (env_binding key) with
  | Some v -> Some v
  | None -> (match setting_of_key key with Some s -> Some s.default | None -> None)

let string_opt cfg key =
  match raw_value cfg key with Some "" -> None | Some v -> Some v | None -> None

let string cfg key = Option.value (string_opt cfg key) ~default:(match setting_of_key key with Some s -> s.default | None -> "")

let bool cfg key =
  match string_opt cfg key with
  | Some v -> Option.value (parse_bool v) ~default:false
  | None -> false

let int cfg key =
  match string_opt cfg key with
  | Some v -> (match int_of_string_opt (String.trim v) with Some i -> i | None -> 0)
  | None -> 0

let duration_ms cfg key =
  match string_opt cfg key with
  | Some v -> (match parse_duration_ms v with Some ms -> ms | None -> 0)
  | None -> (match setting_of_key key with Some s -> Option.value (parse_duration_ms s.default) ~default:0 | None -> 0)

let size cfg key =
  match string_opt cfg key with
  | Some v -> (match parse_size v with Some n -> n | None -> 0)
  | None -> (match setting_of_key key with Some s -> Option.value (parse_size s.default) ~default:0 | None -> 0)

(* ---- Providers ---- *)

let port_of cfg id default =
  match string_opt cfg ("providers." ^ id ^ ".port") with
  | Some v -> (match int_of_string_opt v with Some p when p > 0 -> p | _ -> default)
  | None -> default

let base_defs cfg : provider_def list =
  let llamacpp_port = port_of cfg "llamacpp" 9931 in
  let ollama_port = port_of cfg "ollama" 11434 in
  [
    { id = "openai"; kind = Openai; display_name = "OpenAI";
      base_url = "https://api.openai.com/v1"; api_key_env = Some "OPENAI_API_KEY";
      default_model = None; headers = []; extra_body = None; context_limit = None;
      max_tokens = None; local = false; internal = false };
    { id = "anthropic"; kind = Anthropic; display_name = "Anthropic";
      base_url = "https://api.anthropic.com/v1"; api_key_env = Some "ANTHROPIC_API_KEY";
      default_model = None; headers = []; extra_body = None; context_limit = None;
      max_tokens = Some 8192; local = false; internal = false };
    { id = "openrouter"; kind = Openai; display_name = "OpenRouter";
      base_url = "https://openrouter.ai/api/v1"; api_key_env = Some "OPENROUTER_API_KEY";
      default_model = None; headers = [ ("X-Title", "agentd") ]; extra_body = None;
      context_limit = None; max_tokens = None; local = false; internal = false };
    { id = "opencode-zen"; kind = Openai; display_name = "OpenCode Zen";
      base_url = "https://opencode.ai/zen/v1"; api_key_env = Some "OPENCODE_API_KEY";
      default_model = None; headers = [ ("x-opencode-client", "agentd") ]; extra_body = None;
      context_limit = None; max_tokens = None; local = false; internal = false };
    { id = "opencode-go"; kind = Openai; display_name = "OpenCode Go";
      base_url = "https://opencode.ai/zen/go/v1"; api_key_env = Some "OPENCODE_API_KEY";
      default_model = None; headers = [ ("x-opencode-client", "agentd") ]; extra_body = None;
      context_limit = None; max_tokens = None; local = false; internal = false };
    { id = "deepseek"; kind = Openai; display_name = "DeepSeek";
      base_url = "https://api.deepseek.com/v1"; api_key_env = Some "DEEPSEEK_API_KEY";
      default_model = None; headers = []; extra_body = None; context_limit = None;
      max_tokens = None; local = false; internal = false };
    { id = "llamacpp"; kind = Openai; display_name = "llama.cpp";
      base_url = Printf.sprintf "http://127.0.0.1:%d/v1" llamacpp_port;
      api_key_env = None; default_model = None; headers = []; extra_body = None;
      context_limit = None; max_tokens = None; local = true; internal = false };
    { id = "ollama"; kind = Openai; display_name = "Ollama";
      base_url = Printf.sprintf "http://127.0.0.1:%d/v1" ollama_port;
      api_key_env = None; default_model = None; headers = []; extra_body = None;
      context_limit = None; max_tokens = None; local = true; internal = false };
    { id = "openai-compatible"; kind = Openai; display_name = "OpenAI-compatible";
      base_url = ""; api_key_env = Some "AGENTD_API_KEY"; default_model = None;
      headers = []; extra_body = None; context_limit = None; max_tokens = None;
      local = false; internal = false };
    { id = "anthropic-compatible"; kind = Anthropic; display_name = "Anthropic-compatible";
      base_url = ""; api_key_env = Some "AGENTD_API_KEY"; default_model = None;
      headers = []; extra_body = None; context_limit = None; max_tokens = Some 8192;
      local = false; internal = false };
    { id = "mock"; kind = Mock; display_name = "Mock";
      base_url = ""; api_key_env = None; default_model = Some "mock";
      headers = []; extra_body = None; context_limit = None; max_tokens = None;
      local = true; internal = true };
  ]

let parse_kind ~id = function
  | "anthropic" -> Anthropic
  | "openai" -> Openai
  | "mock" -> Mock
  | _ -> if String.length id >= 9 && String.sub id 0 9 = "anthropic" then Anthropic else Openai

let strip_prefix ~prefix text =
  let n = String.length prefix in
  if String.length text >= n && String.sub text 0 n = prefix then
    Some (String.sub text n (String.length text - n))
  else None

let strip_suffix ~suffix text =
  let n = String.length suffix in
  let m = String.length text in
  if m > n && String.sub text (m - n) n = suffix then
    Some (String.sub text 0 (m - n))
  else None

let dedup values =
  List.fold_left
    (fun acc value -> if List.mem value acc then acc else value :: acc)
    [] values
  |> List.rev

(* Environment variable field suffixes for provider and preset overlays, longest first so a
   suffix cannot shadow a longer field name. *)
let provider_fields =
  [
    ("_DISPLAY_NAME", "display_name");
    ("_DEFAULT_MODEL", "default_model");
    ("_CONTEXT_LIMIT", "context_limit");
    ("_API_KEY_ENV", "api_key_env");
    ("_EXTRA_BODY", "extra_body");
    ("_MAX_TOKENS", "max_tokens");
    ("_BASE_URL", "base_url");
    ("_HEADERS", "headers");
    ("_LOCAL", "local");
    ("_PORT", "port");
    ("_TYPE", "type");
    ("_API", "api");
  ]

let preset_fields =
  [
    ("_SYSTEM_PROMPT_APPEND", "system_prompt_append");
    ("_SYSTEM_PROMPT", "system_prompt");
    ("_DESCRIPTION", "description");
    ("_PROVIDER", "provider");
    ("_MODEL", "model");
    ("_EFFORT", "effort");
  ]

(* Names whose prefixed variables set at least one known overlay field. *)
let overlay_names cfg ~prefix ~fields =
  List.filter_map
    (fun (name, value) ->
      if value = "" then None
      else
        match strip_prefix ~prefix name with
        | None -> None
        | Some rest ->
            List.find_map
              (fun (suffix, _) ->
                match strip_suffix ~suffix rest with
                | Some segment when segment <> "" -> Some (env_token_name segment)
                | _ -> None)
              fields)
    cfg.env
  |> dedup
  |> List.sort String.compare

let parse_headers text =
  String.split_on_char '\n' text
  |> List.filter_map (fun line ->
         let line = String.trim line in
         if line = "" then None
         else
           match String.index_opt line ':' with
           | Some i ->
               let name = String.trim (String.sub line 0 i) in
               let value =
                 String.trim
                   (String.sub line (i + 1) (String.length line - i - 1))
               in
               if name = "" then None else Some (name, value)
           | None -> None)

let apply_provider_block cfg (def : provider_def) : provider_def =
  let key field = "providers." ^ def.id ^ "." ^ field in
  let string_field field = string_opt cfg (key field) in
  let int_field field =
    match string_field field with Some v -> int_of_string_opt (String.trim v) | None -> None
  in
  let headers =
    match string_field "headers" with
    | Some text -> parse_headers text
    | None -> def.headers
  in
  let extra_body =
    match string_field "extra_body" with
    | Some text -> (
        match Jsonu.parse_opt text with
        | Some (`Assoc _ as obj) -> Some obj
        | _ -> def.extra_body)
    | None -> def.extra_body
  in
  let kind =
    match string_field "type" with
    | Some t -> parse_kind ~id:def.id t
    | None -> ( match string_field "api" with Some "anthropic-messages" -> Anthropic | _ -> def.kind)
  in
  let base_url =
    match string_field "base_url" with
    | Some url -> url
    | None ->
        if def.id = "openai-compatible" then Option.value (getenv cfg "AGENTD_OPENAI_BASE_URL") ~default:""
        else if def.id = "anthropic-compatible" then Option.value (getenv cfg "AGENTD_ANTHROPIC_BASE_URL") ~default:""
        else def.base_url
  in
  let api_key_env =
    match string_field "api_key_env" with
    | Some env -> if env = "" then None else Some env
    | None -> def.api_key_env
  in
  let default_model =
    match string_field "default_model" with
    | Some m -> Some m
    | None -> def.default_model
  in
  {
    def with
    kind;
    display_name = Option.value (string_field "display_name") ~default:def.display_name;
    base_url;
    api_key_env;
    default_model;
    headers;
    extra_body;
    context_limit = (match int_field "context_limit" with Some x -> Some x | None -> def.context_limit);
    max_tokens = (match int_field "max_tokens" with Some x -> Some x | None -> def.max_tokens);
    local = def.local || (match string_field "local" with Some v -> Option.value (parse_bool v) ~default:false | None -> false);
  }

let config_provider_ids cfg =
  overlay_names cfg ~prefix:provider_env_prefix ~fields:provider_fields

let all_providers cfg : provider_def list =
  let builtins = base_defs cfg in
  let builtin_ids = List.map (fun d -> d.id) builtins in
  let custom_ids =
    List.filter (fun id -> not (List.mem id builtin_ids)) (config_provider_ids cfg)
  in
  let custom =
    List.map
      (fun id ->
        apply_provider_block cfg
          { id; kind = Openai; display_name = id; base_url = ""; api_key_env = None;
            default_model = None; headers = []; extra_body = None; context_limit = None;
            max_tokens = None; local = false; internal = false })
      custom_ids
  in
  List.map (apply_provider_block cfg) builtins @ custom

let find_provider cfg id = List.find_opt (fun d -> d.id = id) (all_providers cfg)

(* Join a provider's [base_url] with an endpoint path, tolerating a trailing slash. *)
let endpoint (def : provider_def) path =
  let base = def.base_url in
  let base =
    if String.length base > 0 && base.[String.length base - 1] = '/' then
      String.sub base 0 (String.length base - 1)
    else base
  in
  base ^ path

let api_key cfg (def : provider_def) =
  match def.api_key_env with
  | Some env -> getenv cfg env
  | None -> None

let unavailable_reason cfg (def : provider_def) =
  if def.kind = Mock || def.local then None
  else if def.base_url = "" then Some "no base_url configured"
  else
    match def.api_key_env with
    | None -> None
    | Some env -> (
        match getenv cfg env with
        | Some _ -> None
        | None -> Some (env ^ " is not set"))

let available cfg (def : provider_def) = unavailable_reason cfg def = None

(* First available public provider in priority order. *)
let autoselect cfg =
  let defs = all_providers cfg in
  let public = List.filter (fun d -> (not d.internal) && not d.local) defs in
  match List.find_opt (available cfg) public with Some d -> Some d | None -> None

let provider_display_name cfg id =
  match find_provider cfg id with Some d -> d.display_name | None -> id

let context_limit cfg def =
  match def.context_limit with
  | Some n when n > 0 -> n
  | _ -> max 1 (int cfg "context_limit")

let max_tokens def = def.max_tokens

(* ---- Presets ---- *)

let presets cfg : preset list =
  overlay_names cfg ~prefix:preset_env_prefix ~fields:preset_fields
  |> List.map (fun name ->
         let field key = string_opt cfg ("presets." ^ name ^ "." ^ key) in
         {
           name;
           provider = field "provider";
           model = field "model";
           effort = field "effort";
           description = field "description";
           system_prompt = field "system_prompt";
           system_prompt_append = field "system_prompt_append";
         })

let find_preset cfg name = List.find_opt (fun p -> p.name = name) (presets cfg)

(* ---- Prompt values ---- *)

(* Expand a prompt setting that may name a file as @path. Missing files fall back. *)
let expand_prompt_value value =
  if String.length value > 1 && value.[0] = '@' then
    let path = Paths.expand_home (String.sub value 1 (String.length value - 1)) in
    match Paths.read_file_opt path with
    | Some text -> Ok text
    | None -> Error (Printf.sprintf "couldn't read prompt file %s" path)
  else Ok value

let resolved_selection cfg =
  let preset_name = string_opt cfg "preset" in
  let preset = Option.bind preset_name (find_preset cfg) in
  let pick key = match string_opt cfg key with Some v -> Some v | None -> None in
  let provider = match pick "provider" with Some p -> Some p | None -> Option.bind preset (fun p -> p.provider) in
  let model = match pick "model" with Some m -> Some m | None -> Option.bind preset (fun p -> p.model) in
  let effort = match pick "effort" with Some e -> Some e | None -> Option.bind preset (fun p -> p.effort) in
  (preset, provider, model, effort)

let config_summary cfg : (string * string) list =
  List.map
    (fun (s : setting) ->
      let value = Option.value (string_opt cfg s.key) ~default:"" in
      (s.key, value))
    settings
