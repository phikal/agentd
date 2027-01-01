(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Message mailboxes shared by every daemon in one group. A group is the containment tree of
   daemons rooted at the topmost daemon; the leader daemon holds the mailboxes and delivers
   messages to the other members, which reach the leader over the same local protocol. *)

type message = {
  id : int;
  from_id : string;
  from_name : string;
  to_id : string;
  text : string;
  sent : float;
}

type t = {
  mutex : Eio.Mutex.t;
  mailboxes : (string, message list) Hashtbl.t;
  mutable next_id : int;
}

let create () = { mutex = Eio.Mutex.create (); mailboxes = Hashtbl.create 8; next_id = 1 }

let deliver t ~from_id ~from_name ~to_id ~text =
  Eio.Mutex.use_rw ~protect:false t.mutex (fun () ->
      let id = t.next_id in
      t.next_id <- id + 1;
      let message = { id; from_id; from_name; to_id; text; sent = Unix.gettimeofday () } in
      let pending = Option.value (Hashtbl.find_opt t.mailboxes to_id) ~default:[] in
      Hashtbl.replace t.mailboxes to_id (pending @ [ message ]);
      message)

(* Return and remove every pending message for [agent_id], in the order they were sent. *)
let drain t ~agent_id =
  Eio.Mutex.use_rw ~protect:false t.mutex (fun () ->
      let pending = Option.value (Hashtbl.find_opt t.mailboxes agent_id) ~default:[] in
      Hashtbl.remove t.mailboxes agent_id;
      pending)

let format_message (m : message) = Printf.sprintf "from %s: %s" m.from_name m.text

let to_json (m : message) : Jsonu.t =
  Jsonu.obj
    [
      Jsonu.field "id" (`Int m.id);
      Jsonu.field "from" (`String m.from_id);
      Jsonu.field "from_name" (`String m.from_name);
      Jsonu.field "to" (`String m.to_id);
      Jsonu.field "text" (`String m.text);
      Jsonu.field "sent" (`Float m.sent);
    ]

let of_json json =
  match
    ( Jsonu.get_int "id" json,
      Jsonu.get_string "from" json,
      Jsonu.get_string "from_name" json,
      Jsonu.get_string "to" json,
      Jsonu.get_string "text" json )
  with
  | Some id, Some from_id, Some from_name, Some to_id, Some text ->
      Some
        {
          id;
          from_id;
          from_name;
          to_id;
          text;
          sent = Option.value (Jsonu.get_float "sent" json) ~default:0.;
        }
  | _ -> None

type member = {
  id : string;
  name : string;
  root : string;
  parent_id : string option;
}

(* Resolve the [to] field of a message to the members that should receive it. Accepts an exact
   agent id, a unique id prefix, an agent name, "parent" for the sender's parent daemon, and
   "all" or "*" for every other member of the group. *)
let resolve_target ~(members : member list) ~sender_id ~to_ =
  let trimmed = String.trim to_ in
  match List.find_opt (fun (m : member) -> m.id = sender_id) members with
  | None -> Error (Printf.sprintf "unknown sender agent: %s" sender_id)
  | Some sender ->
      if trimmed = "" then Error "missing recipient"
      else if trimmed = "all" || trimmed = "*" then
        let others = List.filter (fun (m : member) -> m.id <> sender_id) members in
        if List.is_empty others then Error "no other agents in this group" else Ok others
      else if trimmed = "parent" then (
        match sender.parent_id with
        | None -> Error "the group leader has no parent agent"
        | Some parent_id -> (
            match List.find_opt (fun (m : member) -> m.id = parent_id) members with
            | Some parent -> Ok [ parent ]
            | None -> Error "the parent agent is not in this group"))
      else
        match List.filter (fun (m : member) -> m.id = trimmed) members with
        | [ member ] -> Ok [ member ]
        | _ -> (
            (* A name wins over a partial id so that [child] addresses the agent named
               "child" even when another agent's id happens to start with those characters. *)
            match List.filter (fun (m : member) -> m.name = trimmed) members with
            | [ member ] -> Ok [ member ]
            | _ :: _ :: _ -> Error (Printf.sprintf "more than one agent is named %s" trimmed)
            | [] -> (
                let by_prefix =
                  if String.length trimmed >= 4 then
                    List.filter
                      (fun (m : member) -> String.starts_with ~prefix:trimmed m.id)
                      members
                  else []
                in
                match by_prefix with
                | [ member ] -> Ok [ member ]
                | _ :: _ :: _ ->
                    Error (Printf.sprintf "agent id prefix %s is ambiguous" trimmed)
                | [] -> Error (Printf.sprintf "no agent named %s in this group" trimmed)))
