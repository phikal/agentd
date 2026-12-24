(* SPDX-License-Identifier: AGPL-3.0-or-later *)

(* Child-process environments: inherit the daemon environment with [overrides] replacing
   inherited values. *)

let with_overrides overrides =
  if overrides = [] then Unix.environment ()
  else
    let overridden = List.map fst overrides in
    let inherited =
      Array.to_list (Unix.environment ())
      |> List.filter (fun entry ->
             match String.index_opt entry '=' with
             | Some i -> not (List.mem (String.sub entry 0 i) overridden)
             | None -> true)
    in
    Array.of_list (inherited @ List.map (fun (k, v) -> k ^ "=" ^ v) overrides)
