(*
 * Copyright (c) Cloud Software Group, Inc.
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published
 * by the Free Software Foundation; version 2.1 only. with the special
 * exception on linking described in file LICENSE.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *)

type tapdisk = int * (int * (string * string))

type decision = {
    disappeared: tapdisk list
  ; rebuild: string option
  ; attempts: (int * int) list
}

let max_attempts = 3

let pid_of (pid, _) = pid

let vdi_of (_, (_, (_, vdi))) = vdi

let decide ~previous ~current ~mapped_vdis ~attempts ~map_initialised ~map_stale
    =
  let disappeared = List.filter (fun t -> not (List.mem t current)) previous in
  (* The VDIs of the disappeared tapdisks are removed from the map before
     looking for unmapped ones: when a VM reboots, its VDI gets a new tapdisk,
     possibly within the same tick, and that VDI must be seen as unmapped now,
     or nothing would put it back before the map goes stale. *)
  let gone = List.map vdi_of disappeared in
  let mapped_vdis = List.filter (fun v -> not (List.mem v gone)) mapped_vdis in
  let unmapped =
    List.filter (fun t -> not (List.mem (vdi_of t) mapped_vdis)) current
  in
  let attempts_of pid =
    List.assoc_opt pid attempts |> Option.value ~default:0
  in
  (* Keyed on the pid, not on the VDI: a new tapdisk for a VDI that had one
     before still needs the map rebuilt. Retried a few times, as the rebuild
     reads xenstore and the VBD backend can be written after the tapdisk
     starts; bounded, so that a VDI that never belongs to a VM (dom0 attach)
     does not trigger a rebuild on every tick. *)
  let to_retry =
    List.filter (fun t -> attempts_of (pid_of t) < max_attempts) unmapped
  in
  let rebuild =
    if to_retry <> [] then
      let tapdisks =
        to_retry
        |> List.map (fun t -> Printf.sprintf "%d (%s)" (pid_of t) (vdi_of t))
        |> String.concat "; "
      in
      Some (Printf.sprintf "found tapdisk(s) with unmapped VDI: [%s]" tapdisks)
    else if unmapped = [] then
      None
    else if not map_initialised then
      Some "performing map initialization"
    else if map_stale then
      Some "map was last updated over 5 minutes ago"
    else
      None
  in
  let attempts =
    List.map
      (fun t ->
        let pid = pid_of t in
        let n = attempts_of pid in
        ( pid
        , if Option.is_some rebuild then
            n + 1
          else
            n
        )
      )
      unmapped
  in
  {disappeared; rebuild; attempts}
