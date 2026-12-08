(*
 * Copyright (C) 2026 Cloud Software Group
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

module By_slot = Map.Make (Int)

let not_found_is_none f = try f () with Db_exn.DBCache_NotFound _ -> []

(* The VGPUs running on or reserved on the card itself, whether or not a
   partition holds them *)
let on_card ~__context ~card =
  let open Xapi_database.Db_filter_types in
  not_found_is_none (fun () -> Db.PGPU.get_resident_VGPUs ~__context ~self:card)
  @ Db.VGPU.get_refs_where ~__context
      ~expr:
        (Eq (Field "scheduled_to_be_resident_on", Literal (Ref.string_of card)))

(* A row being destroyed, or a second row with the slot, leaves the slot
   without one row to join to. A VGPU on the card that no row's partition
   holds, as while a start has reserved the card and not yet a partition,
   may be on any slot, so no slot is unused. The rows are read as records,
   so that one destroyed during the read is not read field by field *)
let holdings ~__context ~card =
  let open Xapi_database.Db_filter_types in
  let row (self, (r : API.gPU_partition_t)) =
    match r.gPU_partition_state with
    | `pending ->
        None
    | (`present | `destroying) as state ->
        let occupants = Xapi_gpu_partition.occupants ~__context ~self in
        let holding =
          match (state, occupants) with
          | `destroying, _ ->
              Gpu_health.Not_recorded
          | `present, [] ->
              Gpu_health.Unused
          | `present, _ :: _ ->
              Gpu_health.Used
        in
        Some ((Int64.to_int r.gPU_partition_vendor_slot_id, holding), occupants)
  in
  let rows =
    Db.GPU_partition.get_records_where ~__context
      ~expr:(Eq (Field "PGPU", Literal (Ref.string_of card)))
    |> List.filter_map row
  in
  let held = List.concat_map snd rows in
  let unplaced =
    List.exists (fun vgpu -> not (List.mem vgpu held)) (on_card ~__context ~card)
  in
  List.fold_left
    (fun slots ((slot, holding), _) ->
      By_slot.update slot
        (function
          | None when unplaced && holding = Gpu_health.Unused ->
              Some Gpu_health.Not_recorded
          | None ->
              Some holding
          | Some _ ->
              Some Gpu_health.Not_recorded
          )
        slots
    )
    By_slot.empty rows
  |> By_slot.bindings
