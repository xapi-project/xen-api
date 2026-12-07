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

(* A row being destroyed, or a second row with the slot, leaves the slot
   without one row to join to *)
let holdings ~__context ~card =
  let open Xapi_database.Db_filter_types in
  let row self =
    match Db.GPU_partition.get_state ~__context ~self with
    | `pending ->
        None
    | (`present | `destroying) as state ->
        let slot =
          Int64.to_int (Db.GPU_partition.get_vendor_slot_id ~__context ~self)
        in
        let holding =
          match (state, Xapi_gpu_partition.occupants ~__context ~self) with
          | `destroying, _ ->
              Gpu_health.Not_recorded
          | `present, [] ->
              Gpu_health.Unused
          | `present, _ :: _ ->
              Gpu_health.Used
        in
        Some (slot, holding)
  in
  Db.GPU_partition.get_refs_where ~__context
    ~expr:(Eq (Field "PGPU", Literal (Ref.string_of card)))
  |> List.filter_map row
  |> List.fold_left
       (fun slots (slot, holding) ->
         By_slot.update slot
           (function
             | None -> Some holding | Some _ -> Some Gpu_health.Not_recorded
             )
           slots
       )
       By_slot.empty
  |> By_slot.bindings
