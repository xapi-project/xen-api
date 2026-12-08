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

module D = Debug.Make (struct let name = "xapi_gpu_health" end)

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

(* Written only when it changes, so that a card read again and again writes
   nothing, and each change is logged with its reason *)
let set_requires_reset ~__context ~card ~why value =
  if Db.PGPU.get_requires_reset ~__context ~self:card <> value then (
    D.info "GPU %s: requires_reset is now %b: %s"
      (Db.PGPU.get_uuid ~__context ~self:card)
      value why ;
    Db.PGPU.set_requires_reset ~__context ~self:card ~value
  )

let describe = function
  | None ->
      "no verdict"
  | Some (v : Gpu_health.verdict) ->
      Printf.sprintf "%s (%s)"
        (Gpu_health.string_of_health v.health)
        (Gpu_health.string_of_card_cause v.card_cause)

let record ~__context ~card ~apart first second =
  match (first, second) with
  | Some f, Some s when Gpu_health.confirms ~apart f s ->
      set_requires_reset ~__context ~card true
        ~why:
          (Printf.sprintf "two verdicts %s apart agree that it is stuck"
             (Fmt.to_to_string Mtime.Span.pp apart)
          )
  | (None | Some _), (None | Some _) ->
      set_requires_reset ~__context ~card false
        ~why:
          (Printf.sprintf "the verdicts are %s, then %s" (describe first)
             (describe second)
          )

let forget ~__context ~card ~why =
  set_requires_reset ~__context ~card false ~why

let forget_after_mode_change ~__context ~card
    (outcome : Gpu_partition_probe.mode_outcome) =
  match outcome with
  | Mode_set _ | Mode_unknown _ ->
      forget ~__context ~card
        ~why:"xapi has changed the card's MIG mode, or may have"
  | Mode_already _ | Mode_refused _ | Mode_instances_present _ | Mode_pending _
    ->
      ()

let forget_at_start ~__context ~host =
  Db.Host.get_PGPUs ~__context ~self:host
  |> List.iter (fun card ->
      try
        forget ~__context ~card
          ~why:"xapi has started, and the card may have been reset meanwhile"
      with Db_exn.DBCache_NotFound _ -> ()
  )
