(*
 * Copyright (C) Cloud Software Group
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

module D = Debug.Make (struct let name = "xapi_gpu_partition_occupancy" end)

open D
module Capacity = Gpu.Gpu_capacity

type request = (int64, API.ref_VGPU_type) Capacity.request

type instance = (int64, API.ref_VGPU_type) Capacity.instance

let serves ~type_profile_id (row : Db_actions.gPU_partition_t) =
  type_profile_id >= 0L
  && Int64.equal row.gPU_partition_profile_id type_profile_id

let request_of ~__context ~vgpu_type =
  match Xapi_vgpu_type.partition_slices ~__context ~self:vgpu_type with
  | None ->
      Error "the type is not partition-backed"
  | Some _ -> (
      let profile =
        Db.VGPU_type.get_partition_profile_id ~__context ~self:vgpu_type
      in
      if profile < 0L then
        Error
          "the profile id of the type's partition is not known yet: no read of \
           a GPU has given it"
      else
        match Xapi_vgpu_type.partition_max_vgpus ~__context ~self:vgpu_type with
        | None ->
            Error
              "the manifest gives no number of vGPUs per partition for the type"
        | Some weight ->
            Ok {Capacity.profile; vgpu_type; weight= Int64.to_int weight}
    )

type row = {
    partition: API.ref_GPU_partition
  ; record: Db_actions.gPU_partition_t
  ; occupancy: API.ref_VGPU_type Capacity.occupancy
}

(* A read of a vGPU, or [None] for one destroyed since a list that names it
   was read: such a vGPU holds nothing *)
let vgpu_read f ~__context ~self =
  try Some (f ~__context ~self) with Db_exn.DBCache_NotFound _ -> None

(* Every binding counts: a vGPU both resident on and scheduled to a partition
   takes two of its slots, as it does on the card while it moves. Two
   exceptions are for a VM that was suspended, whose vGPU runs nowhere. A
   vGPU booked again on the partition it kept, before it runs, is one vGPU on
   the card, and takes one slot. And [returning], a vGPU coming back to the
   partition it kept: that binding is what the choice is for, so it takes no
   slot of it. *)
let occupancy_of ~__context ?returning partition
    (record : Db_actions.gPU_partition_t) =
  let mem self = List.exists (fun v -> Ref.compare v self = 0) in
  let resident =
    match returning with
    | Some (vgpu, kept) when Ref.compare kept partition = 0 ->
        List.filter
          (fun self -> Ref.compare self vgpu <> 0)
          record.gPU_partition_resident_VGPUs
    | Some _ | None ->
        record.gPU_partition_resident_VGPUs
  in
  let runs_nowhere self =
    Option.is_none
      (Option.bind
         (vgpu_read Db.VGPU.get_resident_on ~__context ~self)
         Ref.to_option
      )
  in
  let scheduled =
    List.filter
      (fun self ->
        not (mem self record.gPU_partition_resident_VGPUs && runs_nowhere self)
      )
      record.gPU_partition_scheduled_VGPUs
  in
  let types =
    resident @ scheduled
    |> List.filter_map (fun self -> vgpu_read Db.VGPU.get_type ~__context ~self)
  in
  match List.sort_uniq Ref.compare types with
  | [] ->
      Capacity.Empty
  | [vgpu_type] ->
      Capacity.Bound {vgpu_type; occupants= List.length types}
  | vgpu_type :: _ ->
      debug
        "%s: partition %s holds vGPUs of more than one type; it is counted as \
         holding %d vGPUs of type %s"
        __FUNCTION__ (Ref.string_of partition) (List.length types)
        (Ref.string_of vgpu_type) ;
      Capacity.Bound {vgpu_type; occupants= List.length types}

let bound_vgpus ~__context ~pgpu =
  Db.PGPU.get_partitions ~__context ~self:pgpu
  |> List.concat_map (fun partition ->
      match Db.GPU_partition.get_record_internal ~__context ~self:partition with
      | record ->
          record.gPU_partition_resident_VGPUs
          @ record.gPU_partition_scheduled_VGPUs
      | exception Db_exn.DBCache_NotFound _ ->
          []
  )
  |> List.sort_uniq Ref.compare

let bound ~__context ~pgpu = bound_vgpus ~__context ~pgpu <> []

(* The present rows of the GPU, in the vendor's order, then by reference *)
let present_rows ~__context ~pgpu ?returning () =
  Db.PGPU.get_partitions ~__context ~self:pgpu
  |> List.filter_map (fun partition ->
      match Db.GPU_partition.get_record_internal ~__context ~self:partition with
      | {gPU_partition_state= `present; _} as record ->
          Some
            {
              partition
            ; record
            ; occupancy= occupancy_of ~__context ?returning partition record
            }
      | {gPU_partition_state= `pending | `destroying; _} ->
          None
      | exception Db_exn.DBCache_NotFound _ ->
          (* destroyed since the GPU's list was read *)
          None
  )
  |> List.stable_sort (fun a b ->
      match
        Int64.compare a.record.gPU_partition_vendor_slot_id
          b.record.gPU_partition_vendor_slot_id
      with
      | 0 ->
          Ref.compare a.partition b.partition
      | c ->
          c
  )

(* The vGPUs the GPU holds, resident then scheduled, that no present row of
   the GPU lists among its vGPUs of the same kind: what a row's occupants do
   not show. The rows' lists are read, not the vGPUs' own references. The
   card's reservation of [placing] is the one a partition is being chosen for,
   so it is left out; its resident one, if any, is not *)
let unbound_holders ~__context ~pgpu ?placing rows =
  let unbound listed vgpus =
    let listed = List.concat_map listed rows in
    List.sort Ref.compare vgpus
    |> List.filter (fun self ->
        not (List.exists (fun v -> Ref.compare v self = 0) listed)
    )
  in
  let resident = Db.PGPU.get_resident_VGPUs ~__context ~self:pgpu in
  let scheduled =
    let open Xapi_database.Db_filter_types in
    Db.VGPU.get_refs_where ~__context
      ~expr:
        (Eq (Field "scheduled_to_be_resident_on", Literal (Ref.string_of pgpu)))
    |> List.filter (fun self ->
        match placing with
        | Some placing ->
            Ref.compare self placing <> 0
        | None ->
            true
    )
  in
  unbound (fun row -> row.record.gPU_partition_resident_VGPUs) resident
  @ unbound (fun row -> row.record.gPU_partition_scheduled_VGPUs) scheduled

let take ~vgpu_type ~slots = function
  | Capacity.Empty ->
      Capacity.Bound {vgpu_type; occupants= slots}
  | Capacity.Bound {vgpu_type; occupants} ->
      Capacity.Bound {vgpu_type; occupants= occupants + slots}

(* How a vGPU with no partition booked is given one. [Best_fit] is the slot
   the chooser would give, for the vGPUs a dry run has placed. A vGPU running
   on the GPU went where the driver put it, which no read shows: [Whole] takes
   all of an empty partition, and when none is left the GPU is not judged. A
   slot guessed next to a booked vGPU could be one the driver gave to another
   type, so the count could be more than the GPU has. *)
type placement = Best_fit | Whole

(* A time-sliced vGPU, or one destroyed since it was listed, holds no
   partition. A partition-backed one that cannot be placed is an [Error]: the
   GPU cannot be judged with it left out. *)
let place ~__context ~how rows vgpu =
  match vgpu_read Db.VGPU.get_type ~__context ~self:vgpu with
  | None ->
      Ok rows
  | Some vgpu_type
    when not (Xapi_vgpu_type.is_mig_backed ~__context ~self:vgpu_type) ->
      Ok rows
  | Some vgpu_type ->
      let ( let* ) = Result.bind in
      let* request =
        request_of ~__context ~vgpu_type
        |> Result.map_error (fun why ->
            Printf.sprintf "vGPU %s cannot be counted: %s" (Ref.string_of vgpu)
              why
        )
      in
      let serving =
        List.mapi (fun i row -> (i, row)) rows
        |> List.filter (fun (_, row) ->
            serves ~type_profile_id:request.profile row.record
        )
      in
      let empty =
        List.find_map
          (function i, {occupancy= Capacity.Empty; _} -> Some i | _ -> None)
          serving
      in
      let* chosen, slots =
        match (how, empty) with
        | Whole, Some i ->
            Ok (i, request.weight)
        | Whole, None ->
            Error
              (Printf.sprintf
                 "vGPU %s runs on the GPU with no partition booked, and no \
                  empty partition of its profile is left for it: which \
                  partition the driver gave it cannot be told"
                 (Ref.string_of vgpu)
              )
        | Best_fit, _ ->
            List.map
              (fun (i, row) ->
                ( {Capacity.profile= request.profile; occupancy= row.occupancy}
                , i
                )
              )
              serving
            |> fun geometry ->
            Capacity.choose_instance ~geometry ~request
            |> Option.map (fun i -> (i, 1))
            |> Option.to_result
                 ~none:
                   (Printf.sprintf "vGPU %s has no free partition left for it"
                      (Ref.string_of vgpu)
                   )
      in
      Ok
        (List.mapi
           (fun i row ->
             if i = chosen then
               {row with occupancy= take ~vgpu_type ~slots row.occupancy}
             else
               row
           )
           rows
        )

(* A vGPU a dry run placed, which kept a partition of the GPU when its VM was
   suspended: it runs nowhere, and its binding to that row already counts *)
let kept_on_a_row ~__context rows vgpu =
  Option.is_none
    (Option.bind
       (vgpu_read Db.VGPU.get_resident_on ~__context ~self:vgpu)
       Ref.to_option
    )
  && List.exists
       (fun row ->
         List.exists
           (fun self -> Ref.compare self vgpu = 0)
           row.record.gPU_partition_resident_VGPUs
       )
       rows

(* The GPU's present rows with every vGPU it holds placed, or why a vGPU
   cannot be *)
let placed_rows ~__context ~pgpu ?placing ?kept ~pre_allocated () =
  let ( let* ) = Result.bind in
  let returning =
    match (placing, kept) with
    | Some vgpu, Some partition ->
        Some (vgpu, partition)
    | None, _ | _, None ->
        None
  in
  let rows = present_rows ~__context ~pgpu ?returning () in
  let place how rows vgpus =
    List.fold_left
      (fun rows vgpu ->
        let* rows = rows in
        place ~__context ~how rows vgpu
      )
      (Ok rows) vgpus
  in
  let* rows =
    place Whole rows (unbound_holders ~__context ~pgpu ?placing rows)
  in
  place Best_fit rows
    (List.filter
       (fun vgpu -> not (kept_on_a_row ~__context rows vgpu))
       pre_allocated
    )

(* A vGPU returning to the partition it kept is offered that one only *)
let instances_of ?kept (request : request) rows =
  List.filter
    (fun row ->
      serves ~type_profile_id:request.profile row.record
      &&
      match kept with
      | Some partition ->
          Ref.compare partition row.partition = 0
      | None ->
          true
    )
    rows
  |> List.map (fun row ->
      ( {
          Capacity.profile= row.record.gPU_partition_profile_id
        ; occupancy= row.occupancy
        }
      , row.partition
      )
  )

let instances ~__context ~pgpu ?(pre_allocated = []) ?placing ?kept request =
  match placed_rows ~__context ~pgpu ?placing ?kept ~pre_allocated () with
  | Ok rows ->
      instances_of ?kept request rows
  | Error why ->
      debug "%s: GPU %s: no partition is offered: %s" __FUNCTION__
        (Ref.string_of pgpu) why ;
      []

let geometry ~__context ~pgpu ?(pre_allocated = []) ?placing ?kept request =
  match Db.PGPU.get_partition_mode ~__context ~self:pgpu with
  | `enabled -> (
    match placed_rows ~__context ~pgpu ?placing ?kept ~pre_allocated () with
    | Ok rows ->
        Capacity.Partitions (instances_of ?kept request rows |> List.map fst)
    | Error why ->
        Capacity.Unreadable why
  )
  | `unknown ->
      Capacity.Unreadable "the division of the GPU could not be read"
  | `possibly_enabled ->
      Capacity.Unreadable
        "the GPU was divided and has not been read as undivided since"
  | `disabled | `enable_on_reboot | `disable_on_reboot ->
      Capacity.None_carved
  | `not_supported | `not_checked | `not_in_use ->
      Capacity.Not_applicable
