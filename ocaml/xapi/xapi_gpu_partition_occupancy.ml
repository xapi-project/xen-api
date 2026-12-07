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

(* Every binding counts: a vGPU both resident on and scheduled to a partition
   takes two of its slots, as it does on the card while it moves *)
let occupancy_of ~__context partition (record : Db_actions.gPU_partition_t) =
  let types =
    record.gPU_partition_resident_VGPUs @ record.gPU_partition_scheduled_VGPUs
    |> List.map (fun self -> Db.VGPU.get_type ~__context ~self)
  in
  match List.sort_uniq Ref.compare types with
  | [] ->
      Capacity.Empty
  | [vgpu_type] ->
      Capacity.Bound {vgpu_type; occupants= List.length types}
  | vgpu_type :: _ ->
      warn
        "%s: partition %s holds vGPUs of more than one type; it is counted as \
         holding %d vGPUs of type %s"
        __FUNCTION__ (Ref.string_of partition) (List.length types)
        (Ref.string_of vgpu_type) ;
      Capacity.Bound {vgpu_type; occupants= List.length types}

(* The present rows of the GPU, in the vendor's order, then by reference *)
let present_rows ~__context ~pgpu =
  Db.PGPU.get_partitions ~__context ~self:pgpu
  |> List.filter_map (fun partition ->
      match Db.GPU_partition.get_record_internal ~__context ~self:partition with
      | {gPU_partition_state= `present; _} as record ->
          Some
            {
              partition
            ; record
            ; occupancy= occupancy_of ~__context partition record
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
   not show. The rows' lists are read, not the vGPUs' own references *)
let unbound_holders ~__context ~pgpu rows =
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
  in
  unbound (fun row -> row.record.gPU_partition_resident_VGPUs) resident
  @ unbound (fun row -> row.record.gPU_partition_scheduled_VGPUs) scheduled

let take = function
  | Capacity.Empty ->
      fun vgpu_type -> Capacity.Bound {vgpu_type; occupants= 1}
  | Capacity.Bound {vgpu_type; occupants} ->
      fun _ -> Capacity.Bound {vgpu_type; occupants= occupants + 1}

(* Give [vgpu] the slot the chooser would: a time-sliced vGPU holds no
   partition, and one whose type cannot be counted is logged and left out *)
let place ~__context ~pgpu rows vgpu =
  let vgpu_type = Db.VGPU.get_type ~__context ~self:vgpu in
  if not (Xapi_vgpu_type.is_mig_backed ~__context ~self:vgpu_type) then
    rows
  else
    match request_of ~__context ~vgpu_type with
    | Error why ->
        warn "%s: vGPU %s on GPU %s is not counted on a partition: %s"
          __FUNCTION__ (Ref.string_of vgpu) (Ref.string_of pgpu) why ;
        rows
    | Ok request -> (
        let geometry =
          List.mapi (fun i row -> (i, row)) rows
          |> List.filter (fun (_, row) ->
              serves ~type_profile_id:request.profile row.record
          )
          |> List.map (fun (i, row) ->
              ({Capacity.profile= request.profile; occupancy= row.occupancy}, i)
          )
        in
        match Capacity.choose_instance ~geometry ~request with
        | None ->
            warn
              "%s: vGPU %s on GPU %s has no free partition left for it; it is \
               not counted on one"
              __FUNCTION__ (Ref.string_of vgpu) (Ref.string_of pgpu) ;
            rows
        | Some chosen ->
            List.mapi
              (fun i row ->
                if i = chosen then
                  {row with occupancy= take row.occupancy vgpu_type}
                else
                  row
              )
              rows
      )

let instances ~__context ~pgpu ?(pre_allocated = []) (request : request) =
  let rows = present_rows ~__context ~pgpu in
  unbound_holders ~__context ~pgpu rows @ pre_allocated
  |> List.fold_left (place ~__context ~pgpu) rows
  |> List.filter (fun row -> serves ~type_profile_id:request.profile row.record)
  |> List.map (fun row ->
      ( {
          Capacity.profile= row.record.gPU_partition_profile_id
        ; occupancy= row.occupancy
        }
      , row.partition
      )
  )

let geometry ~__context ~pgpu ?pre_allocated request =
  match Db.PGPU.get_partition_mode ~__context ~self:pgpu with
  | `enabled ->
      Capacity.Partitions
        (instances ~__context ~pgpu ?pre_allocated request |> List.map fst)
  | `unknown ->
      Capacity.Unreadable "the division of the GPU could not be read"
  | `possibly_enabled ->
      Capacity.Unreadable
        "the GPU was divided and has not been read as undivided since"
  | `disabled | `enable_on_reboot | `disable_on_reboot ->
      Capacity.None_carved
  | `not_supported | `not_checked | `not_in_use ->
      Capacity.Not_applicable
