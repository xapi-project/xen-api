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

module D = Debug.Make (struct let name = "xapi_gpu_partition_placement" end)

open D
module Occupancy = Xapi_gpu_partition_occupancy
module Capacity = Gpu.Gpu_capacity

let ( let* ) = Result.bind

(* The partition the vGPU kept, if it resumes on the host of [pgpu] *)
let kept_on_its_gpus_host ~__context ~self ~pgpu =
  match Db.PGPU.get_host ~__context ~self:pgpu with
  | host ->
      Xapi_gpu_partition.kept_partition_on ~__context ~self ~host
  | exception Db_exn.DBCache_NotFound _ ->
      None

let choice ~__context ~self =
  let pgpu = Db.VGPU.get_scheduled_to_be_resident_on ~__context ~self in
  let* () =
    if Ref.compare pgpu Ref.null = 0 then
      Error "the vGPU is not scheduled to a GPU"
    else
      Ok ()
  in
  let vgpu_type = Db.VGPU.get_type ~__context ~self in
  let* request = Occupancy.request_of ~__context ~vgpu_type in
  (* A vGPU whose VM was suspended resumes on the host of the partition it
     kept on that partition, or is refused: it is the only one offered, and
     its own binding to it takes no slot of it. On another host it gets the
     best fit, as any vGPU does *)
  let kept = kept_on_its_gpus_host ~__context ~self ~pgpu in
  let* () =
    match kept with
    | None ->
        Ok ()
    | Some partition -> (
        let named fmt =
          Printf.ksprintf Result.error
            ("the partition %s it kept " ^^ fmt)
            (Ref.string_of partition)
        in
        (* one read: the row may be destroyed at any time *)
        match
          Db.GPU_partition.get_record_internal ~__context ~self:partition
        with
        | exception Db_exn.DBCache_NotFound _ ->
            named "is gone"
        | {gPU_partition_PGPU= card; _} when Ref.compare card pgpu <> 0 ->
            named "is on PGPU %s" (Ref.string_of card)
        | {gPU_partition_state= `present; _} ->
            Ok ()
        | {gPU_partition_state= (`pending | `destroying) as state; _} ->
            named "is %s" (API.gpu_partition_state_to_string state)
      )
  in
  (* The vGPU is left out of its own reservation of the GPU, which is what is
     being chosen for; its resident partition, if any, still counts, unless it
     is the one kept *)
  let* () =
    match Occupancy.geometry ~__context ~pgpu ~placing:self ?kept request with
    | Capacity.Partitions _ ->
        Ok ()
    | Capacity.None_carved ->
        Error "the GPU is not divided"
    | Capacity.Not_applicable ->
        Error "the GPU cannot be divided"
    | Capacity.Unreadable why ->
        Error ("the GPU cannot be judged: " ^ why)
  in
  let instances =
    Occupancy.instances ~__context ~pgpu ~placing:self ?kept request
  in
  match (Capacity.choose_instance ~geometry:instances ~request, kept) with
  | Some partition, _ ->
      Ok partition
  | None, Some partition ->
      Error
        (Printf.sprintf
           "the partition %s it kept does not serve profile %Ld or has no slot \
            for it"
           (Ref.string_of partition) request.profile
        )
  | None, None ->
      Error
        (Printf.sprintf
           "none of the GPU's %d partitions of profile %Ld has a free slot"
           (List.length instances) request.profile
        )

let choose_by_policy : Xapi_gpu_partition.chooser =
 fun ~__context ~self ->
  let pgpu = Db.VGPU.get_scheduled_to_be_resident_on ~__context ~self in
  let how =
    match kept_on_its_gpus_host ~__context ~self ~pgpu with
    | Some _ ->
        "kept"
    | None ->
        "best-fit"
  in
  match choice ~__context ~self with
  | Ok partition ->
      info "VGPU %s on PGPU %s: %s partition %s (vendor slot %Ld)"
        (Ref.string_of self) (Ref.string_of pgpu) how (Ref.string_of partition)
        (Db.GPU_partition.get_vendor_slot_id ~__context ~self:partition) ;
      Some partition
  | Error why ->
      info "VGPU %s on PGPU %s: %s partition none: %s" (Ref.string_of self)
        (Ref.string_of pgpu) how why ;
      None

let placement = Xapi_gpu_partition.Placed_by choose_by_policy

(* [partition] again for [self], if it is still a present partition of its
   GPU with a slot for it: a Reserve and a Confirm, as a resume on it makes,
   after which the VGPU, which runs nowhere, is resident on no PGPU *)
let rebook_nolock ~__context ~self partition =
  let only_it ~__context ~self =
    let pgpu = Db.VGPU.get_scheduled_to_be_resident_on ~__context ~self in
    let vgpu_type = Db.VGPU.get_type ~__context ~self in
    match Occupancy.request_of ~__context ~vgpu_type with
    | Error _ ->
        None
    | Ok request -> (
      match
        Occupancy.geometry ~__context ~pgpu ~placing:self ~kept:partition
          request
      with
      | Capacity.Partitions _ ->
          Capacity.choose_instance
            ~geometry:
              (Occupancy.instances ~__context ~pgpu ~placing:self
                 ~kept:partition request
              )
            ~request
      | Capacity.None_carved | Capacity.Not_applicable | Capacity.Unreadable _
        ->
          None
    )
  in
  match Xapi_gpu_partition.locate ~__context partition with
  | None ->
      false
  | Some {card; _} -> (
      Db.VGPU.set_scheduled_to_be_resident_on ~__context ~self ~value:card ;
      match
        Xapi_gpu_partition.reserve_nolock ~__context ~self
          (Xapi_gpu_partition.Placed_by only_it)
      with
      | Xapi_gpu_partition.Reserved _ ->
          Xapi_gpu_partition.confirm_nolock ~__context ~self ~pgpu:card ;
          Db.VGPU.set_resident_on ~__context ~self ~value:Ref.null ;
          true
      | Not_placed | No_partition_needed | No_free_partition ->
          Db.VGPU.set_scheduled_to_be_resident_on ~__context ~self
            ~value:Ref.null ;
          false
    )

let restore_nolock ~__context ~self ~before =
  let now = Xapi_gpu_partition.kept_partition ~__context ~self in
  match (before, now) with
  | Some b, Some n when Ref.compare b n = 0 ->
      Xapi_gpu_partition.apply_nolock ~__context ~self
        Gpu.Gpu_partition_lifecycle.Release_suspended
  | None, None ->
      Xapi_gpu_partition.apply_nolock ~__context ~self
        Gpu.Gpu_partition_lifecycle.Release_suspended
  | _, _ -> (
      (* the call bound the VGPU to another partition, where it ran for a
         moment: that one is given up *)
      Xapi_gpu_partition.apply_nolock ~__context ~self
        Gpu.Gpu_partition_lifecycle.Release_halted ;
      match before with
      | None ->
          info "VGPU %s: suspended again with no partition, as before"
            (Ref.string_of self)
      | Some partition when rebook_nolock ~__context ~self partition ->
          info "VGPU %s: suspended again on the partition %s it kept"
            (Ref.string_of self) (Ref.string_of partition)
      | Some partition ->
          info
            "VGPU %s: the partition %s it kept is no longer free for it; it is \
             suspended with no partition, and its next resume books one"
            (Ref.string_of self) (Ref.string_of partition)
    )

(* It runs in the clean-up of a failed call, which must finish and must not
   hide that call's error: if it fails, the VGPU is left with no partition *)
let restore_after_failure_nolock ~__context ~self ~before =
  try restore_nolock ~__context ~self ~before
  with e ->
    warn "VGPU %s: its partition could not be restored, so it is released: %s"
      (Ref.string_of self) (Printexc.to_string e) ;
    Xapi_gpu_partition.apply_nolock ~__context ~self
      Gpu.Gpu_partition_lifecycle.Release_halted
