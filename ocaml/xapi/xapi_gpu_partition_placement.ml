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
