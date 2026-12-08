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
  (* The vGPU is left out of its own reservation of the GPU, which is what is
     being chosen for; its resident partition, if any, still counts *)
  let* () =
    match Occupancy.geometry ~__context ~pgpu ~placing:self request with
    | Capacity.Partitions _ ->
        Ok ()
    | Capacity.None_carved ->
        Error "the GPU is not divided"
    | Capacity.Not_applicable ->
        Error "the GPU cannot be divided"
    | Capacity.Unreadable why ->
        Error ("the GPU cannot be judged: " ^ why)
  in
  let instances = Occupancy.instances ~__context ~pgpu ~placing:self request in
  match Capacity.choose_instance ~geometry:instances ~request with
  | Some partition ->
      Ok partition
  | None ->
      Error
        (Printf.sprintf
           "none of the GPU's %d partitions of profile %Ld has a free slot"
           (List.length instances) request.profile
        )

let choose_by_policy : Xapi_gpu_partition.chooser =
 fun ~__context ~self ->
  let pgpu = Db.VGPU.get_scheduled_to_be_resident_on ~__context ~self in
  match choice ~__context ~self with
  | Ok partition ->
      info "VGPU %s on PGPU %s: best-fit partition %s (vendor slot %Ld)"
        (Ref.string_of self) (Ref.string_of pgpu) (Ref.string_of partition)
        (Db.GPU_partition.get_vendor_slot_id ~__context ~self:partition) ;
      Some partition
  | Error why ->
      info "VGPU %s on PGPU %s: best-fit partition none: %s"
        (Ref.string_of self) (Ref.string_of pgpu) why ;
      None

let placement = Xapi_gpu_partition.Placed_by choose_by_policy
