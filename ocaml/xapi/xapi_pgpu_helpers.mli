(*
 * Copyright (C) Citrix Systems Inc.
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

val assert_VGPU_type_enabled :
     __context:Context.t
  -> self:API.ref_PGPU
  -> vgpu_type:API.ref_VGPU_type
  -> unit
(** Check that the specified type of VGPU is enabled on this PGPU. *)

val assert_VGPU_type_supported :
     __context:Context.t
  -> self:API.ref_PGPU
  -> vgpu_type:API.ref_VGPU_type
  -> unit
(** Check that the specified type of VGPU is supported on this PGPU. *)

val assert_VGPU_type_allowed :
     __context:Context.t
  -> self:API.ref_PGPU
  -> vgpu_type:API.ref_VGPU_type
  -> unit
(** Any VGPUs already resident on this PGPU must be compatible with the type of
 *  the VGPUs already running on the PGPU. For now, we only allow one VGPU_type
 *  to run on a PGPU at any one time. *)

val get_allocated_VGPUs :
  __context:Context.t -> self:API.ref_PGPU -> API.ref_VGPU list
(** The vGPUs that are resident on this PGPU or scheduled to be. *)

val assert_no_resident_VGPUs_of_type :
     __context:Context.t
  -> self:API.ref_PGPU
  -> vgpu_type:API.ref_VGPU_type
  -> unit
(** Check that no VMs resident on this PGPU have the specified type. *)

(* Return the number of VGPUs of the specified type for which capacity
 * remains on the PGPU, or the reason there is none. *)
val get_remaining_capacity_internal :
     __context:Context.t
  -> self:API.ref_PGPU
  -> vgpu_type:API.ref_VGPU_type
  -> pre_allocate_list:(API.ref_VGPU * API.ref_PGPU) list
  -> (int64, Vgpu_refusal.t) result

val no_free_partition :
     Xapi_gpu_partition_occupancy.request
  -> Xapi_gpu_partition_occupancy.instance list
  -> string
(** [no_free_partition request instances] says why the partitions
    [instances] of a GPU have no free slot for [request]: the GPU has no
    partition of the request's profile, or how many of them are held by
    another type and how many are full. It begins "no free partition". *)

val partition_room :
     __context:Context.t
  -> self:API.ref_PGPU
  -> vgpu_type:API.ref_VGPU_type
  -> pre_allocated:API.ref_VGPU list
  -> (int64, string) result
(** The free slots that the GPU [self] has for a partition-backed
    [vgpu_type], counted from its partitions after placing the VGPUs
    [pre_allocated] in turn, or why it has none. This is the count, and the
    reason logged, of {!get_remaining_capacity_internal} for such a type once
    the type's kind has been checked against the GPU's request. *)

val get_remaining_capacity_logged :
     log:(string -> unit)
  -> __context:Context.t
  -> self:API.ref_PGPU
  -> vgpu_type:API.ref_VGPU_type
  -> pre_allocate_list:(API.ref_VGPU * API.ref_PGPU) list
  -> int64
(** The number of VGPUs of the specified type for which capacity remains on the
    PGPU, or [0L] when it refuses the type. A refusal is given to [log] as one
    line naming the PGPU, the type and the refusal, which begins with the API
    error code it is reported as. A refusal for no room carries no more than
    that: the precise reason, such as which partitions are taken, is written
    to the debug log where it is found, as {!partition_room} gives it. *)

val get_remaining_capacity :
     __context:Context.t
  -> self:API.ref_PGPU
  -> vgpu_type:API.ref_VGPU_type
  -> pre_allocate_list:(API.ref_VGPU * API.ref_PGPU) list
  -> int64
(** {!get_remaining_capacity_logged} writing to the debug log. *)

val assert_capacity_exists_for_VGPU_type :
     __context:Context.t
  -> self:API.ref_PGPU
  -> vgpu_type:API.ref_VGPU_type
  -> unit
(** Check that the PGPU has capacity to run the specified VGPU. *)

val assert_destination_pgpu_is_compatible_with_vm :
     __context:Context.t
  -> vm:API.ref_VM
  -> vgpu:API.ref_VGPU
  -> pgpu:API.ref_PGPU
  -> host:API.ref_host
  -> ?remote:(Rpc.call -> Rpc.response Client.Id.t) * [< `session] Ref.t
  -> unit
  -> unit
(** Check that the PGPU selected is compatible with the VM VGPU.
 *  Currently checks only nvml compatibility if Nvidia VGPUs
 *  are detected. *)

val assert_destination_has_pgpu_compatible_with_vm :
     __context:Context.t
  -> vm:API.ref_VM
  -> vgpu_map:(API.ref_VGPU * API.ref_GPU_group) list
  -> host:API.ref_host
  -> ?remote:(Rpc.call -> Rpc.response Client.Id.t) * [< `session] Ref.t
  -> unit
  -> unit
(** Check that the host has a PGPU compatible with the VM VGPU.
 *  Currently checks only nvml compatibility if Nvidia VGPUs
 *  are detected. *)
