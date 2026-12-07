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

(** Which vGPUs hold each partition of a GPU, read from the database: the one
    reader that admission and the choice of a partition share, so that a GPU
    has room for a vGPU exactly when a partition can be chosen for it.

    A partition is a [present] GPU_partition row of the GPU; a row that is
    [pending] or [destroying] names no GPU instance a vGPU could use, and is
    never counted. Each row's occupants are its resident and its scheduled
    vGPUs, every binding counted: a vGPU moving from one partition of a GPU to
    another holds both until the move ends, as the driver does. No vGPU is
    left out, the one being placed included. The one binding not counted is
    the booking of a vGPU that runs nowhere (its VM was suspended) on the
    partition it is still resident on: it is one vGPU on the card, which its
    resident binding counts already. *)

(** A vGPU type's needs: the profile id of its partition, the type, and how
    many vGPUs of it share one partition *)
type request = (int64, API.ref_VGPU_type) Gpu.Gpu_capacity.request

type instance = (int64, API.ref_VGPU_type) Gpu.Gpu_capacity.instance

val serves : type_profile_id:int64 -> Db_actions.gPU_partition_t -> bool
(** Whether a partition can hold a vGPU of a type whose partition profile id
    is [type_profile_id]: both ids are known (not negative) and equal. A row or
    a type whose id is not known yet serves nothing. *)

val bound_vgpus : __context:Context.t -> pgpu:API.ref_PGPU -> API.ref_VGPU list
(** The vGPUs bound to a partition of [pgpu], resident or scheduled, whatever
    the partition's state, each once: a vGPU of a suspended VM that kept its
    partition included, which no card-level list shows. *)

val bound : __context:Context.t -> pgpu:API.ref_PGPU -> bool
(** Whether a vGPU is bound to a partition of [pgpu], resident or scheduled,
    whatever the partition's state: a partition that a suspended VM kept
    counts, as does one a read marked [pending]. Such a GPU cannot be given
    whole to another VM. *)

val request_of :
  __context:Context.t -> vgpu_type:API.ref_VGPU_type -> (request, string) result
(** The needs of a partition-backed vGPU type, or why it has none that can be
    counted: the type is not partition-backed, the profile id of its partition
    is not known yet (no read of a GPU has given it), or the manifest gives no
    number of vGPUs per partition. *)

val instances :
     __context:Context.t
  -> pgpu:API.ref_PGPU
  -> ?pre_allocated:API.ref_VGPU list
  -> ?placing:API.ref_VGPU
  -> ?kept:API.ref_GPU_partition
  -> request
  -> (instance * API.ref_GPU_partition) list
(** The partitions of [pgpu] that serve [request], each with its occupancy, in
    a stable order.

    A partition-backed vGPU that the GPU holds (resident or scheduled) with no
    binding to one of its present partitions went where the driver put it,
    which no read shows: it takes all of an empty partition of its profile, so
    that the count is never more than the GPU has. Then each of
    [pre_allocated] (vGPUs a dry run has placed on [pgpu] but not booked) takes
    the slot the chooser would give it, in turn; one that kept a partition of
    [pgpu] when its VM was suspended takes none, as that binding counts
    already.

    [placing] is the vGPU a partition is being chosen for. The GPU already
    holds it as scheduled, at the card level, with no partition yet: that
    reservation is what the choice is for, so it takes no slot. Every other
    binding of it counts, its resident one included, so a vGPU moving between
    two partitions of one GPU needs a second one.

    [kept] is the partition [placing] kept when its VM was suspended
    ({!Xapi_gpu_partition.kept_partition}): the VM resumes on that one or on
    none. Only it is given, if it is a present partition of [pgpu] that
    serves [request], and [placing]'s resident binding to it takes no slot,
    since that is the binding being resumed.

    Empty when one of those vGPUs cannot be placed: its type cannot be counted,
    no empty partition of its profile is left for a vGPU running with none
    booked, or no slot is left for a dry run's vGPU. {!geometry} then says
    why. *)

val geometry :
     __context:Context.t
  -> pgpu:API.ref_PGPU
  -> ?pre_allocated:API.ref_VGPU list
  -> ?placing:API.ref_VGPU
  -> ?kept:API.ref_GPU_partition
  -> request
  -> (int64, API.ref_VGPU_type) Gpu.Gpu_capacity.geometry
(** The GPU as {!Gpu.Gpu_capacity.free_slots} counts it, by its stored
    [partition_mode]: the {!instances} of a GPU that is [enabled]; [Unreadable]
    when its division is not known ([unknown], [possibly_enabled]) or a vGPU it
    holds cannot be placed; none for any other mode, a GPU that is divided with
    no partition included. For an [enabled] GPU, [free_slots] of it is
    positive exactly when {!Gpu.Gpu_capacity.choose_instance} over {!instances}
    finds a partition; a chooser reads [geometry] first for any other mode. *)
