(*
 * Copyright (C) 2006-2011 Citrix Systems Inc.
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

(** Module that defines API functions for GPU_group objects
 * @group Graphics
*)

val create :
     __context:Context.t
  -> name_label:string
  -> name_description:string
  -> other_config:(string * string) list
  -> [`GPU_group] Ref.t
(** Create a GPU group. *)

val destroy : __context:Context.t -> self:[`GPU_group] Ref.t -> unit
(** Destroy a GPU group. *)

val find_or_create :
     __context:Context.t
  -> partitioning_enabled:bool
  -> [`PGPU] Ref.t
  -> [`GPU_group] Ref.t
(** Find a GPU group for a given pGPU, or create a new one. While GPU
    partitioning is enabled, a new GPU joins the group that xapi made for its
    model. *)

val mark_model_groups : __context:Context.t -> unit
(** Mark, for each model that has groups and none marked, the group that has the
    name xapi gives a model's group, else the one with the lowest uuid. *)

val update_enabled_VGPU_types :
  __context:Context.t -> self:[`GPU_group] Ref.t -> unit

val update_supported_VGPU_types :
  __context:Context.t -> self:[`GPU_group] Ref.t -> unit

val get_remaining_capacity_internal :
     __context:Context.t
  -> self:[`GPU_group] Ref.t
  -> vgpu_type:[`VGPU_type] Ref.t
  -> (int64, Vgpu_refusal.t) result

val get_remaining_capacity :
     __context:Context.t
  -> self:[`GPU_group] Ref.t
  -> vgpu_type:[`VGPU_type] Ref.t
  -> int64

val set_partition_mode_intent :
     __context:Context.t
  -> self:[`GPU_group] Ref.t
  -> value:API.partition_mode_intent
  -> unit
(** Raises NOT_SUPPORTED_DURING_UPGRADE as
    {!Xapi_partition_mode_intent.assert_gpu_partitioning_can_be_enabled} does,
    then VALUE_NOT_SUPPORTED for [`not_checked] and [`delegated] ([`adopted]
    is accepted),
    and, for a request that makes the GPUs following the group divided,
    FEATURE_RESTRICTED or GPU_PARTITIONING_STATUS_NOT_REPORTED as
    {!Xapi_partition_mode_intent.assert_gpu_partitioning_can_be_turned_on}
    does. Otherwise stores the value on the group, then runs the request of each
    GPU in the group that has none of its own again on its host, the hosts in
    parallel; a host that is not live runs it at its start. Raises the first
    failure, with the value stored: asking again runs the GPUs again.
    OTHER_OPERATION_IN_PROGRESS stops the other GPUs of the host that was
    busy *)
