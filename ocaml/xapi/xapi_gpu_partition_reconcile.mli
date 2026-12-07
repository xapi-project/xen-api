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

(** A GPU's GPU_partition rows, from what a read of the GPU finds.

    These rows are managed by hand: xapi records each partition that an
    administrator made, and no read deletes a row. Rows that xapi manages
    itself, which it may also delete, get functions of their own.

    Callers hold Xapi_host.gpu_partitioning_m from the GPU's read through
    [apply_manual], and xapi makes or destroys no partition meanwhile. A row's
    placement_start and placement_size are written here only, when the row is
    created. *)

(** A row of the GPU, as the database holds it *)
type row = API.ref_GPU_partition * Db_actions.gPU_partition_t

(** What one read changes in a GPU's rows; a record, so that a field added
    later changes none of its readers *)
type manual_plan = {
    create: Gpumon_interface.Partition_helper.V1_0.Geometry.gpu_instance list
        (** partitions that no row has, in the read's order *)
  ; withheld: Gpumon_interface.Partition_helper.V1_0.Geometry.gpu_instance list
        (** partitions that overlap a row, or a partition before them in
            [create]: recorded once the row in their way is destroyed *)
  ; unseen: row list  (** rows the read did not show; they are kept *)
  ; shown: row list
        (** rows the read shows; empty unless the read shows partitions *)
  ; renumbered: (row * int64) list
        (** rows that the read shows with another vendor id, and that id *)
  ; identified: (row * int64) list
        (** rows whose stored profile id (-1, unknown, included) differs from the
            non-negative id the read gives their partition, and that id; a
            negative id in a read lists none *)
}

val plan_manual : rows:row list -> Gpu_partition_probe.t -> manual_plan
(** A row and a partition are the same partition when their profiles and
    placement starts are equal. Only a read that shows partitions creates
    rows; the rows of a GPU that could not be read are not listed *)

val shown_as :
     row
  -> Gpu_partition_probe.t
  -> Gpumon_interface.Partition_helper.V1_0.Geometry.gpu_instance option
(** The partition of a read that is the row's partition, as [plan_manual]
    matches them: the card's own profile id and placement, which the row does
    not keep. [None] when the read shows no such partition, or is not a read
    that shows partitions *)

val string_of_instance :
  Gpumon_interface.Partition_helper.V1_0.Geometry.gpu_instance -> string
(** A partition as the logs and the alert name it: its profile, and its
    placement as start:size *)

(** Whether {!apply_manual} makes a row for a partition that the read shows and
    no row stands for: [`Record] makes it, [`Withhold] leaves it on the card
    with no row. The other writes of {!apply_manual} are the same under both *)
type new_rows = [`Record | `Withhold]

val rows_of : __context:Context.t -> self:API.ref_PGPU -> row list
(** The rows that the database holds for the GPU [self] *)

val unrecorded :
     __context:Context.t
  -> self:API.ref_PGPU
  -> Gpu_partition_probe.t
  -> Gpumon_interface.Partition_helper.V1_0.Geometry.gpu_instance list
(** The partitions of the read that [apply_manual] with [`Record] would make a
    row for now: those of [plan_manual]'s [create] for the rows that the
    database holds for the GPU [self] *)

val apply_manual :
     new_rows:new_rows
  -> __context:Context.t
  -> self:API.ref_PGPU
  -> Gpu_partition_probe.t
  -> unit
(** Creates the rows of [plan_manual] for the GPU [self], with state [present],
    managed_by [manual] and the read's profile id (none of them under
    [~new_rows:`Withhold]), writes the new
    vendor ids of the [renumbered] rows, the profile ids of the [identified]
    rows and, unless the plan is empty, logs one line naming what it created,
    withheld, did not see, shows again (a state change to [present]),
    renumbered and gave a profile id. The rows of a good read take the state
    [present] if it shows them and [pending] if it does not, and a write
    happens only when the state changes; a row that is [destroying] keeps that
    state, and a GPU that could not be read keeps its rows' states *)

(** A kept row whose partition is to be made again: its uuid, the profile id
    that the row stores, [None] when it is unknown (-1), and the stored
    placement start *)
type kept = {uuid: string; profile_id: int option; start: int}

val restorable : rows:row list -> Gpu_partition_probe.t -> kept list * row list
(** The rows that [plan_manual] does not see in the read, that are not being
    destroyed, and whose stored placement overlaps no partition of the read,
    in [plan_manual]'s order; and the rows left out because a partition of the
    read holds their place *)

val restore :
  __context:Context.t -> self:API.ref_PGPU -> Gpu_partition_probe.t -> kept list
(** [restorable] for the rows that the database holds for the GPU [self], now:
    call it after [apply_manual] of the same read. It logs one line naming the
    rows left out *)

(** A vGPU type's row, as the database holds it *)
type type_row = API.ref_VGPU_type * Db_actions.vGPU_type_t

val plan_type_profile_ids :
     rows:type_row list
  -> Gpumon_interface.Partition_helper.V1_0.Geometry.type_profile list
  -> (type_row * int64) list
(** The rows whose stored [partition_profile_id] differs from the non-negative
    id that a read gives the type their [internal_config] [type_id] names, and
    that id. A type that the read does not mention, or gives no id or a
    negative one, as a time-sliced type is, lists none: its stored id is
    kept *)

val apply_type_profiles :
     __context:Context.t
  -> Gpumon_interface.Partition_helper.V1_0.Geometry.type_profile list
  -> unit
(** Writes the ids of [plan_type_profile_ids] to every vGPU type row, and logs
    one line naming them unless there are none. Only this writes
    [partition_profile_id]; the type scan never does *)
