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
  ; renumbered: (row * int64) list
        (** rows that the read shows with another vendor id, and that id *)
}

val plan_manual : rows:row list -> Gpu_partition_probe.t -> manual_plan
(** A row and a partition are the same partition when their profiles and
    placement starts are equal. Only a read that shows partitions creates
    rows; the rows of a GPU that could not be read are not listed *)

(** What a read does with the partitions that no row has *)
type recording =
  | Record
      (** records them; when the GPU had no row, says so in one message on
          its host, GPU_PARTITIONS_ADOPTED *)
  | Record_quietly
      (** records them, and sends no message: the read adopts the GPU, and
          adoption sends its own *)
  | Withhold
      (** records none, and names them in one message on the GPU's host,
          GPU_PARTITIONS_WITHHELD; renumbers the rows it has as [Record]
          does *)

val apply_manual :
     ?send:
       (   msg:string * int64
        -> cls:API.cls
        -> obj_uuid:string
        -> body:string
        -> unit
       )
  -> ?recording:recording
  -> __context:Context.t
  -> self:API.ref_PGPU
  -> Gpu_partition_probe.t
  -> unit
(** Creates the rows of [plan_manual] for the GPU [self], as [recording]
    (by default [Record]) says, writes the new vendor ids of the [renumbered]
    rows and, unless the plan is empty, logs one line naming what it created,
    withheld, did not see and renumbered. Messages go through [send], by
    default {!Xapi_alert.add} *)
