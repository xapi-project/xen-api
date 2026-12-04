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

(** Adoption of a GPU divided by hand, as a step of a read that adopts it.

    A GPU is adopted once, at a read that adopts, while it resolves to
    partition_mode_intent [adopted]: the GPU gets its own value, [enabled] or
    [disabled], which overrides its group from then on, so a later read
    adopts nothing. Adoption writes only that value and one message on the
    GPU's host; it changes nothing on the GPU and records no partition, as the
    same read records the GPU's partitions. *)

(** What a read that may adopt a GPU resolved at its start *)
type start

val start : __context:Context.t -> self:API.ref_PGPU -> may_adopt:bool -> start
(** Resolves the GPU's partition_mode_intent once, at the start of the read,
    before the read records the GPU's partitions: a GPU whose partitions are
    recorded resolves to [enabled] afterwards, so it would never be adopted.
    [may_adopt] says whether the read is one that adopts: one started by the
    pool's GPU partitioning switch, the GPU group setter or a move of the GPU
    into another group *)

val adopts : start -> bool
(** The read adopts the GPU: it may adopt, and the GPU resolved to [adopted]
    at its start *)

(** What the read does with partitions made by hand that no row records *)
type recording =
  | Record  (** records them: the GPU resolved to [enabled] *)
  | Record_and_adopt
      (** records them, then adopts the GPU with {!finish}: {!adopts} *)
  | Withhold
      (** records none, and says so: the GPU resolved to [disabled], or to
          [adopted] at a read that does not adopt. A GPU waiting for adoption
          keeps its partitions unrecorded until a read adopts it, so that
          recording them does not take it out of adoption for good *)

val recording : start -> recording

val observation :
     vfs:(unit -> int option)
  -> Gpu_partition_probe.reply
  -> Gpu.Gpu_partition_adoption.observation option
(** The observation of a decoded reply; [None] when the reply could not be
    read. [vfs] reads the GPU's VF count, and is called only when the GPU is
    divided *)

val finish :
     ?send:
       (   msg:string * int64
        -> cls:API.cls
        -> obj_uuid:string
        -> body:string
        -> unit
       )
  -> __context:Context.t
  -> start
  -> Gpu.Gpu_partition_adoption.observation
  -> unit
(** Called with the read's observation, after the read has recorded the GPU's
    partitions. On a GPU that resolved to [adopted] at the start of the read
    and whose own value has not changed since, writes the GPU's own value
    and sends the message with [send], by default {!Xapi_alert.add}; on any
    other GPU, writes nothing. A read whose
    reply could not be read has no observation, so the GPU waits for the next
    read that adopts. The caller holds what keeps any other writer of the
    GPU's partition_mode_intent out from {!start} to [finish] *)
