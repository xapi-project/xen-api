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

(** Undivides a GPU that no VM uses: destroys its recorded GPU instances, then
    turns its MIG mode off. The effects are arguments, so that the callers
    choose the locks they run under and tests stand in for the helper. Nothing
    here enables VFs, since the order of operations builds no such step. *)

type instance = Gpumon_interface.Partition_helper.V1_0.Geometry.gpu_instance

(** What the drain of one GPU found, after the GPU was observed again *)
type verdict =
  | Drained  (** the GPU is not divided, or cannot be *)
  | Occupied  (** a VGPU runs on it, or is reserved on it: nothing was done *)
  | Transient of string
      (** a later pass may drain it: the helper's lock or the GPU was busy, or
          a read did not settle; the text says which *)
  | Stuck of string
      (** a person must act, or a later observation must say more: the card is
          left as it is; the text says what was found *)
  | Declined of Gpu_partition_probe.refusal
      (** the helper refused a step for a reason that a later pass does not
          change: it lacks the command, the driver is too old, or it said no *)
  | Partly_done of string
      (** a destroy did only part of its work; asking again retries it *)
  | Reset_pending of string
      (** the mode is set to turn off at the GPU's next reset, and the GPU's
          mode is recorded as such *)

val drain_card :
     occupied:(unit -> bool)
  -> observe:
       (   unit
        -> ( (unit, instance list) Gpu_partition_helper.observation
           , string
           )
           result
       )
  -> destroy:(instance -> Gpu_partition_probe.destroy_outcome)
  -> mode_off:(unit -> Gpu_partition_probe.mode_outcome)
  -> record:(Gpu_partition_probe.reply -> unit)
  -> verdict
(** Nothing is done to an occupied GPU. Otherwise the GPU is observed, then:
    a divided GPU with its VFs enabled or not has its recorded instances
    destroyed, then its mode turned off; one whose mode change is pending has
    the mode turned off again; one that is not divided, has no SR-IOV or cannot
    be divided is [Drained]; one that holds partitions without VFs, whose mode
    cannot be read, whose partitions cannot be read or do not agree with its
    mode or its VF count, is [Stuck]. [record] gets the reply of each
    observation that was read. After any step that ran, successful or not, the
    GPU is observed again before the verdict. An exception from [observe],
    [destroy] or [mode_off] is logged and is an outcome that is not known. A
    refusal for a lock or a card in use, and an outcome not known, are
    [Transient]; a mode change that is pending is [Reset_pending]; a
    partly done destroy is [Partly_done]; the other refusals are [Declined];
    instances that the mode command found are [Stuck]. [mode_off] runs where
    the caller keeps gpumon off the GPU. *)

(** A GPU's passes in a row that found it [Transient] *)
type attempts

val new_attempts : unit -> attempts

val reset_attempts : attempts -> unit
(** Forgets every GPU's count: a leave that ends, or is not retried, counts
    again from none when the next one starts *)

(** What a pass does about a GPU, after the cap on transient passes *)
type outcome =
  | Done  (** the GPU is drained *)
  | Wait of string  (** it is held: the pass is run again *)
  | Held of string  (** it is held, and not run again by this evaluation *)

(** What a leave does after it drained its GPUs *)
type next = Release | Retry_for of string | Hold_left

val next : left:'a list -> waits:string list -> next
(** [Release] when no GPU [left] may be divided; else [Retry_for] the reasons of
    the GPUs that [waits] for another pass; else [Hold_left] *)

val caught : string -> (string -> 'b) -> ('a -> 'b) -> 'a -> 'b
(** [caught what fallback f x] is [f x]; an exception from it is logged, naming
    [what], and answered with [fallback] of its text, so that a step that raised
    is a step of unknown outcome and the GPU is read again after it *)

val settle : cap:int -> attempts -> card:API.ref_PGPU -> verdict -> outcome
(** The [cap]th transient pass in a row for a GPU is [Held], with an error
    logged; a pass that is not transient resets the count. [Reset_pending] counts
    as a transient pass. [Stuck], [Declined] and [Partly_done] are logged as an
    error, [Occupied] is not an error *)

val leave_wait : verdict -> outcome -> string option
(** What a leaving host waits for on a GPU after [settle]: the pass is run again
    for a [Wait], and also for an [Occupied] GPU, because the VM that left may
    not yet be recorded on its new host; [None] for [Done] and [Held] *)

val card_occupied : __context:Context.t -> card:API.ref_PGPU -> bool

val card_occupied_by_shown_rows :
  __context:Context.t -> card:API.ref_PGPU -> bool
(** Whether a VGPU is resident or scheduled to be resident on the GPU, or
    occupies one of its partitions: those of rows that the last read showed
    only. The drain keeps {!card_occupied}, which counts every row, as it
    waits for each VM before it removes anything *)

val record :
  __context:Context.t -> card:API.ref_PGPU -> Gpu_partition_probe.reply -> unit
(** Writes the GPU's partition_mode and its partition rows from a reply, as the
    reads of the host do *)
