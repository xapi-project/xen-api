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

(** The placement policy: which partition of its GPU a partition-backed vGPU
    is booked on.

    The GPU is the one the vGPU is scheduled to at the card level, which
    admission chose. The partitions are read by
    {!Xapi_gpu_partition_occupancy}, the reader admission counts with, so a
    GPU admitted for a vGPU always has a partition for it. Of those, the vGPU
    gets the best fit, {!Gpu.Gpu_capacity.choose_instance}.

    A vGPU whose VM was suspended kept its partition
    ({!Xapi_gpu_partition.kept_partition}). On that partition's host it
    resumes on that one or on none: no other partition is offered to it,
    even with room. On another host it gets the best fit, as any vGPU does.

    @group Graphics *)

val choice :
     __context:Context.t
  -> self:API.ref_VGPU
  -> (API.ref_GPU_partition, string) result
(** [choice ~__context ~self] is the partition the policy books [self] on, or
    why there is none: the vGPU is not scheduled to a GPU; its type is not
    partition-backed, or its partition's profile id is not known yet (never a
    guess: no other partition is taken instead); the GPU is not divided, or
    cannot be judged; or no partition of the profile has a free slot. For a
    vGPU that kept a partition: that partition is gone, is on another GPU, is
    not [present], does not serve the type, or has no slot for it. Reads the
    database only. *)

val choose_by_policy : Xapi_gpu_partition.chooser
(** {!choice} as a chooser, with one info line saying what was chosen and
    why. *)

val placement : Xapi_gpu_partition.placement
(** [Placed_by choose_by_policy]: what a start, a resume and a migration
    within the pool book with. *)

val restore_after_failure_nolock :
     __context:Context.t
  -> self:API.ref_VGPU
  -> before:API.ref_GPU_partition option
  -> unit
(** [restore_after_failure_nolock ~__context ~self ~before] runs when a call
    on [self]'s VM failed and left it [Suspended]. [before] is the partition
    [self] was resident on when the call began. If [self] is resident on it
    still, it is kept ([Release_suspended]). If the call bound [self] to
    another partition (it was confirmed on another host, then the resume
    failed), that one is released, and [before], if any, is booked again for
    [self] when it is still a present partition with a slot for it;
    otherwise [self] is left with no partition, and its next resume books
    one. Takes no lock: call it under the global lock, as
    [clear_reservations] does. *)
