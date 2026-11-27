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

(** Adoption of a GPU divided by hand, outside xapi.

    When an administrator asks xapi to adopt a GPU, one read of the GPU
    decides two things: the partitioning intent that the GPU keeps from then
    on ({!own_intent}), and what xapi tells the administrator about the
    partitions it found ({!adopt}).

    Adoption changes nothing on the GPU, and records no partition: the read
    that adopts the GPU records its partitions. So the answer of {!adopt} only
    chooses what the administrator is told. There is no answer for "adopted
    most of it": a layout that cannot be expressed is reported whole, with
    every reason, and its partitions are still left as they are. *)

(** Where an instance sits: a GPU instance on its GPU, in the driver's
    placement units, and a compute instance inside its GPU instance, in
    compute slices *)
type placement = {start: int; size: int}

(** A GPU instance, as the driver reports it *)
type gpu_instance = {
    profile: int  (** the driver's id of its profile *)
  ; name: string  (** the driver's name of its profile, e.g. "MIG 1g.24gb" *)
  ; placement: placement
  ; compute_instances: placement list
}

(** A profile of GPU instance, as the driver's catalogue reports it *)
type profile = {
    id: int
  ; slice_count: int option
        (** its compute slices, which its default compute instance spans;
            [None] when the driver did not report them *)
}

(** One good read of a GPU: a read whose reply says whether the GPU is
    divided. A reply that could not be read is not an observation: such a
    read adopts nothing, and the GPU waits for the next read that adopts *)
type observation =
  | Not_divisible  (** the GPU cannot be divided *)
  | Undivided of {mode: Partition_mode.mode}
      (** no GPU instance; the GPU may still be in MIG mode *)
  | Divided of {
        disable_pending: bool
            (** MIG mode is on and ends at the GPU's next reset *)
      ; vfs: int option  (** the GPU's VF count; [None] without SR-IOV *)
      ; gpu_instances: gpu_instance list
      ; profiles: profile list option
            (** the driver's catalogue; [None] when it was not read *)
    }  (** in MIG mode, with GPU instances *)

(** The value of the GPU's own partition_mode_intent that adoption writes *)
type intent = Enabled | Disabled

val string_of_intent : intent -> string
(** The value's name, spelt as the XenAPI spells it *)

val own_intent : observation -> intent
(** [Enabled] for a GPU that is in MIG mode after its next reset, else
    [Disabled]: a pending change of mode is the latest one the administrator
    asked for, and no partition can be created or rebuilt on the GPU until
    its next reset applies it *)

(** Why a GPU instance cannot be expressed as a partition that xapi keeps *)
type problem =
  | No_compute_instance  (** no vGPU can start on it *)
  | Not_default_compute_instance
      (** vGPUs run only on one compute instance that spans the whole GPU
          instance *)
  | Slice_count_unknown
      (** its profile's slice count was not reported, so its compute
          instance cannot be checked *)

(** One reason why a layout cannot be expressed *)
type issue =
  | Partitions_without_vfs
      (** enabling the GPU's VFs, which a vGPU start does, destroys its
          partitions *)
  | Gpu_instance of gpu_instance * problem

type answer =
  | Adopt of gpu_instance list
      (** every GPU instance of the GPU, by placement; never empty *)
  | Nothing_to_adopt  (** the GPU has no GPU instance *)
  | Unrepresentable of issue list
      (** every reason, the GPU's own first, then by placement; never empty *)

val adopt : observation -> answer

val string_of_problem : problem -> string

val describe : observation -> string
(** What xapi tells the administrator when it adopts the GPU: the intent it
    keeps, and the partitions it found or why they cannot be expressed *)
