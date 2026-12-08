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

(** Reads PGPU.partition_mode of a host's NVIDIA GPUs, and the state of a GPU
    before its partitions change, through the GPU partition helper *)

val run_helper : string list -> Gpu_partition_probe.run_result
(** Runs the helper, configured as gpu-partition-helper, with these arguments *)

val no_lock_args : string list
(** The lock arguments of a read that takes no lock *)

val read_card :
     run:(string list -> Gpu_partition_probe.run_result)
  -> lock_args:string list
  -> string
  -> Gpu_partition_probe.reply
(** Reads the GPU at a PCI address: [run] gets the helper's arguments for the
    GPU, then [lock_args], which say whether the helper takes the GPU lock *)

val read_card_locked :
     lock:Gpu_lock.t
  -> run:(string list -> Gpu_partition_probe.run_result)
  -> string
  -> Gpu_partition_probe.reply
(** As [read_card], with [lock]'s lock arguments: the helper takes the host
    GPU lock itself, shared, waiting up to 10 s for it.
    @raise Gpu_lock.Refused when [lock] is not engaged: nothing ran. A read
    through {!read_cards_at_start} then finds the GPU unreadable, as when the
    helper crashes. *)

val read_cards_of_host :
     may_adopt:(API.ref_PGPU -> bool)
  -> __context:Context.t
  -> host:API.ref_host
  -> read_card:(string -> Gpu_partition_probe.reply)
  -> API.ref_PGPU list
(** As {!read_cards_at_start}, with no write before the reads *)

val read_cards_at_start :
     may_adopt:(API.ref_PGPU -> bool)
  -> __context:Context.t
  -> host:API.ref_host
  -> read_card:(string -> Gpu_partition_probe.reply)
  -> API.ref_PGPU list
(** For each NVIDIA GPU of [host] bound to the nvidia driver: sets
    partition_mode to what [read_card] answers for its PCI address; a GPU keeps
    its stored mode until then. A failed read affects only its own GPU, unless
    the failure is host-wide: then the GPUs not yet read get its reason without
    a read. A GPU whose read waited for the GPU lock in vain is not read:
    nothing is written for it, the other GPUs are still read, and it is
    returned. The host's other GPUs are set to not_checked.

    What a read records of the partitions made by hand on a GPU keys on the
    partition_mode_intent the GPU resolves to at the start of its read
    ({!Xapi_pgpu_adoption.recording}): a GPU for which [may_adopt] holds and that resolves to adopted is adopted after its
    partitions are recorded. *)

(** A GPU's state before a sequence of operations on it, with the reply that
    the state was read from *)
type ('c, 'd) observation = {
    reply: Gpu_partition_probe.reply
  ; state:
      ( ('c, 'd) Gpu.Gpu_partition_order.observed
      , Gpu.Gpu_partition_order.refusal
      )
      result
}

val observe_card :
     ?num_vfs:(string -> (int option, string) result)
  -> read_card:(string -> Gpu_partition_probe.reply)
  -> Xcp_pci.address
  -> ('c, 'd) observation
(** Reads the VF count of the GPU at a PCI address with [num_vfs], by default
    [Gpu_lock.num_vfs], then [read_card]'s answer for it: two reads, so a VF
    count that changes between them is not seen. It
    takes no GPU lock, and must not run while the caller holds the host's GPU
    lock, which [read_card] may take. Raises an internal error when the VF
    count cannot be read, as a VF enable does, and lets through what
    [read_card] raises: a caller that observes several GPUs catches that for
    each GPU, as [read_cards_at_start] does *)
