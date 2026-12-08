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

val run_helper_within :
  timeout:Mtime.Span.t -> string list -> Gpu_partition_probe.run_result
(** As {!run_helper}, waiting up to [timeout] for the helper to answer *)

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

val destroy_instance_locked :
     lock:Gpu_lock.t
  -> run:(string list -> Gpu_partition_probe.run_result)
  -> string
  -> profile_id:int
  -> start:int
  -> Gpu_partition_probe.destroy_outcome
(** Removes the GPU instance of a profile and placement from the GPU at a PCI
    address. [run] first lists the helper's commands, to find that it has the
    remove command and a driver that allows it; the command itself then runs
    with [lock]'s lock arguments: the helper takes the host GPU lock, exclusive,
    waiting up to 10 s for it. A lock that is not got, or not engaged, is
    [Refused (Lock_refused _)]: nothing ran. *)

val set_mig_mode_locked :
     lock:Gpu_lock.t
  -> run:(timeout:Mtime.Span.t -> string list -> Gpu_partition_probe.run_result)
  -> string
  -> enable:bool
  -> Gpu_partition_probe.mode_outcome
(** Sets the MIG mode of the GPU at a PCI address: on if [enable], else off. As
    {!destroy_instance_locked}: [run] first lists the helper's commands, to
    find that it has the mode command and a driver that allows it, and the
    command then runs with [lock]'s lock arguments, the helper taking the host
    GPU lock exclusive. A lock that is not got, or not engaged, is
    [Mode_refused (Lock_refused _)]: nothing ran. The version run waits as long
    as {!run_helper}. The mode command waits for the lock, the maximum duration
    the helper lists for the command, and 2 s; for 27 s in all when the helper
    lists none, or one that is not positive or is over 60 s. Run it with
    {!run_helper_within}. *)

val create_instances_locked :
     lock:Gpu_lock.t
  -> run:(timeout:Mtime.Span.t -> string list -> Gpu_partition_probe.run_result)
  -> string
  -> instances:(int * int) list
  -> Gpu_partition_probe.create_outcome
(** Creates, on the GPU at a PCI address, the GPU instance of each (profile id,
    placement start) pair, each with a compute instance spanning it. As
    {!set_mig_mode_locked}: [run] first lists the helper's commands, to find
    that it has the create command and a driver that allows it, and the
    command then runs with [lock]'s lock arguments, the helper taking the host
    GPU lock exclusive. A lock that is not got, or not engaged, is
    [Create_refused (Lock_refused _)]: nothing ran. The create command waits
    for the lock, the maximum duration the helper lists for the command, and
    2 s; for 27 s in all when the helper lists none, or one that is not
    positive or is over 60 s. Run it with {!run_helper_within}. *)

val check_create_offered :
     run:(timeout:Mtime.Span.t -> string list -> Gpu_partition_probe.run_result)
  -> (unit, Gpu_partition_probe.refusal) result
(** Whether the helper lists the create command and the driver allows it: the
    version run of {!create_instances_locked}, which reads no card and takes no
    lock, so it can run before the card's MIG mode is turned on. Run it with
    {!run_helper_within} *)

val read_cards_of_host :
     __context:Context.t
  -> host:API.ref_host
  -> read_card:(string -> Gpu_partition_probe.reply)
  -> API.ref_PGPU list
(** As {!read_cards_at_start}, with no write before the reads *)

val read_cards_at_start :
     __context:Context.t
  -> host:API.ref_host
  -> read_card:(string -> Gpu_partition_probe.reply)
  -> API.ref_PGPU list
(** For each NVIDIA GPU of [host] bound to the nvidia driver: sets
    partition_mode to what [read_card] answers for its PCI address; a GPU keeps
    its stored mode until then. A failed read affects only its own GPU, unless
    the failure is host-wide: then the GPUs not yet read get its reason without
    a read. A GPU whose read waited for the GPU lock in vain is not read:
    nothing is written for it, the other GPUs are still read, and it is
    returned. The host's other GPUs are set to not_checked. A good read also
    gives the vGPU types that it names their GPU instance profile id. *)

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

val card_not_read : string
(** The reason of GPU_PARTITION_HELPER_UNAVAILABLE for a GPU that could not be
    read *)

val cards_bound_to_nvidia :
  __context:Context.t -> host:API.ref_host -> (API.ref_PGPU * API.pCI_t) list
(** The host's NVIDIA GPUs whose PCI device is bound to the nvidia driver *)

val new_rows_for :
     __context:Context.t
  -> self:API.ref_PGPU
  -> Xapi_gpu_partition_reconcile.new_rows
(** Whether the partitions that a read of the GPU shows, and that no row stands
    for, become rows now: [`Record] when its request, with
    {!Xapi_partition_mode_intent.resolve} giving [`inherited] its meaning, is
    [`enabled]; [`Withhold] otherwise. A GPU that follows [`adopted] gets its
    rows from {!adopt_reply} only, which sets its own request to [`enabled]
    first *)

val record_probe :
  __context:Context.t -> self:API.ref_PGPU -> Gpu_partition_probe.t -> unit
(** Writes the GPU's partition_mode and its partition rows from what was read;
    a failure to write the rows is logged and does not escape. The partitions
    of the read that no row stands for become rows only when the GPU's request,
    once {!Xapi_partition_mode_intent.resolve} gives [`inherited] its meaning,
    is [`enabled]. Otherwise they stay on the card with no row, and a message
    GPU_PARTITIONS_NOT_RECORDED names them and the next step, once for each GPU
    and set of partitions and request: a repeat read of the same set sends
    nothing, and a read that withholds none, or another request, resets it. A
    GPU that follows [`adopted] gets no message here: when the read shows
    partitions that no row stands for, the GPU is made to owe a run of its
    request, so that the evaluation that read it runs its adoption step, which
    tells. Rows that exist are updated as before, whatever the request *)

val send_alert :
  (msg:string * int64 -> cls:API.cls -> obj_uuid:string -> body:string -> unit)
  ref
(** How the message is sent: {!Xapi_alert.add}, which tests replace *)

val profile_sets :
  Gpu_partition_probe.reply -> (string list * string list) option
(** The card's supported and remaining profile names, each sorted without
    repeats, from the catalogue of a reply that read one; [None] otherwise.
    Remaining is every profile with a count above 0 while the MIG mode is on,
    and empty while it is off *)

val record_profile_sets :
  __context:Context.t -> self:API.ref_PGPU -> Gpu_partition_probe.reply -> unit
(** Stores {!profile_sets} on the GPU, writing a set only if it differs from
    the stored one, and leaves both as they were when the reply holds no
    catalogue. A failure to write is logged and does not escape. Callers hold
    gpu_partitioning_m, as for {!record_probe} *)

val record_reply :
  __context:Context.t -> self:API.ref_PGPU -> Gpu_partition_probe.reply -> unit
(** {!record_probe} of the reply's case, then {!record_profile_sets} *)

(** What the converge of an [adopted] GPU does with a read of it *)
type adoption =
  | Adopt  (** the read shows partitions: take them over *)
  | Nothing_to_adopt  (** the read shows none, or the GPU cannot be divided *)
  | Unrepresentable of string
      (** the read shows partitions that cannot all be recorded as rows: none
          is taken over. The string says why *)

val adoption_of_probe :
     rows:Xapi_gpu_partition_reconcile.row list
  -> Gpu_partition_probe.t
  -> (adoption, string) result
(** [Partitions] is adopted when every partition it shows has a profile id
    and holds exactly one compute instance, as xapi makes a partition again,
    and every partition that no row of [rows] stands for would become a row; it
    is [Unrepresentable] otherwise, with the first of those reasons that
    applies and the partitions it names, sorted;
    [None_carved] and [Not_applicable] have nothing to adopt; [Unreadable] is
    [Error] with the reason's name *)

val adopt_reply :
  __context:Context.t -> self:API.ref_PGPU -> Gpu_partition_probe.reply -> unit
(** For a reply that {!adoption_of_probe} adopts, sets the GPU's own request to
    [enabled], then {!record_reply}: the request comes first so that the
    partitions are recorded as rows. It then sends GPU_PARTITIONS_ADOPTED on
    the GPU's host, naming the GPU and its partitions: once for each adopted
    GPU, as its request is no longer [adopted] after; a failure to send is
    logged. For an [Unrepresentable] one it writes
    nothing to the GPU or its rows, and sends GPU_PARTITIONS_NOT_ADOPTED on the
    GPU's host, naming the GPU and why, once for each GPU and reason: a repeat
    sends nothing, and a read that adopts, or has nothing to adopt, resets it.
    Otherwise it changes nothing and logs why. It sets no run owed: the GPU is
    divided and recorded under the caller's hold. Callers hold
    gpu_partitioning_m, as for {!record_reply} *)

val forget_not_adopted : self:API.ref_PGPU -> unit
(** Forgets why the GPU's last adoption was refused, so that the next refusal
    sends GPU_PARTITIONS_NOT_ADOPTED again. Called for a GPU that is converged,
    or read, under a request other than [`adopted] *)

val adopt_read :
     __context:Context.t
  -> self:API.ref_PGPU
  -> (('c, 'd) observation, string) result
  -> unit
(** {!adopt_reply} for the result of one read of the GPU, when the read gave a
    usable state. A read that failed, or whose state is refused (the mode
    changes at the next reset, or two reads disagree), changes nothing and
    warns. Callers hold gpu_partitioning_m *)

val observe_card :
     ?num_vfs:(string -> (int option, string) result)
  -> read_card:(string -> Gpu_partition_probe.reply)
  -> Xcp_pci.address
  -> (('c, 'd) observation, string) result
(** Reads the VF count of the GPU at a PCI address with [num_vfs], by default
    [Gpu_lock.num_vfs], then [read_card]'s answer for it, then the VF count
    again: a count that differs between the two reads gives a [Contradiction]
    state, and a warning that names both counts. It takes no GPU lock, and
    must not run while the caller holds the host's GPU lock, which [read_card]
    may take. Returns [Error] with the reason when either VF count cannot be
    read, and lets through what [read_card] raises: a caller that observes
    several GPUs catches that for each GPU, as [read_cards_at_start] does *)

val run_steps :
     exec:(('c, 'd) Gpu.Gpu_partition_order.step -> (unit, 'e) result)
  -> ('c, 'd) Gpu.Gpu_partition_order.ordered
  -> (unit, ('c, 'd) Gpu.Gpu_partition_order.step * 'e) result
(** Runs [exec] on each step of the plan's order, and stops at the first one
    that fails: [Error] with that step and the failure. The steps after it do
    not run. *)
