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

(** Reads and changes a VGPU's pair of GPU_partition references. Apart from the
    initial values written by [VGPU.create], which come from {!initial_refs},
    nothing else writes them, and nothing else reads them: a reference is read
    through {!resolve_ref}, which makes the caller decide what a reference that
    no longer holds means.

    A call site names the lifecycle [transition] that has happened. What that
    transition means for the two references is [Gpu.Gpu_partition_lifecycle]'s
    answer, not the site's — which is why no function here accepts an
    [outcome].

    @group Graphics *)

(** Picks the partition a [Reserve] or [Confirm] should bind the VGPU to.
    Injected so the wiring can ship before the placement policy exists. *)
type chooser =
  __context:Context.t -> self:API.ref_VGPU -> API.ref_GPU_partition option

val choose_none : chooser
(** Picks nothing. The default, and the reason the wiring is inert: with it
    [Set] is unreachable and both references stay null, so behaviour is
    identical to a build without partitions. A placement policy supplies a
    real one. *)

val initial_refs : API.ref_GPU_partition * API.ref_GPU_partition
(** The (resident, scheduled) pair a freshly created VGPU starts with, read
    out of the outcome table's [Create] row. A VGPU cannot be born holding a
    partition without that row changing and its mirror test failing. *)

val apply :
     __context:Context.t
  -> self:API.ref_VGPU
  -> ?choose:chooser
  -> Gpu.Gpu_partition_lifecycle.transition
  -> unit
(** [apply ~__context ~self ?choose transition] writes both references
    according to the outcome table, taking the global lock. For a site that
    writes the card-level references under a lock of its own, use
    {!apply_nolock} instead.

    The chooser's pick is written only if the partition still exists and is
    on the card the VGPU holds at the card level for the reference being set:
    [scheduled_to_be_resident_on] for a reservation, [resident_on] for a
    confirmation. Any other pick is logged and the transition then behaves as
    if nothing had been chosen.

    Binding a VGPU to a partition it was not already bound to records the
    card's [partition_layout_generation] on the VGPU. Promoting a reservation
    to resident is not a new binding, so the recorded generation is kept and a
    reservation made stale before it was confirmed stays stale. *)

val apply_nolock :
     __context:Context.t
  -> self:API.ref_VGPU
  -> ?choose:chooser
  -> Gpu.Gpu_partition_lifecycle.transition
  -> unit
(** As {!apply}, but taking no lock, so the write inherits whatever lock the
    caller holds — the same context the card-level references beside it are
    written in.

    [Helpers.with_global_lock] is a plain mutex and is not re-entrant, so any
    site that can be reached from inside it must use this form. Three can:
    [VGPU.atomic_set_resident_on], [Vgpuops.allocate_vgpu_to_gpu] (reached
    from [allocate_vm_to_host], which runs both inside and outside the lock)
    and [clear_reservations]. *)

(** {2 Reading a reference} *)

(** Which of the VGPU's two references to read. *)
type binding =
  | Resident  (** [resident_on_partition] *)
  | Scheduled  (** [scheduled_to_be_resident_on_partition] *)

(** What a VGPU's partition reference means now.

    Re-dividing a card destroys partitions, and a host reboot loses the
    division altogether. The database does not clear a VGPU's reference when
    the partition it names is destroyed, so a reference can be non-null and
    still name nothing. A reference is only honoured when the partition still
    exists, is on the host being asked about, and the card has not been
    re-divided since the VGPU was bound to it. *)
type resolution =
  | Unbound  (** the reference is null: the VGPU holds no partition *)
  | Live of API.ref_GPU_partition  (** all three conditions hold *)
  | Stale_generation
      (** the partition exists on this host, but its card has been re-divided
          since the VGPU was bound to it, so it may be different hardware *)
  | Wrong_host
      (** the partition exists, but on another host than the one asked about,
          as after a VM is resumed or migrated elsewhere *)
  | Destroyed  (** the partition, or the card it was on, no longer exists *)

val resolve_ref :
     __context:Context.t
  -> self:API.ref_VGPU
  -> binding
  -> on_host:API.ref_host
  -> resolution
(** [resolve_ref ~__context ~self binding ~on_host] is what [self]'s [binding]
    reference means for a VM on [on_host]. The three failure cases are kept
    apart because each wants a different response: placing a VM treats all of
    them as no partition and chooses again, resuming one refuses and says
    which, and counting capacity does not count them as occupied.

    The VGPU stores one layout generation for both references. While a
    reservation is held on another card than the resident partition, as during
    a migration, the generation describes the reservation, so the resident
    reference's generation check compares against the wrong card. *)

val string_of_binding : binding -> string

val string_of_resolution : resolution -> string

val occupants :
  __context:Context.t -> self:API.ref_GPU_partition -> API.ref_VGPU list
(** [occupants ~__context ~self] is the VGPUs running on or reserved on the
    partition [self] whose reference to it resolves as {!Live} on its host.
    A VGPU whose binding is stale does not occupy the partition, so counting
    it would refuse VMs that fit. Empty if [self] no longer exists. *)

(** {2 Clearing} *)

val clear_destroyed_refs : __context:Context.t -> unit
(** [clear_destroyed_refs ~__context] sets to null every VGPU reference that
    {!resolve_ref} would call {!Destroyed}, and nothing else. It destroys no
    VGPU: the VGPU belongs to its VM, and the partition it ran on is gone
    because the card was re-divided or the host rebooted, not because the VM
    went away. References that are {!Stale_generation} or {!Wrong_host} are
    left alone, since resuming a VM must still be able to refuse on them and
    say why.

    Run by the database garbage collector, which holds the database lock, so
    this takes no other lock. *)

val choose_reserved : chooser
(** Picks the partition the VGPU has reserved, so that [Confirm] promotes the
    reservation it was given rather than choosing again. Picks nothing when
    nothing is reserved, which is every VGPU until a placement policy makes
    reservations, so with it [Confirm] is as inert as with {!choose_none}. *)

(** {2 Moving a booking to another host}

    A migration has no transition of its own: the outcome table describes
    writes on one VGPU's two references, and a move spans two hosts. It is
    [Reserve] on the destination, then [Confirm] once the VM is running there.
    Between the two the VGPU holds both partitions, so neither can be given
    away; [Confirm] then moves the resident reference to the destination,
    which releases the source, since occupancy is read from the references. A
    move abandoned before [Confirm] runs [Abort], which drops the reservation
    and leaves the source held. *)

(** Where a destination partition comes from. Kept apart from {!chooser}'s
    [option] so that "no policy was asked" and "the policy found nothing" are
    different values: only the second may refuse a move. *)
type placement =
  | Unplaced
      (** no placement policy: [Reserve] runs with {!choose_none}, binding
          nothing, and the move goes ahead exactly as without partitions *)
  | Placed_by of chooser  (** a policy picks the destination partition *)

(** What {!reserve_nolock} did. *)
type reservation =
  | Not_placed  (** {!Unplaced}: nothing was asked, nothing was bound *)
  | No_partition_needed
      (** the VGPU's type runs on no partition, so the policy was not asked
          and nothing was bound *)
  | Reserved of API.ref_GPU_partition
      (** the scheduled reference now names this partition *)
  | No_free_partition
      (** the policy picked nothing, or picked a partition that could not be
          bound. Nothing was written; the caller must refuse the move before
          anything is released *)

val string_of_reservation : reservation -> string

val reserve_nolock :
  __context:Context.t -> self:API.ref_VGPU -> placement -> reservation
(** [reserve_nolock ~__context ~self placement] runs [Reserve] for [self] on
    the card it holds at the card level as [scheduled_to_be_resident_on],
    taking no lock, like {!apply_nolock}. It never touches the resident
    reference, so a VGPU being moved keeps its source partition whatever this
    returns.

    A policy is asked only for a VGPU whose type takes a share of a partition
    ([VGPU_type.partition_slices] above zero); any other VGPU of the same VM
    is [No_partition_needed]. [Reserved] means the pick was written: a pick
    dropped because it is not on the reserved card is [No_free_partition],
    even when the reference already named it. *)

val confirm_nolock :
  __context:Context.t -> self:API.ref_VGPU -> pgpu:API.ref_PGPU -> unit
(** [confirm_nolock ~__context ~self ~pgpu] records that [self] runs on [pgpu]:
    [resident_on] becomes [pgpu], [scheduled_to_be_resident_on] is cleared, and
    [Confirm] promotes the partition reserved, through {!choose_reserved}. The
    body of [VGPU.atomic_set_resident_on], taking no lock. Running it again
    changes nothing, as nothing is then scheduled. *)

(** {2 A move that fails after the domain has moved} *)

(** Confirms one VGPU's reservation on [pgpu]. *)
type settle =
  __context:Context.t -> self:API.ref_VGPU -> pgpu:API.ref_PGPU -> unit

val settle_through_master : settle
(** Calls [VGPU.atomic_set_resident_on] on the pool master, which runs
    {!confirm_nolock} under the global lock. *)

val with_booking_settled_if_moved :
     ?settle:settle
  -> __context:Context.t
  -> vm:API.ref_VM
  -> (mark_moved:(unit -> unit) -> 'a)
  -> 'a
(** Run a migration on its source host. [f] calls [mark_moved] once the
    domain has moved. If [f] then raises, every VGPU of [vm] holding a partition
    reservation has it confirmed on the destination through [settle] (default
    {!settle_through_master}) before the exception is re-raised, so the
    master's cleanup, which runs after, finds nothing left to abort. A VGPU
    holding no partition reservation is not touched, so with no placement
    policy this does nothing. A failing [settle] is logged and the original
    exception is raised.

    Not covered: a cross-pool migration, whose reservation is in the other
    pool's database and is left to that pool's cleanup, so here this finds
    nothing to settle; a failure the source never sees, such as the master
    losing the source mid-call; or [settle] itself failing. Then Abort and the
    destination's Confirm can still run in either order, and if Abort runs
    first the resident reference stays on the source partition while the
    domain runs on the destination. *)
