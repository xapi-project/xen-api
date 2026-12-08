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

val set_evaluation_waker : (unit -> unit) -> unit
(** Registers what {!wake_evaluation_if_leaving} and
    {!wake_evaluation_if_waiting} run. Xapi_host sets it to
    request a GPU partitioning evaluation; tests set their own. *)

val wake_evaluation_if_leaving : __context:Context.t -> unit
(** Runs the registered wake-up when this host's GPU partitioning status is
    [leaving], so that a GPU held back because a VM used it is looked at again
    at once and not at the next retry. Does nothing in any other
    status, and never raises. Takes no lock itself: do not call it inside
    [Helpers.with_global_lock]. *)

val card_owed : __context:Context.t -> API.ref_PGPU -> bool
(** Whether the card's stored request has not been applied yet: it was
    requested more times than it was applied. Reads the database only. *)

val wake_evaluation_if_waiting : __context:Context.t -> unit
(** Runs the registered wake-up when a card of this host waits for a converge,
    or the host is leaving, so that a card held back because a VM used it is
    finished at once when that VM goes. Every card of the host that the
    database lists counts, bound to the driver or not, so that a card that
    cannot be changed may cause one needless evaluation. Does nothing
    otherwise, and never raises. Takes no lock itself: do not call it inside
    [Helpers.with_global_lock]. *)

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

type location = {
    card: API.ref_PGPU
  ; host: API.ref_host
  ; generation: int64  (** the card's partition_layout_generation *)
}

val locate : __context:Context.t -> API.ref_GPU_partition -> location option
(** The card, host and layout generation of a partition. [None] once the
    partition or its card has been destroyed: either can go between two reads,
    so this does not test validity first and then read. *)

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

val holds_partition : __context:Context.t -> self:API.ref_VGPU -> bool
(** Whether either of [self]'s references is set, whatever it names now. For
    a caller that only needs to know whether there is a partition's id to
    refresh; a caller that acts on the partition uses {!resolve_ref} *)

val string_of_binding : binding -> string

val string_of_resolution : resolution -> string

val occupants :
  __context:Context.t -> self:API.ref_GPU_partition -> API.ref_VGPU list
(** [occupants ~__context ~self] is the VGPUs running on or reserved on the
    partition [self] whose reference to it resolves as {!Live} on its host.
    A VGPU whose binding is stale does not occupy the partition, so counting
    it would refuse VMs that fit. Empty if [self] no longer exists. *)

val kept_partition :
  __context:Context.t -> self:API.ref_VGPU -> API.ref_GPU_partition option
(** [kept_partition ~__context ~self] is the partition [self] kept when its VM
    was suspended: its resident reference, while its VM is [Suspended]. A
    VGPU of a VM in any other state, or of no VM, or that holds no partition,
    kept none. The reference is given as it is: the partition may since have
    gone or stopped being [present]. *)

val kept_partition_on :
     __context:Context.t
  -> self:API.ref_VGPU
  -> host:API.ref_host
  -> API.ref_GPU_partition option
(** [kept_partition_on ~__context ~self ~host] is {!kept_partition} when that
    partition is on [host]: a resume on [host] books that partition or none.
    A partition kept on another host, or gone, gives [None]: the VM is tied to
    no host, and a resume books a partition anew wherever it runs. *)

val kept_host : __context:Context.t -> vm:API.ref_VM -> API.ref_host option
(** The host of a partition that a VGPU of [vm] kept, if any: the host a
    resume of [vm] prefers. *)

val resident_partitions :
     __context:Context.t
  -> vm:API.ref_VM
  -> (API.ref_VGPU * API.ref_GPU_partition) list
(** Each VGPU of [vm] bound to a resident partition, with that partition:
    read before a resume, so that a failed one can be undone. *)

(** {2 Destroying a row} *)

(** Runs a function holding the lock that keeps the GPU's partitions from
    changing, and answers [`Ran]; or answers [`Busy], without running it, when
    the lock stays taken for too long. It gives the function a witness that the
    lock is held, which the card's reads and writes ask for. The witness type
    is a parameter: this module cannot make one, so its writes run only inside
    the callback of the hold that makes it. *)
type 'held hold = ('held -> unit) -> [`Ran | `Busy]

val apply_operation_type : string
(** The operation that OTHER_OPERATION_IN_PROGRESS names when a caller that
    waits for the host's GPU partitioning evaluations is refused as busy. *)

val pgpu_busy : [`PGPU] Ref.t -> exn
(** The error that a caller is refused with, when the evaluation of this GPU's
    partitioning is busy: OTHER_OPERATION_IN_PROGRESS, naming the GPU and
    {!apply_operation_type}. *)

val mark_destroying :
  __context:Context.t -> self:API.ref_GPU_partition -> API.gpu_partition_state
(** [mark_destroying ~__context ~self] sets the state of the row [self] to
    [destroying], in one step with checking that no VM uses it, under the lock
    that bookings of partitions are written under: [GPU_PARTITION_IN_USE_BY_VM]
    otherwise, and the state is not changed. A row that is [destroying] is
    marked again. Gives the state the row had. *)

val destroy_marked :
  __context:Context.t -> self:API.ref_GPU_partition -> (unit -> unit) -> unit
(** [destroy_marked ~__context ~self forward] marks the row as
    {!mark_destroying} does, then runs [forward], which sends {!destroy} to the
    GPU's host: the coordinator does this. A refusal by [forward] that leaves
    the card as it was gives the mark back, so the row is [present] again, but
    only when this call found it [present]: a row that was [destroying] stays
    so. The refusal is raised again. A refusal for a destroy that is partly
    done, or whose outcome is not known, leaves the row [destroying]. *)

(** Why the helper's command that removes a partition did not remove it *)
type stopped =
  | Declined of Gpu_partition_probe.refusal  (** the card is as it was *)
  | Part_done of string  (** the card changed in part *)
  | Outcome_unknown of string  (** the card may have changed *)

val exec_step :
     __context:Context.t
  -> card:API.ref_PGPU
  -> write:
       (   __context:Context.t
        -> card:API.ref_PGPU
        -> profile_id:int
        -> start:int
        -> Gpu_partition_probe.destroy_outcome
       )
  -> ( 'c
     , Gpumon_interface.Partition_helper.V1_0.Geometry.gpu_instance
     )
     Gpu.Gpu_partition_order.step
  -> (unit, stopped) result
(** Runs one step of the plan that {!destroy} runs. [Destroy] asks [write] to
    remove the GPU instance, by the profile id and the placement that the GPU
    itself shows, and is [Ok] when [write] reports it removed. The other steps
    are not built by {!destroy}, so reaching one is a bug: it raises
    [INTERNAL_ERROR]. Exposed for testing. *)

val destroy :
     __context:Context.t
  -> self:API.ref_GPU_partition
  -> read:
       (   held:'held
        -> __context:Context.t
        -> card:API.ref_PGPU
        -> ( ( 'c
             , Gpumon_interface.Partition_helper.V1_0.Geometry.gpu_instance
             )
             Gpu_partition_helper.observation
           , string
           )
           result
       )
  -> write:
       (   held:'held
        -> __context:Context.t
        -> card:API.ref_PGPU
        -> profile_id:int
        -> start:int
        -> Gpu_partition_probe.destroy_outcome
       )
  -> hold:'held hold
  -> card_occupied:(__context:Context.t -> card:API.ref_PGPU -> bool)
  -> unit
(** [destroy ~__context ~self ~read ~write ~hold ~card_occupied] removes the
    partition of the row [self] from its GPU if it is there, and deletes the
    row. [read] observes the GPU, and runs inside [hold], with the witness that
    [hold] gives; an [Error] says why it could not. [write] removes the GPU
    instance of a profile id that starts at a placement, and runs inside [hold]
    too.
    Raises [NOT_SUPPORTED_DURING_UPGRADE]
    while the pool is being updated or upgraded. If the GPU is gone from the
    database, the row is deleted and nothing is read. Otherwise, while the
    host's GPU lock is not engaged, nothing is read or held:
    [GPU_PARTITION_HELPER_UNAVAILABLE] with the reason [partitioning_not_active]
    and a message that says to enable the pool's GPU partitioning. With the
    lock engaged and the GPU observed:
    - VMs use the row: [GPU_PARTITION_IN_USE_BY_VM];
    - it does not show the partition: the row is deleted, and the partitions
      of the read that this row kept from being recorded are recorded now;
    - it shows the partition, and the observation allows removing it (the GPU
      is divided, or holds its partitions without VFs), and the write scope is
      [Whole_card] and [card_occupied] says a VM runs on the GPU:
      [GPU_PARTITION_REQUEST_REFUSED] with the reason [vgpu_resident]; the row
      stays, and nothing is written. This is checked under the host's GPU
      partitioning lock, which a VM start does not take: a VM that starts
      during the write is not refused;
    - it shows the partition, and the observation allows removing it, and
      the write scope is [Targeted] or no VM runs on the GPU: [write] runs. If
      it reports the partition removed or already gone, the row is deleted,
      then the GPU is observed again and its partitions recorded, unless that
      read fails;
    - it shows the partition, and the observation does not allow removing it
      (no SR-IOV, a mode that cannot be read or is pending, a GPU that cannot
      be divided, partitions that cannot be read, or readings that disagree):
      [GPU_PARTITION_REQUEST_REFUSED] with the reason [no_sriov],
      [mode_unreadable], [not_divisible], [mode_pending],
      [partitions_unreadable] or [contradiction], and a message; the row
      stays, whether a VM runs on the GPU or not;
    - [write] refuses, having changed nothing: [GPU_PARTITION_REQUEST_REFUSED];
    - [write] removed part of the partition: [GPU_PARTITION_OPERATION_INCOMPLETE],
      and the row stays [destroying];
    - [write] has no known outcome: the GPU is observed again; the row is
      deleted if that read no longer shows the partition, and otherwise stays
      [destroying] with [GPU_PARTITION_HELPER_UNAVAILABLE];
    - the GPU could not be read (its VF count included), or it shows no
      partition and its observation contradicts itself or cannot tell whether
      it has partitions: [GPU_PARTITION_HELPER_UNAVAILABLE] with the reason
      [card_not_read], or the reason the read gives;
    - the hold stays busy: [OTHER_OPERATION_IN_PROGRESS].

    A call again on a [destroying] row finishes the work. A VGPU's partition
    reference to the deleted row is not cleared here: it dangles until the
    garbage collector runs {!clear_destroyed_refs}, and {!resolve_ref} reads it
    as [Destroyed] meanwhile. *)

(** {2 Creating a row} *)

(** What the run that a new row asked for did *)
type run_end =
  | Made  (** the row's partition was made *)
  | Waiting of string
      (** the run is owed, for the reason given: the row stays [pending] *)
  | Declined of exn
      (** the card is as it was; the exception is the run's own refusal, which
          {!create} raises after it removed the row *)
  | Unfinished of exn
      (** the card may have changed; the row stays, and {!create} raises the
          exception *)

(** The reasons of GPU_PARTITION_REQUEST_REFUSED that {!create} gives, each
    raised by one guard below *)
module Create_reason : sig
  val wrong_partition_mode : string

  val card_not_enabled : string

  val partitions_not_on_card : string

  val profile_unsupported : string

  val profile_unavailable : string

  val placement_not_valid : string

  val in_use_on_card : string

  val partition_not_present : string
end

val assert_card_enabled :
  __context:Context.t -> card:[`PGPU] Ref.t -> enabled:bool -> unit
(** Refuses with [card_not_enabled] unless [enabled]; the message names the
    call that sets the GPU's partition mode intent to enabled *)

val assert_profile_supported :
  card:[`PGPU] Ref.t -> profile:string -> supported:string list -> unit
(** Refuses with [profile_unsupported] when the profile is not in [supported] *)

val assert_profile_fits :
  card:[`PGPU] Ref.t -> profile:string -> remaining:string list -> unit
(** Refuses with [profile_unavailable] when the profile is not in [remaining] *)

val assert_profile_offered :
     card:[`PGPU] Ref.t
  -> profile:string
  -> supported:string list
  -> remaining:string list
  -> unit
(** {!assert_profile_supported}, then {!assert_profile_fits} *)

val start_extra_args :
     __context:Context.t
  -> scheduled:API.ref_GPU_partition
  -> resident:API.ref_GPU_partition
  -> extra_args:string
  -> string
(** The arguments handed to xenopsd for a VGPU whose [extra_args] are given
    and whose partitions are [scheduled] and [resident]: [extra_args] with the
    GPU-instance id of the partition it is booked on, which is never stored in
    the VGPU. That is [scheduled] when it is not null: a start, a resume, or a
    move the destination's vGPU is built for. Else [resident], so that the
    stored config of a running VM keeps the id its vGPU runs on. [extra_args]
    as they are when both are null, or [resident] no longer exists.

    A [scheduled] partition must be [present], or the start is refused with
    GPU_PARTITION_REQUEST_REFUSED; a [resident] one is not checked, as the
    VGPU already runs on it and a refresh of the VM's config must not fail.
    An [extra_args] that holds an id of its own is refused with
    VALUE_NOT_SUPPORTED when [scheduled] is pinned; when [resident] is, the
    id is replaced by the resident partition's, with a warning, so that the
    refresh of a running VM's config never fails on it. *)

val start_extra_args_of_record :
  __context:Context.t -> Db_actions.vGPU_t -> string
(** {!start_extra_args} for a VGPU's record: its partition references and its
    [extra_args], read here so that no other module reads the references *)

val without_instance_id : string -> string
(** [extra_args] with any GPU-instance id left out *)

val with_instance_id : int64 option -> string -> string
(** [with_instance_id id extra_args] is [extra_args] with any GPU-instance id
    replaced by [id], or left out when [id] is [None]. For a vGPU moving to
    another pool, whose booking there names the instance it is to run on *)

val assert_placement :
     card:[`PGPU] Ref.t
  -> taken:(int * int) list
  -> requested:int option
  -> Gpumon_interface.Partition_helper.V1_0.Geometry.placement list
  -> Gpumon_interface.Partition_helper.V1_0.Geometry.placement
(** The place of a new partition among the profile's [placements]: the lowest
    one that no [taken] (start, size) overlaps when [requested] is [None], or
    the requested start. Refuses with [profile_unavailable] when no place is
    free, with [placement_not_valid] when the requested start is not one of the
    placements, and with [in_use_on_card] when it overlaps a [taken] one *)

val create :
     __context:Context.t
  -> pGPU:API.ref_PGPU
  -> profile:string
  -> placement_start:int64
  -> read:
       (   held:'held
        -> __context:Context.t
        -> card:API.ref_PGPU
        -> ( ( 'c
             , Gpumon_interface.Partition_helper.V1_0.Geometry.gpu_instance
             )
             Gpu_partition_helper.observation
           , string
           )
           result
       )
  -> hold:'held hold
  -> run:
       (   held:'held
        -> __context:Context.t
        -> host:API.ref_host
        -> pgpu:API.ref_PGPU
        -> run_end
       )
  -> resolves_enabled:(__context:Context.t -> pgpu:API.ref_PGPU -> bool)
  -> API.ref_GPU_partition
(** [create ~__context ~pGPU ~profile ~placement_start ~read ~hold ~run
    ~resolves_enabled] inserts a [pending], [manual] row for a partition of
    [profile] on the GPU and asks for the GPU's run, which makes the partition
    at the row's place; the next read of the GPU turns the row [present]. It
    writes no intent field. Everything runs under [hold], on one read of the
    GPU by [read]. [placement_start] is the start asked for, or below 0 for the
    lowest free start of the profile. Refusals, each before anything is
    written, are GPU_PARTITION_REQUEST_REFUSED with the reason:
    - [wrong_partition_mode]: the GPU is not bound to the nvidia driver, or is
      not divided;
    - [card_not_enabled]: [resolves_enabled] says the stored intent does not
      make the GPU divided;
    - [partitions_not_on_card]: a row of the GPU is [pending] or [destroying]
      once the read is recorded;
    - [profile_unsupported], [profile_unavailable]: the profile against the
      catalogue of the read, or no place of it is free;
    - [placement_not_valid]: the start asked for is not a start of the
      profile;
    - [in_use_on_card]: the place asked for overlaps a partition or a row;

    or GPU_PARTITION_HELPER_UNAVAILABLE when the GPU or its profiles were not
    read, or OTHER_OPERATION_IN_PROGRESS when the hold stays busy. Gives the
    row; it is still [pending] when [run] says it is owed. When [run] ends
    [Declined] the row is deleted and the exception raised; when [Unfinished]
    the row stays and the exception is raised. *)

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
    is [No_partition_needed]. [Reserved] means the pick was written. A pick
    that is gone, is not [present], does not serve the VGPU's type (both
    must name the same known GPU-instance profile), or is not on the reserved
    card is [No_free_partition], even when the reference already named it; it
    is logged, never raised. *)

val confirm_nolock :
  __context:Context.t -> self:API.ref_VGPU -> pgpu:API.ref_PGPU -> unit
(** [confirm_nolock ~__context ~self ~pgpu] records that [self] runs on [pgpu]:
    [resident_on] becomes [pgpu], [scheduled_to_be_resident_on] is cleared, and
    [Confirm] promotes the partition reserved, through {!choose_reserved}. The
    body of [VGPU.atomic_set_resident_on], taking no lock.

    Only a VGPU still scheduled to [pgpu] is confirmed; otherwise nothing is
    written. Callers pass the scheduled PGPU they read before calling, so a
    confirm that arrives after a failed start or resume has cleared the
    reservation writes nothing, for a whole-GPU vGPU as for one on a
    partition. Running it again changes nothing, as nothing is then
    scheduled.

    The partition is promoted even if a read has since marked it [pending] or
    [destroying]: the VM already runs on it, and the record must say so. Only
    a new booking requires a [present] partition. *)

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
    domain has moved. If [f] then raises, every VGPU of [vm] still reserved
    on a PGPU, with a partition or not, has the reservation confirmed on the
    destination through [settle] (default {!settle_through_master}) before
    the exception is re-raised, so the master's cleanup, which runs after,
    finds nothing left to abort. A VGPU reserved on no PGPU is not touched.
    A failing [settle] is logged and the original exception is raised.

    Not covered: a cross-pool migration, whose reservation is in the other
    pool's database and is left to that pool's cleanup, so here this finds
    nothing to settle; a failure the source never sees, such as the master
    losing the source mid-call; or [settle] itself failing. Then Abort and the
    destination's Confirm can still run in either order, and if Abort runs
    first the resident reference stays on the source partition while the
    domain runs on the destination. *)

val release_kept_unless_on :
  __context:Context.t -> vm:API.ref_VM -> host:API.ref_host -> unit
(** [release_kept_unless_on ~__context ~vm ~host] releases
    ([Release_halted]) each partition a VGPU of the suspended [vm] kept on
    another host than [host], or that is gone, and wakes the GPU partitioning
    evaluation if it released one. For a suspended VM moved to [host] without
    being started there, as a non-live migration does: its next resume books
    a partition anew. Takes the global lock. *)
