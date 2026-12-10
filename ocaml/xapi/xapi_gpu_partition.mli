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
    if nothing had been chosen. *)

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
    a partition of one of its cards is asked to be destroyed, or the host is
    leaving, so that a card held back because a VM used it is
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
    and [abort_booking] (called by [clear_reservations]). *)

val abort_booking : __context:Context.t -> vgpu:API.ref_VGPU -> unit
(** Gives back what an aborted start, resume or migrate of the VGPU had booked:
    applies the [Abort] transition, which clears its scheduled partition, and
    when that partition was asked to be destroyed and its card is on another
    host, logs that the card's host finishes it at its next evaluation. Takes
    no lock, as {!apply_nolock}. Does not wake the evaluation: see
    {!wake_evaluation_if_waiting}. *)

(** {2 Reading a reference} *)

(** Which of the VGPU's two references to read. *)
type binding =
  | Resident  (** [resident_on_partition] *)
  | Scheduled  (** [scheduled_to_be_resident_on_partition] *)

type location = {card: API.ref_PGPU; host: API.ref_host}

val locate : __context:Context.t -> API.ref_GPU_partition -> location option
(** The card and host of a partition. [None] once the partition or its card has
    been destroyed: either can go between two reads, so this does not test
    validity first and then read. *)

(** What a VGPU's partition reference means now.

    The database does not clear a VGPU's reference when the partition row it
    names is destroyed, so a reference can be non-null and still name nothing.
    A reference is only honoured when the partition still exists and is on the
    host being asked about. *)
type resolution =
  | Unbound  (** the reference is null: the VGPU holds no partition *)
  | Live of API.ref_GPU_partition  (** both conditions hold *)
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
    reference means for a VM on [on_host]. The two failure cases are kept
    apart because each wants a different response: placing a VM treats both
    as no partition and chooses again, resuming one refuses and says which,
    and counting capacity does not count them as occupied. *)

val string_of_binding : binding -> string

val string_of_resolution : resolution -> string

val occupants :
  __context:Context.t -> self:API.ref_GPU_partition -> API.ref_VGPU list
(** [occupants ~__context ~self] is the VGPUs running on or reserved on the
    partition [self] whose reference to it resolves as {!Live} on its host.
    Empty if [self] no longer exists. *)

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

(** What a row said before a mark: its state, and what is asked of it *)
type before_mark = {
    state: API.gpu_partition_state
  ; intent: API.gpu_partition_state_intent
}

val mark_destroying :
     __context:Context.t
  -> self:API.ref_GPU_partition
  -> expected_state:API.gpu_partition_state
  -> expected_state_intent:API.gpu_partition_state_intent
  -> bool
(** [mark_destroying ~__context ~self ~expected_state ~expected_state_intent]
    runs on the coordinator. When the row [self] still has the expected state
    and state intent, it sets both to [destroying] and gives [true], in one
    step under the lock that bookings and every change of the intent are written
    under; [GPU_PARTITION_IN_USE_BY_VM] when a VM uses the partition, and then
    nothing is changed. It gives [false], and changes nothing, when the row is
    gone or says something else: another writer came first. A row that is
    [destroying] is marked again. *)

(** How the card's host marks a row: [mark ~__context ~self before] asks for
    {!mark_destroying} with what the host read. *)
type mark =
  __context:Context.t -> self:API.ref_GPU_partition -> before_mark -> bool

val mark_on_coordinator : mark
(** The mark of the card's host: calls {!mark_destroying} directly on the
    coordinator, and by the message of that name on a member. *)

val give_back :
     ?between:(unit -> unit)
  -> __context:Context.t
  -> self:API.ref_GPU_partition
  -> before_mark
  -> unit
(** Gives back what a mark changed when it turned [present] or [pending] into
    [destroying]: the intent first and the state last, so that the row is
    [destroying], which every writer on the coordinator refuses, until the last
    write. [between] runs between the two writes. *)

val assert_not_destroying :
  __context:Context.t -> self:API.ref_GPU_partition -> unit
(** Refuses with the reason [destroy_in_progress] when the row is
    [destroying]. It takes no lock: it is the check that the cancel and the
    setter make under theirs. *)

val forward_unless_gone :
  __context:Context.t -> self:API.ref_GPU_partition -> (unit -> unit) -> unit
(** [forward_unless_gone ~__context ~self forward] runs [forward], which sends
    a call about the row to the GPU's host. When [forward] raises and the row
    is gone, the host's evaluation or another call destroyed it, and the call
    has succeeded: it returns. Any other exception is raised again. *)

val set_state_intent :
     __context:Context.t
  -> self:API.ref_GPU_partition
  -> value:API.gpu_partition_state_intent
  -> forward:(unit -> unit)
  -> unit
(** [set_state_intent ~__context ~self ~value ~forward] is the request that the
    partition is, or is not, destroyed, as the coordinator takes it.
    - [`present]: takes a stored request back; refused with
      [destroy_in_progress] once the row is [destroying];
    - [`disabled]: keeps the row and refuses new bookings on it, and takes a
      stored request back, so the host's evaluation never destroys it; refused
      with [destroy_in_progress] once the row is [destroying]; allowed under the
      whole-card write scope; never forwarded;
    - [`destroying]: refused with [destroy_in_progress] once the row is
      [destroying], as the cancel is, so that a request is never reported made
      while a call that is under way may give its mark back; refused with
      [whole_card_write_scope] under the whole-card
      write scope. The request is stored, and refuses new bookings. While a
      VGPU uses the partition that is all. Otherwise [forward] sends the
      request to the GPU's host (see {!destroy_on_request}), after the lock
      that bookings are written under is released. The request stays after a
      refusal and is asked again by the host's next evaluation, or by
      [xe pgpu-scan];
      setting [state-intent=present] takes it back. *)

val destroy_on_request :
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
  -> mark:mark
  -> unit
(** [destroy_on_request] runs on the GPU's host and carries out a stored
    request to destroy the row. Inside [hold] it takes the row, as the host's
    evaluation does: only if the row is still asked to be destroyed and no VM
    keeps it; then it destroys it as {!destroy} does. A row that is not taken
    is left as it is, and so is the request when [hold] is busy past its
    bound: the evaluation finishes it. A refusal that leaves the card as it was
    gives the mark back and is raised; the request stays stored. A row whose
    card is gone is deleted, under the global lock, only if it is still asked to
    be destroyed, read again there; the master's database sweep clears the VGPU
    references to the rows of a gone card before it deletes them. Refused with
    [not_supported_during_upgrade] during an upgrade and with
    [gpu_partition_helper_unavailable] when GPU partitioning is not active on
    the host, before anything is read. *)

val cancel_destroy : __context:Context.t -> self:API.ref_GPU_partition -> unit
(** The [`present] arm of {!set_state_intent}: takes a stored request back. *)

val disable : __context:Context.t -> self:API.ref_GPU_partition -> unit
(** The [`disabled] arm of {!set_state_intent}: keeps the row, refuses new
    bookings on it and takes a stored request back; refused with
    [destroy_in_progress] once the row is [destroying]. *)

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
  -> mark:mark
  -> unit
(** [destroy ~__context ~self ~read ~write ~hold ~card_occupied] removes the
    partition of the row [self] from its GPU if it is there, and deletes the
    row. [read] observes the GPU, and runs inside [hold], with the witness that
    [hold] gives; an [Error] says why it could not. [write] removes the GPU
    instance of a profile id that starts at a placement, and runs inside [hold]
    too. Every read that answers stores the GPU's supported and remaining
    partition profiles, also when the call is then refused.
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
      stays, and nothing is written to the GPU. This is checked under the
      host's GPU partitioning lock, which a VM start does not take: a VM that
      starts during the write is not refused;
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
    - the hold stays busy: [OTHER_OPERATION_IN_PROGRESS], and nothing is
      written.

    Inside [hold], first, the row is marked [destroying] (see
    {!mark_destroying}); a refusal that leaves the card as it was gives the
    mark back, still inside [hold], before it is raised.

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

  val whole_card_write_scope : string

  val destroy_requested : string

  val destroy_in_progress : string

  val partition_disabled : string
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

val start_extra_args : __context:Context.t -> Db_actions.vGPU_t -> string
(** The arguments that a start hands to xenopsd for the given VGPU. It reads the
    VGPU's two partition references and its [extra_args] itself. For a start
    (a scheduled partition): [extra_args] with the partition's GPU-instance id,
    never stored in the VGPU, refusing with VALUE_NOT_SUPPORTED an [extra_args]
    that holds an id of its own, and refusing a partition that is not present.
    For a running VGPU (a resident partition, nothing scheduled): [extra_args]
    with the resident partition's id in place of any id of its own, and never
    raises. With neither set, [extra_args] unchanged *)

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
  -> card_occupied:(__context:Context.t -> card:API.ref_PGPU -> bool)
  -> API.ref_GPU_partition
(** [create ~__context ~pGPU ~profile ~placement_start ~read ~hold ~run
    ~resolves_enabled ~card_occupied] inserts a [pending], [manual] row for a
    partition of [profile] on the GPU and asks for the GPU's run, which makes
    the partition at the row's place; the next read of the GPU turns the row [present]. It
    writes no intent field. Everything runs under [hold], on one read of the
    GPU by [read]. [placement_start] is the start asked for, or below 0 for the
    lowest free start of the profile. Refusals, each before a row is inserted or
    the card is changed, are GPU_PARTITION_REQUEST_REFUSED with the reason:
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
    - [vgpu_resident]: the write scope is [Whole_card] and [card_occupied] says
      a VM runs on the GPU, as for {!destroy}; under [Targeted] the create goes
      ahead beside the VMs. Checked under the host's GPU partitioning lock,
      which a VM start does not take;

    or GPU_PARTITION_HELPER_UNAVAILABLE when the GPU or its profiles were not
    read, or OTHER_OPERATION_IN_PROGRESS when the hold stays busy. Gives the
    row; it is still [pending] when [run] says it is owed. When [run] ends
    [Declined] the row is deleted and the exception raised; when [Unfinished]
    the row stays and the exception is raised. *)

(** {2 Clearing} *)

val clear_destroyed_refs : __context:Context.t -> unit
(** [clear_destroyed_refs ~__context] sets to null every VGPU reference that
    {!resolve_ref} would call {!Destroyed}, and nothing else. It destroys no
    VGPU: the VGPU belongs to its VM, and the partition it ran on is gone,
    for example with its card, not because the VM went away. References that
    are {!Wrong_host} are left alone, since resuming a VM must still be able to
    refuse on them and say why.

    Run by the database garbage collector, which holds the database lock, so
    this takes no other lock. *)

(** {2 Finishing requested destroys} *)

val finish_owed_destroys :
     held:'held
  -> __context:Context.t
  -> host:API.ref_host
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
  -> card_occupied:(__context:Context.t -> card:API.ref_PGPU -> bool)
  -> mark:mark
  -> [`Settled | `Retry]
(** Under the host's hold, destroys every partition of the host's cards that is
    asked to be destroyed and that no VM keeps: no VGPU uses it, and under the
    whole-card write scope no VM runs on its card. A destroy that the card or
    the helper refuses is logged, and the answer is [`Retry]; the row stays as
    the destroy left it, except that a refusal that leaves the card as it was
    gives the mark back. Each row is read again and marked by the coordinator
    first, as a compare-and-set, so that bookings and the cancel of the request
    refuse it while it is destroyed; a row that is gone, no longer asked, or
    kept by a VM is left. [`Settled] otherwise. *)
