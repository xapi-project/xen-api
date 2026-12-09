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

module D = Debug.Make (struct let name = "xapi_gpu_partition" end)

open D
module Lifecycle = Gpu.Gpu_partition_lifecycle

type chooser =
  __context:Context.t -> self:API.ref_VGPU -> API.ref_GPU_partition option

let choose_none : chooser = fun ~__context:_ ~self:_ -> None

let string_of_action = Lifecycle.string_of_ref_action Ref.string_of

let ref_of_action = function
  | Lifecycle.Set v ->
      v
  | Lifecycle.Clear | Lifecycle.Untouched ->
      Ref.null

let initial_refs =
  let open Lifecycle in
  let eff = outcome_of Create ~chosen:None in
  (ref_of_action eff.resident, ref_of_action eff.scheduled)

type binding = Resident | Scheduled

let string_of_binding = function
  | Resident ->
      "resident"
  | Scheduled ->
      "scheduled"

(* The only reads and writes of a VGPU's partition references. *)
let get_binding ~__context ~self = function
  | Resident ->
      Db.VGPU.get_resident_on_partition ~__context ~self
  | Scheduled ->
      Db.VGPU.get_scheduled_to_be_resident_on_partition ~__context ~self

let set_binding ~__context ~self binding ~value =
  match binding with
  | Resident ->
      Db.VGPU.set_resident_on_partition ~__context ~self ~value
  | Scheduled ->
      Db.VGPU.set_scheduled_to_be_resident_on_partition ~__context ~self ~value

(* The card-level reference a partition reference has to agree with. *)
let card_of_binding ~__context ~self = function
  | Resident ->
      Db.VGPU.get_resident_on ~__context ~self
  | Scheduled ->
      Db.VGPU.get_scheduled_to_be_resident_on ~__context ~self

type location = {card: API.ref_PGPU; host: API.ref_host}

(* Where a partition is. [None] once the partition or its card has been
   destroyed: either can go between two reads, so this does not test validity
   first and then read. *)
let locate ~__context partition =
  try
    let card = Db.GPU_partition.get_PGPU ~__context ~self:partition in
    let host = Db.PGPU.get_host ~__context ~self:card in
    Some {card; host}
  with Db_exn.DBCache_NotFound _ -> None

type resolution =
  | Unbound
  | Live of API.ref_GPU_partition
  | Wrong_host
  | Destroyed

let string_of_resolution = function
  | Unbound ->
      "Unbound"
  | Live partition ->
      Printf.sprintf "Live %s" (Ref.string_of partition)
  | Wrong_host ->
      "Wrong_host"
  | Destroyed ->
      "Destroyed"

let resolve_ref ~__context ~self binding ~on_host =
  let partition = get_binding ~__context ~self binding in
  if partition = Ref.null then
    Unbound
  else
    match locate ~__context partition with
    | None ->
        Destroyed
    | Some {host; _} when host <> on_host ->
        Wrong_host
    | Some _ ->
        Live partition

let occupants ~__context ~self:partition =
  match locate ~__context partition with
  | None ->
      []
  | Some {host; _} ->
      let holds binding vgpu =
        resolve_ref ~__context ~self:vgpu binding ~on_host:host = Live partition
      in
      List.filter (holds Resident)
        (Db.GPU_partition.get_resident_VGPUs ~__context ~self:partition)
      @ List.filter (holds Scheduled)
          (Db.GPU_partition.get_scheduled_VGPUs ~__context ~self:partition)
      |> Xapi_stdext_std.Listext.List.setify

type 'held hold = ('held -> unit) -> [`Ran | `Busy]

(* The operation that the host's evaluations are named by when a caller that
   waits for them is refused as busy: the one name, for every such refusal *)
let apply_operation_type = "apply_gpu_partitioning"

(* The answer of a GPU whose partitioning is being applied by another
   operation: OTHER_OPERATION_IN_PROGRESS, as for the host *)
let pgpu_busy pgpu =
  Api_errors.(
    Server_error
      ( other_operation_in_progress
      , [
          "PGPU"
        ; Ref.string_of pgpu
        ; apply_operation_type
        ; Ref.string_of Ref.null
        ]
      )
  )

let refuse code args = raise (Api_errors.Server_error (code, args))

let vm_refs ~__context vgpus =
  vgpus |> List.map (fun self -> Ref.string_of (Db.VGPU.get_VM ~__context ~self))

(* The VMs' refusal, when VGPUs use the partition *)
let occupied ~__context ~self =
  match occupants ~__context ~self with
  | [] ->
      None
  | vgpus ->
      Some (Ref.string_of self :: vm_refs ~__context vgpus)

(* The refusal of a caller that the host's evaluations keep busy *)
let refuse_busy ~host =
  refuse Api_errors.other_operation_in_progress
    ["host"; Ref.string_of host; apply_operation_type; Ref.string_of Ref.null]

let refuse_in_use args = refuse Api_errors.gpu_partition_in_use_by_vm args

(* What a row said before a mark: the state, and what is asked of the
   partition *)
type before_mark = {
    state: API.gpu_partition_state
  ; intent: API.gpu_partition_state_intent
}

(* Whether two states are the same. One arm per value and no wildcard, so that
   a new value stops the build here *)
let same_state a b =
  match (a : API.gpu_partition_state) with
  | `present -> (
    match (b : API.gpu_partition_state) with
    | `present ->
        true
    | `pending | `destroying ->
        false
  )
  | `pending -> (
    match (b : API.gpu_partition_state) with
    | `pending ->
        true
    | `present | `destroying ->
        false
  )
  | `destroying -> (
    match (b : API.gpu_partition_state) with
    | `destroying ->
        true
    | `present | `pending ->
        false
  )

let same_intent a b =
  match (a : API.gpu_partition_state_intent) with
  | `present -> (
    match (b : API.gpu_partition_state_intent) with
    | `present ->
        true
    | `disabled ->
        false
    | `destroying ->
        false
  )
  | `disabled -> (
    match (b : API.gpu_partition_state_intent) with
    | `present ->
        false
    | `disabled ->
        true
    | `destroying ->
        false
  )
  | `destroying -> (
    match (b : API.gpu_partition_state_intent) with
    | `present ->
        false
    | `disabled ->
        false
    | `destroying ->
        true
  )

(* What the row says now, [None] when it is gone *)
let read_before ~__context ~self =
  try
    Some
      {
        state= Db.GPU_partition.get_state ~__context ~self
      ; intent= Db.GPU_partition.get_state_intent ~__context ~self
      }
  with Db_exn.DBCache_NotFound _ -> None

(* The mark, on the coordinator: marks the row [destroying], asked to be
   destroyed too, when it still says what the caller read, and gives [true].
   One step under the global lock, which bookings and every change of the
   intent are written under, so that the mark is atomic with them. [false]
   when the row is gone or says something else: another writer came first, and
   the caller decides again. Refused with [gpu_partition_in_use_by_vm] when a
   VGPU uses the partition. A row that is [destroying] already is marked
   again: a call that retries *)
let mark_destroying ~__context ~self ~expected_state ~expected_state_intent =
  Helpers.with_global_lock (fun () ->
      match read_before ~__context ~self with
      | None ->
          false
      | Some {state; intent}
        when not
               (same_state state expected_state
               && same_intent intent expected_state_intent
               ) ->
          false
      | Some _ ->
          Option.iter refuse_in_use (occupied ~__context ~self) ;
          Db.GPU_partition.set_state ~__context ~self ~value:`destroying ;
          Db.GPU_partition.set_state_intent ~__context ~self ~value:`destroying ;
          true
  )

(* What the card's host calls to mark a row: the coordinator's own function on
   the coordinator, the message on a member. A member calls only the
   coordinator, which is upgraded first and is the only one that runs this
   message, so that a member never asks a coordinator that does not know it *)
type mark =
  __context:Context.t -> self:API.ref_GPU_partition -> before_mark -> bool

let mark_on_coordinator ~__context ~self {state; intent} =
  if Pool_role.is_master () then
    mark_destroying ~__context ~self ~expected_state:state
      ~expected_state_intent:intent
  else
    Helpers.call_api_functions ~__context (fun rpc session_id ->
        Client.Client.GPU_partition.mark_destroying ~rpc ~session_id ~self
          ~expected_state:state ~expected_state_intent:intent
    )

let outcome_unknown_reason = "destroy_outcome_unknown"

(* Whether a refusal of [destroy] says that the card is as it was. Two do not:
   that the helper's outcome is not known, and that the destroy is partly
   done *)
let left_card_unchanged code args =
  if String.equal code Api_errors.gpu_partition_helper_unavailable then
    match args with
    | [_; reason; _] ->
        not (String.equal reason outcome_unknown_reason)
    | _ ->
        false
  else
    List.exists (String.equal code)
      Api_errors.
        [
          gpu_partition_in_use_by_vm
        ; gpu_partition_request_refused
        ; other_operation_in_progress
        ; host_offline
        ]

(* Gives back what a mark changed, but only when the mark turned [present] or
   [pending] into [destroying]: a row that was [destroying] already is left so,
   for it is that of a destroy that ran before, or that runs now. The
   intent goes back with the state, so that a request that was stored stays.
   The caller holds the card's hold, so that no evaluation takes the row between
   the refusal and this, and the coordinator refuses every other writer while
   the row is [destroying] (bookings, the setter, the cancel), so nothing writes
   the row between the mark and this. On a member the global lock taken here is
   the member's own, not the coordinator's, so it is the order of the two writes
   that protects the row: the intent goes back first and the state last, and
   the row is [destroying], which every writer refuses, until the last write.
   [between] is run between the two writes, for a test *)
let give_back ?(between = ignore) ~__context ~self {state; intent} =
  Helpers.with_global_lock (fun () ->
      match state with
      | (`present | `pending) as before -> (
        (* a concurrent call may have deleted the row since the mark *)
        try
          Db.GPU_partition.set_state_intent ~__context ~self ~value:intent ;
          between () ;
          Db.GPU_partition.set_state ~__context ~self ~value:before
        with Db_exn.DBCache_NotFound _ ->
          debug "%s: partition %s is gone: nothing to give back" __FUNCTION__
            (Ref.string_of self)
      )
      | `destroying ->
          ()
  )

(* Runs [forward], which sends a call to the GPU's host. The row may be gone
   when [forward] raises: the host's evaluation, or another call, destroyed it,
   and then this call has succeeded *)
let forward_unless_gone ~__context ~self forward =
  try forward ()
  with e when not (Db.is_valid_ref __context self) ->
    debug "%s: partition %s is gone after the destroy: %s" __FUNCTION__
      (Ref.string_of self) (Printexc.to_string e)

module Order = Gpu.Gpu_partition_order

(* The place of one GPU instance on the card, as the card names it: what the
   helper's remove command is asked for. It is the ['d] of the destroy plan *)
type instance = Gpumon_interface.Partition_helper.V1_0.Geometry.gpu_instance

(* What an observation of the card says about the row's partition *)
type 'c seen =
  | Not_read of string * string  (** the reason and the message *)
  | Off_card of Gpu_partition_probe.t
      (** the card is read and does not show the partition *)
  | On_card of instance * (('c, instance) Order.observed, Order.refusal) result
      (** the card shows the partition, and the observation's state *)

(* A read that gives no trustworthy answer on whether the partition is there
   is [Not_read]: the GPU could not be read, or it shows nothing and its
   observation contradicts itself or cannot tell whether it has partitions *)
let seen_of row = function
  | Error message ->
      Not_read (Gpu_partition_helper.card_not_read, message)
  | Ok {Gpu_partition_helper.reply= {probe; _}; state} -> (
    match probe with
    | Gpu_partition_probe.Unreadable {reason; _} ->
        let reason = Gpu_partition_probe.string_of_reason reason in
        Not_read (reason, "the GPU could not be read: " ^ reason)
    | Partitions _ | None_carved _ | Not_applicable -> (
      match Xapi_gpu_partition_reconcile.shown_as row probe with
      | Some instance ->
          On_card (instance, state)
      | None -> (
        match state with
        | Ok (Order.Vfs_disabled _ | Vfs_enabled _ | Holding _)
        | Error
            ( Order.No_sriov
            | Mode_unreadable
            | Not_divisible
            | Mode_pending
            | Partitions_without_vfs ) ->
            Off_card probe
        | Error (Contradiction | Partitions_unreadable) ->
            Not_read
              ( Gpu_partition_helper.card_not_read
              , "the GPU's reads contradict each other"
              )
      )
    )
  )

(* A VGPU's booking is written under the global lock on the coordinator, and
   this delete is not under that lock. That is safe today: no production code
   passes a chooser, so no VGPU gets a partition reference. The first chooser
   that does must pick a row only after checking, under the global lock, that
   this delete cannot remove it at the same time. The row is deleted before
   the card's rows are recorded, so it stays deleted if recording raises, and
   the next reconcile pass records the rest *)
let delete_and_record ~__context ~self ~card probe =
  Db.GPU_partition.destroy ~__context ~self ;
  Xapi_gpu_partition_reconcile.apply_manual
    ~new_rows:(Gpu_partition_helper.new_rows_for ~__context ~self:card)
    ~__context ~self:card probe

(* After the row went on the helper's report: what the card shows now, so that
   a partition this row withheld is recorded in the same call. A read that
   fails, or that still shows the partition, costs nothing: the next good read
   records it *)
let record_after_destroy ~__context ~card seen =
  try
    match seen () with
    | Off_card probe ->
        Xapi_gpu_partition_reconcile.apply_manual
          ~new_rows:(Gpu_partition_helper.new_rows_for ~__context ~self:card)
          ~__context ~self:card probe
    | Not_read _ ->
        info "%s: GPU %s was not read after the destroy, so not recorded"
          __FUNCTION__ (Ref.string_of card)
    | On_card _ ->
        warn
          "%s: GPU %s still shows the partition after the helper reported its \
           removal"
          __FUNCTION__ (Ref.string_of card)
  with e ->
    log_backtrace e ;
    warn "%s: reading or recording the GPU's partitions failed: %s" __FUNCTION__
      (Printexc.to_string e)

(* The steps that remove the partition from the card, if the observation
   allows it: a divided GPU with VFs, or one that holds its partitions
   without VFs. The other [Ok] observations are not reached: [observe] gives
   them only for a GPU that shows no partition, and the partition is shown *)
let removal instance = function
  | Ok (Order.Vfs_enabled (Order.Divided plan)) ->
      Ok (Order.steps (Order.destroy instance plan))
  | Ok (Order.Holding plan) ->
      Ok (Order.steps (Order.destroy instance plan))
  | Ok
      ( ( Order.Vfs_enabled (Order.Undivided _)
        | Order.Vfs_disabled (Order.Undivided _ | Order.Divided _) ) as observed
      ) ->
      warn "%s: the observation %s cannot follow a shown partition" __FUNCTION__
        ( match observed with
        | Order.Vfs_enabled (Order.Undivided _) ->
            "vfs enabled, undivided"
        | Order.Vfs_disabled (Order.Undivided _) ->
            "vfs disabled, undivided"
        | Order.Vfs_disabled (Order.Divided _) ->
            "vfs disabled, divided"
        | Order.Vfs_enabled (Order.Divided _) ->
            "vfs enabled, divided"
        | Order.Holding _ ->
            "holding"
        ) ;
      Error Order.Contradiction
  | Error refusal ->
      Error refusal

(* Why a step of the removal did not remove the partition *)
type stopped =
  | Declined of Gpu_partition_probe.refusal  (** the card is as it was *)
  | Part_done of string  (** the card changed in part *)
  | Outcome_unknown of string  (** the card may have changed *)

(* The helper runs the one step that removes the partition. A step that
   [destroy] does not build is a bug *)
let exec_step ~__context ~card ~write = function
  | Order.Destroy
      {Gpumon_interface.Partition_helper.V1_0.Geometry.profile_id; placement; _}
    -> (
    match write ~__context ~card ~profile_id ~start:placement.start with
    | Gpu_partition_probe.Reported ->
        Ok ()
    | Refused refusal ->
        Error (Declined refusal)
    | Incomplete message ->
        Error (Part_done message)
    | Unknown_outcome message ->
        Error (Outcome_unknown message)
  )
  | Order.Vf_enable | Order.Divide _ | Order.Restore _ | Order.Undivide _ ->
      raise
        (Api_errors.Server_error
           ( Api_errors.internal_error
           , ["a step that GPU_partition.destroy does not build"]
           )
        )

let vgpu_resident_reason = "vgpu_resident"

let vgpu_resident_message =
  "a VM runs on the GPU, and the host allows a write only when none does"

(* Under the whole-card write scope, a write to the card is refused while a VM
   runs on the card: that scope refuses for the VMs that use other partitions
   too. Under the targeted scope the write goes ahead. Raises
   GPU_PARTITION_REQUEST_REFUSED. Used by the removal and by the create, which
   follow the same scope. The check runs under the host's GPU partitioning lock,
   which a VM start does not take: a VM that starts during the write is not
   refused *)
let assert_write_in_scope ~__context ~card ~card_occupied =
  match !Xapi_globs.gpu_partitioning_write_scope with
  | Xapi_globs.Whole_card when card_occupied ~__context ~card ->
      refuse Api_errors.gpu_partition_request_refused
        [Ref.string_of card; vgpu_resident_reason; vgpu_resident_message]
  | Xapi_globs.Whole_card | Xapi_globs.Targeted ->
      ()

(* The removal's steps, or the observation's own refusal. When the observation
   allows the removal, [assert_write_in_scope] decides whether the write scope
   lets it go ahead *)
let removal_in_scope ~__context ~card ~card_occupied instance state =
  match removal instance state with
  | Error _ as observed ->
      observed
  | Ok _ as steps ->
      assert_write_in_scope ~__context ~card ~card_occupied ;
      steps

(* Under the hold, with the card observed: a partition that the card does not
   show goes if no VM uses it, and a partition that was withheld from being
   recorded is recorded from the same read. One that the card shows is removed
   by the helper, if the observation allows it, and the row goes on its report.
   What the helper did decides the row: nothing changed, and the call is
   refused as such, for the caller to give the mark back; the card changed
   in part, or may have, and the call is refused so that the row stays
   [destroying] and a call again finishes the work *)
let destroy_under_hold ~held ~__context ~self ~card ~host ~read ~write
    ~card_occupied =
  let row = (self, Db.GPU_partition.get_record_internal ~__context ~self) in
  (* every good read stores the card's profile sets, so that after the removal
     the remaining ones are those of the card as it is now *)
  let seen () =
    let observed = read ~held ~__context ~card in
    Result.iter
      (fun {Gpu_partition_helper.reply; _} ->
        Gpu_partition_helper.record_profile_sets ~__context ~self:card reply
      )
      observed ;
    seen_of row observed
  in
  let unavailable reason message =
    refuse Api_errors.gpu_partition_helper_unavailable
      [Ref.string_of host; reason; message]
  in
  let unknown message =
    unavailable outcome_unknown_reason (message ^ "; call destroy again")
  in
  let refused_by_card refusal =
    refuse Api_errors.gpu_partition_request_refused
      [
        Ref.string_of card
      ; Order.reason_of_refusal refusal
      ; Order.message_of_refusal refusal
      ]
  in
  match seen () with
  | Not_read (reason, message) ->
      unavailable reason message
  | Off_card probe ->
      delete_and_record ~__context ~self ~card probe
  | On_card (instance, state) -> (
    match removal_in_scope ~__context ~card ~card_occupied instance state with
    | Error refusal ->
        refused_by_card refusal
    | Ok steps -> (
      match
        Gpu_partition_helper.run_steps
          ~exec:(exec_step ~__context ~card ~write:(write ~held))
          steps
      with
      | Ok () ->
          Db.GPU_partition.destroy ~__context ~self ;
          record_after_destroy ~__context ~card seen
      | Error (_, Declined refusal) ->
          refuse Api_errors.gpu_partition_request_refused
            [
              Ref.string_of card
            ; Gpu_partition_probe.refusal_reason refusal
            ; Gpu_partition_probe.refusal_message refusal
            ]
      | Error (_, Part_done message) ->
          refuse Api_errors.gpu_partition_operation_incomplete
            [
              Ref.string_of card
            ; "ci_destroyed_gi_kept"
            ; message ^ "; call destroy again"
            ]
      | Error (_, Outcome_unknown message) -> (
        (* The card may have changed: the row goes only if a good read no
           longer shows the partition *)
        match seen () with
        | Off_card probe ->
            delete_and_record ~__context ~self ~card probe
        | Not_read _ | On_card _ ->
            unknown message
      )
    )
  )

let partitioning_not_active_reason = "partitioning_not_active"

(* The card is read and written only while xapi takes the GPU lock on its
   host, which it does once the host has entered GPU partitioning; a call
   before that is refused with what to do, instead of with the read's
   refusal. It leaves the card as it was *)
let assert_partitioning_active ~__context ~host =
  if not (Xapi_pgpu.gpu_lock_engaged ()) then
    let self = Helpers.get_pool ~__context in
    let pool = Db.Pool.get_uuid ~__context ~self in
    refuse Api_errors.gpu_partition_helper_unavailable
      [
        Ref.string_of host
      ; partitioning_not_active_reason
      ; Printf.sprintf
          "GPU partitioning is not active on this host; set the pool's GPU \
           partitioning to enabled with 'xe pool-param-set uuid=%s \
           gpu-partitioning=enabled', or wait for the host to finish entering \
           it; a host where it is forced off, or without the GPU helper, does \
           not enter it"
          pool
      ]

(* A row waits for the VMs: while a VGPU uses it, and, under the whole-card
   write scope, while any VM runs on its card *)
let ready_to_finish ~__context ~card ~card_occupied self =
  Option.is_none (occupied ~__context ~self)
  &&
  match !Xapi_globs.gpu_partitioning_write_scope with
  | Xapi_globs.Whole_card ->
      not (card_occupied ~__context ~card)
  | Xapi_globs.Targeted ->
      true

(* The row is taken for the destroy: it must be asked to be destroyed and no VM
   must keep it, as read now, and then the coordinator marks it, so that from
   then on bookings and the cancel refuse it. [None] when the row is not to be
   destroyed now: it is gone, not asked, kept by a VM, or the coordinator found
   that another writer came between the read and the mark, whose value stands.
   The mark is a compare-and-set on the coordinator, so it is atomic with
   bookings and with every change of the intent *)
let take_for_destroy ~__context ~card ~card_occupied ~mark self =
  match read_before ~__context ~self with
  | None ->
      None
  | Some {intent= `present | `disabled; _} ->
      None
  | Some ({intent= `destroying; _} as before) -> (
      if not (ready_to_finish ~__context ~card ~card_occupied self) then
        None
      else
        match mark ~__context ~self before with
        | true ->
            Some before
        | false ->
            None
        | exception Api_errors.Server_error (code, _)
          when String.equal code Api_errors.gpu_partition_in_use_by_vm ->
            None
    )

(* The mark of a plain destroy, whatever the row says: when the coordinator
   finds that another writer came between the read and the mark, the row is
   read again and the mark asked again, up to three times, and then the call is
   refused as busy. What the last read said is what a refusal gives back, so
   that a request stored meanwhile stays *)
let mark_for_plain_destroy ~__context ~card ~mark self =
  let rec attempt remaining =
    match read_before ~__context ~self with
    | None ->
        None
    | Some before -> (
      match mark ~__context ~self before with
      | true ->
          Some before
      | false when remaining > 1 ->
          attempt (remaining - 1)
      | false ->
          refuse_busy ~host:(Db.PGPU.get_host ~__context ~self:card)
    )
  in
  attempt 3

(* On the GPU's host, inside its hold: [take] marks the row, or says that it is
   not to be destroyed now; then the destroy runs, and a refusal that leaves
   the card as it was gives the mark back before it is raised. The mark, the
   work on the card and the give-back are all under the hold, so a row that is
   [destroying] while the hold is free is that of a destroy that was cut short,
   never of a call that is still running, and the evaluation finishes it.
   Lock order, in every caller: the hold, then the global lock (taken by the
   coordinator's mark, which a member asks by a call, and by the give-back, one
   at a time); no code that holds the coordinator's global lock waits for a
   hold; a caller on the coordinator stores its request and releases the
   global lock before it forwards *)
let destroy_when_taken ~held ~__context ~self ~card ~host ~read ~write
    ~card_occupied ~take =
  match take () with
  | None ->
      ()
  | Some before -> (
    try
      destroy_under_hold ~held ~__context ~self ~card ~host ~read ~write
        ~card_occupied
    with
    | Api_errors.Server_error (code, args) as e
    when left_card_unchanged code args
    ->
      give_back ~__context ~self before ;
      raise e
  )

(* Destroys the row, from a call, on the GPU's host or for it: the row of a
   card that is gone is dealt with by [on_gone]; otherwise [take] (given the
   card) marks the row inside the hold, and [on_busy] says what a hold that
   stays busy past its bound means *)
let destroy_in_hold ~__context ~self ~read ~write ~hold ~card_occupied ~on_gone
    ~take ~on_busy =
  Xapi_partition_mode_intent.assert_gpu_partitioning_can_be_enabled ~__context ;
  match locate ~__context self with
  | None ->
      on_gone ()
  | Some {card; host; _} -> (
      assert_partitioning_active ~__context ~host ;
      match
        hold (fun held ->
            destroy_when_taken ~held ~__context ~self ~card ~host ~read ~write
              ~card_occupied ~take:(fun () -> take ~card
            )
        )
      with
      | `Ran ->
          ()
      | `Busy ->
          on_busy ~host
    )

let destroy ~__context ~self ~read ~write ~hold ~card_occupied ~mark =
  destroy_in_hold ~__context ~self ~read ~write ~hold ~card_occupied
    ~on_gone:(fun () -> Db.GPU_partition.destroy ~__context ~self)
    ~take:(fun ~card -> mark_for_plain_destroy ~__context ~card ~mark self)
    ~on_busy:refuse_busy

(* The GPU's host carries out a stored request to destroy the row: the row is
   taken if it is still asked to be destroyed and no VM keeps it, and a
   request that cannot be carried out now stays stored, for the host's
   evaluation to finish. A row whose GPU is gone is deleted only if it is still
   asked to be destroyed, read again under the global lock: the request may
   have been taken back since it was forwarded. It has no VGPU claim to check:
   the master's database sweep clears the VGPU references to the rows of a
   gone card before it deletes them *)
let destroy_on_request ~__context ~self ~read ~write ~hold ~card_occupied ~mark
    =
  destroy_in_hold ~__context ~self ~read ~write ~hold ~card_occupied
    ~on_gone:(fun () ->
      Helpers.with_global_lock (fun () ->
          if Db.is_valid_ref __context self then
            match Db.GPU_partition.get_state_intent ~__context ~self with
            | `destroying ->
                Db.GPU_partition.destroy ~__context ~self
            | `present | `disabled ->
                ()
      )
    )
    ~take:(fun ~card ->
      take_for_destroy ~__context ~card ~card_occupied ~mark self
    )
    ~on_busy:(fun ~host ->
      (* the hold is busy past its bound: the request stays stored, and the
         host's evaluation finishes it *)
      info
        "%s: partition %s: the card is busy, so the request to destroy it \
         stays stored; the host's next evaluation, [xe pgpu-scan \
         host-uuid=%s], or setting the request again finishes it"
        __FUNCTION__
        (Db.GPU_partition.get_uuid ~__context ~self)
        (Db.Host.get_uuid ~__context ~self:host)
    )

(* {2 Creating a row} *)

module Geometry = Gpumon_interface.Partition_helper.V1_0.Geometry

(* The reasons of GPU_PARTITION_REQUEST_REFUSED that [create] gives. Each is
   raised by one guard below, and by no other code *)
module Create_reason = struct
  let wrong_partition_mode = "wrong_partition_mode"

  let card_not_enabled = "card_not_enabled"

  let partitions_not_on_card = "partitions_not_on_card"

  let profile_unsupported = "profile_unsupported"

  let profile_unavailable = "profile_unavailable"

  let placement_not_valid = "placement_not_valid"

  let in_use_on_card = "in_use_on_card"

  let partition_not_present = "partition_not_present"

  let whole_card_write_scope = "whole_card_write_scope"

  let destroy_requested = "destroy_requested"

  let destroy_in_progress = "destroy_in_progress"

  let partition_disabled = "partition_disabled"
end

let request_refused ~card reason message =
  Api_errors.(
    Server_error
      (gpu_partition_request_refused, [Ref.string_of card; reason; message])
  )

(* Under the whole-card write scope a partition is not destroyed by a request
   that waits for the VMs to stop: that scope refuses a write to the card
   while any VM runs on it, so the message names the request that makes the
   card's own change. The card is the partition's, when it has one. The scope
   read is this host's (the coordinator's); the GPU's host applies its own
   when it carries the request out *)
let assert_scope_allows_waiting ~__context ~self =
  match (!Xapi_globs.gpu_partitioning_write_scope, locate ~__context self) with
  | Xapi_globs.Whole_card, Some {card; _} ->
      raise
        (request_refused ~card Create_reason.whole_card_write_scope
           (Printf.sprintf
              "the host's write scope is whole-card, so a partition is not \
               destroyed by a request that waits for the VMs to stop: set the \
               GPU's partition mode intent instead, with \"xe pgpu-param-set \
               uuid=%s partition-mode-intent=disabled\" once no VM runs on the \
               GPU"
              (Db.PGPU.get_uuid ~__context ~self:card)
           )
        )
  | Xapi_globs.Whole_card, None | Xapi_globs.Targeted, (Some _ | None) ->
      ()

(* A partition that is being destroyed keeps the request: the destroy that is
   under way, or that was cut short, is finished, not taken back *)
let assert_not_destroying ~__context ~self =
  match Db.GPU_partition.get_state ~__context ~self with
  | `destroying ->
      raise
        (request_refused
           ~card:(Db.GPU_partition.get_PGPU ~__context ~self)
           Create_reason.destroy_in_progress
           (Printf.sprintf
              "the partition %s is being destroyed: it is destroyed by the \
               call, or by the host's next evaluation"
              (Db.GPU_partition.get_uuid ~__context ~self)
           )
        )
  | `present | `pending ->
      ()

(* One step under the global lock, which bookings are written under: the
   intent is set unless the row is being destroyed *)
let store_unless_destroying ~__context ~self value =
  Helpers.with_global_lock (fun () ->
      assert_not_destroying ~__context ~self ;
      Db.GPU_partition.set_state_intent ~__context ~self ~value
  )

(* [present] takes a stored request back *)
let cancel_destroy ~__context ~self =
  store_unless_destroying ~__context ~self `present

(* [disabled] keeps the row and refuses new bookings on it, and takes a stored
   request back: the host's evaluation never destroys the row. The GPU's host
   has nothing to do, so this is never forwarded, and the whole-card write
   scope does not refuse it: nothing is written to the card *)
let disable ~__context ~self =
  store_unless_destroying ~__context ~self `disabled

(* What a request to destroy the row did, under the global lock *)
type requested = Stored | Free

(* The request is stored, whatever the row's use. A partition that a VGPU
   uses keeps the request until no VGPU does, and a stored request refuses new
   bookings; the row is not marked here: the GPU's host marks it, under its
   hold, when it carries the request out. A row that is being destroyed is
   refused, as the cancel refuses it: the call that is under way may give its
   mark back, and the request would then be lost while the caller is told it
   was made. One step under the global lock, which bookings are written
   under *)
let request_destroying ~__context ~self =
  Helpers.with_global_lock (fun () ->
      assert_not_destroying ~__context ~self ;
      Db.GPU_partition.set_state_intent ~__context ~self ~value:`destroying ;
      match occupied ~__context ~self with Some _ -> Stored | None -> Free
  )

(* The request that the partition is, or is not, destroyed, on the
   coordinator. [present] and [disabled] are only written. [destroying] is
   stored, and while a VGPU uses the partition that is all; otherwise [forward]
   sends the request, not a destroy, to the GPU's host, which carries it out
   only if it is still asked, as its evaluation does. The global lock is
   released before [forward] runs. A refusal that leaves the card as it was
   keeps the request, which the host's evaluation carries out *)
let set_state_intent ~__context ~self ~value ~forward =
  match value with
  | `present ->
      cancel_destroy ~__context ~self
  | `disabled ->
      disable ~__context ~self
  | `destroying -> (
      assert_scope_allows_waiting ~__context ~self ;
      match request_destroying ~__context ~self with
      | Stored ->
          ()
      | Free ->
          forward_unless_gone ~__context ~self forward
    )

let refuse_undivided ~card =
  raise
    (request_refused ~card Create_reason.wrong_partition_mode
       "the GPU is not divided: create does not turn the partition mode on; \
        enable it first"
    )

let refuse_not_bound_to_nvidia ~card =
  raise
    (request_refused ~card Create_reason.wrong_partition_mode
       "the GPU is not bound to the nvidia driver"
    )

(* The GPU's stored intent does not make it divided: the message names the
   call that does *)
let assert_card_enabled ~__context ~card ~enabled =
  if not enabled then
    raise
      (request_refused ~card Create_reason.card_not_enabled
         (Printf.sprintf
            "the GPU's partition mode intent is not enabled: run \"xe \
             pgpu-param-set uuid=%s partition-mode-intent=enabled\""
            (Db.PGPU.get_uuid ~__context ~self:card)
         )
      )

let listed profile names = List.exists (String.equal profile) names

(* The profile must be one the GPU offers *)
let assert_profile_supported ~card ~profile ~supported =
  if not (listed profile supported) then
    raise
      (request_refused ~card Create_reason.profile_unsupported
         (Printf.sprintf "the GPU does not offer the profile %s" profile)
      )

(* The profile must have room left on the GPU *)
let assert_profile_fits ~card ~profile ~remaining =
  if not (listed profile remaining) then
    raise
      (request_refused ~card Create_reason.profile_unavailable
         (Printf.sprintf "no more partitions of the profile %s fit on the GPU"
            profile
         )
      )

(* The profile against the sets of names that a read of the GPU gave: it must
   be one the GPU offers, and have room left *)
let assert_profile_offered ~card ~profile ~supported ~remaining =
  assert_profile_supported ~card ~profile ~supported ;
  assert_profile_fits ~card ~profile ~remaining

(* A row that the read does not confirm, or that is being destroyed, is not a
   place that this call can reason about: the message names the calls that
   settle it *)
let assert_rows_settled ~__context ~card =
  let unsettled =
    Db.PGPU.get_partitions ~__context ~self:card
    |> List.filter (fun self ->
        match Db.GPU_partition.get_state ~__context ~self with
        | `pending | `destroying ->
            true
        | `present ->
            false
    )
  in
  match unsettled with
  | [] ->
      ()
  | rows ->
      let host = Db.PGPU.get_host ~__context ~self:card in
      let uuids =
        List.map (fun self -> Db.GPU_partition.get_uuid ~__context ~self) rows
      in
      raise
        (request_refused ~card Create_reason.partitions_not_on_card
           (Printf.sprintf
              "the partitions %s are not on the GPU or are being destroyed: \
               run \"xe pgpu-param-set uuid=%s partition-mode-intent=enabled\" \
               to make them, \"xe pgpu-scan host-uuid=%s\" to read the GPU \
               again, or \"xe gpu-partition-destroy uuid=<row>\" to remove one"
              (String.concat ", " uuids)
              (Db.PGPU.get_uuid ~__context ~self:card)
              (Db.Host.get_uuid ~__context ~self:host)
           )
        )

(* What a run that a new row asked for did, as its caller reads it *)
type run_end =
  | Made  (** the row's partition was made *)
  | Waiting of string  (** the run is owed: the reason *)
  | Declined of exn
      (** the card is as it was: the run's own refusal, which [create] raises
          after it removed the row *)
  | Unfinished of exn
      (** the card may have changed: the row stays, and [create] raises this *)

let overlaps (start, size) (other_start, other_size) =
  start < other_start + other_size && other_start < start + size

(* The partitions that a new place must not touch: those the read shows and
   the rows of the card, in any state *)
let taken_places ~__context ~card (reply : Gpu_partition_probe.reply) =
  let shown =
    match reply.probe with
    | Gpu_partition_probe.Partitions {gpu_instances; _} ->
        List.map
          (fun (gi : Geometry.gpu_instance) ->
            (gi.placement.start, gi.placement.size)
          )
          gpu_instances
    | None_carved _ | Unreadable _ | Not_applicable ->
        []
  in
  let rows =
    List.map
      (fun self ->
        ( Int64.to_int (Db.GPU_partition.get_placement_start ~__context ~self)
        , Int64.to_int (Db.GPU_partition.get_placement_size ~__context ~self)
        )
      )
      (Db.PGPU.get_partitions ~__context ~self:card)
  in
  shown @ rows

(* The place of the new partition: the lowest free start of the profile when
   none is asked for, or the asked start when it is one of the profile's *)
let assert_placement ~card ~taken ~requested
    (placements : Geometry.placement list) =
  let free (p : Geometry.placement) =
    not (List.exists (overlaps (p.start, p.size)) taken)
  in
  let by_start (a : Geometry.placement) (b : Geometry.placement) =
    Int.compare a.start b.start
  in
  match requested with
  | None -> (
    match List.sort by_start (List.filter free placements) with
    | p :: _ ->
        p
    | [] ->
        raise
          (request_refused ~card Create_reason.profile_unavailable
             "no place of the profile is free on the GPU"
          )
  )
  | Some start -> (
    match
      List.find_opt
        (fun (p : Geometry.placement) -> Int.equal p.start start)
        placements
    with
    | None ->
        let starts =
          List.sort Int.compare
            (List.map (fun (p : Geometry.placement) -> p.start) placements)
        in
        raise
          (request_refused ~card Create_reason.placement_not_valid
             (Printf.sprintf
                "%d is not a start of the profile; the starts are %s" start
                (String.concat ", " (List.map string_of_int starts))
             )
          )
    | Some p ->
        if free p then
          p
        else
          raise
            (request_refused ~card Create_reason.in_use_on_card
               (Printf.sprintf "the place at %d overlaps a partition of the GPU"
                  start
               )
            )
  )

let helper_unavailable ~host reason message =
  Api_errors.(
    Server_error
      (gpu_partition_helper_unavailable, [Ref.string_of host; reason; message])
  )

(* What a state of the GPU lets [create] do: only a divided GPU *)
let assert_divided ~card state =
  match state with
  | Ok
      ( Order.Vfs_disabled (Order.Divided _)
      | Order.Vfs_enabled (Order.Divided _) ) ->
      ()
  | Ok
      ( Order.Vfs_disabled (Order.Undivided _)
      | Order.Vfs_enabled (Order.Undivided _) ) ->
      refuse_undivided ~card
  | Ok (Order.Holding _) ->
      raise
        (request_refused ~card
           (Order.reason_of_refusal Order.Partitions_without_vfs)
           (Order.message_of_refusal Order.Partitions_without_vfs)
        )
  | Error refusal ->
      raise
        (request_refused ~card
           (Order.reason_of_refusal refusal)
           (Order.message_of_refusal refusal)
        )

let profile_id_of_catalogue (p : Geometry.profile) =
  if p.profile_id >= 0 then
    Int64.of_int p.profile_id
  else (
    warn "%s: the profile %s has the negative id %d: it is stored as -1"
      __FUNCTION__ p.name p.profile_id ;
    -1L
  )

(* The checks and the insert of [create], inside the hold, on one read of the
   GPU *)
let create_under_hold ~held ~__context ~card ~host ~profile ~requested ~read
    ~run ~resolves_enabled ~card_occupied =
  if
    not
      (List.mem_assoc card
         (Gpu_partition_helper.cards_bound_to_nvidia ~__context ~host)
      )
  then
    refuse_not_bound_to_nvidia ~card ;
  assert_card_enabled ~__context ~card
    ~enabled:(resolves_enabled ~__context ~pgpu:card) ;
  match read ~held ~__context ~card with
  | Error message ->
      raise (helper_unavailable ~host Gpu_partition_helper.card_not_read message)
  | Ok {Gpu_partition_helper.reply= {probe= Unreadable {reason; _}; _}; _} ->
      let reason = Gpu_partition_probe.string_of_reason reason in
      raise
        (helper_unavailable ~host reason
           ("the GPU could not be read: " ^ reason)
        )
  | Ok {Gpu_partition_helper.reply; state} -> (
      Gpu_partition_helper.record_reply ~__context ~self:card reply ;
      assert_divided ~card state ;
      assert_rows_settled ~__context ~card ;
      match
        ( Gpu_partition_helper.profile_sets reply
        , Gpu_partition_probe.(ask Catalogue reply)
        )
      with
      | Some (supported, remaining), Some catalogue -> (
          assert_profile_offered ~card ~profile ~supported ~remaining ;
          match
            List.find_opt
              (fun (p : Geometry.profile) -> String.equal p.name profile)
              catalogue
          with
          | None ->
              raise
                (helper_unavailable ~host Gpu_partition_helper.card_not_read
                   "the catalogue of the GPU does not hold the profile"
                )
          | Some entry ->
              let place =
                assert_placement ~card
                  ~taken:(taken_places ~__context ~card reply)
                  ~requested entry.placements
              in
              assert_write_in_scope ~__context ~card ~card_occupied ;
              let row = Ref.make () in
              Db.GPU_partition.create ~__context ~ref:row
                ~uuid:Uuidx.(to_string (make ()))
                ~pGPU:card ~profile ~vendor_slot_id:0L
                ~placement_start:(Int64.of_int place.start)
                ~placement_size:(Int64.of_int place.size) ~state:`pending
                ~state_intent:`present ~managed_by:`manual
                ~profile_id:(profile_id_of_catalogue entry) ;
              info "%s: GPU %s: row %s inserted for the profile %s at %d"
                __FUNCTION__ (Ref.string_of card) (Ref.string_of row) profile
                place.start ;
              let finished = run ~held ~__context ~host ~pgpu:card in
              ( match finished with
              | Made -> (
                (* the run says it is done, but a partition that the card
                     did not show to it, or that it made elsewhere, leaves the
                     row pending: that is not a finished create. The error is
                     the one that [Xapi_gpu_converge] answers for a kept row
                     that is still not on the card, which this module cannot
                     name. *)
                match Db.GPU_partition.get_state ~__context ~self:row with
                | `present ->
                    ()
                | `pending | `destroying ->
                    raise
                      Api_errors.(
                        Server_error
                          ( gpu_partition_operation_incomplete
                          , [
                              Ref.string_of card
                            ; "partitions_not_restored"
                            ; "the partition was not made: its row "
                              ^ Db.GPU_partition.get_uuid ~__context ~self:row
                              ^ " stays pending"
                            ]
                          )
                      )
              )
              | Waiting why ->
                  info "%s: row %s stays pending: %s" __FUNCTION__
                    (Ref.string_of row) why
              | Declined e ->
                  if Db.is_valid_ref __context row then
                    Db.GPU_partition.destroy ~__context ~self:row ;
                  raise e
              | Unfinished e ->
                  raise e
              ) ;
              row
        )
      | None, _ | _, None ->
          raise
            (helper_unavailable ~host Gpu_partition_helper.card_not_read
               "the GPU's profiles were not read"
            )
    )

let create ~__context ~pGPU:card ~profile ~placement_start ~read ~hold ~run
    ~resolves_enabled ~card_occupied =
  let host = Db.PGPU.get_host ~__context ~self:card in
  let requested =
    if Int64.compare placement_start 0L < 0 then
      None
    else
      Some (Int64.to_int placement_start)
  in
  (* the hold's callback gives no result: a hold that did not run leaves the
     busy refusal *)
  let outcome = ref (Error (pgpu_busy card)) in
  ( match
      hold (fun held ->
          outcome :=
            Ok
              (create_under_hold ~held ~__context ~card ~host ~profile
                 ~requested ~read ~run ~resolves_enabled ~card_occupied
              )
      )
    with
  | `Ran | `Busy ->
      ()
  ) ;
  match !outcome with Ok row -> row | Error e -> raise e

let clear_destroyed_refs ~__context =
  let clear self binding =
    let partition = get_binding ~__context ~self binding in
    if partition <> Ref.null && Option.is_none (locate ~__context partition)
    then (
      info
        "%s: VGPU %s: %s partition %s no longer exists; clearing the reference"
        __FUNCTION__ (Ref.string_of self)
        (string_of_binding binding)
        (Ref.string_of partition) ;
      set_binding ~__context ~self binding ~value:Ref.null
    )
  in
  Db.VGPU.get_all ~__context
  |> List.iter (fun self -> clear self Resident ; clear self Scheduled)

let apply_ref_action ~__context ~self binding action =
  let open Lifecycle in
  match action with
  | Untouched ->
      ()
  | Clear ->
      set_binding ~__context ~self binding ~value:Ref.null
  | Set value ->
      set_binding ~__context ~self binding ~value

(* The references an outcome sets, with the partition it sets them to. *)
let bindings_set (eff : _ Lifecycle.outcome) =
  let set binding = function
    | Lifecycle.Set partition ->
        [(binding, partition)]
    | Lifecycle.Clear | Lifecycle.Untouched ->
        []
  in
  set Resident eff.resident @ set Scheduled eff.scheduled

(* A VGPU is booked only on a partition that the card's last read showed: the
   row of a partition that is still to be made, or is being destroyed, names no
   GPU instance that the start could use *)
let assert_state_present ~__context ~card partition =
  match Db.GPU_partition.get_state ~__context ~self:partition with
  | `present ->
      ()
  | `pending | `destroying ->
      raise
        (request_refused ~card Create_reason.partition_not_present
           (Printf.sprintf
              "the partition %s is not on the GPU yet, or is being destroyed; \
               a VGPU is booked only on a partition that the GPU shows"
              (Db.GPU_partition.get_uuid ~__context ~self:partition)
           )
        )

(* Nor is a VGPU booked on a partition that is asked to be destroyed: the
   request is carried out once no VGPU uses the partition *)
let assert_intent_present ~__context ~card partition =
  match Db.GPU_partition.get_state_intent ~__context ~self:partition with
  | `present ->
      ()
  | `destroying ->
      raise
        (request_refused ~card Create_reason.destroy_requested
           (Printf.sprintf
              "the partition %s is to be destroyed; a VGPU is booked only on a \
               partition that is to stay: set its state intent to present to \
               take the request back"
              (Db.GPU_partition.get_uuid ~__context ~self:partition)
           )
        )
  | `disabled ->
      raise
        (request_refused ~card Create_reason.partition_disabled
           (Printf.sprintf
              "the partition %s is disabled; a VGPU is booked only on a \
               partition that is present: set its state intent to present to \
               book on it"
              (Db.GPU_partition.get_uuid ~__context ~self:partition)
           )
        )

let assert_partition_present ~__context ~card partition =
  assert_state_present ~__context ~card partition ;
  assert_intent_present ~__context ~card partition

(* A pick is admitted when the partition still exists and is on the card the
   VGPU holds at the card level for every reference the transition would set
   with it. A transition that sets nothing with the pick ignores it. *)
let admit ~__context ~self transition partition =
  let eff = Lifecycle.outcome_of transition ~chosen:(Some partition) in
  if bindings_set eff = [] then
    None
  else
    match locate ~__context partition with
    | None ->
        error "%s: VGPU %s %s: chosen partition %s no longer exists"
          __FUNCTION__ (Ref.string_of self)
          (Lifecycle.string_of_transition transition)
          (Ref.string_of partition) ;
        None
    | Some ({card; _} as location) -> (
        assert_partition_present ~__context ~card partition ;
        let off_card =
          List.filter
            (fun (binding, _) ->
              card_of_binding ~__context ~self binding <> card
            )
            (bindings_set eff)
        in
        match off_card with
        | [] ->
            Some location
        | (binding, _) :: _ ->
            error
              "%s: VGPU %s %s: chosen partition %s is on PGPU %s, but the \
               VGPU's %s PGPU is %s"
              __FUNCTION__ (Ref.string_of self)
              (Lifecycle.string_of_transition transition)
              (Ref.string_of partition) (Ref.string_of card)
              (string_of_binding binding)
              (Ref.string_of (card_of_binding ~__context ~self binding)) ;
            None
      )

let apply_nolock ~__context ~self ?(choose = choose_none) transition =
  let open Lifecycle in
  let chosen =
    Option.bind (choose ~__context ~self) (fun partition ->
        admit ~__context ~self transition partition
        |> Option.map (fun _ -> partition)
    )
  in
  let eff = outcome_of transition ~chosen in
  debug "%s: VGPU %s %s -> resident:%s scheduled:%s" __FUNCTION__
    (Ref.string_of self)
    (string_of_transition transition)
    (string_of_action eff.resident)
    (string_of_action eff.scheduled) ;
  apply_ref_action ~__context ~self Resident eff.resident ;
  apply_ref_action ~__context ~self Scheduled eff.scheduled

let apply ~__context ~self ?choose transition =
  Helpers.with_global_lock (fun () ->
      apply_nolock ~__context ~self ?choose transition
  )

(* An aborted start, resume or migrate gives the partition back. A partition
   that was asked to be destroyed is free now: the card's own host finishes it
   at its next evaluation, so a failed start on another host's card only says
   so *)
let abort_booking ~__context ~vgpu =
  let booked = Ref.to_option (get_binding ~__context ~self:vgpu Scheduled) in
  apply_nolock ~__context ~self:vgpu Lifecycle.Abort ;
  Option.iter
    (fun partition ->
      match
        (locate ~__context partition, read_before ~__context ~self:partition)
      with
      | Some {host; _}, Some {intent= `destroying; _}
        when host <> Helpers.get_localhost ~__context ->
          info
            "%s: partition %s is asked to be destroyed and is free now, but \
             its card is on host %s: that host finishes it at its next \
             evaluation; [xe pgpu-scan host-uuid=%s] does it now"
            __FUNCTION__ (Ref.string_of partition)
            (Db.Host.get_uuid ~__context ~self:host)
            (Db.Host.get_uuid ~__context ~self:host)
      | Some _, Some {intent= `present | `disabled | `destroying; _} ->
          ()
      | Some _, None ->
          ()
      | None, _ ->
          ()
    )
    booked

(* {2 The GPU-instance id at a start} *)

(* The argument that tells the vGPU daemon which GPU instance to use; the vGPU
   daemon refuses a start whose id is not the instance's own *)
let instance_id_key = "mig-gpu-instance-id"

let is_instance_id_argument arg =
  String.starts_with ~prefix:(instance_id_key ^ "=") arg
  || String.equal arg instance_id_key

(* The GPU instance's id as the vendor numbers it: the same for every manager
   of the row today, but each is named so that a new manager must be decided *)
let instance_id_of_row ~__context ~partition =
  match Db.GPU_partition.get_managed_by ~__context ~self:partition with
  | `manual | `xapi_managed | `delegated ->
      Db.GPU_partition.get_vendor_slot_id ~__context ~self:partition

(* The arguments that a start hands to xenopsd for a VGPU: its own [extra_args]
   and, when it is booked on a partition, that partition's GPU-instance id.
   The id is never stored in the VGPU: it follows the partition, which can be
   another one at the next start. An id that an administrator put in
   [extra_args] is refused at a start, because it would name an instance that
   the booking did not choose. A VGPU that is running (resident, nothing
   scheduled) is described again from its resident partition, and this never
   raises: the VM is already running, so a refusal would only break a refresh
   of its metadata *)
let start_extra_args ~__context vgpu =
  let scheduled = vgpu.Db_actions.vGPU_scheduled_to_be_resident_on_partition in
  let resident = vgpu.Db_actions.vGPU_resident_on_partition in
  let extra_args = vgpu.Db_actions.vGPU_extra_args in
  let is_null r = Ref.compare r Ref.null |> Int.equal 0 in
  if is_null scheduled && not (is_null resident) then
    if Db.is_valid_ref __context resident then
      let args =
        String.split_on_char ',' extra_args
        |> List.map String.trim
        |> List.filter (fun arg ->
            (not (String.equal arg "")) && not (is_instance_id_argument arg)
        )
      in
      let id = instance_id_of_row ~__context ~partition:resident in
      String.concat "," (args @ [Printf.sprintf "%s=%Ld" instance_id_key id])
    else
      extra_args
  else if is_null scheduled then
    extra_args
  else
    let () =
      (* the state only: a VM that was booked before the request is asked to
         destroy the partition still starts, for the request waits for it *)
      assert_state_present ~__context
        ~card:(Db.GPU_partition.get_PGPU ~__context ~self:scheduled)
        scheduled
    in
    let args =
      String.split_on_char ',' extra_args
      |> List.map String.trim
      |> List.filter (fun arg -> not (String.equal arg ""))
    in
    match List.find_opt is_instance_id_argument args with
    | Some arg ->
        let value =
          match String.index_opt arg '=' with
          | Some i ->
              String.sub arg (i + 1) (String.length arg - i - 1)
          | None ->
              ""
        in
        warn
          "%s: the extra_args hold %s, which only the partition's booking may \
           set"
          __FUNCTION__ instance_id_key ;
        raise
          Api_errors.(
            Server_error
              ( value_not_supported
              , [
                  instance_id_key
                ; value
                ; "the GPU instance is chosen by the partition that the VGPU \
                   is booked on"
                ]
              )
          )
    | None ->
        let id = instance_id_of_row ~__context ~partition:scheduled in
        String.concat "," (args @ [Printf.sprintf "%s=%Ld" instance_id_key id])

(* The host's GPU partitioning evaluation is in Xapi_host, which depends on the
   modules that free partitions, so it registers its wake-up here when it
   loads. Until then, and in tests that do not set one, nothing is woken. *)
let evaluation_waker : (unit -> unit) Atomic.t = Atomic.make ignore

let set_evaluation_waker waker = Atomic.set evaluation_waker waker

(* Whether the card's stored request has not been applied yet. Read from the
   database only *)
let card_owed ~__context pgpu =
  Int64.compare
    (Db.PGPU.get_partition_requested ~__context ~self:pgpu)
    (Db.PGPU.get_partition_applied ~__context ~self:pgpu)
  > 0

(* The rows of the host's cards that are asked to be destroyed, with their
   cards *)
let rows_asked_to_destroy ~__context ~host =
  Db.Host.get_PGPUs ~__context ~self:host
  |> List.concat_map (fun card ->
      Db.PGPU.get_partitions ~__context ~self:card
      |> List.filter_map (fun self ->
          match Db.GPU_partition.get_state_intent ~__context ~self with
          | `destroying ->
              Some (self, card)
          | `present | `disabled ->
              None
      )
  )

(* Whether a partition of the host's cards is asked to be destroyed. Read from
   the database only *)
let destroy_owed ~__context ~host =
  match rows_asked_to_destroy ~__context ~host with
  | [] ->
      false
  | _ :: _ ->
      true

(* Under the host's hold, the destroy of every row that is asked to be
   destroyed and that no VM keeps. The rows that wait for a VM are woken by the
   VM's release. A destroy that the card or the helper refuses is logged and
   asked again; it keeps the row [destroying] or asked, as a destroy that was
   cut short does, and a refusal that leaves the card as it was gives the mark
   back. Any other failure of a row, such as a failed call for the mark, is
   logged and asked again too, and gives nothing back: the outcome is not
   known, so the row keeps its mark and the next pass takes it again. The other
   rows still run *)
let finish_owed_destroys ~held ~__context ~host ~read ~write ~card_occupied
    ~mark =
  let refused =
    rows_asked_to_destroy ~__context ~host
    |> List.filter_map (fun (self, card) ->
        match
          destroy_when_taken ~held ~__context ~self ~card ~host ~read ~write
            ~card_occupied ~take:(fun () ->
              take_for_destroy ~__context ~card ~card_occupied ~mark self
          )
        with
        | () ->
            None
        | exception e ->
            warn
              "%s: the destroy of partition %s failed with %s: it is asked \
               again"
              __FUNCTION__ (Ref.string_of self) (Printexc.to_string e) ;
            Some self
    )
  in
  match refused with [] -> `Settled | _ :: _ -> `Retry

(* Runs the registered wake-up when [wanted] says so of the local host. A
   failure to read or to wake is logged and never raised *)
let wake_evaluation_when ~__context wanted =
  try
    let host = Helpers.get_localhost ~__context in
    if wanted ~host then (Atomic.get evaluation_waker) ()
  with e ->
    warn "Waking the GPU partitioning evaluation failed: %s"
      (Printexc.to_string e)

let host_is_leaving ~__context ~host =
  match Db.Host.get_gpu_partitioning_status ~__context ~self:host with
  | `leaving ->
      true
  | `inactive | `entering | `active | `not_reported ->
      false

let wake_evaluation_if_leaving ~__context =
  wake_evaluation_when ~__context (host_is_leaving ~__context)

let wake_evaluation_if_waiting ~__context =
  wake_evaluation_when ~__context (fun ~host ->
      host_is_leaving ~__context ~host
      || List.exists (card_owed ~__context)
           (Db.Host.get_PGPUs ~__context ~self:host)
      || destroy_owed ~__context ~host
  )
