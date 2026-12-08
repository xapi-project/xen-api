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

let holds_partition ~__context ~self =
  get_binding ~__context ~self Scheduled <> Ref.null
  || get_binding ~__context ~self Resident <> Ref.null

(* The card-level reference a partition reference has to agree with. *)
let card_of_binding ~__context ~self = function
  | Resident ->
      Db.VGPU.get_resident_on ~__context ~self
  | Scheduled ->
      Db.VGPU.get_scheduled_to_be_resident_on ~__context ~self

type location = {
    card: API.ref_PGPU
  ; host: API.ref_host
  ; generation: int64  (** the card's partition_layout_generation *)
}

(* Where a partition is. [None] once the partition or its card has been
   destroyed: either can go between two reads, so this does not test validity
   first and then read. *)
let locate ~__context partition =
  try
    let card = Db.GPU_partition.get_PGPU ~__context ~self:partition in
    let host = Db.PGPU.get_host ~__context ~self:card in
    let generation =
      Db.PGPU.get_partition_layout_generation ~__context ~self:card
    in
    Some {card; host; generation}
  with Db_exn.DBCache_NotFound _ -> None

type resolution =
  | Unbound
  | Live of API.ref_GPU_partition
  | Stale_generation
  | Wrong_host
  | Destroyed

let string_of_resolution = function
  | Unbound ->
      "Unbound"
  | Live partition ->
      Printf.sprintf "Live %s" (Ref.string_of partition)
  | Stale_generation ->
      "Stale_generation"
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
    | Some {generation; _}
      when generation
           <> Db.VGPU.get_partition_layout_generation ~__context ~self ->
        Stale_generation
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

(* A suspended VM runs nowhere: the resident partition of its vGPU is the
   one it kept, to resume on. A VGPU of no VM, or of one gone, kept nothing *)
let kept_partition ~__context ~self =
  match Ref.to_option (get_binding ~__context ~self Resident) with
  | None ->
      None
  | Some partition -> (
      let vm = Db.VGPU.get_VM ~__context ~self in
      match Db.VM.get_power_state ~__context ~self:vm with
      | `Suspended ->
          Some partition
      | `Halted | `Paused | `Running ->
          None
      | exception Db_exn.DBCache_NotFound _ ->
          None
    )

(* The partition a VM resumed on [host] returns to. A partition kept on
   another host, or gone, ties the VM to no host: it is booked anew where it
   resumes *)
let kept_partition_on ~__context ~self ~host =
  Option.bind (kept_partition ~__context ~self) (fun partition ->
      match locate ~__context partition with
      | Some {host= kept_host; _} when Ref.compare kept_host host = 0 ->
          Some partition
      | Some _ | None ->
          None
  )

let kept_host ~__context ~vm =
  Db.VM.get_VGPUs ~__context ~self:vm
  |> List.find_map (fun self ->
      Option.bind (kept_partition ~__context ~self) (fun partition ->
          Option.map (fun {host; _} -> host) (locate ~__context partition)
      )
  )

let resident_partitions ~__context ~vm =
  Db.VM.get_VGPUs ~__context ~self:vm
  |> List.filter_map (fun self ->
      Ref.to_option (get_binding ~__context ~self Resident)
      |> Option.map (fun partition -> (self, partition))
  )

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

let refuse_in_use args = refuse Api_errors.gpu_partition_in_use_by_vm args

(* The check and the mark are one step under the global lock, which
   bookings are written under, so that no VGPU books the partition between
   them. A row that is [destroying] already is marked again: a call that
   retries. Gives the state the row had *)
let mark_destroying ~__context ~self =
  Helpers.with_global_lock (fun () ->
      Option.iter refuse_in_use (occupied ~__context ~self) ;
      let prior = Db.GPU_partition.get_state ~__context ~self in
      Db.GPU_partition.set_state ~__context ~self ~value:`destroying ;
      prior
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
        ]

(* Marks the row, then runs [forward], which sends the destroy to the GPU's
   host. A refusal that leaves the card as it was gives the mark back, but only
   when this call turned [present] into [destroying]: a call that found the row
   [destroying] leaves it so, for it is that of a destroy that ran before, or
   that runs now *)
let destroy_marked ~__context ~self forward =
  let prior = mark_destroying ~__context ~self in
  try forward ()
  with
  | Api_errors.Server_error (code, args) as e
  when left_card_unchanged code args
  ->
    ( match prior with
    | `present ->
        (* a concurrent call may have deleted the row since the mark *)
        if Db.is_valid_ref __context self then
          Db.GPU_partition.set_state ~__context ~self ~value:`present
    | `pending | `destroying ->
        ()
    ) ;
    raise e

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
  match seen with
  | Off_card probe -> (
    try
      Xapi_gpu_partition_reconcile.apply_manual
        ~new_rows:(Gpu_partition_helper.new_rows_for ~__context ~self:card)
        ~__context ~self:card probe
    with e ->
      log_backtrace e ;
      warn "%s: recording the GPU's partitions failed: %s" __FUNCTION__
        (Printexc.to_string e)
  )
  | Not_read _ ->
      info "%s: GPU %s was not read after the destroy, so not recorded"
        __FUNCTION__ (Ref.string_of card)
  | On_card _ ->
      warn
        "%s: GPU %s still shows the partition after the helper reported its \
         removal"
        __FUNCTION__ (Ref.string_of card)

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

(* The removal's steps, or the observation's own refusal. When the observation
   allows the removal, the write scope is the whole card and a VM runs on the
   card, this raises GPU_PARTITION_REQUEST_REFUSED: that scope refuses for the
   VMs that use other partitions too. The check runs under the host's GPU
   partitioning lock, which a VM start does not take: a VM that starts during
   the write is not refused *)
let removal_in_scope ~__context ~card ~card_occupied instance state =
  match removal instance state with
  | Error _ as observed ->
      observed
  | Ok _ as steps -> (
    match !Xapi_globs.gpu_partitioning_write_scope with
    | Xapi_globs.Whole_card when card_occupied ~__context ~card ->
        refuse Api_errors.gpu_partition_request_refused
          [Ref.string_of card; vgpu_resident_reason; vgpu_resident_message]
    | Xapi_globs.Whole_card | Xapi_globs.Targeted ->
        steps
  )

(* Under the hold, with the card observed: a partition that the card does not
   show goes if no VM uses it, and a partition that was withheld from being
   recorded is recorded from the same read. One that the card shows is removed
   by the helper, if the observation allows it, and the row goes on its report.
   What the helper did decides the row: nothing changed, and the call is
   refused as such, for the coordinator to give the mark back; the card changed
   in part, or may have, and the call is refused so that the row stays
   [destroying] and a call again finishes the work *)
let destroy_under_hold ~held ~__context ~self ~card ~host ~read ~write
    ~card_occupied =
  let row = (self, Db.GPU_partition.get_record_internal ~__context ~self) in
  let seen () = seen_of row (read ~held ~__context ~card) in
  let unavailable reason message =
    refuse Api_errors.gpu_partition_helper_unavailable
      [Ref.string_of host; reason; message]
  in
  let unused () = Option.iter refuse_in_use (occupied ~__context ~self) in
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
      unused () ;
      delete_and_record ~__context ~self ~card probe
  | On_card (instance, state) -> (
      unused () ;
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
            record_after_destroy ~__context ~card (seen ())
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

let destroy ~__context ~self ~read ~write ~hold ~card_occupied =
  Xapi_partition_mode_intent.assert_gpu_partitioning_can_be_enabled ~__context ;
  match locate ~__context self with
  | None ->
      Db.GPU_partition.destroy ~__context ~self
  | Some {card; host; _} -> (
      assert_partitioning_active ~__context ~host ;
      match
        hold (fun held ->
            destroy_under_hold ~held ~__context ~self ~card ~host ~read ~write
              ~card_occupied
        )
      with
      | `Ran ->
          ()
      | `Busy ->
          refuse Api_errors.other_operation_in_progress
            [
              "host"
            ; Ref.string_of host
            ; apply_operation_type
            ; Ref.string_of Ref.null
            ]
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
end

let request_refused ~card reason message =
  Api_errors.(
    Server_error
      (gpu_partition_request_refused, [Ref.string_of card; reason; message])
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
    ~run ~resolves_enabled =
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
              let row = Ref.make () in
              Db.GPU_partition.create ~__context ~ref:row
                ~uuid:Uuidx.(to_string (make ()))
                ~pGPU:card ~profile ~vendor_slot_id:0L
                ~placement_start:(Int64.of_int place.start)
                ~placement_size:(Int64.of_int place.size) ~state:`pending
                ~managed_by:`manual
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
    ~resolves_enabled =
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
                 ~requested ~read ~run ~resolves_enabled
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
let assert_partition_present ~__context ~card partition =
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

(* A pick is admitted when the partition still exists and is on the card the
   VGPU holds at the card level for every reference the transition would set
   with it. Returns the partition's location so its generation can be
   recorded. A transition that sets nothing with the pick ignores it. *)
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
        (* A new booking needs a partition the GPU shows. A confirmation
           records where the VM already runs: its partition was checked when
           it was booked, and refusing to record it would leave the card-level
           reference written and the partition one not *)
        if List.mem_assoc Scheduled (bindings_set eff) then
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

(* Returns whether the chooser's pick was admitted, which is the only way a
   caller can tell a written pick from one that was dropped: reading the
   reference back cannot, as it may already have held the same value. *)
let apply_admitted_nolock ~__context ~self ?(choose = choose_none) transition =
  let open Lifecycle in
  let chosen =
    Option.bind (choose ~__context ~self) (fun partition ->
        admit ~__context ~self transition partition
        |> Option.map (fun location -> (partition, location))
    )
  in
  let eff = outcome_of transition ~chosen:(Option.map fst chosen) in
  debug "%s: VGPU %s %s -> resident:%s scheduled:%s" __FUNCTION__
    (Ref.string_of self)
    (string_of_transition transition)
    (string_of_action eff.resident)
    (string_of_action eff.scheduled) ;
  (* Read before writing: whether this is a new binding depends on what the
     VGPU held before the transition. *)
  let held =
    [
      get_binding ~__context ~self Resident
    ; get_binding ~__context ~self Scheduled
    ]
  in
  apply_ref_action ~__context ~self Resident eff.resident ;
  apply_ref_action ~__context ~self Scheduled eff.scheduled ;
  ( match chosen with
  | Some (partition, {generation; _})
    when bindings_set eff <> [] && not (List.mem partition held) ->
      Db.VGPU.set_partition_layout_generation ~__context ~self ~value:generation
  | Some _ | None ->
      ()
  ) ;
  Option.is_some chosen

let apply_nolock ~__context ~self ?choose transition =
  ignore (apply_admitted_nolock ~__context ~self ?choose transition : bool)

let apply ~__context ~self ?choose transition =
  Helpers.with_global_lock (fun () ->
      apply_nolock ~__context ~self ?choose transition
  )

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

let split_args extra_args =
  String.split_on_char ',' extra_args
  |> List.map String.trim
  |> List.filter (fun arg -> not (String.equal arg ""))

let with_instance_id instance_id extra_args =
  let args =
    split_args extra_args
    |> List.filter (fun arg -> not (is_instance_id_argument arg))
  in
  match instance_id with
  | None ->
      String.concat "," args
  | Some id ->
      String.concat "," (args @ [Printf.sprintf "%s=%Ld" instance_id_key id])

let without_instance_id extra_args = with_instance_id None extra_args

(* The partition whose GPU-instance id is pinned, and whether it is booked:
   the one the VGPU is booked on for a start or a move, else the one it runs
   on. Only a booking is checked: the start must not pin an instance the GPU
   does not show, while a running VM's config is refreshed after every event
   on the VM and must not fail *)
let pinned_partition ~__context ~scheduled ~resident =
  let is_null r = Ref.compare r Ref.null |> Int.equal 0 in
  if not (is_null scheduled) then (
    assert_partition_present ~__context
      ~card:(Db.GPU_partition.get_PGPU ~__context ~self:scheduled)
      scheduled ;
    Some (`Booked scheduled)
  ) else if (not (is_null resident)) && Db.is_valid_ref __context resident then
    Some (`Running resident)
  else
    None

let value_of_argument arg =
  match String.index_opt arg '=' with
  | Some i ->
      String.sub arg (i + 1) (String.length arg - i - 1)
  | None ->
      ""

(* The arguments that xenopsd is given for a VGPU: its own [extra_args] and,
   when it is booked on or runs on a partition, that partition's GPU-instance
   id. The id is never stored in the VGPU: it follows the partition, which can
   be another one at the next start. An id that an administrator put in
   [extra_args] would name an instance that the booking did not choose: a
   booking refuses it, and a running VM's refresh, which must not fail,
   replaces it with the instance the VGPU runs on *)
let start_extra_args ~__context ~scheduled ~resident ~extra_args =
  match pinned_partition ~__context ~scheduled ~resident with
  | None ->
      extra_args
  | Some pinned -> (
      let args = split_args extra_args in
      let pin partition args =
        let id = instance_id_of_row ~__context ~partition in
        String.concat "," (args @ [Printf.sprintf "%s=%Ld" instance_id_key id])
      in
      match (List.find_opt is_instance_id_argument args, pinned) with
      | None, (`Booked partition | `Running partition) ->
          pin partition args
      | Some arg, `Running partition ->
          warn
            "%s: the extra_args hold %s=%s, which only the partition's booking \
             may set; the instance the VGPU runs on is kept"
            __FUNCTION__ instance_id_key (value_of_argument arg) ;
          pin partition
            (List.filter (fun arg -> not (is_instance_id_argument arg)) args)
      | Some arg, `Booked _ ->
          warn
            "%s: the extra_args hold %s, which only the partition's booking \
             may set"
            __FUNCTION__ instance_id_key ;
          raise
            Api_errors.(
              Server_error
                ( value_not_supported
                , [
                    instance_id_key
                  ; value_of_argument arg
                  ; "the GPU instance is chosen by the partition that the VGPU \
                     is booked on"
                  ]
                )
            )
    )

let start_extra_args_of_record ~__context (vgpu : Db_actions.vGPU_t) =
  start_extra_args ~__context
    ~scheduled:vgpu.Db_actions.vGPU_scheduled_to_be_resident_on_partition
    ~resident:vgpu.Db_actions.vGPU_resident_on_partition
    ~extra_args:vgpu.Db_actions.vGPU_extra_args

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
  )

let choose_reserved : chooser =
 fun ~__context ~self ->
  let partition = get_binding ~__context ~self Scheduled in
  if partition = Ref.null then
    None
  else
    Some partition

(* -- moving a booking to another host --------------------------------------

   A migration is not a transition of its own. The outcome table describes
   writes on one VGPU's two references, and a move spans two hosts, so it is
   composed from transitions that exist: Reserve on the destination, then
   Confirm when the VM lands there. In between the VGPU holds both - the
   source as resident, the destination as scheduled - so neither card can give
   its partition away. Confirm moves the resident reference to the destination,
   which is what releases the source: occupancy is read from the references,
   and nothing refers to the source any more. An abandoned move runs Abort,
   which clears the reservation and leaves the source held. *)

type placement = Unplaced | Placed_by of chooser

type reservation =
  | Not_placed
  | No_partition_needed
  | Reserved of API.ref_GPU_partition
  | No_free_partition

let string_of_reservation = function
  | Not_placed ->
      "Not_placed"
  | No_partition_needed ->
      "No_partition_needed"
  | Reserved partition ->
      Printf.sprintf "Reserved %s" (Ref.string_of partition)
  | No_free_partition ->
      "No_free_partition"

(* A VGPU runs on a partition when its type takes a share of one. A type
   whose manifest gave no size - time-sliced, pass-through - does not, and
   neither does a VGPU whose type cannot be read. *)
let needs_partition ~__context ~self =
  try
    let vgpu_type = Db.VGPU.get_type ~__context ~self in
    Db.VGPU_type.get_partition_slices ~__context ~self:vgpu_type > 0L
  with Db_exn.DBCache_NotFound _ -> false

(* A pick is booked only on a partition that is still a present row serving
   the VGPU's type: both name the same known GPU-instance profile, so the
   GPU-instance id a start pins never names an instance of another profile.
   Anything else is logged and is no placement, never an exception *)
let bookable ~__context ~self partition =
  let refuse why =
    warn "%s: VGPU %s: partition %s is not booked: %s" __FUNCTION__
      (Ref.string_of self) (Ref.string_of partition) why ;
    false
  in
  match Db.GPU_partition.get_record_internal ~__context ~self:partition with
  | exception Db_exn.DBCache_NotFound _ ->
      refuse "it no longer exists"
  | {gPU_partition_state= `pending | `destroying; _} ->
      refuse "the GPU does not show it, or it is being destroyed"
  | {gPU_partition_state= `present; _} as row ->
      let type_profile_id =
        Db.VGPU_type.get_partition_profile_id ~__context
          ~self:(Db.VGPU.get_type ~__context ~self)
      in
      Xapi_gpu_partition_occupancy.serves ~type_profile_id row
      || refuse
           (Printf.sprintf
              "its profile id %Ld does not serve the type's profile id %Ld"
              row.gPU_partition_profile_id type_profile_id
           )

let reserve_nolock ~__context ~self placement =
  match placement with
  | Unplaced ->
      apply_nolock ~__context ~self Lifecycle.Reserve ;
      Not_placed
  | Placed_by _ when not (needs_partition ~__context ~self) ->
      apply_nolock ~__context ~self Lifecycle.Reserve ;
      No_partition_needed
  | Placed_by choose -> (
    match choose ~__context ~self with
    | None ->
        No_free_partition
    | Some partition when not (bookable ~__context ~self partition) ->
        No_free_partition
    | Some partition ->
        let choose ~__context:_ ~self:_ = Some partition in
        (* The pick is dropped when it is not on the card reserved at the card
           level; a placement that cannot be written is no placement. *)
        if apply_admitted_nolock ~__context ~self ~choose Lifecycle.Reserve then
          Reserved partition
        else
          No_free_partition
  )

(* The caller read [pgpu] as the VGPU's scheduled PGPU before it called. A
   start that failed meanwhile has cleared that reservation, and a confirm
   arriving after the clearing must not record a halted VM as running on the
   card, nor on a partition *)
let confirm_nolock ~__context ~self ~pgpu =
  let scheduled = Db.VGPU.get_scheduled_to_be_resident_on ~__context ~self in
  if pgpu <> Ref.null && scheduled = pgpu then (
    Db.VGPU.set_resident_on ~__context ~self ~value:pgpu ;
    Db.VGPU.set_scheduled_to_be_resident_on ~__context ~self ~value:Ref.null ;
    apply_nolock ~__context ~self ~choose:choose_reserved Lifecycle.Confirm
  ) else
    info
      "%s: VGPU %s is scheduled to PGPU %s, not %s: its reservation was \
       cleared or moved, so nothing is confirmed"
      __FUNCTION__ (Ref.string_of self) (Ref.string_of scheduled)
      (Ref.string_of pgpu)

(* -- a move that fails after the domain has moved --------------------------

   Once the domain runs on the destination, the booking must end there. The
   master's cleanup runs Abort on every outcome, and the destination's Confirm
   arrives from its own event thread, so the two can run in either order; if
   Abort runs first, Confirm finds nothing to promote. The source knows the
   domain moved, so before it reports the failure it confirms the reservation
   through the master. That call completes before the master's cleanup can
   start, and Confirm run twice is harmless: the second finds nothing
   scheduled.

   A vGPU reserved on a card with no partition is settled the same way.
   Confirm writes only while the vGPU is still scheduled to the card, so the
   destination's own Confirm, if it read the reservation before the master's
   cleanup cleared it, writes nothing, and the vGPU would stay recorded on
   the source card while it runs on the destination. *)

type settle =
  __context:Context.t -> self:API.ref_VGPU -> pgpu:API.ref_PGPU -> unit

let settle_through_master : settle =
 fun ~__context ~self ~pgpu ->
  Helpers.call_api_functions ~__context (fun rpc session_id ->
      Client.Client.VGPU.atomic_set_resident_on ~rpc ~session_id ~self
        ~value:pgpu
  )

let settle_moved_bookings ~settle ~__context ~vm =
  Db.VM.get_VGPUs ~__context ~self:vm
  |> List.iter (fun self ->
      let partition = get_binding ~__context ~self Scheduled in
      let pgpu = Db.VGPU.get_scheduled_to_be_resident_on ~__context ~self in
      if pgpu <> Ref.null then (
        info
          "%s: VM %s moved before its migration failed: confirming VGPU %s on \
           PGPU %s%s"
          __FUNCTION__ (Ref.string_of vm) (Ref.string_of self)
          (Ref.string_of pgpu)
          ( if partition = Ref.null then
              ", with no partition"
            else
              ", partition " ^ Ref.string_of partition
          ) ;
        try settle ~__context ~self ~pgpu
        with e ->
          warn "%s: VGPU %s of VM %s not confirmed on PGPU %s: %s" __FUNCTION__
            (Ref.string_of self) (Ref.string_of vm) (Ref.string_of pgpu)
            (Printexc.to_string e)
      )
  )

let with_booking_settled_if_moved ?(settle = settle_through_master) ~__context
    ~vm f =
  let moved = ref false in
  try f ~mark_moved:(fun () -> moved := true)
  with e ->
    Backtrace.is_important e ;
    ( if !moved then
        try settle_moved_bookings ~settle ~__context ~vm
        with e' ->
          (* Never let the settle hide why the migration failed. *)
          warn "%s: bookings of VM %s not settled: %s" __FUNCTION__
            (Ref.string_of vm) (Printexc.to_string e')
    ) ;
    raise e

(* A suspended VM moved to [host] without being started there gives up the
   partitions it kept elsewhere: it is booked anew where it resumes *)
let release_kept_unless_on ~__context ~vm ~host =
  let released =
    Helpers.with_global_lock (fun () ->
        Db.VM.get_VGPUs ~__context ~self:vm
        |> List.filter (fun self ->
            match
              ( kept_partition ~__context ~self
              , kept_partition_on ~__context ~self ~host
              )
            with
            | Some partition, None ->
                info
                  "VM %s moved to host %s: VGPU %s gives up the partition %s \
                   it kept"
                  (Ref.string_of vm) (Ref.string_of host) (Ref.string_of self)
                  (Ref.string_of partition) ;
                apply_nolock ~__context ~self Lifecycle.Release_halted ;
                true
            | Some _, Some _ | None, _ ->
                false
        )
    )
  in
  if released <> [] then wake_evaluation_if_waiting ~__context
