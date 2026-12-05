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

module D = Debug.Make (struct let name = __MODULE__ end)

module Order = Gpu.Gpu_partition_order
module Probe = Gpu_partition_probe
module Reconcile = Xapi_gpu_partition_reconcile

(* The kept rows whose partitions the division makes again *)
type restore = Reconcile.kept list

(* Whether the GPU's stored request makes it divided, which is what a call that
   needs a divided GPU asks before it writes anything *)
let resolves_enabled ~__context ~pgpu =
  match
    Xapi_partition_mode_intent.resolve
      ~has_rows:(fun () ->
        Xapi_partition_mode_intent.holds_rows ~__context ~pgpu
      )
      ~group:(fun () ->
        Xapi_partition_mode_intent.group_request ~__context ~self:pgpu
      )
      (Db.PGPU.get_partition_mode_intent ~__context ~self:pgpu)
  with
  | `enabled ->
      true
  | `disabled | `adopted | `not_checked | `delegated ->
      false

(* Why a step must not run now. No step is run without the value that the
   gate makes for the GPU *)
module Gate : sig
  type t

  type closed =
    | Not_wanted of string
    | Host_not_active of API.host_gpu_partitioning_status
    | Not_bound_to_nvidia

  val make :
       wanted:(unit, string) result
    -> status:API.host_gpu_partitioning_status
    -> bound_to_nvidia:bool
    -> (t, closed) result

  val describe : closed -> string
end = struct
  type t = Open

  type closed =
    | Not_wanted of string
    | Host_not_active of API.host_gpu_partitioning_status
    | Not_bound_to_nvidia

  let make ~wanted ~status ~bound_to_nvidia =
    match (wanted, status, bound_to_nvidia) with
    | Error reason, _, _ ->
        Error (Not_wanted reason)
    | Ok (), (`inactive | `entering | `leaving | `not_reported), _ ->
        Error (Host_not_active status)
    | Ok (), `active, false ->
        Error Not_bound_to_nvidia
    | Ok (), `active, true ->
        Ok Open

  let describe = function
    | Not_wanted reason ->
        "GPU partitioning is not wanted on this host: " ^ reason
    | Host_not_active status ->
        "the host's GPU partitioning is "
        ^ API.host_gpu_partitioning_status_to_string status
    | Not_bound_to_nvidia ->
        "the GPU is not bound to the nvidia driver"
end

(* The steps that the card's division needs: enabling the VFs first, which
   destroys what the card shows as partitions, so only for a card that shows
   none; then, with the VFs up, the division and the restore of the kept rows.
   A divided card with its VFs down gets the VFs and the rows in one plan *)
type decision =
  | Nothing
  | Enable_vfs of (restore, unit) Order.ordered
  | Turn_on of (restore, unit) Order.ordered
  | Defer
  | Skip of skip

and skip =
  | Mode_waiting  (** the mode is already set to turn on at the next reset *)
  | Refused_by_order of Order.refusal

(* A card that a VM uses is not divided now, nor are its kept rows restored
   under the whole-card scope *)
let unless_occupied ~occupied make ~restore plan =
  if occupied () then
    Defer
  else
    Turn_on (Order.steps (make restore plan))

(* A divided card needs a step only when the read shows a kept row missing, and
   then only with its VFs up: a create needs them, and enabling them later
   would destroy what it made *)
let restore_missing ~write_scope ~occupied ~restore plan =
  match restore with
  | [] ->
      Nothing
  | _ :: _ -> (
    (* the restore makes a partition at the place of a kept row, as a create
         does: under [Targeted] it runs beside the VMs of the GPU, under
         [Whole_card] it waits for the last of them *)
    match write_scope with
    | Xapi_globs.Targeted ->
        Turn_on (Order.steps (Order.restore restore plan))
    | Xapi_globs.Whole_card ->
        unless_occupied ~occupied Order.restore ~restore plan
  )

(* A divided card with its VFs down shows no partition, so enabling the VFs
   destroys nothing; the kept rows are made after them, never before *)
let enable_vfs_then_restore ~occupied ~restore plan =
  match restore with
  | [] ->
      Nothing
  | _ :: _ ->
      if occupied () then
        Defer
      else
        Enable_vfs (Order.steps (Order.restore restore (Order.vf_enable plan)))

(* [mode] is the observed mode: only it tells which way a pending mode goes.
   [restore] is what the read shows as missing, so a divided card needs a
   step only when it is not empty *)
let decide ~write_scope ~occupied ~restore ~mode = function
  | Error Order.Mode_pending -> (
    match mode with
    | Some Gpu.Partition_mode.Enable_on_reboot ->
        Skip Mode_waiting
    | Some
        ( Gpu.Partition_mode.Not_supported
        | Disabled
        | Enabled
        | Disable_on_reboot )
    | None ->
        Skip (Refused_by_order Order.Mode_pending)
  )
  | Error refusal ->
      Skip (Refused_by_order refusal)
  | Ok (Order.Holding _) ->
      Skip (Refused_by_order Order.Partitions_without_vfs)
  | Ok (Order.Vfs_disabled (Order.Divided plan)) ->
      enable_vfs_then_restore ~occupied ~restore plan
  | Ok (Order.Vfs_enabled (Order.Divided plan)) ->
      restore_missing ~write_scope ~occupied ~restore plan
  | Ok (Order.Vfs_disabled (Order.Undivided plan)) ->
      Enable_vfs (Order.steps (Order.vf_enable plan))
  | Ok (Order.Vfs_enabled (Order.Undivided plan)) ->
      unless_occupied ~occupied Order.divide ~restore plan

(* Why the VFs were not enabled *)
type vf_failure =
  | Vf_busy
      (** the card's VF set-up, or the host's GPU lock, was not taken within
          its bound: nothing ran *)
  | Vf_misconfigured of string
      (** the card does not report how many VFs it has: nothing ran *)
  | Vf_failed of string  (** the enabling failed or ran out of time *)

(* Why the step did not turn the mode on *)
type stopped =
  | Declined of Probe.refusal  (** the step changed nothing *)
  | Declined_after_change of Probe.refusal
      (** the create ran after any mode step, so the card may have changed *)
  | Needs_reset of string  (** the mode changes at the card's next reset *)
  | Outcome_unknown of string  (** the card may have changed *)
  | Vfs_stopped of vf_failure

(* The pairs of profile id and placement start that the create command takes,
   or the refusal for a row that stores no profile id, the last such row, as
   the fold starts from the end: the id is not looked up by name, so that row
   cannot be made again *)
let instances_of restore =
  List.fold_right
    (fun {Reconcile.uuid; profile_id; start} pairs ->
      match (profile_id, pairs) with
      | Some id, Ok rest ->
          Ok ((id, start) :: rest)
      | None, Ok _ ->
          Error
            (Probe.Row_without_profile_id
               (Printf.sprintf
                  "the kept partition %s at start %d stores no profile id: \
                   clear it with: xe gpu-partition-destroy uuid=%s"
                  uuid start uuid
               )
            )
      | (Some _ | None), (Error _ as refused) ->
          refused
    )
    restore (Ok [])

(* Makes the kept partitions again, each at its stored placement *)
let create_kept ~create_instances = function
  | [] ->
      Ok ()
  | instances -> (
    match create_instances instances with
    | Probe.Create_done ->
        Ok ()
    | Probe.Create_refused refusal ->
        Error (Declined_after_change refusal)
    | Probe.Create_partly message | Probe.Create_unknown message ->
        Error (Outcome_unknown message)
  )

(* The create command is checked before the mode is turned on, when there is
   a row to make: a card that is turned on and then cannot be restored has
   changed *)
let check_create_offered ~create_offered = function
  | [] ->
      Ok ()
  | _ :: _ ->
      create_offered ()

(* The pairs to make, once the rows are all made from a stored profile id and
   the helper offers the create command: nothing has changed on the card, so a
   refusal is a plain [Declined] *)
let checked_instances ~create_offered restore =
  Result.bind (instances_of restore) (fun instances ->
      Result.map
        (fun () -> instances)
        (check_create_offered ~create_offered instances)
  )
  |> Result.map_error (fun refusal -> Declined refusal)

(* Makes the kept partitions again on a card that is divided already: there is
   no mode step *)
let exec_restore ~create_offered ~create_instances restore =
  Result.bind
    (checked_instances ~create_offered restore)
    (create_kept ~create_instances)

let exec ~gated:(_ : Gate.t) ~create_offered ~mode_on ~create_instances
    ~vf_enable = function
  | Order.Vf_enable ->
      Result.map_error (fun failure -> Vfs_stopped failure) (vf_enable ())
  | Order.Restore restore ->
      exec_restore ~create_offered ~create_instances restore
  | Order.Divide restore ->
      Result.bind (checked_instances ~create_offered restore) (fun instances ->
          match mode_on () with
          | Probe.Mode_set _ | Probe.Mode_already _ ->
              create_kept ~create_instances instances
          | Probe.Mode_refused refusal ->
              Error (Declined refusal)
          | Probe.Mode_pending message ->
              Error (Needs_reset message)
          | Probe.Mode_instances_present message | Probe.Mode_unknown message ->
              (* The probe gives the first as the answer to turning the mode
                 off, so for turning it on it is unexpected, and the re-read
                 decides *)
              Error (Outcome_unknown message)
      )
  | Order.Destroy () | Order.Undivide () ->
      raise
        (Api_errors.Server_error
           ( Api_errors.internal_error
           , ["a step that the enabled arm of the GPU converge does not build"]
           )
        )

type owed =
  | Occupied
  | Gate_closed of Gate.closed
  | Reset_needed of string
  | Reset_needed_off of string
      (** the mode is set to turn off at the GPU's next reset; the drain's read
          has recorded it, so the converge writes nothing *)
  | Driver_too_old of string
      (** the host's driver is below the floor, and the card is as it was,
          except for a VF or mode step that ran first *)
  | Host_behind
      (** the host's versions are behind the pool's newest: nothing was read and
          no step ran, and the host's start at the newest version requests every
          card again. It answers first, so that a host held back at its start
          and one that fell behind later are owed alike, and never reach the
          refusal of a helper call *)
  | Update_running
      (** a pool update is running and the request takes the card back to
          undivided: nothing was read and no step ran, and the card is tried
          again every minute until the update ends. It asks no retry of the
          count, so the attempt cap never holds it *)

type failure =
  | Not_read of string
  | Refused of Order.refusal
  | Step_declined of Probe.refusal
  | Incomplete of {message: string; read: bool}
      (** the GPU could not be read after the step when [read] is false *)
  | Step_unsure of string
      (** the step's outcome is not known and the GPU, read again, has its MIG
          mode on and misses no kept partition *)
  | Drain_unsettled of string
      (** the drain did not finish; the next scan or call that names the GPU runs
          it again *)
  | Drain_stuck of string  (** the drain stopped, and a person must act *)
  | Drain_partly of string
      (** a destroy did only part of its work; asking again retries it *)
  | Rows_not_restored of string
      (** the mode is on and kept rows are still not on the card; the string
          names them by uuid *)
  | Vfs_not_enabled of vf_failure

type answer = Done | Owed of owed | Failed of failure

let already_waiting = "the mode is already set to turn on"

(* Turns the GPU's MIG mode on when it is free: its VFs are enabled first when
   they are down, then the GPU is read again, divided, and the kept partitions
   that [restore] finds missing in the read are made again, which it computes
   after [record]. A GPU that is divided and misses none needs nothing. The
   effects are arguments, so that the caller chooses the locks they run under
   and tests stand in for the helper *)
let converge_card ~gate ~write_scope ~occupied ~restore ~observe ~create_offered
    ~mode_on ~create_instances ~vf_enable ~record =
  let observe = Xapi_gpu_drain.caught "the observation" Result.error observe in
  let mode_on () =
    Xapi_gpu_drain.caught "the mode command"
      (fun why -> Probe.Mode_unknown why)
      mode_on ()
  in
  let create_instances instances =
    Xapi_gpu_drain.caught "the create command"
      (fun why -> Probe.Create_unknown why)
      create_instances instances
  in
  let vf_enable () =
    Xapi_gpu_drain.caught "the VF enabling"
      (fun why -> Error (Vf_failed why))
      vf_enable ()
  in
  match gate () with
  | Error closed ->
      Owed (Gate_closed closed)
  | Ok gated -> (
      let seen () =
        Result.map
          (fun observation ->
            let reply = observation.Gpu_partition_helper.reply in
            record reply ;
            ( observation.Gpu_partition_helper.state
            , Gpu.Partition_mode.of_observations (Probe.axes reply.Probe.probe)
            , restore reply.Probe.probe
            )
          )
          (observe ())
      in
      let unread message why =
        Failed
          (Incomplete
             {
               message= message ^ "; the GPU could not be read again: " ^ why
             ; read= false
             }
          )
      in
      let after_unsure message =
        match seen () with
        | Error why ->
            unread message why
        | Ok (again, mode, still_missing) -> (
          match
            decide ~write_scope ~occupied ~restore:still_missing ~mode again
          with
          | Nothing ->
              Done
          | Skip Mode_waiting ->
              Owed (Reset_needed already_waiting)
          | Defer | Skip (Refused_by_order _) | Enable_vfs _ | Turn_on _ -> (
              let incomplete = Failed (Incomplete {message; read= true}) in
              match still_missing with
              | [] -> (
                match mode with
                | Some Gpu.Partition_mode.Enabled ->
                    Failed (Step_unsure message)
                | Some
                    ( Gpu.Partition_mode.Not_supported
                    | Disabled
                    | Disable_on_reboot
                    | Enable_on_reboot )
                | None ->
                    incomplete
              )
              | _ :: _ -> (
                match mode with
                | Some Gpu.Partition_mode.Enabled ->
                    Failed
                      (Rows_not_restored
                         (String.concat ", "
                            (List.map (fun k -> k.Reconcile.uuid) still_missing)
                         )
                      )
                | Some
                    ( Gpu.Partition_mode.Not_supported
                    | Disabled
                    | Disable_on_reboot
                    | Enable_on_reboot )
                | None ->
                    incomplete
              )
            )
        )
      in
      (* A refusal after the mode was turned on is answered after a read, which
         records the mode the card now has. A create that finds no VFs on the
         card is the race in which they went down after the decision: the
         failure that the VF step gives *)
      let declined refusal =
        match refusal with
        | Probe.Driver_too_old version ->
            Owed (Driver_too_old version)
        | Probe.No_vfs_on_card message ->
            Failed (Vfs_not_enabled (Vf_failed message))
        | Probe.No_write_verb
        | Probe.In_use _
        | Probe.Expect_mismatch _
        | Probe.Lock_refused _
        | Probe.Helper_refused _
        | Probe.Row_without_profile_id _ ->
            Failed (Step_declined refusal)
      in
      let declined_after_change refusal =
        match seen () with
        | Error why ->
            unread (Probe.refusal_message refusal) why
        | Ok _ ->
            declined refusal
      in
      let answer_of_stop = function
        | Declined refusal ->
            declined refusal
        | Declined_after_change refusal ->
            declined_after_change refusal
        | Needs_reset message ->
            Owed (Reset_needed message)
        | Outcome_unknown message ->
            after_unsure message
        | Vfs_stopped failure ->
            Failed (Vfs_not_enabled failure)
      in
      (* The answer to a stop of a plan that enables the VFs first: only the
         restore step declines, and the VF step before it changed the card *)
      let answer_after_vfs = function
        | Declined refusal ->
            declined_after_change refusal
        | ( Declined_after_change _
          | Needs_reset _
          | Outcome_unknown _
          | Vfs_stopped _ ) as stop ->
            answer_of_stop stop
      in
      let run ordered =
        Gpu_partition_helper.run_steps
          ~exec:
            (exec ~gated ~create_offered ~mode_on ~create_instances ~vf_enable)
          ordered
      in
      let turn_on ordered =
        match run ordered with
        | Ok () ->
            after_unsure "the step reported success"
        | Error (_, stop) ->
            answer_of_stop stop
      in
      (* The VFs are enabled once: a card that shows them down again after the
         step is a failure, not a reason to enable them again *)
      let rec from ~vfs_tried (state, mode, missing) =
        match decide ~write_scope ~occupied ~restore:missing ~mode state with
        | Nothing ->
            Done
        | Defer ->
            Owed Occupied
        | Skip Mode_waiting ->
            Owed (Reset_needed already_waiting)
        | Skip (Refused_by_order refusal) ->
            Failed (Refused refusal)
        | Enable_vfs ordered -> (
            if vfs_tried then
              Failed
                (Vfs_not_enabled
                   (Vf_failed "the VFs are not enabled after the step")
                )
            else
              match run ordered with
              | Error (_, stop) ->
                  answer_after_vfs stop
              | Ok () -> (
                match (ordered :> (restore, unit) Order.step list) with
                | [Order.Vf_enable] -> (
                  (* only what the card shows now is divided *)
                  match seen () with
                  | Error message ->
                      Failed (Not_read message)
                  | Ok next ->
                      from ~vfs_tried:true next
                )
                | [] | _ :: _ ->
                    (* the rows were made after the VFs, in the same plan *)
                    after_unsure "the step reported success"
              )
          )
        | Turn_on ordered ->
            turn_on ordered
      in
      match seen () with
      | Error message ->
          Failed (Not_read message)
      | Ok first ->
          from ~vfs_tried:false first
    )

(* What a drain's verdict is, as an answer of the converge *)
let answer_of_drain : Xapi_gpu_drain.verdict -> answer = function
  | Xapi_gpu_drain.Drained ->
      Done
  | Xapi_gpu_drain.Occupied ->
      Owed Occupied
  | Xapi_gpu_drain.Transient message ->
      Failed (Drain_unsettled message)
  | Xapi_gpu_drain.Stuck message ->
      Failed (Drain_stuck message)
  | Xapi_gpu_drain.Declined (Probe.Driver_too_old version) ->
      Owed (Driver_too_old version)
  | Xapi_gpu_drain.Declined refusal ->
      Failed (Step_declined refusal)
  | Xapi_gpu_drain.Partly_done message ->
      Failed (Drain_partly message)
  | Xapi_gpu_drain.Reset_pending message ->
      Owed (Reset_needed_off message)

(* Takes the GPU back to undivided when it is free: the drain does the work,
   and the gate decides whether it may run *)
let turn_off_card ~gate ~drain =
  match gate () with
  | Error closed ->
      Owed (Gate_closed closed)
  | Ok (_ : Gate.t) ->
      answer_of_drain (drain ())

let describe_owed = function
  | Occupied ->
      "a VM uses the GPU"
  | Gate_closed closed ->
      Gate.describe closed
  | Reset_needed message ->
      "the mode changes at the GPU's next reset: " ^ message
  | Reset_needed_off message ->
      "the mode turns off at the GPU's next reset: " ^ message
  | Driver_too_old version ->
      Printf.sprintf
        "the host driver%s is too old to change the GPU's mode: upgrade the \
         host driver to %s or later; a later xe pgpu-scan or the host's next \
         start applies it"
        ( if String.equal version "" then
            ""
          else
            " (" ^ version ^ ")"
        )
        Probe.driver_floor_text
  | Host_behind ->
      "this host is behind the pool's newest version; its GPUs converge at its \
       start at the newest version"
  | Update_running ->
      "a pool update is running; the GPU is taken back to undivided once it \
       ends"

(* The error that the setter's call answers, once the pair and the mode are
   written. [Xapi_gpu_partition.create] answers it as well, after a run for
   a row *)
let failure_error ~card:pgpu ~host failure =
  let error code args = Api_errors.Server_error (code, args) in
  let card = Ref.string_of pgpu in
  match failure with
  | Not_read message ->
      error Api_errors.gpu_partition_helper_unavailable
        [Ref.string_of host; Gpu_partition_helper.card_not_read; message]
  | Refused refusal ->
      error Api_errors.gpu_partition_request_refused
        [
          card; Order.reason_of_refusal refusal; Order.message_of_refusal refusal
        ]
  | Step_declined (Probe.No_write_verb as refusal) ->
      error Api_errors.gpu_partition_request_refused
        [
          card
        ; Probe.refusal_reason refusal
        ; "the GPU partition helper does not offer the command that this step \
           needs"
        ]
  | Step_declined refusal ->
      error Api_errors.gpu_partition_request_refused
        [card; Probe.refusal_reason refusal; Probe.refusal_message refusal]
  | Incomplete {message= _; read= true} ->
      error Api_errors.gpu_partition_operation_incomplete
        [
          card
        ; "mode_not_changed"
        ; "the GPU's MIG mode is still off after the step"
        ]
  | Step_unsure message ->
      error Api_errors.gpu_partition_operation_incomplete
        [
          card
        ; "step_outcome_unknown"
        ; "the GPU's MIG mode is on, but whether the step finished is not \
           known: "
          ^ message
        ]
  | Incomplete {message; read= false} ->
      error Api_errors.gpu_partition_operation_incomplete
        [
          card
        ; "mode_outcome_unknown"
        ; "the outcome of turning the GPU's MIG mode on is not known: "
          ^ message
        ]
  | Drain_unsettled message ->
      error Api_errors.gpu_partition_operation_incomplete
        [card; "drain_unsettled"; "the GPU is not yet undivided: " ^ message]
  | Drain_partly message ->
      error Api_errors.gpu_partition_operation_incomplete
        [card; "drain_partly_done"; "the GPU is not undivided: " ^ message]
  | Drain_stuck message ->
      error Api_errors.gpu_partition_request_refused
        [card; "drain_stuck"; "the GPU is not undivided: " ^ message]
  | Rows_not_restored message ->
      error Api_errors.gpu_partition_operation_incomplete
        [
          card
        ; "partitions_not_restored"
        ; "the kept partitions are still not on the card: " ^ message
        ]
  | Vfs_not_enabled Vf_busy ->
      Xapi_gpu_partition.pgpu_busy pgpu
  | Vfs_not_enabled (Vf_misconfigured message) ->
      error Api_errors.gpu_partition_request_refused
        [card; "nvidia_sriov_misconfigured"; message]
  | Vfs_not_enabled (Vf_failed message) ->
      error Api_errors.gpu_partition_operation_incomplete
        [card; "vf_enable_failed"; "the GPU's VFs are not enabled: " ^ message]

let raise_failure ~card ~host failure = raise (failure_error ~card ~host failure)

(* The failure in words, for a log line *)
let describe_failure = function
  | Not_read message ->
      "the GPU is not read: " ^ message
  | Refused refusal ->
      Order.message_of_refusal refusal
  | Step_declined refusal ->
      Probe.refusal_message refusal
  | Incomplete {message; read= _}
  | Step_unsure message
  | Drain_unsettled message ->
      message
  | Drain_stuck message | Drain_partly message ->
      message
  | Rows_not_restored message ->
      "the kept partitions are still not on the card: " ^ message
  | Vfs_not_enabled Vf_busy ->
      "the GPU's VFs are not enabled: the card is busy"
  | Vfs_not_enabled (Vf_misconfigured message | Vf_failed message) ->
      "the GPU's VFs are not enabled: " ^ message

(* Whether the answer asks for a retry, which is the host's GPU-partitioning
   evaluation a minute later ([retry_gpu_lock_switch]): the failures that
   [record_answer] retries *)
let asks_retry = function
  | Failed
      ( Incomplete _
      | Not_read _
      | Drain_unsettled _
      | Rows_not_restored _
      | Step_unsure _
      | Step_declined (Probe.Lock_refused _)
      | Vfs_not_enabled (Vf_busy | Vf_failed _) ) ->
      true
  | Failed
      ( Refused _
      | Step_declined
          ( Probe.No_write_verb
          | Probe.Driver_too_old _
          | Probe.In_use _
          | Probe.Expect_mismatch _
          | Probe.Helper_refused _
          | Probe.Row_without_profile_id _
          | Probe.No_vfs_on_card _ )
      | Drain_stuck _
      | Drain_partly _
      | Vfs_not_enabled (Vf_misconfigured _) )
  | Done
  | Owed _ ->
      false

(* Writes what the converge learnt about the card, for a later converge to
   finish: the request's count on success, a mode that waits for a reset, or
   a mode that may have changed. A run that failed to change the card or to
   read it asks for the host's GPUs to be read again soon, which writes back
   the mode they really have; a refusal or a declined step changed nothing,
   or the read after it has recorded what changed, so reading again would find
   nothing new, except when the GPU lock was refused or the VF set-up was busy,
   which a later run may find free *)
let record_answer ~__context ~pgpu ~retry = function
  | Done ->
      Db.PGPU.set_partition_applied ~__context ~self:pgpu
        ~value:(Db.PGPU.get_partition_requested ~__context ~self:pgpu)
  | Owed (Reset_needed _) ->
      Db.PGPU.set_partition_mode ~__context ~self:pgpu ~value:`enable_on_reboot
  | Owed
      ( Occupied
      | Gate_closed _
      | Driver_too_old _
      | Reset_needed_off _
      | Host_behind ) ->
      ()
  | Owed Update_running ->
      retry ()
  | Failed (Incomplete {read= false; _}) ->
      Xapi_pgpu.set_possibly_enabled_or ~__context ~otherwise:`possibly_enabled
        pgpu ;
      retry ()
  | Failed _ as answer ->
      if asks_retry answer then retry ()
