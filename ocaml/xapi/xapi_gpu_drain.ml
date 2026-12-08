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

type instance = Gpumon_interface.Partition_helper.V1_0.Geometry.gpu_instance

type verdict =
  | Drained
  | Occupied
  | Transient of string
  | Stuck of string
  | Declined of Probe.refusal
  | Partly_done of string
  | Reset_pending of string

(* Why a step of the drain did not do its work *)
type stopped =
  | Destroy_refused of Probe.refusal
  | Destroy_partly of string
  | Destroy_unknown of string
  | Mode_declined of Probe.refusal
  | Mode_has_instances of string
  | Mode_late of string
  | Mode_unknown_outcome of string

(* A lock that was busy, a card in use, and a card that is not the one the
   plan came from are gone by a later observation; the rest are not *)
let refusal_verdict refusal =
  match refusal with
  | Probe.In_use _ | Probe.Lock_refused _ | Probe.Expect_mismatch _ ->
      Transient (Probe.refusal_message refusal)
  | Probe.No_write_verb
  | Probe.Driver_too_old _
  | Probe.Helper_refused _
  | Probe.Row_without_profile_id _
  | Probe.No_vfs_on_card _ ->
      Declined refusal

let verdict_of_stopped = function
  | Destroy_refused refusal | Mode_declined refusal ->
      refusal_verdict refusal
  | Destroy_partly message ->
      Partly_done ("the destroy is partly done: " ^ message)
  | Destroy_unknown message ->
      Transient ("the destroy's outcome is not known: " ^ message)
  | Mode_has_instances message ->
      Stuck ("GPU instances that were not recorded are on the card: " ^ message)
  | Mode_late message ->
      Reset_pending
        ("the mode change is pending and needs a GPU reset: " ^ message)
  | Mode_unknown_outcome message ->
      Transient ("the mode change's outcome is not known: " ^ message)

let destroy_step destroy instance =
  match destroy instance with
  | Probe.Reported ->
      Ok ()
  | Probe.Refused refusal ->
      Error (Destroy_refused refusal)
  | Probe.Incomplete message ->
      Error (Destroy_partly message)
  | Probe.Unknown_outcome message ->
      Error (Destroy_unknown message)

let mode_step mode_off () =
  match mode_off () with
  | Probe.Mode_set _ | Probe.Mode_already _ ->
      Ok ()
  | Probe.Mode_refused refusal ->
      Error (Mode_declined refusal)
  | Probe.Mode_instances_present message ->
      Error (Mode_has_instances message)
  | Probe.Mode_pending message ->
      Error (Mode_late message)
  | Probe.Mode_unknown message ->
      Error (Mode_unknown_outcome message)

(* Destroys each recorded instance, then turns the mode off: the one step
   that the drain builds is [Undivide]; a plan of this drain has no other *)
let exec ~destroy ~mode_off = function
  | Order.Undivide instances ->
      let ( let* ) = Result.bind in
      let* () =
        List.fold_left
          (fun done_ instance ->
            Result.bind done_ (fun () -> destroy_step destroy instance)
          )
          (Ok ()) instances
      in
      mode_step mode_off ()
  | Order.Vf_enable | Order.Divide _ | Order.Restore _ | Order.Destroy _ ->
      raise
        (Api_errors.Server_error
           ( Api_errors.internal_error
           , ["a step that the GPU drain does not build"]
           )
        )

(* What to do with an observed GPU *)
type decision =
  | Is_drained
  | Run of (unit, instance list) Order.ordered
  | Mode_again  (** its mode change is pending: turn the mode off again *)
  | Not_drainable of string
  | Read_again of string  (** the read says try again, so it is not held yet *)

let recorded_of (reply : Probe.reply) =
  match reply.probe with
  | Probe.Partitions {gpu_instances; _} ->
      gpu_instances
  | Probe.None_carved _ | Probe.Unreadable _ | Probe.Not_applicable ->
      []

let decide {Gpu_partition_helper.reply; state} =
  let recorded = recorded_of reply in
  match state with
  | Ok (Order.Vfs_disabled (Order.Undivided _))
  | Ok (Order.Vfs_enabled (Order.Undivided _)) ->
      Is_drained
  | Ok (Order.Vfs_disabled (Order.Divided plan)) ->
      Run (Order.steps (Order.undivide recorded plan))
  | Ok (Order.Vfs_enabled (Order.Divided plan)) ->
      Run (Order.steps (Order.undivide recorded plan))
  | Ok (Order.Holding _) ->
      Not_drainable
        "the GPU holds partitions without VFs, and undivide is not run from \
         there"
  | Error (Order.No_sriov | Order.Not_divisible) ->
      Is_drained
  | Error Order.Mode_pending ->
      Mode_again
  | Error ((Order.Partitions_unreadable | Order.Contradiction) as refusal) ->
      Read_again (Order.string_of_refusal refusal)
  | Error ((Order.Mode_unreadable | Order.Partitions_without_vfs) as refusal) ->
      Not_drainable (Order.string_of_refusal refusal)

(* An exception from an effect is a result of that step, so that the GPU is
   still observed and recorded after it, and the pass is counted. Out of
   memory, a stack overflow and an interrupt are not results of the step: they
   go on up, as nothing can be recorded after them *)
let caught what fallback f x =
  try f x with
  | (Out_of_memory | Stack_overflow | Sys.Break) as fatal ->
      raise fatal
  | e ->
      D.log_backtrace e ;
      D.warn "%s: %s raised: %s" __FUNCTION__ what (Printexc.to_string e) ;
      fallback (Printexc.to_string e)

let drain_card ~occupied ~observe ~destroy ~mode_off ~record =
  let observe = caught "the observation" (fun why -> Error why) observe in
  let destroy =
    caught "a destroy" (fun why -> Probe.Unknown_outcome why) destroy
  in
  let mode_off () =
    caught "the mode command" (fun why -> Probe.Mode_unknown why) mode_off ()
  in
  (* Observes again after a run, then records, whatever the run did *)
  let after () =
    match observe () with
    | Error why ->
        Transient ("the GPU could not be read after the run: " ^ why)
    | Ok observation -> (
        record observation.Gpu_partition_helper.reply ;
        match decide observation with
        | Is_drained ->
            Drained
        | Run _ | Mode_again ->
            Transient "the GPU still shows a division after the run"
        | Not_drainable why ->
            Stuck why
        | Read_again why ->
            Transient why
      )
  in
  let run step =
    let ran = step () in
    let seen = after () in
    match (ran, seen) with
    | Ok (), _ | Error _, Drained ->
        seen
    | Error stopped, _ ->
        verdict_of_stopped stopped
  in
  if occupied () then
    Occupied
  else
    match observe () with
    | Error why ->
        Transient ("the GPU could not be read: " ^ why)
    | Ok observation -> (
        record observation.Gpu_partition_helper.reply ;
        match decide observation with
        | Is_drained ->
            Drained
        | Run ordered ->
            run (fun () ->
                Gpu_partition_helper.run_steps ~exec:(exec ~destroy ~mode_off)
                  ordered
                |> Result.map_error snd
            )
        | Mode_again ->
            run (mode_step mode_off)
        | Not_drainable why ->
            Stuck why
        | Read_again why ->
            Transient why
      )

type attempts = (API.ref_PGPU, int) Hashtbl.t

let new_attempts () = Hashtbl.create 4

let reset_attempts = Hashtbl.reset

type outcome = Done | Wait of string | Held of string

type next = Release | Retry_for of string | Hold_left

let next ~left ~waits =
  match (left, waits) with
  | [], _ ->
      Release
  | _ :: _, (_ :: _ as why) ->
      Retry_for (String.concat "; " why)
  | _ :: _, [] ->
      Hold_left

let settle ~cap attempts ~card verdict =
  let name = Ref.string_of card in
  let reset () = Hashtbl.remove attempts card in
  match verdict with
  | Drained ->
      reset () ; Done
  | Occupied ->
      reset () ;
      D.info "%s: GPU %s is used by a VGPU, so it is not drained" __FUNCTION__
        name ;
      Held "a VGPU uses it"
  | Stuck why | Partly_done why ->
      reset () ;
      D.error "%s: GPU %s is not drained: %s" __FUNCTION__ name why ;
      Held why
  | Declined refusal ->
      let why = Probe.refusal_message refusal in
      reset () ;
      D.error "%s: GPU %s is not drained: %s" __FUNCTION__ name why ;
      Held why
  | Transient why | Reset_pending why ->
      let passes =
        1 + Option.value ~default:0 (Hashtbl.find_opt attempts card)
      in
      if passes >= cap then (
        reset () ;
        D.error "%s: GPU %s is not drained after %d passes: %s" __FUNCTION__
          name passes why ;
        Held why
      ) else (
        Hashtbl.replace attempts card passes ;
        D.info "%s: GPU %s is not drained yet (pass %d of %d): %s" __FUNCTION__
          name passes cap why ;
        Wait why
      )

let leave_wait verdict outcome =
  match (verdict, outcome) with
  | Occupied, _ ->
      Some "a VGPU uses it"
  | _, Wait why ->
      Some why
  | _, (Done | Held _) ->
      None

let occupied_by ~holds ~__context ~card =
  let open Xapi_database.Db_filter_types in
  let on_card =
    Db.PGPU.get_resident_VGPUs ~__context ~self:card
    @ Db.VGPU.get_refs_where ~__context
        ~expr:
          (Eq (Field "scheduled_to_be_resident_on", Literal (Ref.string_of card))
          )
  in
  match on_card with
  | _ :: _ ->
      true
  | [] ->
      Db.GPU_partition.get_refs_where ~__context
        ~expr:(Eq (Field "PGPU", Literal (Ref.string_of card)))
      |> List.filter holds
      |> List.exists (fun self ->
          match Xapi_gpu_partition.occupants ~__context ~self with
          | _ :: _ ->
              true
          | [] ->
              false
      )

let card_occupied = occupied_by ~holds:(Fun.const true)

(* A VM bound to a row that the last read did not show does not hold the card:
   there is no partition for it to use. The drain keeps [card_occupied], which
   counts every row, as it must wait for each VM before it removes anything *)
let card_occupied_by_shown_rows ~__context ~card =
  let shown self =
    match Db.GPU_partition.get_state ~__context ~self with
    | `pending ->
        false
    | `present | `destroying ->
        true
  in
  occupied_by ~holds:shown ~__context ~card

(* Unlike a read of the whole host, this also writes the mode after a read that
   waited for the GPU lock in vain, as unknown: the drain's own run changed
   the GPU, so the earlier mode must not stay *)
let record ~__context ~card (reply : Probe.reply) =
  Gpu_partition_helper.record_probe ~__context ~self:card reply.probe
