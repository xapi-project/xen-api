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

(** Turns the MIG mode of one GPU on when it is free and its VFs are up. The
    effects are arguments, so that the caller chooses the locks they run under
    and tests stand in for the helper. *)

val resolves_enabled : __context:Context.t -> pgpu:API.ref_PGPU -> bool
(** Whether the GPU's stored request, once [`inherited] is resolved by
    {!Xapi_partition_mode_intent.holds_rows}, is [`enabled]: the GPU is to be
    divided *)

(** Why a step must not run now *)
module Gate : sig
  (** Made only by {!make}: no step runs without it *)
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
end

type owed =
  | Occupied
  | Gate_closed of Gate.closed
  | Reset_needed of string
  | Reset_needed_off of string
      (** the mode turns off at the GPU's next reset; the drain's read has
          recorded that, so nothing is written for it *)
  | Driver_too_old of string
      (** the host's driver is below the floor, and the card is as it was,
          except for a VF or mode step that ran first *)
  | Host_behind
      (** the host's versions are behind the pool's newest: nothing was read and
          no step ran, and the host's start at the newest version requests every
          card again *)
  | Update_running
      (** a pool update is running and the request takes the card back to
          undivided: nothing was read and no step ran, and the card is tried
          again every minute until the update ends; the attempt cap does not
          count it *)

(** Why the VFs were not enabled *)
type vf_failure =
  | Vf_busy
      (** the card's VF set-up mutex, or the host's GPU lock, was not taken
          within its bound: nothing ran *)
  | Vf_misconfigured of string
      (** the card does not report how many VFs it has: nothing ran *)
  | Vf_failed of string  (** the enabling failed or ran out of time *)

type failure =
  | Not_read of string
  | Refused of Gpu.Gpu_partition_order.refusal
  | Step_declined of Gpu_partition_probe.refusal
  | Incomplete of {message: string; read: bool}
      (** the GPU could not be read after the step when [read] is false *)
  | Drain_unsettled of string
      (** the drain did not finish; the next scan or call that names the GPU runs
          it again *)
  | Drain_stuck of string  (** the drain stopped, and a person must act *)
  | Drain_partly of string
      (** a destroy did only part of its work; asking again retries it *)
  | Rows_not_restored of string
      (** the mode is on and kept rows are still not on the card; the string
          names them by uuid *)
  | Unsatisfiable of Xapi_gpu_partition_reconcile.unsatisfiable
      (** kept rows cannot be made again on the card as it is, so no step
          that divides the card or makes a partition ran, not even one that
          the rest of the rows needed; the VFs may have been enabled first. A
          person must free their places or destroy them *)
  | Vfs_not_enabled of vf_failure

type answer = Done | Owed of owed | Failed of failure

val converge_card :
     gate:(unit -> (Gate.t, Gate.closed) result)
  -> occupied:(unit -> bool)
  -> restore:
       (   Gpu_partition_probe.reply
        -> ( Xapi_gpu_partition_reconcile.kept list
           , Xapi_gpu_partition_reconcile.unsatisfiable
           )
           result
       )
  -> observe:
       (   unit
        -> ( ( Xapi_gpu_partition_reconcile.kept list
             , unit
             )
             Gpu_partition_helper.observation
           , string
           )
           result
       )
  -> create_offered:(unit -> (unit, Gpu_partition_probe.refusal) result)
  -> mode_on:(unit -> Gpu_partition_probe.mode_outcome)
  -> create_instances:((int * int) list -> Gpu_partition_probe.create_outcome)
  -> vf_enable:(unit -> (unit, vf_failure) result)
  -> record:(Gpu_partition_probe.reply -> unit)
  -> answer
(** A GPU that is divided already needs nothing, unless [restore] finds kept
    rows missing in its read: [restore] runs after [record], and the kept
    partitions are made again at their stored placements, with
    [create_instances] taking the pairs of profile id and placement start.
    When [restore] answers, at the first read, that a kept row cannot be made
    again, no step runs, whatever the card's state, and the answer is
    [Unsatisfiable], or [Occupied] when [occupied] says a VM uses the card:
    the card is never rebuilt in part, and a card in use is owed before its
    rows are judged. At the read after a
    step that changed the card, such rows are rows still missing. A
    GPU whose VFs are down has them enabled by [vf_enable] only when it shows
    no partitions, and is read again before it is divided; once. A kept row
    that stores no profile id refuses the step before the card is touched, and
    so does [create_offered] when it refuses, which runs before the mode is
    turned on and only when there is a row to make. A refusal of the create
    step, after the mode is on, is answered after a read that records the
    card's mode; a create that finds no VFs on the card fails as the VF step
    does. A mode that is set to turn on at the next reset is owed, as is a card
    whose host driver is too old *)

val turn_off_card :
     gate:(unit -> (Gate.t, Gate.closed) result)
  -> drain:(unit -> Xapi_gpu_drain.verdict)
  -> answer
(** Takes a GPU back to undivided: [drain] runs only when the gate is open, and
    its verdict is the answer. A GPU that is undivided already is [Done] *)

val describe_owed : owed -> string

val describe_failure : failure -> string
(** The failure in words, for a log line *)

val asks_retry : answer -> bool
(** Whether {!record_answer} asks for a retry, which is the host's
    GPU-partitioning evaluation a minute later: a failure to change or to read
    the GPU, a drain that did not settle, kept partitions that are not yet back
    on the card, or VFs that failed to enable (not a busy card or a card that
    does not report its VF count) *)

val failure_error : card:API.ref_PGPU -> host:API.ref_host -> failure -> exn
(** The error of {!raise_failure}, not raised *)

val raise_failure : card:API.ref_PGPU -> host:API.ref_host -> failure -> 'a
(** The error that the setter's call answers. A VF set-up that was not taken in
    time answers OTHER_OPERATION_IN_PROGRESS *)

val record_answer :
     __context:Context.t
  -> pgpu:API.ref_PGPU
  -> retry:(unit -> unit)
  -> answer
  -> unit
(** Writes what the converge learnt: [partition_applied] follows
    [partition_requested] when done; a mode that waits for a reset is
    [enable_on_reboot]; a failed step that left the outcome unknown keeps the
    GPU's mode [possibly_enabled]. Other answers write nothing. A step whose
    outcome is unknown or that left the mode off, a failed VF enabling, or a GPU
    that could not be read, also calls [retry], which the caller uses to have
    the GPUs read again; no other answer does *)
