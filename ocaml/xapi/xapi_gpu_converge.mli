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

val resolve :
     has_rows:(unit -> bool)
  -> API.partition_mode_intent
  -> [> `enabled | `disabled | `adopted | `not_checked | `delegated]
(** The request that a GPU follows: its own, or, when it has none ([`inherited]),
    [`enabled] while it holds partition rows, else [`disabled] *)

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
  | Vfs_not_up
  | Gate_closed of Gate.closed
  | Reset_needed of string
  | Reset_needed_off of string
      (** the mode turns off at the GPU's next reset; the drain's read has
          recorded that, so nothing is written for it *)
  | Driver_too_old of string
      (** the host's driver is below the floor, and the card is as it was *)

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

type answer = Done | Owed of owed | Failed of failure

val converge_card :
     gate:(unit -> (Gate.t, Gate.closed) result)
  -> occupied:(unit -> bool)
  -> observe:
       (unit -> ((unit, unit) Gpu_partition_helper.observation, string) result)
  -> mode_on:(unit -> Gpu_partition_probe.mode_outcome)
  -> record:(Gpu_partition_probe.reply -> unit)
  -> answer
(** A GPU that is divided already needs nothing. A mode that is set to turn on
    at the next reset is owed, as is a card whose host driver is too old *)

val turn_off_card :
     gate:(unit -> (Gate.t, Gate.closed) result)
  -> drain:(unit -> Xapi_gpu_drain.verdict)
  -> answer
(** Takes a GPU back to undivided: [drain] runs only when the gate is open, and
    its verdict is the answer. A GPU that is undivided already is [Done] *)

val describe_owed : owed -> string

val raise_failure : card:API.ref_PGPU -> host:API.ref_host -> failure -> 'a
(** The error that the setter's call answers *)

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
    outcome is unknown or that left the mode off, or a GPU that could not be
    read, also calls [retry], which the caller uses to have the GPUs read
    again; no other answer does *)
