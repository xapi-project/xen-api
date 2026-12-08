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

(** What xapi's records say about a card's GPU instances, for
    {!Gpu_health.report}. It only reads the database. *)

val holdings :
  __context:Context.t -> card:API.ref_PGPU -> (int * Gpu_health.holding) list
(** [holdings ~__context ~card] is each slot that a row of [card] names, with
    what the rows say. A slot with one row that the last read of the card
    showed, [present], is [Used] when a VGPU runs on it or is reserved on it,
    resolved as {!Xapi_gpu_partition.occupants} does, and [Unused] otherwise.
    A slot with more than one such row, or whose row is being destroyed, is
    [Not_recorded]. While a VGPU runs on or is reserved on [card] itself and
    no row's partition holds it, as between a start's reservation of the
    card and of a partition, no slot is [Unused]: each would be
    [Not_recorded]. A row that the last read did not show, [pending], names no
    slot of the card. Read it after the helper's reply that it is joined to *)

(** {2 The stuck verdict that admission reads}

    A card's [requires_reset] is what admission reads: set, the card takes no
    VGPU ({!Xapi_pgpu_helpers.get_remaining_capacity_internal}). Only the
    card's own host writes it, through these functions, and only two
    agreeing [Wedged] verdicts set it. A [Healthy] or [Unknown] verdict, or a
    run with none, clears it, so a card whose health is not known is placed
    on as before.

    How long it counts: until the card's host writes it again, with no clock.
    It is cleared when xapi starts on the card's host, since the card may
    have been reset meanwhile, and a reboot resets it, and after xapi
    changes the card's MIG mode, which renumbers its GPU instances. So a card
    reset by hand outside xapi stays refused until the next verdict, or the
    next start of xapi on its host. A time limit is not used: nothing reads
    the cards' health periodically, so a limit would let a card that is
    still stuck be placed on again, each start then failing after minutes. *)

val record :
     __context:Context.t
  -> card:API.ref_PGPU
  -> apart:Mtime.Span.t
  -> Gpu_health.verdict option
  -> Gpu_health.verdict option
  -> unit
(** [record ~__context ~card ~apart first second] sets [card]'s
    [requires_reset] when {!Gpu_health.confirms} holds for two verdicts on it,
    and clears it otherwise. [apart] is as for {!Gpu_health.confirms}. Run it
    on the card's host, with the verdicts of two runs that each read
    {!holdings} after their reply *)

val forget : __context:Context.t -> card:API.ref_PGPU -> why:string -> unit
(** Clears [card]'s [requires_reset], logging [why] if it was set *)

val forget_after_mode_change :
     __context:Context.t
  -> card:API.ref_PGPU
  -> Gpu_partition_probe.mode_outcome
  -> unit
(** Clears [card]'s [requires_reset] after xapi's MIG mode command on it, when
    the command changed the mode, or may have ([Mode_set], [Mode_unknown]).
    Kept when it changed nothing ([Mode_already], [Mode_refused],
    [Mode_instances_present]), or when the change waits for a reset
    ([Mode_pending]): the GPU instances the verdicts named are still there *)

val forget_at_start : __context:Context.t -> host:API.ref_host -> unit
(** Clears [requires_reset] on every card of [host]: xapi's start on the host *)
