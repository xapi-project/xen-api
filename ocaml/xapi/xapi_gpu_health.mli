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
