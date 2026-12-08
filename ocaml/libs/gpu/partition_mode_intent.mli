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

(** What is wanted of a GPU's division into partitions, as against
    PGPU.partition_mode, what a read of the GPU found.

    A GPU group's value covers its member GPUs, and a GPU's own value
    overrides it. Every rule that keys on a GPU's intent reads the value it
    resolves to, {!effective}: its own value alone would ignore its group. *)

(** A value of PGPU.partition_mode_intent or GPU_group.partition_mode_intent,
    spelt as the generated API spells it *)
type t =
  [`inherited | `enabled | `disabled | `adopted | `not_checked | `_external]

(** The value a GPU resolves to *)
type effective = [`enabled | `disabled | `adopted | `not_checked | `_external]

val default : effective
(** What a GPU group's [`inherited] means in this version: [`disabled], so
    that turning GPU partitioning on for a pool changes no GPU until a group
    asks for it *)

val effective : own:t -> holds_partition:bool -> group:t -> effective
(** In this order: the GPU's own value, unless [`inherited]; [`enabled], if
    the GPU holds a partition record, since every partition record is kept
    until an administrator removes it; its group's value, unless
    [`inherited]; else {!default} *)
