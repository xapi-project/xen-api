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

(** The rules of a partition request: which values are accepted, what a GPU
    follows when it has none of its own, and the checks that turning GPU
    partitioning on needs. They sit below the GPU and GPU group modules, which
    both carry the request *)

val versions_of : __context:Context.t -> API.ref_host -> string
(** The software versions of the host, as a string for a log line *)

val pool_is_updating : __context:Context.t -> bool
(** Whether the pool is being updated or upgraded, or its hosts' versions
    differ *)

val assert_gpu_partitioning_can_be_enabled : __context:Context.t -> unit
(** Raises NOT_SUPPORTED_DURING_UPGRADE while a rolling pool upgrade is marked
    or the hosts' versions differ *)

val assert_gpu_partitioning_can_be_turned_on : __context:Context.t -> unit
(** What every call that turns GPU partitioning on checks first. Raises
    FEATURE_RESTRICTED without a pool license that includes GPU features,
    NOT_SUPPORTED_DURING_UPGRADE as {!assert_gpu_partitioning_can_be_enabled}
    does, then GPU_PARTITIONING_STATUS_NOT_REPORTED naming the hosts that have
    not reported their GPU partitioning status *)

val resolve :
     has_rows:(unit -> bool)
  -> group:(unit -> API.partition_mode_intent)
  -> API.partition_mode_intent
  -> [> `enabled | `disabled | `adopted | `not_checked | `delegated]
(** The request that a GPU follows: its own, or, when it has none
    ([`inherited]), its group's, which [group] reads and which is read only
    then. A GPU that holds partition rows follows [`enabled] when its group
    asks nothing or adopts; a group's own request reaches the GPUs that follow
    it even when they hold rows *)

val card_can_be_divided : __context:Context.t -> self:API.ref_PGPU -> bool
(** Whether the GPU can be divided at all: false only when its partition_mode
    is [`not_supported] *)

val group_request :
  __context:Context.t -> self:API.ref_PGPU -> API.partition_mode_intent
(** What the GPU's group asks of the GPUs that follow it; a GPU with no group,
    or that cannot be divided, follows no request ([`inherited]) *)

val holds_rows : __context:Context.t -> pgpu:API.ref_PGPU -> bool
(** Whether the database holds a partition row of the GPU, in any state *)

val turns_on :
     value:API.partition_mode_intent
  -> has_rows:(unit -> bool)
  -> group:(unit -> API.partition_mode_intent)
  -> bool
(** Whether storing [value] on a GPU would make it follow [`enabled] or
    [`adopted], once {!resolve} has given [`inherited] its meaning: the checks
    for turning GPU partitioning on apply to such a request and to no other *)

val refuse_value : value:API.partition_mode_intent -> string -> 'a
(** Raises VALUE_NOT_SUPPORTED for [value], with the reason *)

val assert_partition_mode_intent_accepted :
  value:API.partition_mode_intent -> unit
(** Raises VALUE_NOT_SUPPORTED for a value no call sets: [`not_checked] and
    [`delegated]. [`enabled], [`disabled], [`inherited] and [`adopted] are
    accepted *)

val host_is_live : __context:Context.t -> API.ref_host -> bool
(** Whether the host is among the pool's live hosts *)

val name_other_failed_cards :
     __context:Context.t
  -> first_card:API.ref_PGPU
  -> others:(API.ref_PGPU * exn * Printexc.raw_backtrace) list
  -> exn
  -> exn
(** The error that a run over several GPUs raises: the first failure, [first]
    of [first_card], unchanged. When [others] failed too, they are logged once
    with each one's exception, and, if the first failure is one of the GPU
    partition errors, named at the end of its last parameter, the free message *)
