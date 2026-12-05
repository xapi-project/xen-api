(*
 * Copyright (C) 2006-2011 Citrix Systems Inc.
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
(** Module that defines API functions for PGPU objects
 * @group Graphics
*)

type sync_result = [`Synced | `Held_back]

val sync_gpus : __context:Context.t -> unit -> sync_result
(** Synchronise the PGPU objects in the database with the actual devices
 *  in the local host, unless {!sync_held_back} holds for it; then, when
 *  xapi's start is the first since a boot, it only stores each GPU's dom0
 *  access as the boot configuration gives it. In production, only xapi's
 *  start calls it: a later sync reads dom0 access as {!scan} does. *)

val start_sync : sync_result option Atomic.t
(** [Some `Synced] once a sync of this host's GPUs has refreshed its records,
    whether xapi's start or {!scan} ran it; [Some `Held_back] when the start's
    sync was held back and no later sync has refreshed them; [None] before
    either runs, as while xapi's start-up GPU sync is switched off *)

val scan :
     apply:(__context:Context.t -> timeout:Mtime.Span.t -> unit)
  -> __context:Context.t
  -> host:API.ref_host
  -> with_gpu_partitioning:API.pgpu_scan_partitioning
  -> unit
(** Syncs this host's GPUs as {!sync_gpus} does, reading known GPUs' dom0
    access from the database. Calls that wait for the sync's lock share the
    next sync. A sync that refreshes the records sets {!start_sync} to
    [Some `Synced]. Raises NOT_SUPPORTED_DURING_UPGRADE where
    {!sync_held_back} holds, storing nothing, and OTHER_OPERATION_IN_PROGRESS
    if no sync that covers the call has ended within
    {!Xapi_globs.gpu_partitioning_apply_timeout}.

    Unless [with_gpu_partitioning] is [`no], it then calls [apply] with the
    time left of that limit. [apply] asks for an evaluation of the host's GPU
    partitioning and waits at most that long for one that covers the call; its
    error reaches the caller. A GPU partitioning run must not call [scan], as
    it takes the locks that [apply] takes. {!Xapi_pgpu} cannot name
    [Xapi_host], so the API's server binds [apply] *)

val gpu_partitioning_on : API.pool_gpu_partitioning -> bool
(** Whether a value of the pool's GPU partitioning setting means enabled *)

val gpu_partitioning_enabled : __context:Context.t -> bool
(** Whether the pool's GPU partitioning setting is enabled. No pool record, a
    coordinator whose version has no setting, and a value this version does
    not know, all read as not enabled *)

val assert_gpu_partitioning_can_be_enabled : __context:Context.t -> unit
(** Raises NOT_SUPPORTED_DURING_UPGRADE while a rolling pool upgrade is marked
    or the hosts' versions differ *)

val assert_gpu_partitioning_can_be_turned_on : __context:Context.t -> unit
(** What every call that turns GPU partitioning on checks first. Raises
    FEATURE_RESTRICTED without a pool license that includes GPU features,
    NOT_SUPPORTED_DURING_UPGRADE as {!assert_gpu_partitioning_can_be_enabled}
    does, then GPU_PARTITIONING_STATUS_NOT_REPORTED naming the hosts that have
    not reported their GPU partitioning status *)

val card_can_be_divided : __context:Context.t -> self:API.ref_PGPU -> bool
(** Whether the GPU can be divided at all: false only when its partition_mode
    is [`not_supported] *)

val assert_card_can_be_divided :
  __context:Context.t -> self:API.ref_PGPU -> unit
(** Raises GPU_PARTITION_REQUEST_REFUSED with the reason not_divisible, when
    {!card_can_be_divided} is false *)

val passthrough_users :
  __context:Context.t -> self:API.ref_PGPU -> API.ref_VM list
(** The VMs that have the whole GPU: those its PCI device is attached to, and
    those with a vGPU resident on the GPU or scheduled to it whose type needs
    the whole function passed through *)

val assert_not_passed_through : __context:Context.t -> self:API.ref_PGPU -> unit
(** Raises PGPU_IN_USE_BY_VM naming {!passthrough_users}, when there are any *)

val resolve :
     has_rows:(unit -> bool)
  -> API.partition_mode_intent
  -> [> `enabled | `disabled | `adopted | `not_checked | `delegated]
(** The request that a GPU follows: its own, or, when it has none
    ([`inherited]), [`enabled] while it holds partition rows, else
    [`disabled] *)

val holds_rows : __context:Context.t -> pgpu:API.ref_PGPU -> bool
(** Whether the database holds a partition row of the GPU, in any state *)

val turns_on :
  value:API.partition_mode_intent -> has_rows:(unit -> bool) -> bool
(** Whether storing [value] on a GPU would make it follow [`enabled] or
    [`adopted], once {!resolve} has given [`inherited] its meaning: the checks
    for turning GPU partitioning on apply to such a request and to no other *)

val set_partition_mode_intent :
     __context:Context.t
  -> self:API.ref_PGPU
  -> value:API.partition_mode_intent
  -> unit
(** Raises VALUE_NOT_SUPPORTED for a value this release does not accept
    ([`adopted] among them), and NOT_SUPPORTED_DURING_UPGRADE as
    {!assert_gpu_partitioning_can_be_enabled} does. When {!turns_on} holds for
    the value and the GPU, it also raises the errors of
    {!assert_gpu_partitioning_can_be_turned_on} and
    GPU_PARTITION_REQUEST_REFUSED with the reason [not_divisible] for a GPU
    whose partition_mode is [`not_supported]; a request that does not turn
    partitioning on needs neither. Then it writes a new fence into the GPU's partition_last_write and
    calls the GPU's host to store the value, naming the GPU, the value and the
    fence *)

val add_enabled_VGPU_types :
  __context:Context.t -> self:API.ref_PGPU -> value:API.ref_VGPU_type -> unit
(** Enable one of the VGPU types supported by the PGPU. *)

val remove_enabled_VGPU_types :
  __context:Context.t -> self:API.ref_PGPU -> value:API.ref_VGPU_type -> unit
(** Disable one of the VGPU types supported by the PGPU. *)

val set_enabled_VGPU_types :
     __context:Context.t
  -> self:API.ref_PGPU
  -> value:API.ref_VGPU_type list
  -> unit
(** Enable a set of VGPU types supported by the PGPU. *)

val set_GPU_group :
  __context:Context.t -> self:API.ref_PGPU -> value:API.ref_GPU_group -> unit
(** Move the PGPU to a new GPU group. Where GPU partitioning is wanted, it then
    asks the PGPU's host to run the request stored on the PGPU, outside the
    mutex of the move, and what that run raises is the call's answer: the PGPU
    is in its new group in every case. Nothing is run for a PGPU that had no
    group, while the pool is being updated, without the GPU feature, for a PGPU
    that cannot be divided, or when its host is not live. A move to the PGPU's
    own group runs it too. *)

(** Why a move of a GPU to a group runs nothing on the GPU's host *)
type move_skip =
  | Partitioning_off
  | New_card
  | Pool_updating
  | Restricted
  | Not_divisible
  | Host_not_live

type move_run = Run | Skip of move_skip

(** What {!decide_move_run} reads, each read taken only when the ones before it
    did not decide *)
type move_reads = {
    partitioning_enabled: unit -> bool
  ; had_a_group: unit -> bool
  ; pool_updating: unit -> bool
  ; gpu_feature: unit -> bool
  ; divisible: unit -> bool
  ; host_live: unit -> bool
}

val decide_move_run : move_reads -> move_run
(** Whether a move runs the GPU's stored request on its host: the first read,
    in the order of the fields, that says it must not decides which {!Skip} *)

(* Return the number of VGPUs of the specified type for which capacity
 * remains on the PGPU. *)
val get_remaining_capacity :
     __context:Context.t
  -> self:API.ref_PGPU
  -> vgpu_type:API.ref_VGPU_type
  -> int64

val assert_can_run_VGPU :
  __context:Context.t -> self:API.ref_PGPU -> vgpu:API.ref_VGPU -> unit
(** Check whether a VGPU can run on a particular PGPU. *)

val enable_dom0_access :
     __context:Context.t
  -> self:API.ref_PGPU
  -> [`disable_on_reboot | `disabled | `enable_on_reboot | `enabled]

val disable_dom0_access :
     __context:Context.t
  -> self:API.ref_PGPU
  -> [`disable_on_reboot | `disabled | `enable_on_reboot | `enabled]

(* For AMD MxGPU. Acts on the local host only.
 * Ensures that the "gim" kernel module is loaded on localhost,
 * that PCI DB entries exist for the VF PCI devices reported by the module,
 * and that those entries have the "physical_function" field set correctly. *)
val mxgpu_vf_setup : __context:Context.t -> unit

(* For nvidia vgpu. Acts on the local host only.  Ensures that the
 * nvidia VFs are created on localhost, that PCI DB entries exist for
 * the VF PCI devices, and that those entries have the
 * "physical_function" field set correctly.  If [pf] is [Ref.null], all
 * VFs will be created. *)
val nvidia_vf_setup :
  __context:Context.t -> pf:API.ref_PCI -> enable:bool -> unit

val gpu_lock : Gpu_lock.t
(** The host GPU lock, taken around VF enables while engaged *)

val gpu_lock_engaged : unit -> bool
(** Whether VF enables take the host GPU lock *)

val nvidia_vf_setup_within :
     timeout:Mtime.Span.t
  -> __context:Context.t
  -> pf:API.ref_PCI
  -> enable:bool
  -> [`Ran | `Busy]
(** As {!nvidia_vf_setup}, but the wait for the card's VF set-up mutex is
    bounded by [timeout], counted from the first wait; [`Busy] when it was not
    taken, and nothing ran *)

val nvidia_vf_setup_mutex : Mutex.t
(** The host's VF set-up mutex, taken while the GPU lock is not engaged *)

val card_vf_setup_mutex : Xcp_pci.address -> Mutex.t
(** The mutex of a card's VF set-up, taken while the GPU lock is engaged; made
    when first asked for *)

val take_within : Clock.Timer.t -> Mutex.t -> (unit -> 'a) -> ('a, unit) result
(** Runs the function holding the mutex, waiting for it no longer than what
    the timer has left: one timer serves any number of mutexes *)

val with_every_card_vf_setup_mutex :
     take:(Mutex.t -> (unit -> ('a, 'e) result) -> (('a, 'e) result, 'e) result)
  -> (Xcp_pci.address list -> 'a)
  -> ('a, 'e) result
(** Runs the function with the mutex of every card held, taken in the order of
    the PCI addresses by [take]; the function gets the cards, and no card has a
    mutex made between the last one taken and the function's run. They are all
    let go once it ends *)

val with_vf_setup_mutex : Xcp_pci.address -> (unit -> 'a) -> 'a
(** Runs the function holding the VF set-up mutex of the card: one for each
    card while the GPU lock is engaged, the host's one while it is not. The
    wait is not bounded *)

val with_vf_setup_mutex_within :
  timeout:Mtime.Span.t -> Xcp_pci.address -> (unit -> 'a) -> 'a option
(** As {!with_vf_setup_mutex}, but [None] when the mutex was not taken within
    [timeout], counted from the first wait, which a change of the mutex to take
    does not restart *)

(** Whether the function ran when the flag read at the start still held once the
    mutex was taken *)
type 'a vf_setup_turn = Ran of 'a | Flag_changed

val with_vf_setup_mutex_using :
     take:
       (Mutex.t -> (unit -> 'a vf_setup_turn) -> ('a vf_setup_turn, 'e) result)
  -> Xcp_pci.address
  -> (unit -> 'a)
  -> ('a, 'e) result
(** {!with_vf_setup_mutex} with the way the mutex is taken as an argument, for
    tests *)

val set_gpu_lock_engaged : timeout:Mtime.Span.t -> bool -> (bool, string) result
(** Sets [gpu_lock_engaged], waiting for running VF setups up to [timeout],
    counted once from the first wait; returns its previous value. Engaging
    waits for the host's mutex only. Disengaging also waits for the mutex of
    every card, and lets them all go together once the flag is set. *)

val has_nvidia_gpu : __context:Context.t -> host:API.ref_host -> bool

val nvidia_cards :
  __context:Context.t -> host:API.ref_host -> (API.ref_PGPU * API.pCI_t) list
(** The host's NVIDIA GPUs, found by PCI vendor, with their PCI records *)

(* Sets [PGPU.partition_mode] from the observed state of each partition axis
 * of the card, where [None] is an axis that could not be read. A card that
 * could not be read keeps showing that it may still be divided. *)
val update_partition_mode :
     __context:Context.t
  -> self:API.ref_PGPU
  -> Gpu.Partition_mode.mode option list
  -> unit

val set_possibly_enabled_or :
  __context:Context.t -> otherwise:API.partition_mode -> API.ref_PGPU -> unit
(** Sets the partition_mode of a GPU whose division is not known now:
    [`possibly_enabled] over evidence that it may still be divided, else
    [otherwise] *)

val partitioning_ended : __context:Context.t -> host:API.ref_host -> unit
(** Partitioning is not in use on [host] now: its GPUs read [`not_in_use],
    except those that may still be divided *)

val set_not_checked : __context:Context.t -> self:API.ref_PGPU -> unit
(** The GPU is not read, by design: it is not bound to the driver through
    which xapi reads its division. Any earlier value is replaced, as the
    GPU's division can change while another driver holds it *)

(* Below exposed only for ease of testing *)

val update_gpus_m : Mutex.t
(** Held by every sync of this host's GPUs *)

val scan_test_rpc : (Rpc.call -> Rpc.response) option ref
(** The RPC each {!scan} sync's context uses, if set *)

val read_pci_hidden : (__context:Context.t -> API.ref_PCI -> bool) ref
(** Reads from the boot configuration whether dom0 is denied a PCI device *)

val scan_within : __context:Context.t -> timeout:Mtime.Span.t option -> unit
(** {!scan}, waiting at most [timeout] for the sync that covers the call *)

val sync_held_back : __context:Context.t -> host:API.ref_host -> bool
(** Whether the pool's GPU partitioning setting is enabled and [host] is behind
    the pool's newest version, so that its GPU sync must not run. Production
    code calls {!sync_gpus} and {!scan} *)

val pool_is_updating : __context:Context.t -> bool
(** Whether the pool is being updated or upgraded, or its hosts' versions
    differ *)
