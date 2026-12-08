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

(** Module that handles assigning vGPUs to VMs.
 * @group Virtual-Machine Management
*)

val create_vgpus :
     ?placement:Xapi_gpu_partition.placement
  -> __context:Context.t
  -> API.ref_host
  -> API.ref_VM * API.vM_t
  -> bool
  -> unit
(** Assign a list of VGPU and/or PCI devices to a VM. [placement] (default
    [Unplaced]) says where each vGPU's partition comes from; a policy that
    finds none refuses with the same error as a card with no capacity. *)

val list_pcis_for_passthrough :
  __context:Context.t -> vm:API.ref_VM -> (int * (int * int * int * int)) list
(** Return a list of the GPU PCI devices which have been assigned to this VM *)

(** Allocate a vGPU to a pGPU of a host for the VM
 *  return a list indicate which pGPU is allocated for the vGPU in following format
 *  [(v1,p1);(v2,p2);(v3,p1)]
 *  Two additional arguments dry_run and pre_allocate_list is added to this fuction.
 *  They are designed to be optional to keep the arguments interface backward-compatibility
 *  dry_run set to "false", pre_allocate_list set to "[]" by default.
 *  if dry_run mode is specified, the function just dry run the allocation process
 *  without any database operation. pre_allocate_list is used to record the dry run
 *  states *)
type vgpu_t

val allocate_vgpu_to_gpu :
     ?dry_run:bool
  -> ?pre_allocate_list:(API.ref_VGPU * API.ref_PGPU) list
  -> ?placement:Xapi_gpu_partition.placement
  -> __context:Context.t
  -> API.ref_VM
  -> API.ref_host
  -> vgpu_t
  -> (API.ref_VGPU * API.ref_PGPU) list

val plan_vgpus :
     __context:Context.t
  -> pre_allocate_list:(API.ref_VGPU * API.ref_PGPU) list
  -> API.ref_VM
  -> API.ref_host
  -> (API.ref_VGPU * API.ref_PGPU) list
(** [plan_vgpus ~__context ~pre_allocate_list vm host] dry-runs the allocation
    of each of [vm]'s vGPUs to a pGPU of [host], counting the vGPUs already in
    [pre_allocate_list] as placed. It returns [pre_allocate_list] with [vm]'s
    placements added, so that the total can be carried from one VM to the next.
    It writes nothing to the database. When a vGPU cannot be placed it raises
    the error [VM.start] would raise, and none of [vm]'s placements is kept. *)

val vgpu_of_ref : __context:Context.t -> API.ref_VGPU -> vgpu_t
(** Get a vgpu record from vgpu ref *)

(** Rolling VGPU.PCI back when a migration fails. Reserving a migration
    destination writes the destination's function into VGPU.PCI before the VM
    moves; these put back the function the VM is still using. *)

type saved_pcis

val save_pcis : __context:Context.t -> vm:API.ref_VM -> saved_pcis
(** Each vGPU's VGPU.PCI, read before a reservation rewrites it. *)

val restore_saved_pcis :
  __context:Context.t -> vm:API.ref_VM -> saved_pcis -> unit
(** Write the saved values back. Only for a failure where nothing has moved,
    such as a reservation that failed part-way. Never raises; neither does
    [save_pcis]. *)

val source_vfs :
     __context:Context.t
  -> vm:API.ref_VM
  -> host:API.ref_host
  -> (string * Xenops_interface.Pci.address option) list
  -> (API.ref_VGPU * API.ref_PCI) list
(** [source_vfs ~__context ~vm ~host attached] maps xenopsd's view of the VM's
    vGPUs on [host] — device to the function the domain uses — to a PCI
    record on [host] for each NVIDIA SR-IOV vGPU. A vGPU xenopsd does not
    report, or whose function is not on [host], is left out and logged. *)

val with_vfs_restored_unless_moved :
     __context:Context.t
  -> vm:API.ref_VM
  -> read_attached:(unit -> (string * Xenops_interface.Pci.address option) list)
  -> (mark_moved:(unit -> unit) -> 'a)
  -> 'a
(** Run a migration on its source host. [f] calls [mark_moved] once the
    domain has moved. If [f] raises before that and the VM is still running
    on this host, each NVIDIA SR-IOV vGPU's VGPU.PCI
    is set from [read_attached] (the source xenopsd) through [source_vfs], and
    the original exception is re-raised; a failure to read or restore is only
    logged. This runs before the caller's reservation cleanup, so VGPU.PCI is
    restored before the GPU-side booking is released. *)
