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
  __context:Context.t -> API.ref_host -> API.ref_VM * API.vM_t -> bool -> unit
(** Assign a list of VGPU and/or PCI devices to a VM *)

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
  -> __context:Context.t
  -> API.ref_VM
  -> API.ref_host
  -> vgpu_t
  -> (API.ref_VGPU * API.ref_PGPU) list

val vgpu_of_ref : __context:Context.t -> API.ref_VGPU -> vgpu_t
(** Get a vgpu record from vgpu ref *)

val assign_virtual_function :
     __context:Context.t
  -> API.ref_host
  -> API.ref_VM
  -> vgpu_t
  -> API.ref_PCI
  -> unit
(** Assign an SR-IOV virtual function of the host to the vGPU. If the VM is
    running, this is a migration and the VF is only reserved in
    VGPU.scheduled_to_be_assigned_to, while VGPU.attached_PCI keeps naming the
    VF the VM holds; the legacy VGPU.PCI is also pointed at the reserved VF if
    the source or the destination host runs another version than the
    coordinator. Otherwise VGPU.attached_PCI and VGPU.PCI are set to the VF. *)

val take_legacy_pcis : __context:Context.t -> vm:API.ref_VM -> unit
(** After an intra-pool migration of [vm] completed, set VGPU.attached_PCI
    from the legacy VGPU.PCI where VGPU.PCI names a VF on the host the VM now
    runs on. A destination on another version than the coordinator sets only
    VGPU.PCI. *)

val restore_legacy_pcis : __context:Context.t -> vm:API.ref_VM -> unit
(** After an intra-pool migration of [vm] failed with the VM still on its
    source, point the legacy VGPU.PCI back at VGPU.attached_PCI where the VM
    still holds that VF. *)
