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
module D = Debug.Make (struct let name = "vgpuops" end)

open D
module Listext = Xapi_stdext_std.Listext.List

type vgpu_t = {
    vgpu_ref: API.ref_VGPU
  ; gpu_group_ref: API.ref_GPU_group
  ; type_ref: API.ref_VGPU_type
  ; requires_passthrough: [`PF | `VF] option
}

let vgpu_of_ref ~__context vgpu =
  let vgpu_r = Db.VGPU.get_record ~__context ~self:vgpu in
  {
    vgpu_ref= vgpu
  ; gpu_group_ref= vgpu_r.API.vGPU_GPU_group
  ; type_ref= vgpu_r.API.vGPU_type
  ; requires_passthrough= Xapi_vgpu.requires_passthrough ~__context ~self:vgpu
  }

let vgpus_of_vm ~__context vm_r =
  List.map (vgpu_of_ref ~__context) vm_r.API.vM_VGPUs

let fail_creation vm vgpu =
  match vgpu.requires_passthrough with
  | None | Some `VF ->
      raise
        (Api_errors.Server_error
           ( Api_errors.vm_requires_vgpu
           , [
               Ref.string_of vm
             ; Ref.string_of vgpu.gpu_group_ref
             ; Ref.string_of vgpu.type_ref
             ]
           )
        )
  | Some `PF ->
      raise
        (Api_errors.Server_error
           ( Api_errors.vm_requires_gpu
           , [Ref.string_of vm; Ref.string_of vgpu.gpu_group_ref]
           )
        )

let allocate_vgpu_to_gpu ?(dry_run = false) ?(pre_allocate_list = []) ~__context
    vm host vgpu =
  (* Get all pGPU from the host *)
  let available_pgpus = Db.Host.get_PGPUs ~__context ~self:host in
  (* Get all pGPU from the required groups *)
  let compatible_pgpus =
    Db.GPU_group.get_PGPUs ~__context ~self:vgpu.gpu_group_ref
  in
  let vgpu_type = Db.VGPU.get_type ~__context ~self:vgpu.vgpu_ref in
  (* Make a asso list as follows
   * [(p1,capacity1);(p2,capacity2)...] *)
  let pgpu_capacity_assoc =
    Listext.intersect compatible_pgpus available_pgpus
    |> List.filter (fun pgpu ->
        Xapi_gpumon.Nvidia.vgpu_pgpu_are_compatible ~__context ~pgpu
          ~vgpu:vgpu.vgpu_ref
    )
    (* Filter all compatible pGPUs *)
    |> List.map (fun self ->
        ( self
        , Xapi_pgpu_helpers.get_remaining_capacity ~__context ~pre_allocate_list
            ~self ~vgpu_type
        )
    )
    |> List.filter (fun (_, capacity) -> capacity > 0L)
  in
  (* Sort the pgpus in lists of equal optimality for vGPU placement based on
   * the GPU groups allocation algorithm *)
  let sort_desc =
    match
      Db.GPU_group.get_allocation_algorithm ~__context ~self:vgpu.gpu_group_ref
    with
    | `depth_first ->
        false
    | `breadth_first ->
        true
  in
  (* Sort the pGPU list by the capacity for the target vGPU *)
  Helpers.sort_by_schwarzian ~descending:sort_desc
    (fun pgpu -> List.assoc pgpu pgpu_capacity_assoc)
    (List.map (fun (pgpu, _) -> pgpu) pgpu_capacity_assoc)
  |> function
  | [] ->
      fail_creation vm vgpu
  | hd :: _ ->
      if not dry_run then
        Db.VGPU.set_scheduled_to_be_resident_on ~__context ~self:vgpu.vgpu_ref
          ~value:hd ;
      (vgpu.vgpu_ref, hd) :: pre_allocate_list

(* Take a PCI device and assign it to the VM. VGPU.PCI is deprecated, but
   other pools read it to find the VF assigned to the VM in a cross-pool
   migration, and hosts on older versions read it, so it mirrors
   VGPU.attached_PCI. *)
let add_pcis_to_vm ~__context _host vm vgpu pci =
  Db.VGPU.set_attached_PCI ~__context ~self:vgpu.vgpu_ref ~value:pci ;
  Db.VGPU.set_PCI ~__context ~self:vgpu.vgpu_ref ~value:pci ;
  (* Add a platform key to the VM if any of the PCIs are integrated GPUs;
   * otherwise remove the key. *)
  Db.VM.remove_from_platform ~__context ~self:vm
    ~key:Xapi_globs.igd_passthru_key ;
  let _, pci_bus, _, _ = Pciops.pcidev_of_pci ~__context pci in
  if pci_bus = 0 && Xapi_pci_helpers.igd_is_whitelisted ~__context pci then
    Db.VM.add_to_platform ~__context ~self:vm ~key:Xapi_globs.igd_passthru_key
      ~value:"true"

(* Reserve [vf] on [host], the destination of a migration of a running VM.
   VGPU.attached_PCI keeps naming the VF the VM holds on [source] until the
   destination's pool_migrate_complete moves it to the reserved one. Hosts on
   another version than the coordinator take the destination VF only from the
   legacy VGPU.PCI, and don't move it on completion, so point VGPU.PCI at it
   while either end of the migration runs one. *)
let reserve_vf_for_migration ~__context ~source host vgpu vf =
  Db.VGPU.set_scheduled_to_be_assigned_to ~__context ~self:vgpu.vgpu_ref
    ~value:vf ;
  let same_as_coordinator host =
    Helpers.Checks.RPU.are_host_versions_same_on_master ~__context ~host
  in
  if not (same_as_coordinator source && same_as_coordinator host) then
    Db.VGPU.set_PCI ~__context ~self:vgpu.vgpu_ref ~value:vf

let assign_virtual_function ~__context host vm vgpu vf =
  let source = Db.VM.get_resident_on ~__context ~self:vm in
  let held = Db.VGPU.get_attached_PCI ~__context ~self:vgpu.vgpu_ref in
  if Db.is_valid_ref __context source && Db.is_valid_ref __context held then
    reserve_vf_for_migration ~__context ~source host vgpu vf
  else
    add_pcis_to_vm ~__context host vm vgpu vf

(* The vGPUs of [vm] whose legacy VGPU.PCI differs from VGPU.attached_PCI.
   In a pool on one version they never differ. *)
let diverged_legacy_pcis ~__context ~vm =
  Db.VM.get_VGPUs ~__context ~self:vm
  |> List.filter_map (fun vgpu ->
      let attached = Db.VGPU.get_attached_PCI ~__context ~self:vgpu in
      let legacy = Db.VGPU.get_PCI ~__context ~self:vgpu in
      if attached <> legacy then
        Some (vgpu, attached, legacy)
      else
        None
  )

let take_legacy_pcis ~__context ~vm =
  let host = Db.VM.get_resident_on ~__context ~self:vm in
  diverged_legacy_pcis ~__context ~vm
  |> List.iter (fun (vgpu, attached, legacy) ->
      if
        Db.is_valid_ref __context legacy
        && Db.PCI.get_host ~__context ~self:legacy = host
      then (
        debug
          "%s: VGPU %s of VM %s migrated to VF %s; setting attached_PCI from %s"
          __FUNCTION__ (Ref.string_of vgpu) (Ref.string_of vm)
          (Ref.string_of legacy) (Ref.string_of attached) ;
        Db.VGPU.set_attached_PCI ~__context ~self:vgpu ~value:legacy
      )
  )

let restore_legacy_pcis ~__context ~vm =
  let still_held pci =
    Db.is_valid_ref __context pci
    && List.mem vm (Db.PCI.get_attached_VMs ~__context ~self:pci)
  in
  diverged_legacy_pcis ~__context ~vm
  |> List.iter (fun (vgpu, attached, _) ->
      if still_held attached then (
        debug "%s: restoring PCI %s of VGPU %s for VM %s" __FUNCTION__
          (Ref.string_of attached) (Ref.string_of vgpu) (Ref.string_of vm) ;
        Db.VGPU.set_PCI ~__context ~self:vgpu ~value:attached
      )
  )

let reserve_free_virtual_function ~__context vm impl pf =
  let host = Db.PCI.get_host ~__context ~self:pf in
  let rec get retry =
    match Pciops.reserve_free_virtual_function ~__context vm pf with
    | Some vf ->
        vf
    | None when retry ->
        ( match impl with
        | `mxgpu ->
            Helpers.call_api_functions ~__context @@ fun rpc session_id ->
            Client.Client.Host.mxgpu_vf_setup ~rpc ~session_id ~host
        | `nvidia_sriov ->
            Helpers.call_api_functions ~__context @@ fun rpc session_id ->
            Client.Client.Host.nvidia_vf_setup ~rpc ~session_id ~host ~pf
              ~enable:true
        | _other ->
            let vm_ref = Ref.string_of vm in
            let pf_ref = Ref.string_of pf in
            Helpers.internal_error
              "Unexpected GPU implementation vm=%s pf=%s (%s)" vm_ref pf_ref
              __LOC__
        ) ;
        get false
    | None ->
        (* This probably means that our capacity checking went wrong! *)
        Helpers.internal_error "No free virtual function found"
  in
  match impl with
  | `nvidia_sriov ->
      (* Always call the setup function. If we are coming out of
       * pass-through, xapi assumes the VFs are active but they are not - so
       * activate them. The setup function itself avoids unnecessary
       * work *)
      Helpers.call_api_functions ~__context @@ fun rpc session_id ->
      Client.Client.Host.nvidia_vf_setup ~rpc ~session_id ~host ~pf ~enable:true ;
      get false
  | _ ->
      get true

let add_vgpus_to_vm ~__context host vm vgpus =
  debug "vGPUs allocated to VM (%s) are: %s" (Ref.string_of vm)
    (List.map (fun vgpu -> Ref.string_of vgpu.vgpu_ref) vgpus
    |> String.concat ";"
    ) ;
  List.iter
    (fun vgpu ->
      match vgpu.requires_passthrough with
      | Some `PF ->
          debug "Creating passthrough VGPUs" ;
          let pgpu =
            List.assoc vgpu.vgpu_ref
              (allocate_vgpu_to_gpu ~__context vm host vgpu)
          in
          let pci = Db.PGPU.get_PCI ~__context ~self:pgpu in
          add_pcis_to_vm ~__context host vm vgpu pci
      | Some `VF ->
          Pool_features.assert_enabled ~__context ~f:Features.VGPU ;
          debug "Creating SR-IOV VGPUs" ;
          let pgpu =
            List.assoc vgpu.vgpu_ref
              (allocate_vgpu_to_gpu ~__context vm host vgpu)
          in
          let impl =
            Db.VGPU.get_type ~__context ~self:vgpu.vgpu_ref |> fun self ->
            Db.VGPU_type.get_implementation ~__context ~self
          in
          Db.PGPU.get_PCI ~__context ~self:pgpu
          |> reserve_free_virtual_function ~__context vm impl
          |> assign_virtual_function ~__context host vm vgpu
      | None ->
          Pool_features.assert_enabled ~__context ~f:Features.VGPU ;
          debug "Creating virtual VGPUs" ;
          ignore (allocate_vgpu_to_gpu ~__context vm host vgpu)
    )
    vgpus

(* The two functions below are the main entry points of this module *)

(* Note that this function is called from Message_forwarding.allocate_vm_to_host,
 * only on the pool master, and with the global lock held. We therefore do not
 * need any further locking in any of the functions above, where resources are
 * reserved. *)
let create_vgpus ~__context host (vm, vm_r) hvm =
  let vgpus = vgpus_of_vm ~__context vm_r in
  if vgpus <> [] && not hvm then
    raise
      (Api_errors.Server_error
         ( Api_errors.feature_requires_hvm
         , ["vGPU- and GPU-passthrough needs HVM"]
         )
      ) ;
  add_vgpus_to_vm ~__context host vm vgpus

(* This function is called from Xapi_xenops, after forwarding, so possibly on a slave. *)
let list_pcis_for_passthrough ~__context ~vm :
    (int * (int * int * int * int)) list =
  let pcis_of_vgpu = function
    | vgpu when vgpu = Ref.null ->
        None
    | vgpu when not (Db.is_valid_ref __context vgpu) ->
        None
    | vgpu ->
        (* The GPU PCI devices that xapi manages may have dependencies *)
        let pci = Db.VGPU.get_attached_PCI ~__context ~self:vgpu in
        let dependent_pcis = Db.PCI.get_dependencies ~__context ~self:pci in
        pci :: dependent_pcis
        |> List.map (Pciops.pcidev_of_pci ~__context)
        (* Add a hotplug ordering (see pcidevs_of_pci) *)
        |> List.sort compare
        |> List.mapi (fun i pci -> (i, pci))
        |> fun devs -> Some devs
  in
  try
    Db.VM.get_VGPUs ~__context ~self:vm
    |> List.filter_map pcis_of_vgpu
    |> List.concat
  with _ -> []
