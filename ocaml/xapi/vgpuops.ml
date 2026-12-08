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

(* [refusals] are the reasons the candidate PGPUs gave. When the best of them
   says more than "no PGPU could host it", that is the error raised, so that
   the operator is told about a type conflict rather than sent to look for
   capacity. A full PGPU, or an internal failure, is what the generic errors
   already say, and they are kept for those.

   A whole PGPU passed through can share the card with nothing, so for it a
   PGPU running anything at all is simply in use: that is reported as the
   PGPU being full, not as a type conflict. *)
let fail_creation ?(refusals = []) vm vgpu =
  let refusals =
    match vgpu.requires_passthrough with
    | Some `PF ->
        List.map
          (function
            | Vgpu_refusal.Type_incompatible_with_running {pgpu; vgpu_type; _}
              ->
                Vgpu_refusal.Insufficient_capacity {pgpu; vgpu_type}
            | r ->
                r
            )
          refusals
    | None | Some `VF ->
        refusals
  in
  match Vgpu_refusal.best_refusal refusals with
  | Some
      ( ( Vgpu_refusal.Type_incompatible_with_running _
        | Vgpu_refusal.Type_not_enabled _
        | Vgpu_refusal.Type_not_supported _ ) as r
      ) ->
      raise (Vgpu_refusal.to_api_error r)
  | Some
      ( Vgpu_refusal.Insufficient_capacity _
      | Vgpu_refusal.Group_contains_no_pgpus _
      | Vgpu_refusal.Unexpected _ )
  | None -> (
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
  )

let allocate_vgpu_to_gpu ?(dry_run = false) ?(pre_allocate_list = [])
    ?(placement = Xapi_gpu_partition.Unplaced) ~__context vm host vgpu =
  (* Get all pGPU from the host *)
  let available_pgpus = Db.Host.get_PGPUs ~__context ~self:host in
  (* Get all pGPU from the required groups *)
  let compatible_pgpus =
    Db.GPU_group.get_PGPUs ~__context ~self:vgpu.gpu_group_ref
  in
  let vgpu_type = Db.VGPU.get_type ~__context ~self:vgpu.vgpu_ref in
  (* A VGPU that kept its partition when its VM was suspended resumes on it,
     on its host, or not at all: there a PGPU has room for it only if that
     partition is one of its own. On another host it is placed as any VGPU
     is, and the partition it kept is given up once it runs there *)
  let kept =
    Xapi_gpu_partition.kept_partition_on ~__context ~self:vgpu.vgpu_ref ~host
  in
  let remaining_capacity ~self =
    match kept with
    | None ->
        Xapi_pgpu_helpers.get_remaining_capacity_internal ~__context
          ~pre_allocate_list ~self ~vgpu_type
    | Some kept ->
        Xapi_pgpu_helpers.get_remaining_capacity_returning ~__context
          ~pre_allocate_list ~self ~vgpu_type ~vgpu:vgpu.vgpu_ref ~kept
  in
  (* Make a asso list as follows
   * [(p1,capacity1);(p2,capacity2)...] *)
  let pgpu_capacity_assoc, refusals =
    Listext.intersect compatible_pgpus available_pgpus
    |> List.filter (fun pgpu ->
        Xapi_gpumon.Nvidia.vgpu_pgpu_are_compatible ~__context ~pgpu
          ~vgpu:vgpu.vgpu_ref
    )
    (* Keep the pGPUs with capacity, and the reason each of the others gave *)
    |> List.partition_map (fun self ->
        match remaining_capacity ~self with
        | Ok capacity when capacity > 0L ->
            Either.Left (self, capacity)
        | Ok _ ->
            Either.Right None
        | Error r ->
            debug "VM %s: PGPU %s cannot host VGPU %s of type %s: %s"
              (Ref.string_of vm) (Ref.string_of self)
              (Ref.string_of vgpu.vgpu_ref)
              (Ref.string_of vgpu_type) (Vgpu_refusal.to_string r) ;
            Either.Right (Some r)
    )
    |> fun (with_capacity, refusals) ->
    (with_capacity, List.filter_map Fun.id refusals)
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
      fail_creation ~refusals vm vgpu
  | hd :: _ when dry_run ->
      (vgpu.vgpu_ref, hd) :: pre_allocate_list
  | candidates ->
      (* The PGPU is chosen before the partition, so a PGPU on which the
         placement policy finds none gives way to the next one, in the same
         order. Admission counts partitions with the policy's own reader, so
         this is not expected to happen. *)
      let rec book = function
        | [] ->
            (* Refused before anything is released: a VGPU being moved still
               holds its source partition, and the caller's clear_reservations
               drops the card-level reservation made below. *)
            fail_creation vm vgpu
        | pgpu :: rest -> (
            Db.VGPU.set_scheduled_to_be_resident_on ~__context
              ~self:vgpu.vgpu_ref ~value:pgpu ;
            (* Lock-free form: this inherits the caller's lock context,
               exactly as the card-level line above does. See the note on
               create_vgpus. *)
            match
              Xapi_gpu_partition.reserve_nolock ~__context ~self:vgpu.vgpu_ref
                placement
            with
            | Xapi_gpu_partition.Not_placed | No_partition_needed | Reserved _
              ->
                (vgpu.vgpu_ref, pgpu) :: pre_allocate_list
            | No_free_partition ->
                debug
                  "VM %s: VGPU %s: no partition booked on PGPU %s; %d PGPUs \
                   left"
                  (Ref.string_of vm)
                  (Ref.string_of vgpu.vgpu_ref)
                  (Ref.string_of pgpu) (List.length rest) ;
                book rest
          )
      in
      book candidates

(* Take a PCI device and assign it to the VM *)
let add_pcis_to_vm ~__context _host vm vgpu pci =
  Db.VGPU.set_PCI ~__context ~self:vgpu.vgpu_ref ~value:pci ;
  (* Add a platform key to the VM if any of the PCIs are integrated GPUs;
   * otherwise remove the key. *)
  Db.VM.remove_from_platform ~__context ~self:vm
    ~key:Xapi_globs.igd_passthru_key ;
  let _, pci_bus, _, _ = Pciops.pcidev_of_pci ~__context pci in
  if pci_bus = 0 && Xapi_pci_helpers.igd_is_whitelisted ~__context pci then
    Db.VM.add_to_platform ~__context ~self:vm ~key:Xapi_globs.igd_passthru_key
      ~value:"true"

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

let add_vgpus_to_vm ?placement ~__context host vm vgpus =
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
              (allocate_vgpu_to_gpu ?placement ~__context vm host vgpu)
          in
          let pci = Db.PGPU.get_PCI ~__context ~self:pgpu in
          add_pcis_to_vm ~__context host vm vgpu pci
      | Some `VF ->
          Pool_features.assert_enabled ~__context ~f:Features.VGPU ;
          debug "Creating SR-IOV VGPUs" ;
          let pgpu =
            List.assoc vgpu.vgpu_ref
              (allocate_vgpu_to_gpu ?placement ~__context vm host vgpu)
          in
          let impl =
            Db.VGPU.get_type ~__context ~self:vgpu.vgpu_ref |> fun self ->
            Db.VGPU_type.get_implementation ~__context ~self
          in
          Db.PGPU.get_PCI ~__context ~self:pgpu
          |> reserve_free_virtual_function ~__context vm impl
          |> add_pcis_to_vm ~__context host vm vgpu
      | None ->
          Pool_features.assert_enabled ~__context ~f:Features.VGPU ;
          debug "Creating virtual VGPUs" ;
          ignore (allocate_vgpu_to_gpu ?placement ~__context vm host vgpu)
    )
    vgpus

(* The two functions below are the main entry points of this module *)

(* Note that this function is called from Message_forwarding.allocate_vm_to_host,
 * only on the pool master, and with the global lock held. We therefore do not
 * need any further locking in any of the functions above, where resources are
 * reserved. *)
let create_vgpus ?placement ~__context host (vm, vm_r) hvm =
  let vgpus = vgpus_of_vm ~__context vm_r in
  if vgpus <> [] && not hvm then
    raise
      (Api_errors.Server_error
         ( Api_errors.feature_requires_hvm
         , ["vGPU- and GPU-passthrough needs HVM"]
         )
      ) ;
  add_vgpus_to_vm ?placement ~__context host vm vgpus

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
        let pci = Db.VGPU.get_PCI ~__context ~self:vgpu in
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

(* Reserving a host for a VM (create_vgpus -> add_pcis_to_vm) writes the
   destination's PCI function into VGPU.PCI of each SR-IOV vGPU before the VM
   has moved. If the migration then fails, VGPU.PCI must name the function the
   VM is still using; otherwise it disagrees with VM.attached_PCIs and every
   later migration, suspend and checkpoint is refused with
   VM_HAS_PCI_ATTACHED. *)

type saved_pcis = (API.ref_VGPU * API.ref_PCI) list

(* Neither save_pcis nor restore_saved_pcis raises: they run on the path
   that clears a failed reservation, which must always complete. *)
let save_pcis ~__context ~vm =
  try
    Db.VM.get_VGPUs ~__context ~self:vm
    |> List.map (fun vgpu -> (vgpu, Db.VGPU.get_PCI ~__context ~self:vgpu))
  with e ->
    warn "%s: VM %s: %s" __FUNCTION__ (Ref.string_of vm) (Printexc.to_string e) ;
    []

let set_pcis ~__context ~vm pcis =
  List.iter
    (fun (vgpu, pci) ->
      if
        Db.is_valid_ref __context vgpu
        && Db.VGPU.get_PCI ~__context ~self:vgpu <> pci
      then (
        debug "%s: VGPU %s of VM %s back to PCI %s" __FUNCTION__
          (Ref.string_of vgpu) (Ref.string_of vm) (Ref.string_of pci) ;
        Db.VGPU.set_PCI ~__context ~self:vgpu ~value:pci
      )
    )
    pcis

let restore_saved_pcis ~__context ~vm saved =
  try set_pcis ~__context ~vm saved
  with e ->
    warn "%s: VM %s: %s" __FUNCTION__ (Ref.string_of vm) (Printexc.to_string e)

let source_vfs ~__context ~vm ~host attached =
  let local_pcis =
    Db.Host.get_PCIs ~__context ~self:host
    |> List.filter_map (fun pci ->
        try
          Some
            ( Db.PCI.get_pci_id ~__context ~self:pci
              |> Xenops_interface.Pci.address_of_string
            , pci
            )
        with _ -> None
    )
  in
  (* Only NVIDIA SR-IOV: xenopsd reports a function for no other vGPU, and
     only these are exempt from the VM_HAS_PCI_ATTACHED check. *)
  Db.VM.get_VGPUs ~__context ~self:vm
  |> List.filter (fun vgpu ->
      Db.VGPU.get_type ~__context ~self:vgpu |> fun self ->
      Db.VGPU_type.get_implementation ~__context ~self = `nvidia_sriov
  )
  |> List.filter_map (fun vgpu ->
      let device = Db.VGPU.get_device ~__context ~self:vgpu in
      let skip why =
        warn "%s: VGPU %s (device %s) of VM %s: %s; not restored" __FUNCTION__
          (Ref.string_of vgpu) device (Ref.string_of vm) why ;
        None
      in
      match List.assoc_opt device attached with
      | Some (Some address) -> (
        match List.assoc_opt address local_pcis with
        | Some pci ->
            Some (vgpu, pci)
        | None ->
            skip "xenopsd names a function that is not on this host"
      )
      | Some None ->
          skip "xenopsd reports no function"
      | None ->
          skip "xenopsd does not know the vGPU"
  )

let with_vfs_restored_unless_moved ~__context ~vm ~read_attached f =
  let moved = ref false in
  try f ~mark_moved:(fun () -> moved := true)
  with e ->
    Backtrace.is_important e ;
    ( if not !moved then
        try
          let host = Helpers.get_localhost ~__context in
          (* The failure path may already have shut the VM down, which
             clears VGPU.PCI; only a VM still running here is restored. *)
          let still_running_here =
            Db.is_valid_ref __context vm
            && Db.VM.get_resident_on ~__context ~self:vm = host
            &&
            match Db.VM.get_power_state ~__context ~self:vm with
            | `Running | `Paused ->
                true
            | _ ->
                false
          in
          if still_running_here then
            read_attached ()
            |> source_vfs ~__context ~vm ~host
            |> set_pcis ~__context ~vm
        with e' ->
          (* Never let the restore hide why the migration failed. *)
          warn "%s: VGPU PCIs of VM %s not restored: %s" __FUNCTION__
            (Ref.string_of vm) (Printexc.to_string e')
    ) ;
    raise e
