(*
 * Copyright (C) 2006-2009 Citrix Systems Inc.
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
(**
 * @group Virtual-Machine Management
*)

open Client
module Listext = Xapi_stdext_std.Listext.List

module D = Debug.Make (struct let name = "xapi_vm_snapshot" end)

module Xs = Ezxenstore_core.Xenstore
open D

(******************************************************************************)
(* Crash-consistant snapshot                                                  *)
(******************************************************************************)
let snapshot ~__context ~vm ~new_name ~ignore_vdis =
  debug "Snapshot: begin" ;
  TaskHelper.set_cancellable ~__context ;
  Xapi_vmss.show_task_in_xencenter ~__context ~vm ;
  let res =
    Xapi_vm_clone.clone Xapi_vm_clone.Disk_op_snapshot ~__context ~vm ~new_name
      ~ignore_vdis
  in
  debug "Snapshot: end" ; res

(******************************************************************************)
(* Quiesced snapshot                                                          *)
(******************************************************************************)
(* xenstore paths *)
let control_path ~xs ~domid x = xs.Xs.getdomainpath domid ^ "/control/" ^ x

let snapshot_path ~xs ~domid x =
  xs.Xs.getdomainpath domid ^ "/control/snapshot/" ^ x

let snapshot_cleanup_path ~xs ~domid =
  xs.Xs.getdomainpath domid ^ "/control/snapshot"

(* check if [flag] is set in the control_path of the VM [vm]. This looks like
   this code is a kind of duplicate of the one in {!xal.ml}, {!events.ml} and
   {!xapi_guest_agent.ml} which are looking dynamically if there is a change in
   this part of the VM's xenstore tree. However, at the moment always allowing
   the operation and checking if it is enabled when it is triggered is
   sufficient. *)
let is_flag_set ~xs ~flag ~domid ~vm =
  try xs.Xs.read (control_path ~xs ~domid flag) = "1"
  with e ->
    debug "Exception while reading %s flag of VM %s (domain %i): %s" flag
      (Ref.string_of vm) domid (Printexc.to_string e) ;
    false

(* we want to compare the integer at the end of a common string, ie. strings as
   x="/local/..../3" and y="/local/.../12". The result should be x < y. *)
let compare_snapid_chunks s1 s2 =
  if String.length s1 <> String.length s2 then
    String.length s1 - String.length s2
  else
    compare s1 s2

(******************************************************************************)
(* Checkpoint                                                                 *)
(******************************************************************************)
let checkpoint ~__context ~vm ~new_name =
  Xapi_vmss.show_task_in_xencenter ~__context ~vm ;
  let power_state = Db.VM.get_power_state ~__context ~self:vm in
  let snapshot_info = ref [] in
  (* live-suspend the VM if the VM is running *)
  ( if power_state = `Running then
      try
        (* Save the state of the vm *)
        snapshot_info :=
          Xapi_vm_clone.snapshot_info ~power_state ~is_a_snapshot:true ;
        (* Get all the VM's VDI's except CD's *)
        let vbds = Db.VM.get_VBDs ~__context ~self:vm in
        let vbds =
          List.filter (fun x -> Db.VBD.get_type ~__context ~self:x <> `CD) vbds
        in
        let vdis =
          List.map (fun self -> Db.VBD.get_VDI ~__context ~self) vbds
        in
        (* Get SR of each VDI *)
        let vdi_sr =
          List.filter_map
            (fun vdi ->
              try Some (Db.VDI.get_SR ~__context ~self:vdi) with _ -> None
            )
            vdis
        in
        let vdi_sr = Listext.setify vdi_sr in
        let sr_records =
          List.map
            (fun self -> Db.SR.get_record_internal ~__context ~self)
            vdi_sr
        in
        (* Check if SR has snapshot feature *)
        let sr_has_snapshot_feature sr =
          Smint.Feature.(has_capability Vdi_snapshot)
            (Xapi_sr_operations.features_of_sr ~__context sr)
        in
        List.iter
          (fun sr ->
            if not (sr_has_snapshot_feature sr) then
              raise
                Api_errors.(
                  Server_error (sr_operation_not_supported, [Ref.string_of vm])
                )
          )
          sr_records ;
        (* suspend the VM *)
        Xapi_gpumon.update_vgpu_metadata ~__context ~vm ;
        Xapi_xenops.suspend ~__context ~self:vm
      with Api_errors.Server_error (_, _) as e -> raise e
  ) ;
  (* snapshot the disks and the suspend VDI *)
  let snap, err =
    if not (TaskHelper.is_cancelling ~__context) then
      try
        ( Some
            (Xapi_vm_clone.clone Xapi_vm_clone.Disk_op_checkpoint ~__context ~vm
               ~new_name ~snapshot_info_record:!snapshot_info
            )
        , None
        )
      with e -> (None, Some e)
    else
      (None, None)
  in
  (* restore the power state of the VM *)
  if power_state = `Running then (
    debug "Performing a slow resume" ;
    Xapi_xenops.resume ~__context ~self:vm ~start_paused:false ~force:false
  ) ;
  match snap with
  | None -> (
    match err with
    | None ->
        TaskHelper.raise_cancelled ~__context
    | Some (Api_errors.Server_error (x, _)) when x = Api_errors.task_cancelled
      ->
        TaskHelper.raise_cancelled ~__context
    | Some e ->
        raise e
  )
  | Some snap ->
      snap

(********************************************************************************)
(*                        Revert                                                *)
(********************************************************************************)

(* The following code have to run on the master as it manipulates the DB cache directly. *)
let copy_vm_fields ~__context ~metadata ~dst ~do_not_copy ~overrides =
  if not (Pool_role.is_master ()) then
    Helpers.internal_error
      "copy_vm_fields: Aborting because the host is not master" ;
  debug "copying metadata into %s" (Ref.string_of dst) ;
  let db = Context.database_of __context in
  let module DB =
    Xapi_database.Db_interface_compat.OfCached
      (( val Xapi_database.Db_cache.get db
           : Xapi_database.Db_interface.DB_ACCESS2
         )) in
  List.iter
    (fun (key, value) ->
      let value = Option.value ~default:value (List.assoc_opt key overrides) in
      if not (List.mem key do_not_copy) then
        try DB.write_field db Db_names.vm (Ref.string_of dst) key value
        with Db_exn.DBCache_NotFound ("missing column", _, name) ->
          warn
            "%s: ignoring field '%s'. VM records do not contain it. The \
             snapshot was probably created before the field was removed."
            __FUNCTION__ name
    )
    metadata

let safe_destroy_vbd ~__context ~rpc ~session_id vbd =
  if Db.is_valid_ref __context vbd then
    Client.VBD.destroy ~rpc ~session_id ~self:vbd

let safe_destroy_vif ~__context ~rpc ~session_id vif =
  if Db.is_valid_ref __context vif then
    Client.VIF.destroy ~rpc ~session_id ~self:vif

let safe_destroy_vgpu ~__context ~rpc ~session_id vgpu =
  if Db.is_valid_ref __context vgpu then
    Client.VGPU.destroy ~rpc ~session_id ~self:vgpu

let safe_destroy_vdi ~__context ~rpc ~session_id vdi =
  if Db.is_valid_ref __context vdi then
    let sr = Db.VDI.get_SR ~__context ~self:vdi in
    if not (Db.SR.get_content_type ~__context ~self:sr = "iso") then
      Client.VDI.destroy ~rpc ~session_id ~self:vdi

let safe_destroy_vusb ~__context ~rpc ~session_id vusb =
  if Db.is_valid_ref __context vusb then
    Client.VUSB.destroy ~rpc ~session_id ~self:vusb

let with_vdis_on_error ~vdis f = try f () with e -> Error (e, vdis)

let ( let@ ) f x = f x

(* Revert the VBDs of a VM to have the contents of the snapshot and copy the
   VIFs from a snapshot VM to the VM. This operation destroys the data of the
   dest VM. *)

type cloned = {
    disks: ([`VBD] Ref.t * API.ref_VDI * bool) list
  ; cds: ([`VBD] Ref.t * API.ref_VDI * bool) list
  ; suspend_VDI: [`VDI] Ref.t
}

module VDISet = Set.Make (struct
  type t = [`VDI] Ref.t

  let compare = Ref.compare
end)

module VBDSet = Set.Make (struct
  type t = [`VBD] Ref.t

  let compare = Ref.compare
end)

(* After [snapshot_disk] of a snapshot of [vm] has been cloned into a new disk
   of [vm], return the VDIs whose snapshot_of must move from [previous] (the
   old snapshot_of of [snapshot_disk]) to the new disk.

   Only VDIs that belong to [vm] may move. Updating every VDI that has
   [previous] would join the snapshots of unrelated VMs, for example all those
   with a null snapshot_of, to this VM's disk. A later revert of one of those
   VMs then does not find its own disk pointed at, and leaves it in the SR
   (CA-434073).

   - [previous] is a disk of [vm] that the revert replaced: every snapshot of
     that disk now refers to the new disk, except the disks of snapshots of
     other VMs.
   - otherwise: only the snapshot disks of [vm] that share [previous]. A null
     [previous] matches nothing but [snapshot_disk]. *)
let vdis_to_repoint ~__context ~vm ~snapshot_disk ~previous ~replaced_disks =
  let snapshot_owners vdi =
    Db.VDI.get_VBDs ~__context ~self:vdi
    |> List.filter_map (fun vbd ->
        let owner = Db.VBD.get_VM ~__context ~self:vbd in
        if
          Db.is_valid_ref __context owner
          && Db.VM.get_is_a_snapshot ~__context ~self:owner
        then
          Some (Db.VM.get_snapshot_of ~__context ~self:owner)
        else
          None
    )
  in
  let pointing_at_previous () =
    let open Xapi_database.Db_filter_types in
    Db.VDI.get_refs_where ~__context
      ~expr:(Eq (Field "snapshot_of", Literal (Ref.string_of previous)))
  in
  let others =
    if previous = Ref.null then
      []
    else if VDISet.mem previous replaced_disks then
      pointing_at_previous ()
      |> List.filter (fun vdi ->
          List.for_all (fun of_vm -> of_vm = vm) (snapshot_owners vdi)
      )
    else
      pointing_at_previous ()
      |> List.filter (fun vdi -> List.mem vm (snapshot_owners vdi))
  in
  VDISet.of_list (snapshot_disk :: others) |> VDISet.elements

let revert_vbds ~__context ~rpc ~session_id ~snapshot ~vm =
  let get_snapshot_of vdi = Db.VDI.get_snapshot_of ~__context ~self:vdi in

  let disks_of_vbds vbds =
    vbds
    |> VBDSet.to_seq
    |> Seq.map (fun vbd -> Db.VBD.get_VDI ~__context ~self:vbd)
    |> VDISet.of_seq
  in

  let snap_VBDs_disk, snap_VBDs_CD =
    Db.VM.get_VBDs ~__context ~self:snapshot
    |> VBDSet.of_list
    |> VBDSet.partition (fun vbd -> Db.VBD.get_type ~__context ~self:vbd = `Disk)
  in
  let snap_suspend_VDI = Db.VM.get_suspend_VDI ~__context ~self:snapshot in
  let snap_disks_all = disks_of_vbds snap_VBDs_disk in
  let snap_disks_snapshot_of = VDISet.map get_snapshot_of snap_disks_all in

  let vm_VBDs_all = Db.VM.get_VBDs ~__context ~self:vm |> VBDSet.of_list in
  let vm_VBDs_disk =
    (* Filter VBDs to ensure that we don't read empty CDROMs *)
    VBDSet.filter
      (fun vbd -> Db.VBD.get_type ~__context ~self:vbd = `Disk)
      vm_VBDs_all
  in
  let vm_disks_all = disks_of_vbds vm_VBDs_disk in

  let vm_suspend_VDI =
    Db.VM.get_suspend_VDI ~__context ~self:vm |> VDISet.singleton
  in

  if VDISet.cardinal snap_disks_all <> 0 then
    debug "%s: trying to revert VDIs using VDI.revert" __FUNCTION__ ;

  let snap_disks_reverted =
    VDISet.filter
      (fun snapshot ->
        try
          Client.VDI.revert ~rpc ~session_id ~snapshot ;
          true
        with
        | Api_errors.(Server_error (e, _))
        when e = Api_errors.sr_operation_not_supported
             || e = Api_errors.unimplemented_in_sm_backend
        ->
          false
      )
      snap_disks_all
  in

  let vm_disks_already_reverted =
    VDISet.map get_snapshot_of snap_disks_reverted
  in

  let vm_disks_without_snapshot =
    let ( --- ) = VDISet.diff in
    vm_disks_all --- snap_disks_snapshot_of
  in

  let vm_disks_to_be_destroyed =
    let ( --- ) = VDISet.diff in
    let ( +++ ) = VDISet.union in

    vm_disks_all
    (* Disks without snapshot are left unattached after the revert is complete. *)
    --- vm_disks_without_snapshot
    --- vm_disks_already_reverted
    +++ vm_suspend_VDI
  in

  let filter_vbds_from_vdis vbds vdis =
    vbds
    |> VBDSet.filter (fun vbd ->
        VDISet.mem (Db.VBD.get_VDI ~__context ~self:vbd) vdis
    )
  in

  let vm_vbds_to_be_destroyed = vm_VBDs_all in

  let snap_VBDs_reverted =
    filter_vbds_from_vdis snap_VBDs_disk snap_disks_reverted
  in

  let reverted_disks =
    let snap_VBDs_reverted = VBDSet.elements snap_VBDs_reverted in
    List.map
      (fun self ->
        let vdi = Db.VBD.get_VDI ~__context ~self |> get_snapshot_of in
        (self, vdi, false)
      )
      snap_VBDs_reverted
  in

  (*
     snap VBDs (disk)
   - snap VBDs from reverted disks
   = snap VBDs to be cloned
   *)
  let snap_VBDs_to_be_cloned =
    let ( --- ) = VBDSet.diff in
    snap_VBDs_disk --- snap_VBDs_reverted |> VBDSet.elements
  in
  (* Collect the VDIs to repoint at each clone before destroying any disk: an
     SR.scan that runs after the destroy resets the snapshot_of of the
     snapshot disks that pointed at a destroyed disk to null. *)
  let to_repoint =
    List.map
      (fun vbd ->
        let snapshot_disk = Db.VBD.get_VDI ~__context ~self:vbd in
        vdis_to_repoint ~__context ~vm ~snapshot_disk
          ~previous:(get_snapshot_of snapshot_disk)
          ~replaced_disks:vm_disks_to_be_destroyed
      )
      snap_VBDs_to_be_cloned
  in
  if
    VBDSet.cardinal vm_vbds_to_be_destroyed <> 0
    || VDISet.cardinal vm_disks_to_be_destroyed <> 0
  then
    debug "%s: Cleaning up the old VBDs and VDIs to have more free space"
      __FUNCTION__ ;
  VBDSet.iter
    (safe_destroy_vbd ~__context ~rpc ~session_id)
    vm_vbds_to_be_destroyed ;
  VDISet.iter
    (safe_destroy_vdi ~__context ~rpc ~session_id)
    vm_disks_to_be_destroyed ;
  TaskHelper.set_progress ~__context 0.2 ;
  if snap_VBDs_to_be_cloned <> [] then
    debug "%s: Cloning the snapshotted disks" __FUNCTION__ ;

  let driver_params = Xapi_vm_clone.make_driver_params () in
  let cloned_disks =
    (* the list of cloned VDIs maintains the order of the VBDs given, use this
       to correlate the VDI with the original VDI before the clone *)
    let cloned =
      Xapi_vm_clone.safe_clone_disks rpc session_id Xapi_vm_clone.Disk_op_clone
        ~__context snap_VBDs_to_be_cloned driver_params
    in
    List.combine cloned to_repoint
  in
  let destroy_vdis_on_error =
    List.filter_map
      (fun ((_, vdi, on_error_delete), _) ->
        if on_error_delete then
          Some vdi
        else
          None
      )
      cloned_disks
  in
  let@ () = with_vdis_on_error ~vdis:destroy_vdis_on_error in
  let cloned_CDs =
    let snap_VBDs_CD = VBDSet.elements snap_VBDs_CD in
    Xapi_vm_clone.safe_clone_disks rpc session_id Xapi_vm_clone.Disk_op_clone
      ~__context snap_VBDs_CD driver_params
  in
  TaskHelper.set_progress ~__context 0.5 ;
  if cloned_disks <> [] then
    debug "%s: Updating the snapshot_of fields for relevant VDIs" __FUNCTION__ ;

  List.iter
    (fun ((_, cloned_disk, _), vdis) ->
      List.iter
        (fun self ->
          if Db.is_valid_ref __context self then
            Db.VDI.set_snapshot_of ~__context ~self ~value:cloned_disk
        )
        vdis
    )
    cloned_disks ;
  debug "Cloning the suspend VDI if needed" ;
  let cloned_suspend_VDI =
    if snap_suspend_VDI = Ref.null then
      Ref.null
    else
      Xapi_vm_clone.clone_single_vdi rpc session_id Xapi_vm_clone.Disk_op_clone
        ~__context snap_suspend_VDI driver_params
  in
  let destroy_vdis_on_error = cloned_suspend_VDI :: destroy_vdis_on_error in
  let@ () = with_vdis_on_error ~vdis:destroy_vdis_on_error in
  let vbds_to_copy = List.map fst cloned_disks @ cloned_CDs @ reverted_disks in
  TaskHelper.set_progress ~__context 0.6 ;
  if vbds_to_copy <> [] then debug "%s: Copying the VBDs" __FUNCTION__ ;
  let (_ : [`VBD] Ref.t list) =
    List.map
      (fun (vbd, vdi, _) -> Xapi_vbd_helpers.copy ~__context ~vm ~vdi vbd)
      vbds_to_copy
  in
  debug "Update the suspend_VDI" ;
  Db.VM.set_suspend_VDI ~__context ~self:vm ~value:cloned_suspend_VDI ;
  Ok destroy_vdis_on_error

let update_vifs_vbds_vgpus_and_vusbs ~__context ~snapshot ~vm =
  let snap_VIFs = Db.VM.get_VIFs ~__context ~self:snapshot in
  let snap_VGPUs = Db.VM.get_VGPUs ~__context ~self:snapshot in
  let vm_VIFs = Db.VM.get_VIFs ~__context ~self:vm in
  let vm_VGPUs = Db.VM.get_VGPUs ~__context ~self:vm in
  let vm_VUSBs = Db.VM.get_VUSBs ~__context ~self:vm in

  (* clone all the disks of the snapshot *)
  Helpers.call_api_functions ~__context (fun rpc session_id ->
      let ( let* ) = Result.bind in
      let destroy_error_vdis =
        let* new_vdis = revert_vbds ~__context ~rpc ~session_id ~snapshot ~vm in
        let@ () = with_vdis_on_error ~vdis:new_vdis in
        TaskHelper.set_progress ~__context 0.7 ;
        debug "Cleaning up the old VIFs" ;
        List.iter (safe_destroy_vif ~__context ~rpc ~session_id) vm_VIFs ;
        debug "Setting up the new VIFs" ;
        let (_ : [`VIF] Ref.t list) =
          List.map
            (fun vif ->
              Xapi_vif_helpers.copy ~__context ~vm ~preserve_mac_address:true
                vif
            )
            snap_VIFs
        in
        TaskHelper.set_progress ~__context 0.8 ;
        debug "Cleaning up the old VUSBs" ;
        (* As snapshot is not allowed when vm has VUSBs, so no need to set up
           new VUSBs.*)
        List.iter (safe_destroy_vusb ~__context ~rpc ~session_id) vm_VUSBs ;
        debug "Cleaning up the old VGPUs" ;
        List.iter (safe_destroy_vgpu ~__context ~rpc ~session_id) vm_VGPUs ;
        debug "Setting up the new VGPUs" ;
        let (_ : [`VGPU] Ref.t list) =
          List.map (fun vgpu -> Xapi_vgpu.copy ~__context ~vm vgpu) snap_VGPUs
        in
        TaskHelper.set_progress ~__context 0.9 ;
        Ok ()
      in
      match destroy_error_vdis with
      | Ok () ->
          ()
      | Error (e, vdis) ->
          error
            "Error while updating the new VBD, VDI, VIF and VGPU records. \
             Cleaning up the cloned VDIs." ;
          List.iter (safe_destroy_vdi ~__context ~rpc ~session_id) vdis ;
          raise e
  )

let update_guest_metrics ~__context ~vm ~snapshot =
  let snap_gm = Db.VM.get_guest_metrics ~__context ~self:snapshot in
  let vm_gm = Db.VM.get_guest_metrics ~__context ~self:vm in
  debug "Reverting the guest metrics" ;
  if Db.is_valid_ref __context vm_gm then
    Db.VM_guest_metrics.destroy ~__context ~self:vm_gm ;
  if Db.is_valid_ref __context snap_gm then
    let new_gm = Xapi_vm_helpers.copy_guest_metrics ~__context ~vm:snapshot in
    Db.VM.set_guest_metrics ~__context ~self:vm ~value:new_gm

let update_metrics ~__context ~vm ~snapshot =
  let snap_m = Db.VM.get_metrics ~__context ~self:snapshot in
  let vm_m = Db.VM.get_metrics ~__context ~self:vm in
  debug "Reverting the metrics" ;
  if Db.is_valid_ref __context vm_m then
    Db.VM_metrics.destroy ~__context ~self:vm_m ;
  if Db.is_valid_ref __context snap_m then
    let new_m = Xapi_vm_helpers.copy_metrics ~__context ~vm:snapshot in
    Db.VM.set_metrics ~__context ~self:vm ~value:new_m

let update_parent ~__context ~vm ~snapshot =
  Db.VM.set_parent ~__context ~self:vm ~value:snapshot

let do_not_copy =
  [
    Db_names.uuid
  ; Db_names.ref
  ; Db_names.suspend_VDI
  ; Db_names.power_state
  ; Db_names.parent
  ; Db_names.current_operations
  ; Db_names.allowed_operations
  ; Db_names.metrics
  ; Db_names.guest_metrics
  ; Db_names.resident_on
  ; Db_names.domid
  ; Db_names.protection_policy
  ; Db_names.snapshot_schedule
  ; Db_names.scheduled_to_be_resident_on
  ; (* Global persistent fields should keep *)
    "snapshots"
  ; "tags"
  ; "affinity"
  ; "groups"
  ; (* Current fields should remain to get destroyed during revert process *)
    "consoles"
  ; "VBDs"
  ; "VIFs"
  ; "VGPUs"
  ; "VUSBs"
  ; "VTPMs"
  ; (* Stateful fields that will be reset anyway *)
    "power_state"
  ; (* Attached PCIs should not revert from snapshot *)
    "attached_PCIs"
  ; (* These fields have been removed from the database and cannot be loaded *)
    "is_snapshot_from_vmpp"
  ]

let overrides = [(Db_names.ha_always_run, "false")]

let extended_do_not_copy =
  [
    Db_names.name_label
  ; Db_names.is_a_snapshot
  ; Db_names.is_a_template
  ; Db_names.is_default_template
  ; Db_names.snapshot_of
  ; Db_names.snapshot_time
  ; Db_names.transportable_snapshot_id
  ; "children"
  ]
  @ do_not_copy

let domain_type_to_string = function `pv -> "pv" | `hvm -> "hvm"

(* Update the domain_type field if it does not match the HVM boot policy *)
let ensure_domain_type_is_consistent ~__context ~snap_metadata =
  let hvm_boot_policy () =
    (* XSI-828 the HVM boot policy is actually stored in the database as HVM__boot_policy
     * we keep the check for HVM_boot_policy 'just in case' *)
    let if_none f x =
      if Option.is_none x then
        f ()
      else
        x
    in
    let module List = Stdlib.List in
    List.assoc_opt "HVM__boot_policy" snap_metadata
    |> if_none (fun () -> List.assoc_opt "HVM_boot_policy" snap_metadata)
    |> if_none (fun () ->
        D.error "couldn't find HVM boot policy in snapshot metadata" ;
        raise
          Api_errors.(
            Server_error
              (invalid_value, ["snapshot_metadata:HVM__boot_policy"; "null"])
          )
    )
    |> Option.get
  in
  match Stdlib.List.assoc_opt "domain_type" snap_metadata with
  | Some "unspecified" | None ->
      let policy = hvm_boot_policy () in
      ( "domain_type"
      , domain_type_to_string
          (Xapi_vm_helpers.derive_domain_type ~hVM_boot_policy:policy)
      )
      :: List.remove_assoc "domain_type" snap_metadata
  | _ ->
      snap_metadata

(* This function has to be done on the master *)
let revert_vm_fields ~__context ~snapshot ~vm =
  let snap_metadata = Db.VM.get_snapshot_metadata ~__context ~self:snapshot in
  let post_MNR = snap_metadata <> "" in
  debug "Reverting the fields of %s to the ones of %s (%s)" (Ref.string_of vm)
    (Ref.string_of snapshot)
    ( if post_MNR then
        "post-MNR"
      else
        "pre-MNR"
    ) ;
  let snap_metadata =
    if post_MNR then
      Helpers.vm_string_to_assoc snap_metadata
    else
      Helpers.vm_string_to_assoc (Helpers.vm_to_string __context snapshot)
  in
  let do_not_copy =
    if post_MNR then
      do_not_copy
    else
      extended_do_not_copy
  in
  let snap_metadata =
    ensure_domain_type_is_consistent ~__context ~snap_metadata
  in
  copy_vm_fields ~__context ~metadata:snap_metadata ~dst:vm ~do_not_copy
    ~overrides ;
  TaskHelper.set_progress ~__context 0.1

(* See CP-40528. A snapshot is a VM record that contains the record of
   the VM at snapshot time in snapshot_metadata, including its VTPM.
   Most data is restored from snapshot_metadata. At the time the
   snapshot is taken, a copy of the VTPM is taken and this is part of
   the VM record. We want to use a copy of this VTPM. We need to make a
   copy because a snapshot can be restored multiple times and we have to
   ensure the VTPM of the snapshot remains unaltered. *)

let update_vtpm ~__context ~snapshot ~vm =
  debug "%s for VM %s (1/2)" __FUNCTION__ (Ref.string_of vm) ;
  let vtpms = Db.VM.get_VTPMs ~__context ~self:vm in
  (* destroy current VTPM, but don't fail if it doesn't exist *)
  List.iter
    (fun vtpm ->
      if Db.is_valid_ref __context vtpm then
        Xapi_vtpm.destroy ~__context ~self:vtpm
    )
    vtpms ;
  (* assign copy of snapshot VTPM to VM *)
  let _vtpms =
    Db.VM.get_VTPMs ~__context ~self:snapshot
    |> List.map (fun vtpm -> Xapi_vtpm.copy ~__context ~vM:vm vtpm)
  in
  (* A restored VTPM has a different UUID than the one that took the
     snapshot from. But there is no easy way to maintain it. In
     particular, the current VM could have a different number of VTPMs
     than the snapshot. So code can't rely on this anyway. *)
  debug "%s for VM %s (2/2)" __FUNCTION__ (Ref.string_of vm)

let revert ~__context ~snapshot ~vm =
  debug "Reverting %s to %s" (Ref.string_of vm) (Ref.string_of snapshot) ;
  (* This is destructive and relatively fast. There's no point advertising cancel since it
     	   will result in a broken VM. *)
  TaskHelper.set_not_cancellable ~__context ;
  try
    let power_state = Db.VM.get_power_state ~__context ~self:snapshot in
    update_vifs_vbds_vgpus_and_vusbs ~__context ~snapshot ~vm ;
    update_guest_metrics ~__context ~snapshot ~vm ;
    update_metrics ~__context ~snapshot ~vm ;
    update_parent ~__context ~snapshot ~vm ;
    update_vtpm ~__context ~snapshot ~vm ;
    TaskHelper.set_progress ~__context 1. ;
    Xapi_vm_lifecycle.force_state_reset ~__context ~self:vm ~value:power_state ;
    debug "VM.revert done"
  with e -> (
    error "revert failed: %s" (Printexc.to_string e) ;
    Xapi_vm_lifecycle.force_state_reset ~__context ~self:vm ~value:`Halted ;
    match e with
    | Api_errors.Server_error ("SR_BACKEND_FAILURE_44", _) as e ->
        error "Not enough space to create the new disk images" ;
        raise e
    | Api_errors.Server_error ("SR_BACKEND_FAILURE_109", _) as e ->
        error "Snapshot chain too long" ;
        raise e
    | Api_errors.Server_error (code, _) as e
      when code = Api_errors.vdi_incompatible_type ->
        raise e
    | _ ->
        raise
          (Api_errors.Server_error
             ( Api_errors.vm_revert_failed
             , [Ref.string_of snapshot; Ref.string_of vm]
             )
          )
  )

let create_vm_from_snapshot ~__context ~snapshot =
  let old_vm = Db.VM.get_snapshot_of ~__context ~self:snapshot in
  try
    (* The snapshots of the destroyed VM. A null snapshot_of names no VM:
       selecting by it would select every VM whose snapshot_of is null. *)
    let snapshots =
      if old_vm = Ref.null then
        [snapshot]
      else
        let expr =
          Xapi_database.Db_filter_types.(
            Eq (Field "snapshot_of", Literal (Ref.string_of old_vm))
          )
        in
        Db.VM.get_refs_where ~__context ~expr
    in
    let snap_metadata = Db.VM.get_snapshot_metadata ~__context ~self:snapshot in
    let snap_metadata = Helpers.vm_string_to_assoc snap_metadata in
    let vm_uuid = List.assoc Db_names.uuid snap_metadata in
    let snap_record = Db.VM.get_record ~__context ~self:snapshot in
    let snap_record =
      {
        snap_record with
        API.vM_suspend_VDI= Ref.null
      ; API.vM_power_state= `Halted
      }
    in
    Helpers.call_api_functions ~__context (fun rpc session_id ->
        let new_vm =
          Client.VM.create_from_record ~rpc ~session_id ~value:snap_record
        in
        try
          Db.VM.set_uuid ~__context ~self:new_vm ~value:vm_uuid ;
          let snap_metadata =
            ensure_domain_type_is_consistent ~__context ~snap_metadata
          in
          copy_vm_fields ~__context ~metadata:snap_metadata ~dst:new_vm
            ~do_not_copy ~overrides ;
          List.iter
            (fun snap ->
              Db.VM.set_snapshot_of ~__context ~self:snap ~value:new_vm
            )
            snapshots ;
          new_vm
        with e ->
          debug "cleaning-up by deleting the VM %s" (Ref.string_of new_vm) ;
          Client.VM.destroy ~rpc ~session_id ~self:new_vm ;
          raise e
    )
  with e ->
    error "create_vm_from_snapshot failed: %s" (Printexc.to_string e) ;
    raise
      (Api_errors.Server_error
         ( Api_errors.vm_revert_failed
         , [Ref.string_of snapshot; Ref.string_of old_vm]
         )
      )
