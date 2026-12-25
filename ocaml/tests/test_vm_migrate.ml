(*
 * Copyright (C) Citrix Systems Inc.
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

let mac1 = "00:00:00:00:00:01"

let mac2 = "00:00:00:00:00:02"

let check_network_map =
  Alcotest.(
    check
      (slist
         (pair (Alcotest_comparators.ref ()) (Alcotest_comparators.ref ()))
         compare
      )
  )

let test_infer_vif_map_empty () =
  let __context = Test_common.make_test_database () in
  check_network_map "Asserted by test_infer_vif_map_empty" []
    (Xapi_vm_migrate.infer_vif_map ~__context [] [])

let test_infer_vif_map () =
  let __context = Test_common.make_test_database () in
  let vm_vif1 = Test_common.make_vif ~__context ~mAC:mac1 () in
  let vm_vif2 = Test_common.make_vif ~__context ~mAC:mac2 () in
  let snap_vif1 = Test_common.make_vif ~__context ~mAC:mac1 () in
  let snap_vif2 = Test_common.make_vif ~__context ~mAC:mac2 () in
  (* In reality this network won't be in the local database, but for our
     	 * purposes it is a meaningless UUID so it's OK for it to be in the local
     	 * database. *)
  let network1 = Test_common.make_network ~__context () in
  check_network_map
    "test_infer_vif_map: check that a map with a single VIF -> network pair is \
     unchanged"
    (Xapi_vm_migrate.infer_vif_map ~__context [vm_vif1] [(vm_vif1, network1)])
    [(vm_vif1, network1)] ;
  Alcotest.check_raises "test_infer_vif_map: check that a missing VIF is caught"
    Api_errors.(Server_error (vif_not_in_map, [Ref.string_of vm_vif2]))
    (fun () ->
      ignore
        (Xapi_vm_migrate.infer_vif_map ~__context [vm_vif1; vm_vif2]
           [(vm_vif1, network1)]
        )
    ) ;
  let inferred_map =
    Xapi_vm_migrate.infer_vif_map ~__context [vm_vif1; snap_vif1]
      [(vm_vif1, network1)]
  in
  Alcotest.(check (Alcotest_comparators.ref ()))
    "test_infer_vif_map: check that a snapshot VIF is mapped implicitly"
    (List.assoc snap_vif1 inferred_map)
    network1 ;
  Alcotest.check_raises
    "Check that an orphaned, unmapped snapshot VIF is caught."
    Api_errors.(Server_error (vif_not_in_map, [Ref.string_of snap_vif2]))
    (fun () ->
      ignore
        (Xapi_vm_migrate.infer_vif_map ~__context
           [vm_vif1; snap_vif1; snap_vif2]
           [(vm_vif1, network1)]
        )
    )

type sriov_vgpu = {
    vm: API.ref_VM
  ; vgpu: API.ref_VGPU
  ; held: API.ref_PCI
  ; reserved: API.ref_PCI
  ; held_pgpu: API.ref_PGPU
  ; reserved_pgpu: API.ref_PGPU
}

let pf_address = "0000:41:00.0"

let held_pf_address = "0000:81:00.0"

let held_address = "0000:81:00.5"

let reserved_address = "0000:41:00.4"

let set_xapi_version ~__context host version =
  [(Xapi_globs._platform_version, "3.4.0"); (Xapi_globs._xapi_version, version)]
  |> List.iter (fun (key, value) ->
      Db.Host.remove_from_software_version ~__context ~self:host ~key ;
      Db.Host.add_to_software_version ~__context ~self:host ~key ~value
  )

(* The coordinator (localhost) on version 26.24.0 and another host on
   [other_version] *)
let make_pool other_version =
  let __context = Test_common.make_test_database () in
  let coordinator = Helpers.get_localhost ~__context in
  let other = Test_common.make_host ~__context () in
  set_xapi_version ~__context coordinator "26.24.0" ;
  set_xapi_version ~__context other other_version ;
  (__context, coordinator, other)

(* A VM with an SR-IOV vGPU, assigned a VF on [dest]. If [running], the VM
   runs on [source] and holds a VF there. *)
let make_sriov_vgpu ~__context ?(running = true) ~source ~dest () =
  let pci ?physical_function host pci_id =
    Test_common.make_pci ~__context ?physical_function ~host ~pci_id ()
  in
  let pf = pci dest pf_address in
  let held_pf = pci source held_pf_address in
  let held = pci ~physical_function:held_pf source held_address in
  let reserved = pci ~physical_function:pf dest reserved_address in
  let pgpu = Test_common.make_pgpu ~__context ~pCI:pf ~host:dest () in
  let held_pgpu =
    Test_common.make_pgpu ~__context ~pCI:held_pf ~host:source ()
  in
  let power_state =
    if running then
      `Running
    else
      `Halted
  in
  let vm = Test_common.make_vm ~__context ~power_state () in
  let _type =
    Test_common.make_vgpu_type ~__context ~implementation:`nvidia_sriov ()
  in
  let vgpu =
    Test_common.make_vgpu ~__context ~vM:vm ~_type
      ~scheduled_to_be_resident_on:pgpu ()
  in
  if running then (
    Db.VM.set_resident_on ~__context ~self:vm ~value:source ;
    Db.VGPU.set_resident_on ~__context ~self:vgpu ~value:held_pgpu ;
    Db.VGPU.set_attached_PCI ~__context ~self:vgpu ~value:held ;
    Db.VGPU.set_PCI ~__context ~self:vgpu ~value:held ;
    Db.PCI.add_attached_VMs ~__context ~self:held ~value:vm
  ) ;
  Db.PCI.set_scheduled_to_be_attached_to ~__context ~self:reserved ~value:vm ;
  Vgpuops.assign_virtual_function ~__context dest vm
    (Vgpuops.vgpu_of_ref ~__context vgpu)
    reserved ;
  {vm; vgpu; held; reserved; held_pgpu; reserved_pgpu= pgpu}

let check_ref = Alcotest.(check (Alcotest_comparators.ref ()))

(* [attached] is VGPU.attached_PCI, [pci] the legacy VGPU.PCI *)
let check_vgpu ~__context ~attached ~pci ~scheduled v =
  check_ref "VGPU.attached_PCI" attached
    (Db.VGPU.get_attached_PCI ~__context ~self:v.vgpu) ;
  check_ref "VGPU.PCI" pci (Db.VGPU.get_PCI ~__context ~self:v.vgpu) ;
  check_ref "VGPU.scheduled_to_be_assigned_to" scheduled
    (Db.VGPU.get_scheduled_to_be_assigned_to ~__context ~self:v.vgpu)

let addresses map =
  List.map
    (fun (_, address) -> Xenops_interface.Pci.string_of_address address)
    map

let check_vgpu_map ~__context v =
  Xapi_vm_migrate.infer_vgpu_map ~__context v.vm
  |> addresses
  |> Alcotest.(check (list string))
       "vGPU map has the destination PF and VF"
       [pf_address; reserved_address]

(* The VM's own VFs must not count as plain PCI passthrough, which would
   block migration with VM_HAS_PCI_ATTACHED *)
let check_no_pci_attached ~__context v =
  let sriov_pcis =
    Xapi_vm_lifecycle.nvidia_sriov_pcis ~__context
      (Db.VM.get_VGPUs ~__context ~self:v.vm)
  in
  Db.VM.get_attached_PCIs ~__context ~self:v.vm
  |> List.iter (fun pci ->
      Alcotest.(check bool)
        (Printf.sprintf "PCI %s belongs to the vGPU" (Ref.string_of pci))
        true (List.mem pci sriov_pcis)
  ) ;
  match
    Xapi_vm_lifecycle.check_operation_error ~__context ~ref:v.vm
      ~op:`pool_migrate ~strict:false
  with
  | Some (code, _) when code = Api_errors.vm_has_pci_attached ->
      Alcotest.fail "pool_migrate refused with VM_HAS_PCI_ATTACHED"
  | _ ->
      ()

(* xenopsd on this host reports the VM's vGPU on [address] *)
let xenopsd_reports ~__context v address =
  let device = Db.VGPU.get_device ~__context ~self:v.vgpu in
  let open Xenops_interface in
  [
    {
      Vgpu.id= (Db.VM.get_uuid ~__context ~self:v.vm, device)
    ; position= 0
    ; virtual_pci_address= Some (Pci.address_of_string address)
    ; physical_pci_address= Vgpu.pci_default
    ; implementation= Vgpu.Empty
    }
  ]

(* What clear_reservations does on the coordinator *)
let clear_reservation ~__context v =
  Db.VGPU.set_scheduled_to_be_assigned_to ~__context ~self:v.vgpu
    ~value:Ref.null ;
  Db.VGPU.set_scheduled_to_be_resident_on ~__context ~self:v.vgpu
    ~value:Ref.null

(* What the destination's pool_migrate_complete does, with xenopsd reporting
   the vGPU on [address] *)
let complete_on_localhost ~__context v address =
  Xapi_vm_migrate.take_reserved_vfs ~__context ~vm:v.vm ;
  xenopsd_reports ~__context v address
  |> Xapi_vm_migrate.set_vgpu_pcis_from_xenopsd ~__context ~vm:v.vm ;
  Db.PCI.add_attached_VMs ~__context ~self:v.reserved ~value:v.vm ;
  Xapi_vm_migrate.remove_stale_pcis ~__context ~vm:v.vm ;
  Db.VM.set_resident_on ~__context ~self:v.vm
    ~value:(Helpers.get_localhost ~__context)

let check_attached_pcis ~__context ~expected v =
  Alcotest.(check (list (Alcotest_comparators.ref ())))
    "VM.attached_PCIs" expected
    (Db.VM.get_attached_PCIs ~__context ~self:v.vm)

let test_migration_keeps_held_vf () =
  let __context, coordinator, other = make_pool "26.24.0" in
  let v = make_sriov_vgpu ~__context ~source:other ~dest:coordinator () in
  check_vgpu ~__context ~attached:v.held ~pci:v.held ~scheduled:v.reserved v ;
  check_vgpu_map ~__context v ;
  check_no_pci_attached ~__context v ;
  Xapi_vm_migrate.take_reserved_vfs ~__context ~vm:v.vm ;
  check_vgpu ~__context ~attached:v.reserved ~pci:v.reserved ~scheduled:Ref.null
    v

let test_failed_migration_restores_nothing () =
  let __context, coordinator, other = make_pool "26.24.0" in
  let v = make_sriov_vgpu ~__context ~source:other ~dest:coordinator () in
  clear_reservation ~__context v ;
  Vgpuops.restore_legacy_pcis ~__context ~vm:v.vm ;
  check_vgpu ~__context ~attached:v.held ~pci:v.held ~scheduled:Ref.null v ;
  check_no_pci_attached ~__context v

let test_migration_from_older_host () =
  let __context, coordinator, other = make_pool "26.23.0" in
  let v = make_sriov_vgpu ~__context ~source:other ~dest:coordinator () in
  check_vgpu ~__context ~attached:v.held ~pci:v.reserved ~scheduled:v.reserved v ;
  check_vgpu_map ~__context v ;
  check_no_pci_attached ~__context v ;
  Xapi_vm_migrate.take_reserved_vfs ~__context ~vm:v.vm ;
  check_vgpu ~__context ~attached:v.reserved ~pci:v.reserved ~scheduled:Ref.null
    v

let test_failed_migration_from_older_host () =
  let __context, coordinator, other = make_pool "26.23.0" in
  let v = make_sriov_vgpu ~__context ~source:other ~dest:coordinator () in
  clear_reservation ~__context v ;
  Vgpuops.restore_legacy_pcis ~__context ~vm:v.vm ;
  check_vgpu ~__context ~attached:v.held ~pci:v.held ~scheduled:Ref.null v ;
  check_no_pci_attached ~__context v

let test_failed_migration_vf_not_held () =
  let __context, coordinator, other = make_pool "26.23.0" in
  let v = make_sriov_vgpu ~__context ~source:other ~dest:coordinator () in
  Db.PCI.remove_attached_VMs ~__context ~self:v.held ~value:v.vm ;
  Vgpuops.restore_legacy_pcis ~__context ~vm:v.vm ;
  check_vgpu ~__context ~attached:v.held ~pci:v.reserved ~scheduled:v.reserved v

(* Both ends on an older version: the destination sets VGPU.PCI only, and
   the coordinator takes VGPU.attached_PCI from it once the migration
   succeeded *)
let test_migration_between_older_hosts () =
  let __context, _, source = make_pool "26.23.0" in
  let dest = Test_common.make_host ~__context () in
  set_xapi_version ~__context dest "26.23.0" ;
  let v = make_sriov_vgpu ~__context ~source ~dest () in
  check_vgpu ~__context ~attached:v.held ~pci:v.reserved ~scheduled:v.reserved v ;
  (* The older destination's pool_migrate_complete *)
  Db.PCI.add_attached_VMs ~__context ~self:v.reserved ~value:v.vm ;
  Db.PCI.remove_attached_VMs ~__context ~self:v.held ~value:v.vm ;
  Db.VM.set_resident_on ~__context ~self:v.vm ~value:dest ;
  clear_reservation ~__context v ;
  check_no_pci_attached ~__context v ;
  Vgpuops.take_legacy_pcis ~__context ~vm:v.vm ;
  check_vgpu ~__context ~attached:v.reserved ~pci:v.reserved ~scheduled:Ref.null
    v

let test_take_legacy_pcis_on_source () =
  let __context, coordinator, other = make_pool "26.23.0" in
  let v = make_sriov_vgpu ~__context ~source:other ~dest:coordinator () in
  Vgpuops.take_legacy_pcis ~__context ~vm:v.vm ;
  check_vgpu ~__context ~attached:v.held ~pci:v.reserved ~scheduled:v.reserved v

let test_migration_to_older_host () =
  let __context, coordinator, other = make_pool "26.23.0" in
  let v = make_sriov_vgpu ~__context ~source:coordinator ~dest:other () in
  check_vgpu ~__context ~attached:v.held ~pci:v.reserved ~scheduled:v.reserved v

let test_start_assigns_vf () =
  let __context, coordinator, other = make_pool "26.24.0" in
  let v =
    make_sriov_vgpu ~__context ~running:false ~source:other ~dest:coordinator ()
  in
  check_vgpu ~__context ~attached:v.reserved ~pci:v.reserved ~scheduled:Ref.null
    v

let test_take_reserved_vfs_of_other_host () =
  let __context, coordinator, other = make_pool "26.24.0" in
  let v = make_sriov_vgpu ~__context ~source:coordinator ~dest:other () in
  Xapi_vm_migrate.take_reserved_vfs ~__context ~vm:v.vm ;
  check_vgpu ~__context ~attached:v.held ~pci:v.held ~scheduled:v.reserved v

(* The coordinator lost its connection to the source and cleared the
   reservation, but the migration completes on the destination *)
let test_lost_connection () =
  let __context, coordinator, other = make_pool "26.24.0" in
  let v = make_sriov_vgpu ~__context ~source:other ~dest:coordinator () in
  clear_reservation ~__context v ;
  Vgpuops.restore_legacy_pcis ~__context ~vm:v.vm ;
  complete_on_localhost ~__context v reserved_address ;
  check_vgpu ~__context ~attached:v.reserved ~pci:v.reserved ~scheduled:Ref.null
    v ;
  (* gpumon is asked for the vGPU on the PGPU named by VGPU.resident_on *)
  Alcotest.(check (Alcotest_comparators.ref ()))
    "VGPU.resident_on" v.reserved_pgpu
    (Db.VGPU.get_resident_on ~__context ~self:v.vgpu) ;
  check_attached_pcis ~__context ~expected:[v.reserved] v ;
  check_no_pci_attached ~__context v

let test_lost_connection_from_older_host () =
  let __context, coordinator, other = make_pool "26.23.0" in
  let v = make_sriov_vgpu ~__context ~source:other ~dest:coordinator () in
  clear_reservation ~__context v ;
  Vgpuops.restore_legacy_pcis ~__context ~vm:v.vm ;
  check_vgpu ~__context ~attached:v.held ~pci:v.held ~scheduled:Ref.null v ;
  complete_on_localhost ~__context v reserved_address ;
  check_vgpu ~__context ~attached:v.reserved ~pci:v.reserved ~scheduled:Ref.null
    v ;
  check_attached_pcis ~__context ~expected:[v.reserved] v ;
  check_no_pci_attached ~__context v

let test_sync_ignores_vf_of_other_host () =
  let __context, coordinator, other = make_pool "26.24.0" in
  let v = make_sriov_vgpu ~__context ~source:other ~dest:coordinator () in
  let address = "0000:81:00.6" in
  let _ : API.ref_PCI =
    Test_common.make_pci ~__context ~host:other ~pci_id:address ()
  in
  xenopsd_reports ~__context v address
  |> Xapi_vm_migrate.set_vgpu_pcis_from_xenopsd ~__context ~vm:v.vm ;
  check_vgpu ~__context ~attached:v.held ~pci:v.held ~scheduled:v.reserved v

(* xenopsd on the host the VM runs on repairs whichever of VGPU.attached_PCI
   and VGPU.PCI names another VF *)
let test_sync_repairs_either_field () =
  let __context, coordinator, other = make_pool "26.24.0" in
  let v = make_sriov_vgpu ~__context ~source:other ~dest:coordinator () in
  let sync () =
    xenopsd_reports ~__context v reserved_address
    |> Xapi_vm_migrate.set_vgpu_pcis_from_xenopsd ~__context ~vm:v.vm
  in
  Db.VGPU.set_attached_PCI ~__context ~self:v.vgpu ~value:v.reserved ;
  sync () ;
  check_vgpu ~__context ~attached:v.reserved ~pci:v.reserved
    ~scheduled:v.reserved v ;
  Db.VGPU.set_attached_PCI ~__context ~self:v.vgpu ~value:v.held ;
  sync () ;
  check_vgpu ~__context ~attached:v.reserved ~pci:v.reserved
    ~scheduled:v.reserved v

let test_halt_clears_vfs () =
  let __context, coordinator, other = make_pool "26.24.0" in
  let v = make_sriov_vgpu ~__context ~source:other ~dest:coordinator () in
  Xapi_vm_lifecycle.force_state_reset_keep_current_operations ~__context
    ~self:v.vm ~value:`Halted ;
  check_vgpu ~__context ~attached:Ref.null ~pci:Ref.null ~scheduled:Ref.null v

(* A remote pool answering the XenAPI calls of infer_vgpu_map from this
   database, with the methods it was called with *)
let remote_pool ~__context =
  let calls = ref [] in
  let rpc call =
    calls := call.Rpc.name :: !calls ;
    let self () =
      match call.Rpc.params with
      | [_; self] ->
          Rpc.string_of_rpc self
      | _ ->
          failwith "unexpected parameters"
    in
    let contents =
      match call.Rpc.name with
      | "VM.get_VGPUs" ->
          Db.VM.get_VGPUs ~__context ~self:(Ref.of_string (self ()))
          |> API.rpc_of_ref_VGPU_set
      | "VGPU.get_PCI" ->
          Db.VGPU.get_PCI ~__context ~self:(Ref.of_string (self ()))
          |> API.rpc_of_ref_PCI
      | "VGPU.get_scheduled_to_be_resident_on" ->
          Db.VGPU.get_scheduled_to_be_resident_on ~__context
            ~self:(Ref.of_string (self ()))
          |> API.rpc_of_ref_PGPU
      | "VGPU.get_device" ->
          Rpc.String
            (Db.VGPU.get_device ~__context ~self:(Ref.of_string (self ())))
      | "PGPU.get_PCI" ->
          Db.PGPU.get_PCI ~__context ~self:(Ref.of_string (self ()))
          |> API.rpc_of_ref_PCI
      | "PCI.get_pci_id" ->
          Rpc.String
            (Db.PCI.get_pci_id ~__context ~self:(Ref.of_string (self ())))
      | name ->
          failwith ("remote pool does not implement " ^ name)
    in
    Rpc.success contents
  in
  let remote =
    Xapi_vm_migrate.
      {
        rpc
      ; session= Ref.make_secret ()
      ; sm_url= ""
      ; xenops_url= ""
      ; master_url= ""
      ; remote_ip= ""
      ; remote_master_ip= ""
      ; dest_host= Helpers.get_localhost ~__context
      }
  in
  (remote, calls)

(* Cross-pool, the destination pool's copy of the VM is halted and has the VF
   in VGPU.PCI. A destination pool on an older version has no
   VGPU.attached_PCI, so it is read from VGPU.PCI. *)
let test_cross_pool_map_reads_pci () =
  let __context, coordinator, other = make_pool "26.24.0" in
  let v =
    make_sriov_vgpu ~__context ~running:false ~source:other ~dest:coordinator ()
  in
  Db.VGPU.set_attached_PCI ~__context ~self:v.vgpu ~value:Ref.null ;
  let remote, calls = remote_pool ~__context in
  Xapi_vm_migrate.infer_vgpu_map ~__context ~remote v.vm
  |> addresses
  |> Alcotest.(check (list string))
       "vGPU map has the destination PF and VF"
       [pf_address; reserved_address] ;
  Alcotest.(check bool)
    "VGPU.get_attached_PCI not called" false
    (List.mem "VGPU.get_attached_PCI" !calls)

let test =
  [
    ("test_infer_vif_map_empty", `Quick, test_infer_vif_map_empty)
  ; ("test_infer_vif_map", `Quick, test_infer_vif_map)
  ; ("test_migration_keeps_held_vf", `Quick, test_migration_keeps_held_vf)
  ; ( "test_failed_migration_restores_nothing"
    , `Quick
    , test_failed_migration_restores_nothing
    )
  ; ("test_migration_from_older_host", `Quick, test_migration_from_older_host)
  ; ( "test_failed_migration_from_older_host"
    , `Quick
    , test_failed_migration_from_older_host
    )
  ; ( "test_failed_migration_vf_not_held"
    , `Quick
    , test_failed_migration_vf_not_held
    )
  ; ( "test_migration_between_older_hosts"
    , `Quick
    , test_migration_between_older_hosts
    )
  ; ("test_take_legacy_pcis_on_source", `Quick, test_take_legacy_pcis_on_source)
  ; ("test_migration_to_older_host", `Quick, test_migration_to_older_host)
  ; ("test_start_assigns_vf", `Quick, test_start_assigns_vf)
  ; ( "test_take_reserved_vfs_of_other_host"
    , `Quick
    , test_take_reserved_vfs_of_other_host
    )
  ; ("test_lost_connection", `Quick, test_lost_connection)
  ; ( "test_lost_connection_from_older_host"
    , `Quick
    , test_lost_connection_from_older_host
    )
  ; ( "test_sync_ignores_vf_of_other_host"
    , `Quick
    , test_sync_ignores_vf_of_other_host
    )
  ; ("test_sync_repairs_either_field", `Quick, test_sync_repairs_either_field)
  ; ("test_halt_clears_vfs", `Quick, test_halt_clears_vfs)
  ; ("test_cross_pool_map_reads_pci", `Quick, test_cross_pool_map_reads_pci)
  ]
