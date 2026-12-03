(*
 * Copyright (c) Cloud Software Group, Inc.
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

(* Reserving a migration destination writes the destination's PCI function
   into VGPU.PCI before the VM moves. When the migration fails before the
   domain has moved, VGPU.PCI must again name the function the VM is using,
   or it disagrees with VM.attached_PCIs and every later migration is refused
   with VM_HAS_PCI_ATTACHED. *)

module T = Test_common

exception Migration_failed

let pci_ref = Alcotest.testable (Fmt.of_to_string Ref.string_of) ( = )

let pci_refs = Alcotest.(list pci_ref)

let address = Xenops_interface.Pci.address_of_string

let first = function
  | x :: _ ->
      x
  | [] ->
      Alcotest.fail "the fixture made an empty list"

type pool = {
    __context: Context.t
  ; group: API.ref_GPU_group
  ; vgpu_type: API.ref_VGPU_type
  ; sriov: API.ref_VGPU_type
  ; source: API.ref_host
  ; dest: API.ref_host
}

let make_pool () =
  let __context = T.make_test_database () in
  let source = Helpers.get_localhost ~__context in
  let dest = T.make_host ~__context ~name_label:"dest" () in
  let group = T.make_gpu_group ~__context () in
  (* mxgpu is SR-IOV, and reserving one of its free functions makes no RPC *)
  let vgpu_type =
    T.make_vgpu_type ~__context ~implementation:`mxgpu ~size:1L ()
  in
  Db.VGPU_type.set_compatible_types_on_pgpu ~__context ~self:vgpu_type
    ~value:[vgpu_type] ;
  (* The only vGPUs xenopsd reports a function for, and the ones restored *)
  let sriov =
    T.make_vgpu_type ~__context ~implementation:`nvidia_sriov ~size:1L ()
  in
  {__context; group; vgpu_type; sriov; source; dest}

(* A card on [host] with SR-IOV functions numbered [fns] on [bus]. *)
let make_card ?(size = 8L) p ~host ~bus fns =
  let __context = p.__context in
  let pf =
    T.make_pci ~__context ~host ~pci_id:(Printf.sprintf "0000:%02x:00.0" bus) ()
  in
  let vfs =
    List.map
      (fun fn ->
        T.make_pci ~__context ~host ~physical_function:pf
          ~pci_id:(Printf.sprintf "0000:%02x:00.%d" bus fn)
          ()
      )
      fns
  in
  let pgpu =
    T.make_pgpu ~__context ~host ~pCI:pf ~gPU_group:p.group ~size
      ~supported_VGPU_types:[p.vgpu_type] ~enabled_VGPU_types:[p.vgpu_type] ()
  in
  (pgpu, vfs)

(* A running VM on the source whose vGPUs use [vfs], in device order. *)
let make_vm ?typ p ~card vfs =
  let typ = Option.value typ ~default:p.sriov in
  let __context = p.__context in
  let vm = T.make_vm ~__context () in
  Db.VM.set_power_state ~__context ~self:vm ~value:`Running ;
  Db.VM.set_resident_on ~__context ~self:vm ~value:p.source ;
  let vgpus =
    List.mapi
      (fun i vf ->
        Db.PCI.add_attached_VMs ~__context ~self:vf ~value:vm ;
        T.make_vgpu ~__context ~vM:vm ~gPU_group:p.group ~_type:typ
          ~device:(string_of_int i) ~pCI:vf ~resident_on:card ()
      )
      vfs
  in
  (vm, vgpus)

let pci_id p pci = Db.PCI.get_pci_id ~__context:p.__context ~self:pci

let vgpu_pcis p vgpus =
  List.map (fun self -> Db.VGPU.get_PCI ~__context:p.__context ~self) vgpus

(* What the reservation does to VGPU.PCI: Vgpuops.add_pcis_to_vm. *)
let rewrite p vgpus pcis =
  List.iter2
    (fun self value -> Db.VGPU.set_PCI ~__context:p.__context ~self ~value)
    vgpus pcis

(* --- source_vfs: xenopsd's view to PCI records on this host --- *)

let test_maps_two_vgpus () =
  let p = make_pool () in
  let card, vfs = make_card p ~host:p.source ~bus:0x10 [1; 2; 3] in
  let vm, vgpus = make_vm p ~card [List.nth vfs 2; List.nth vfs 0] in
  let attached =
    [
      ("0", Some (address (pci_id p (List.nth vfs 2))))
    ; ("1", Some (address (pci_id p (List.nth vfs 0))))
    ]
  in
  let mapped =
    Vgpuops.source_vfs ~__context:p.__context ~vm ~host:p.source attached
  in
  Alcotest.check pci_refs "each vGPU maps to its own function"
    [List.nth vfs 2; List.nth vfs 0]
    (List.map (fun vgpu -> List.assoc vgpu mapped) vgpus)

let test_skips_what_it_cannot_map () =
  let p = make_pool () in
  let card, vfs = make_card p ~host:p.source ~bus:0x10 [1; 2; 3] in
  let _, dest_vfs = make_card p ~host:p.dest ~bus:0x20 [1] in
  let vm, vgpus = make_vm p ~card vfs in
  let attached =
    [
      ("0", Some (address (pci_id p (first vfs))))
    ; ("1", None)
    ; (* a function that exists only on another host *)
      ("2", Some (address (pci_id p (first dest_vfs))))
    ]
  in
  let mapped =
    Vgpuops.source_vfs ~__context:p.__context ~vm ~host:p.source attached
  in
  Alcotest.check pci_refs "only the vGPU with a local function is mapped"
    [first vfs]
    (List.filter_map (fun vgpu -> List.assoc_opt vgpu mapped) vgpus) ;
  Alcotest.(check int)
    "unknown devices are skipped too" 0
    (List.length
       (Vgpuops.source_vfs ~__context:p.__context ~vm ~host:p.source [])
    )

let test_ignores_non_sriov () =
  let p = make_pool () in
  let card, vfs = make_card p ~host:p.source ~bus:0x10 [1] in
  let vm, vgpus = make_vm p ~card vfs in
  let attached = [("0", Some (address (pci_id p (first vfs))))] in
  let classic =
    T.make_vgpu_type ~__context:p.__context ~implementation:`nvidia ()
  in
  List.iter
    (fun (name, typ) ->
      List.iter
        (fun self -> Db.VGPU.set_type ~__context:p.__context ~self ~value:typ)
        vgpus ;
      Alcotest.(check int)
        (name ^ " is never touched")
        0
        (List.length
           (Vgpuops.source_vfs ~__context:p.__context ~vm ~host:p.source
              attached
           )
        )
    )
    [("a classic NVIDIA vGPU", classic); ("an MxGPU vGPU", p.vgpu_type)]

(* --- with_vfs_restored_unless_moved: the decision on the source --- *)

let setup_single () =
  let p = make_pool () in
  let card, vfs = make_card p ~host:p.source ~bus:0x10 [1] in
  let _, dest_vfs = make_card p ~host:p.dest ~bus:0x20 [1] in
  let vm, vgpus = make_vm p ~card vfs in
  let read_attached () = [("0", Some (address (pci_id p (first vfs))))] in
  (p, vm, vgpus, vfs, dest_vfs, read_attached)

let run_on_source p ~vm ~read_attached f =
  Vgpuops.with_vfs_restored_unless_moved ~__context:p.__context ~vm
    ~read_attached f

let test_not_moved_restores () =
  let p, vm, vgpus, vfs, dest_vfs, read_attached = setup_single () in
  rewrite p vgpus dest_vfs ;
  Alcotest.check_raises "the original exception is re-raised" Migration_failed
    (fun () ->
      run_on_source p ~vm ~read_attached (fun ~mark_moved:_ ->
          raise Migration_failed
      )
  ) ;
  Alcotest.check pci_refs
    "a failure before the move puts back the function xenopsd reports" vfs
    (vgpu_pcis p vgpus)

let test_halted_vm_not_restored () =
  (* The failure path shut the VM down, which clears VGPU.PCI. *)
  let p, vm, vgpus, _, dest_vfs, read_attached = setup_single () in
  rewrite p vgpus dest_vfs ;
  Alcotest.check_raises "the original exception is re-raised" Migration_failed
    (fun () ->
      run_on_source p ~vm ~read_attached (fun ~mark_moved:_ ->
          let __context = p.__context in
          Db.VM.set_power_state ~__context ~self:vm ~value:`Halted ;
          Db.VM.set_resident_on ~__context ~self:vm ~value:Ref.null ;
          rewrite p vgpus (List.map (fun _ -> Ref.null) vgpus) ;
          raise Migration_failed
      )
  ) ;
  Alcotest.check pci_refs "a halted VM keeps VGPU.PCI cleared" [Ref.null]
    (vgpu_pcis p vgpus)

let test_moved_keeps_destination () =
  let p, vm, vgpus, _, dest_vfs, read_attached = setup_single () in
  rewrite p vgpus dest_vfs ;
  Alcotest.check_raises "the original exception is re-raised" Migration_failed
    (fun () ->
      run_on_source p ~vm ~read_attached (fun ~mark_moved ->
          mark_moved () ; raise Migration_failed
      )
  ) ;
  Alcotest.check pci_refs "a failure after the move keeps the destination"
    dest_vfs (vgpu_pcis p vgpus)

let test_success_keeps_destination () =
  let p, vm, vgpus, _, dest_vfs, read_attached = setup_single () in
  rewrite p vgpus dest_vfs ;
  run_on_source p ~vm ~read_attached (fun ~mark_moved -> mark_moved ()) ;
  Alcotest.check pci_refs "a successful migration is never undone" dest_vfs
    (vgpu_pcis p vgpus)

let test_domain_gone_keeps_exception () =
  let p, vm, vgpus, _, dest_vfs, _ = setup_single () in
  rewrite p vgpus dest_vfs ;
  let read_attached () =
    raise Xenops_interface.(Xenopsd_error (Does_not_exist ("VM", "gone")))
  in
  Alcotest.check_raises "a failed read never hides the original exception"
    Migration_failed (fun () ->
      run_on_source p ~vm ~read_attached (fun ~mark_moved:_ ->
          raise Migration_failed
      )
  ) ;
  Alcotest.check pci_refs "and nothing is changed" dest_vfs (vgpu_pcis p vgpus)

let test_restored_before_reservation_cleanup () =
  (* The master releases the reservation, and the GPU-side booking, in a
     finally around the forwarded call: VGPU.PCI must already be back. *)
  let p, vm, vgpus, vfs, dest_vfs, read_attached = setup_single () in
  rewrite p vgpus dest_vfs ;
  let seen_by_cleanup = ref [] in
  ( try
      Xapi_stdext_pervasives.Pervasiveext.finally
        (fun () ->
          run_on_source p ~vm ~read_attached (fun ~mark_moved:_ ->
              raise Migration_failed
          )
        )
        (fun () -> seen_by_cleanup := vgpu_pcis p vgpus)
    with Migration_failed -> ()
  ) ;
  Alcotest.check pci_refs "the master's cleanup sees the restored VGPU.PCI" vfs
    !seen_by_cleanup

(* --- the master's restore when the reservation itself fails --- *)

let test_failed_reservation_restores () =
  let p = make_pool () in
  let card, vfs = make_card p ~host:p.source ~bus:0x10 [1; 2] in
  (* Room for one vGPU only, so the second reservation fails after the first
     has rewritten VGPU.PCI. *)
  let _, dest_vfs = make_card ~size:1L p ~host:p.dest ~bus:0x20 [1; 2] in
  (* MxGPU: reserving its free functions makes no RPC. *)
  let vm, vgpus = make_vm ~typ:p.vgpu_type p ~card vfs in
  let __context = p.__context in
  let snapshot = Db.VM.get_record ~__context ~self:vm in
  let failed =
    try
      Api_server_common.Forwarder.VM.allocate_vm_to_host ~__context ~vm
        ~host:p.dest ~snapshot () ;
      false
    with Api_errors.Server_error _ -> true
  in
  Alcotest.(check bool) "non-vacuity: the reservation failed" true failed ;
  Alcotest.check pci_refs "VGPU.PCI is back on the source functions" vfs
    (vgpu_pcis p vgpus) ;
  Alcotest.check pci_refs "and no destination function stays reserved" []
    (List.filter
       (fun self -> Db.PCI.get_scheduled_to_be_attached_to ~__context ~self = vm)
       dest_vfs
    )

(* --- the metadata push from the source host's xapi to its xenopsd --- *)

(* The source host's xapi refreshes the domain's stored config in xenopsd on
   every event on the VM record, including those the master's reservation
   makes. [stored] plays xenopsd's VGPU records, and [push] does what
   Xenopsd_metadata.update and import_metadata do to them. *)
let metadata_setup ?(other_config = []) () =
  let p = make_pool () in
  let __context = p.__context in
  let card, vfs = make_card p ~host:p.source ~bus:0x10 [1] in
  let dest_card, dest_vfs = make_card p ~host:p.dest ~bus:0x20 [1] in
  let vm, vgpus = make_vm p ~card vfs in
  Db.VM.set_other_config ~__context ~self:vm ~value:other_config ;
  (* As started: xenopsd stores what create_metadata produced. *)
  let stored =
    ref
      (Xapi_xenops.create_metadata ~__context ~self:vm)
        .Xenops_interface.Metadata.vgpus
  in
  let push () =
    let md =
      Xapi_xenops.create_metadata ~__context ~self:vm
      |> Xapi_xenops.keep_running_vfs ~stored:!stored
    in
    stored := md.Xenops_interface.Metadata.vgpus ;
    md
  in
  let reserve_destination () =
    List.iter
      (fun self ->
        Db.VGPU.set_scheduled_to_be_resident_on ~__context ~self
          ~value:dest_card ;
        Db.VGPU.set_PCI ~__context ~self ~value:(first dest_vfs)
      )
      vgpus
  in
  (p, vm, vgpus, vfs, dest_vfs, stored, push, reserve_destination)

let address_list =
  Alcotest.testable
    (Fmt.Dump.list
       (Fmt.of_to_string (fun a ->
            Xenops_interface.Pci.(
              Printf.sprintf "%04x:%02x:%02x.%x" a.domain a.bus a.dev a.fn
            )
        )
       )
    )
    ( = )

let test_push_keeps_running_vf () =
  let p, vm, vgpus, vfs, dest_vfs, stored, push, reserve_destination =
    metadata_setup ()
  in
  let source = address (pci_id p (first vfs)) in
  let dest = address (pci_id p (first dest_vfs)) in
  let stored_vfs () =
    List.filter_map
      (fun v -> v.Xenops_interface.Vgpu.virtual_pci_address)
      !stored
  in
  Alcotest.check address_list "non-vacuity: started on the source function"
    [source] (stored_vfs ()) ;
  reserve_destination () ;
  (* Non-vacuity: without keep_running_vfs the push carries the destination. *)
  Alcotest.check address_list "create_metadata now reads the destination" [dest]
    (List.filter_map
       (fun v -> v.Xenops_interface.Vgpu.virtual_pci_address)
       (Xapi_xenops.create_metadata ~__context:p.__context ~self:vm)
         .Xenops_interface.Metadata.vgpus
    ) ;
  let stored_pfs () =
    List.map (fun v -> v.Xenops_interface.Vgpu.physical_pci_address) !stored
  in
  let source_pfs = stored_pfs () in
  let md = push () in
  Alcotest.check address_list "the push keeps the function the domain uses"
    [source] (stored_vfs ()) ;
  Alcotest.check address_list "and the PCI entry for it" [source]
    (List.map
       (fun pci -> pci.Xenops_interface.Pci.address)
       md.Xenops_interface.Metadata.pcis
    ) ;
  Alcotest.check address_list "and its physical function" source_pfs
    (stored_pfs ()) ;
  (* The migration then fails before the domain moves. *)
  let read_attached () =
    List.map
      (fun v ->
        ( snd v.Xenops_interface.Vgpu.id
        , v.Xenops_interface.Vgpu.virtual_pci_address
        )
      )
      !stored
  in
  Alcotest.check_raises "the original exception is re-raised" Migration_failed
    (fun () ->
      Vgpuops.with_vfs_restored_unless_moved ~__context:p.__context ~vm
        ~read_attached (fun ~mark_moved:_ -> raise Migration_failed
      )
  ) ;
  Alcotest.check pci_refs "VGPU.PCI is back on the source function" vfs
    (vgpu_pcis p vgpus)

let test_push_leaves_other_pcis () =
  (* An unmanaged passthrough device in other_config:pci is not a vGPU's
     function and is pushed as it is, even when it sits at the address of the
     destination's function (0000:20:00.1). *)
  let p, _, _, vfs, _, _, push, reserve_destination =
    metadata_setup ~other_config:[("pci", "0/0000:20:00.1")] ()
  in
  reserve_destination () ;
  let md = push () in
  Alcotest.check address_list
    "the vGPU's function is kept and the unmanaged device stays"
    [address (pci_id p (first vfs)); address "0000:20:00.1"]
    (List.map
       (fun pci -> pci.Xenops_interface.Pci.address)
       md.Xenops_interface.Metadata.pcis
    )

let test_push_unchanged_when_equal () =
  let _, _, _, _, _, stored, push, _ = metadata_setup () in
  let before = !stored in
  ignore (push ()) ;
  Alcotest.(check bool)
    "with nothing reserved the push is what create_metadata made" true
    (before = !stored)

let test =
  [
    ("maps two vGPUs", `Quick, test_maps_two_vgpus)
  ; ("skips what it cannot map", `Quick, test_skips_what_it_cannot_map)
  ; ("ignores non-SR-IOV vGPUs", `Quick, test_ignores_non_sriov)
  ; ("not moved: restores", `Quick, test_not_moved_restores)
  ; ("halted VM: not restored", `Quick, test_halted_vm_not_restored)
  ; ("moved: keeps the destination", `Quick, test_moved_keeps_destination)
  ; ("success: keeps the destination", `Quick, test_success_keeps_destination)
  ; ( "domain gone: keeps the exception"
    , `Quick
    , test_domain_gone_keeps_exception
    )
  ; ( "restored before the reservation cleanup"
    , `Quick
    , test_restored_before_reservation_cleanup
    )
  ; ("failed reservation restores", `Quick, test_failed_reservation_restores)
  ; ("push keeps the running function", `Quick, test_push_keeps_running_vf)
  ; ("push leaves other PCI devices", `Quick, test_push_leaves_other_pcis)
  ; ("push unchanged when equal", `Quick, test_push_unchanged_when_equal)
  ]
