(*
 * Copyright (C) 2013 Citrix Systems Inc.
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

module T = Test_common
module VGPU_T = Test_vgpu_common
open Xapi_vm_helpers

(* Normally we provide the actual exn thrown (ie error code AND params) and test with Alcotest.check_raises
 * but these errors are a bit involved and basically require duplicating the logic for returning the params *)
let assert_raises_api_error expected_error_string f =
  match f () with
  | exception Api_errors.(Server_error (actual_error, _)) ->
      Alcotest.(check string)
        "check for API error" expected_error_string actual_error
  | _ ->
      Alcotest.fail ("check for API error, expecting " ^ expected_error_string)

(*--- Helper functions ---*)
let on_pool_of_k1s
    (f : Context.t -> API.ref_host -> API.ref_host -> API.ref_host -> 'a) =
  (* Note: f c h h' h'' applied to hosts with the same number of k1s as 's
     	 *           +----------+  +----------+  +----------+
     	 *           |          |  |   +--+   |  |+--+  +--+|
     	 *           |          |  |   |K1|   |  ||K1|  |K1||
     	 *           |          |  |   +--+   |  |+--+  +--+|
     	 *           +----------+  +----------+  +----------+
     	 *                h             h'            h''
  *)
  let __context = T.make_test_database () in
  let h = List.hd (Db.Host.get_all ~__context) in
  (* Make two more hosts *)
  match (T.make_host ~__context (), T.make_host ~__context ()) with
  | h', h'' ->
      let gPU_group = T.make_gpu_group ~__context () in
      let rec make_k1s_on (host, num) =
        if num > 0 then
          let (_ : API.ref_PGPU) =
            VGPU_T.make_pgpu ~__context ~host ~gPU_group VGPU_T.default_k1
          in
          make_k1s_on (host, num - 1)
      in
      List.iter make_k1s_on [(h, 0); (h', 1); (h'', 2)] ;
      f __context h h' h''

let make_vm_with_vgpu_in_group ~__context vgpu_type gpu_group_ref =
  let vgpu_ref = VGPU_T.make_vgpu ~__context ~resident_on:Ref.null vgpu_type
  and vm_ref = T.make_vm ~__context () in
  Db.VGPU.set_GPU_group ~__context ~self:vgpu_ref ~value:gpu_group_ref ;
  Db.VGPU.set_VM ~__context ~self:vgpu_ref ~value:vm_ref ;
  vm_ref

(*--- Xapi_vm_helpers.assert_gpus_available ---*)
let test_gpus_available_succeeds () =
  on_pool_of_k1s (fun __context _ h' _ ->
      let group = List.hd (Db.GPU_group.get_all ~__context) in
      let vm = make_vm_with_vgpu_in_group ~__context VGPU_T.k100 group in
      assert_gpus_available ~__context ~self:vm ~host:h'
  )

let test_gpus_available_fails_no_pgpu () =
  on_pool_of_k1s (fun __context h _ _ ->
      let group = List.hd (Db.GPU_group.get_all ~__context) in
      let vm = make_vm_with_vgpu_in_group ~__context VGPU_T.k100 group in
      assert_raises_api_error Api_errors.vm_requires_vgpu (fun () ->
          assert_gpus_available ~__context ~self:vm ~host:h
      )
  )

let test_gpus_available_fails_disabled_type () =
  on_pool_of_k1s (fun __context _ h' _ ->
      let group = List.hd (Db.GPU_group.get_all ~__context) in
      let pgpus = Db.GPU_group.get_PGPUs ~__context ~self:group in
      List.iter
        (fun p -> Db.PGPU.set_enabled_VGPU_types ~__context ~self:p ~value:[])
        pgpus ;
      let vm = make_vm_with_vgpu_in_group ~__context VGPU_T.k100 group in
      assert_raises_api_error Api_errors.vgpu_type_not_enabled (fun () ->
          assert_gpus_available ~__context ~self:vm ~host:h'
      )
  )

(* A PGPU passed through whole to another VM refuses because its running type
   is not compatible, and that, not "no PGPU available", is what is reported. *)
let test_gpus_available_fails_passed_through () =
  on_pool_of_k1s (fun __context _ h' _ ->
      let group = List.hd (Db.GPU_group.get_all ~__context) in
      let pgpus = Db.GPU_group.get_PGPUs ~__context ~self:group in
      (* Fill up all the PGPUs *)
      List.iter
        (fun p ->
          ignore
            VGPU_T.(
              make_vgpu ~__context ~resident_on:p Xapi_vgpu_type.passthrough_gpu
            )
        )
        pgpus ;
      let vm = make_vm_with_vgpu_in_group ~__context VGPU_T.k100 group in
      assert_raises_api_error
        Api_errors.vgpu_type_not_compatible_with_running_type (fun () ->
          assert_gpus_available ~__context ~self:vm ~host:h'
      )
  )

(* A whole-PGPU passthrough request when every PGPU is already passed through
   is refused because the PGPUs are in use, not because passthrough is
   incompatible with passthrough: the generic error is kept. *)
let test_gpus_available_fails_passthrough_all_passed_through () =
  on_pool_of_k1s (fun __context _ h' _ ->
      let group =
        match Db.GPU_group.get_all ~__context with
        | group :: _ ->
            group
        | [] ->
            Alcotest.fail "the pool has no GPU group"
      in
      let pgpus = Db.GPU_group.get_PGPUs ~__context ~self:group in
      List.iter
        (fun p ->
          ignore
            VGPU_T.(
              make_vgpu ~__context ~resident_on:p Xapi_vgpu_type.passthrough_gpu
            )
        )
        pgpus ;
      let vm =
        make_vm_with_vgpu_in_group ~__context Xapi_vgpu_type.passthrough_gpu
          group
      in
      assert_raises_api_error Api_errors.vm_requires_gpu (fun () ->
          assert_gpus_available ~__context ~self:vm ~host:h'
      )
  )

(* The single element of [l]; fails the test otherwise. *)
let the what = function
  | [x] ->
      x
  | l ->
      Alcotest.failf "expected exactly one %s, found %d" what (List.length l)

(* Make VGPUs of [vgpu_type] resident on [pgpu] until it has no room left. *)
let fill_pgpu ~__context pgpu vgpu_type =
  let type_ref = Xapi_vgpu_type.find_or_create ~__context vgpu_type in
  let remaining () =
    Xapi_pgpu_helpers.get_remaining_capacity ~__context ~self:pgpu
      ~vgpu_type:type_ref ~pre_allocate_list:[]
  in
  let rec fill n =
    if n > 64 then Alcotest.fail "fill_pgpu: the PGPU never filled up" ;
    if remaining () > 0L then (
      ignore (VGPU_T.make_vgpu ~__context ~resident_on:pgpu vgpu_type) ;
      fill (n + 1)
    )
  in
  fill 0

(* Every PGPU merely full: the generic error is the accurate one, and stays. *)
let test_gpus_available_fails_no_capacity () =
  on_pool_of_k1s (fun __context _ h' _ ->
      let group = the "GPU group" (Db.GPU_group.get_all ~__context) in
      let pgpus = Db.GPU_group.get_PGPUs ~__context ~self:group in
      List.iter (fun p -> fill_pgpu ~__context p VGPU_T.k100) pgpus ;
      let vm = make_vm_with_vgpu_in_group ~__context VGPU_T.k100 group in
      assert_raises_api_error Api_errors.vm_requires_vgpu (fun () ->
          assert_gpus_available ~__context ~self:vm ~host:h'
      )
  )

(* The only PGPU runs another type. The type conflict is reported, not
   VM_REQUIRES_VGPU, and the capacity read still says 0. *)
let test_gpus_available_fails_type_conflict () =
  on_pool_of_k1s (fun __context _ h' _ ->
      let group = the "GPU group" (Db.GPU_group.get_all ~__context) in
      let pgpu = the "PGPU on h'" (Db.Host.get_PGPUs ~__context ~self:h') in
      ignore (VGPU_T.make_vgpu ~__context ~resident_on:pgpu VGPU_T.k140q) ;
      let vm = make_vm_with_vgpu_in_group ~__context VGPU_T.k100 group in
      assert_raises_api_error
        Api_errors.vgpu_type_not_compatible_with_running_type (fun () ->
          assert_gpus_available ~__context ~self:vm ~host:h'
      ) ;
      Alcotest.(check int64)
        "a refusing PGPU still reports no capacity" 0L
        (Xapi_pgpu_helpers.get_remaining_capacity ~__context ~self:pgpu
           ~vgpu_type:(Xapi_vgpu_type.find_or_create ~__context VGPU_T.k100)
           ~pre_allocate_list:[]
        )
  )

(* The only PGPU supports a type whose size is still 0, as an import leaves
   it. Starting a VM with it names the type's definition as unavailable,
   rather than asking for a VGPU on a PGPU with nothing on it. *)
let test_gpus_available_fails_unread_type () =
  on_pool_of_k1s (fun __context _ h' _ ->
      let group = the "GPU group" (Db.GPU_group.get_all ~__context) in
      let pgpu = the "PGPU on h'" (Db.Host.get_PGPUs ~__context ~self:h') in
      let unread =
        Xapi_vgpu_type.find_or_create ~__context VGPU_T.unread_type
      in
      Db.PGPU.add_supported_VGPU_types ~__context ~self:pgpu ~value:unread ;
      Db.PGPU.add_enabled_VGPU_types ~__context ~self:pgpu ~value:unread ;
      let vm = make_vm_with_vgpu_in_group ~__context VGPU_T.unread_type group in
      assert_raises_api_error Api_errors.vgpu_type_definition_unavailable
        (fun () -> assert_gpus_available ~__context ~self:vm ~host:h'
      )
  )

(* One PGPU full, the other running another type: the type conflict wins,
   whichever PGPU is which. *)
let test_gpus_available_full_and_type_conflict () =
  List.iter
    (fun swap ->
      on_pool_of_k1s (fun __context _ _ h'' ->
          let group = the "GPU group" (Db.GPU_group.get_all ~__context) in
          let full, conflicting =
            match Db.Host.get_PGPUs ~__context ~self:h'' with
            | [a; b] ->
                if swap then
                  (b, a)
                else
                  (a, b)
            | _ ->
                Alcotest.fail "expected two PGPUs on h''"
          in
          fill_pgpu ~__context full VGPU_T.k100 ;
          ignore
            (VGPU_T.make_vgpu ~__context ~resident_on:conflicting VGPU_T.k140q) ;
          let vm = make_vm_with_vgpu_in_group ~__context VGPU_T.k100 group in
          assert_raises_api_error
            Api_errors.vgpu_type_not_compatible_with_running_type (fun () ->
              assert_gpus_available ~__context ~self:vm ~host:h''
          )
      )
    )
    [false; true]

(*--- Xapi_vm_helpers.group_hosts_by_best_pgpu ---*)
let assert_list_is_set l =
  let rec inner ac = function
    | x :: xs ->
        Alcotest.(check bool) "List is not set" false (List.mem x ac) ;
        inner (x :: ac) xs
    | [] ->
        ()
  in
  inner [] l

let assert_host_group_coherent g =
  match g with
  | [] ->
      ()
  | (_, c) :: _ ->
      assert_list_is_set (List.map fst g) ;
      Alcotest.(check bool)
        "Score not same for all hosts in group" true
        (List.for_all (fun x -> snd x = c) g)

let assert_host_groups_equal g g' =
  match g' with
  | [] ->
      ()
  | _ ->
      let extract_host_strings g =
        let hosts = List.map fst g in
        List.sort String.compare (List.map Ref.string_of hosts)
      in
      Alcotest.(check (slist string String.compare))
        "check host strings" (extract_host_strings g) (extract_host_strings g') ;
      let score_of g = snd (List.hd g) in
      Alcotest.(check int64) "check host score" (score_of g) (score_of g')

let rec assert_equivalent expected_grouping actual_grouping =
  match (expected_grouping, actual_grouping) with
  | [], [] ->
      ()
  | [], xx ->
      Alcotest.fail
        (Printf.sprintf "%d more groups than expected." (List.length xx))
  | xx, [] ->
      Alcotest.fail
        (Printf.sprintf "%d fewer groups than expected." (List.length xx))
  | e :: es, g :: gs ->
      assert_host_group_coherent g ;
      assert_host_groups_equal e g ;
      assert_equivalent es gs

let assert_host_groups_equal g g' =
  match g' with
  | [] ->
      ()
  | _ ->
      let extract_host_strings hosts =
        List.sort String.compare (List.map Ref.string_of hosts)
      in
      Alcotest.(check (slist string String.compare))
        "check host strings" (extract_host_strings g) (extract_host_strings g')

let rec assert_equivalent_for_grouping expected_grouping actual_grouping =
  match (expected_grouping, actual_grouping) with
  | [], [] ->
      ()
  | [], xx ->
      Alcotest.fail
        (Printf.sprintf "%d more groups than expected." (List.length xx))
  | xx, [] ->
      Alcotest.fail
        (Printf.sprintf "%d fewer groups than expected." (List.length xx))
  | e :: es, g :: gs ->
      assert_host_groups_equal e g ;
      assert_equivalent_for_grouping es gs

let assert_grouping ~__context gpu_group ~visible_hosts vgpu_type g =
  let vgpu = VGPU_T.make_vgpu ~__context ~gPU_group:gpu_group vgpu_type in
  let host_lists = rank_hosts_by_best_vgpu ~__context vgpu visible_hosts in
  assert_equivalent_for_grouping g host_lists

let check_expectations ~__context gpu_group visible_hosts vgpu_type
    expected_grouping =
  assert_grouping ~__context gpu_group ~visible_hosts vgpu_type
    expected_grouping

let test_group_hosts_bf () =
  on_pool_of_k1s
    VGPU_T.(
      fun __context _ h' h'' ->
        let gpu_group = List.hd (Db.GPU_group.get_all ~__context) in
        Db.GPU_group.set_allocation_algorithm ~__context ~self:gpu_group
          ~value:`breadth_first ;
        match
          Db.Host.get_PGPUs ~__context ~self:h'
          @ Db.Host.get_PGPUs ~__context ~self:h''
        with
        | [h'_p; h''_p; h''_p'] ->
            check_expectations ~__context gpu_group [h'; h''] k100 [[h'']; [h']] ;
            check_expectations ~__context gpu_group [h'; h''] k140q
              [[h'']; [h']] ;
            ignore (make_vgpu ~__context ~resident_on:h''_p k100) ;
            check_expectations ~__context gpu_group [h'; h''] k100 [[h'']; [h']] ;
            check_expectations ~__context gpu_group [h'; h''] k140q [[h'; h'']] ;
            ignore (make_vgpu ~__context ~resident_on:h''_p' k140q) ;
            check_expectations ~__context gpu_group [h'; h''] k100 [[h']; [h'']] ;
            check_expectations ~__context gpu_group [h''] k140q [[h'']] ;
            ignore (make_vgpu ~__context ~resident_on:h'_p k100) ;
            check_expectations ~__context gpu_group [h'; h''] k100 [[h'; h'']] ;
            ignore (make_vgpu ~__context ~resident_on:h'_p k100) ;
            check_expectations ~__context gpu_group [h'; h''] k100 [[h'']; [h']]
        | _ ->
            Alcotest.fail
              "Test-failure: Unexpected number of pgpus in test setup"
    )

let test_group_hosts_df () =
  on_pool_of_k1s
    VGPU_T.(
      fun __context _ h' h'' ->
        let gpu_group = List.hd (Db.GPU_group.get_all ~__context) in
        Db.GPU_group.set_allocation_algorithm ~__context ~self:gpu_group
          ~value:`depth_first ;
        match
          Db.Host.get_PGPUs ~__context ~self:h'
          @ Db.Host.get_PGPUs ~__context ~self:h''
        with
        | [h'_p; h''_p; h''_p'] ->
            check_expectations ~__context gpu_group [h'; h''] k100 [[h']; [h'']] ;
            check_expectations ~__context gpu_group [h'; h''] k140q
              [[h']; [h'']] ;
            ignore (make_vgpu ~__context ~resident_on:h''_p k100) ;
            check_expectations ~__context gpu_group [h'; h''] k100 [[h']; [h'']] ;
            check_expectations ~__context gpu_group [h'; h''] k140q [[h'; h'']] ;
            ignore (make_vgpu ~__context ~resident_on:h''_p' k140q) ;
            check_expectations ~__context gpu_group [h'; h''] k100 [[h'']; [h']] ;
            check_expectations ~__context gpu_group [h''] k140q [[h'']] ;
            ignore (make_vgpu ~__context ~resident_on:h'_p k100) ;
            check_expectations ~__context gpu_group [h'; h''] k100 [[h'; h'']] ;
            ignore (make_vgpu ~__context ~resident_on:h'_p k100) ;
            check_expectations ~__context gpu_group [h'; h''] k100 [[h']; [h'']]
        | _ ->
            Alcotest.fail
              "Test-failure: Unexpected number of pgpus in test setup"
    )

let on_pool_of_intel_i350
    (f : Context.t -> API.ref_host -> API.ref_host -> API.ref_host -> 'a) =
  (* Note: f c h h' h'' applied to hosts with the same number of Intel I350 as 's
      Due to one host at most have one pif in a network, for h'', the remaining vfs for each pif doesn't matter.
      What really matters is on same sriov network,on different host h' and h'' pif's remaining vfs.
   *           +------------+  +----------------+ +--------------+
   *           |            |  | +----+ +----+  | |+----+  +----+|
   *           |            |  | |I350| | K1 |  | ||I350|  |I350||
   *           |            |  | +----+ +----+  | |+----+  +----+|
   *           +------------+  +----------------+ +--------------+
   *                 h                h'              h''
   *)
  let __context = T.make_test_database () in
  let h = List.hd (Db.Host.get_all ~__context) in
  (* Make two more hosts *)
  let h' = T.make_host ~__context () in
  let h'' = T.make_host ~__context () in
  let sriov_network1 =
    T.make_network ~__context ~name_description:"sriov1" ~bridge:"" ()
  in
  let sriov_network2 =
    T.make_network ~__context ~name_description:"sriov2" ~bridge:"" ()
  in
  let make_sriov_on (host, network) =
    let local_network =
      T.make_network ~__context ~name_description:"local_network" ()
    in
    let pf = T.make_pci ~__context ~host ~functions:1L ~driver_name:"igb" () in
    let physical_PIF = T.make_pif ~__context ~host ~network:local_network () in
    Db.PIF.set_PCI ~__context ~self:physical_PIF ~value:pf ;
    let logical_pif =
      T.create_sriov_pif ~__context ~pif:physical_PIF ~network ()
    in
    Db.PIF.set_currently_attached ~__context ~self:logical_pif ~value:true ;
    T.make_vfs_on_pf ~__context ~pf ~num:8L
  in
  List.iter make_sriov_on
    [(h', sriov_network1); (h'', sriov_network1); (h'', sriov_network2)] ;
  (* make one k1 on h' *)
  let gPU_group = T.make_gpu_group ~__context () in
  let (_ : API.ref_PGPU) =
    VGPU_T.(make_pgpu ~__context ~host:h' ~gPU_group default_k1)
  in
  f __context h h' h''

let make_vm_with_vif ~__context ~network =
  let vm = T.make_vm ~__context () in
  let (_ : API.ref_VIF) = T.make_vif ~__context ~vM:vm ~network () in
  vm

let make_allocated_vfs ~__context ~vm ~pci ~num =
  let rec allocate_vf num =
    if num > 0L then
      let _ = Pciops.reserve_free_virtual_function ~__context vm pci in
      allocate_vf (Int64.sub num 1L)
  in
  allocate_vf num

(* --- Xapi_network_sriov_helpers.is_sriov_network --- *)
let test_is_sriov_network_succeeds () =
  on_pool_of_intel_i350 (fun __context _ h' _ ->
      let local_logical_PIFs =
        Db.PIF.get_records_where ~__context
          ~expr:
            (And
               ( Eq (Field "host", Literal (Ref.string_of h'))
               , Eq (Field "physical", Literal "false")
               )
            )
      in
      let network =
        List.map
          (fun (rf, _) -> Db.PIF.get_network ~__context ~self:rf)
          local_logical_PIFs
        |> List.hd
      in
      Alcotest.(check bool)
        "check is sriov_network" true
        (Xapi_network_sriov_helpers.is_sriov_network ~__context ~self:network)
  )

(*--- Xapi_vm_helpers.assert_netsriov_available ---*)
let test_netsriov_available_succeeds () =
  on_pool_of_intel_i350 (fun __context _ h' _ ->
      let sriov_networks =
        List.find_all
          (fun network ->
            Xapi_network_sriov_helpers.is_sriov_network ~__context ~self:network
          )
          (Db.Network.get_all ~__context)
      in
      let network_on_h =
        List.find
          (fun network ->
            let pifs = Db.Network.get_PIFs ~__context ~self:network in
            List.exists
              (fun pif -> h' = Db.PIF.get_host ~__context ~self:pif)
              pifs
          )
          sriov_networks
      in
      let vm = make_vm_with_vif ~__context ~network:network_on_h in
      assert_netsriov_available ~__context ~self:vm ~host:h'
  )

(* If a host without a SR-IOV network was chosen,then the assert_can_see_networks will raise `vm_requires_net` before `assert_netsriov_available` *)
let test_netsriov_available_fails_no_netsriov () =
  on_pool_of_intel_i350 (fun __context h _ _ ->
      let sriov_network =
        List.find
          (fun network ->
            Xapi_network_sriov_helpers.is_sriov_network ~__context ~self:network
          )
          (Db.Network.get_all ~__context)
      in
      let vm = make_vm_with_vif ~__context ~network:sriov_network in
      assert_raises_api_error Api_errors.vm_requires_net (fun () ->
          assert_can_see_networks ~__context ~self:vm ~host:h
      )
  )

let test_netsriov_available_fails_no_capacity () =
  on_pool_of_intel_i350 (fun __context _ h' _ ->
      let sriov_networks =
        List.find_all
          (fun network ->
            Xapi_network_sriov_helpers.is_sriov_network ~__context ~self:network
          )
          (Db.Network.get_all ~__context)
      in
      let network_on_h =
        List.find
          (fun network ->
            let pifs = Db.Network.get_PIFs ~__context ~self:network in
            List.exists
              (fun pif -> h' = Db.PIF.get_host ~__context ~self:pif)
              pifs
          )
          sriov_networks
      in
      let vm = make_vm_with_vif ~__context ~network:network_on_h in
      match
        Xapi_network_sriov_helpers.get_local_underlying_pif ~__context
          ~network:network_on_h ~host:h'
      with
      | None ->
          Alcotest.fail "Cannot get underlying pif from sr-iov network"
      | Some pif ->
          let pci = Db.PIF.get_PCI ~__context ~self:pif in
          make_allocated_vfs ~__context ~vm ~pci ~num:8L ;
          assert_raises_api_error Api_errors.network_sriov_insufficient_capacity
            (fun () -> assert_netsriov_available ~__context ~self:vm ~host:h'
          )
  )

let assert_grouping_of_sriov ~__context ~network ~expection_groups =
  let host_lists =
    Xapi_network_sriov_helpers.group_hosts_by_best_sriov ~__context ~network
  in
  assert_equivalent expection_groups host_lists

let test_group_hosts_netsriov () =
  on_pool_of_intel_i350 (fun __context _ h' h'' ->
      let sriov_networks =
        List.find_all
          (fun network ->
            Xapi_network_sriov_helpers.is_sriov_network ~__context ~self:network
          )
          (Db.Network.get_all ~__context)
        |> List.sort (fun a b ->
            compare
              (List.length (Db.Network.get_PIFs ~__context ~self:a))
              (List.length (Db.Network.get_PIFs ~__context ~self:b))
        )
      in
      match sriov_networks with
      (* we create 2 sriov networks,one include h and h'' and the other only has h'' *)
      | n1 :: n2 :: _ ->
          (* n1 only have sriov on h'' *)
          assert_grouping_of_sriov ~__context ~network:n1
            ~expection_groups:[[(h'', 8L)]] ;
          (* n2 has sriovs on h' and h'' *)
          assert_grouping_of_sriov ~__context ~network:n2
            ~expection_groups:[[(h', 8L); (h'', 8L)]]
      | _ ->
          Alcotest.fail
            "Test-failure: Unexpected number of sriov network in test"
  )

let test_group_hosts_netsriov_unattached () =
  on_pool_of_intel_i350 (fun __context _ h' h'' ->
      let sriov_networks =
        List.find_all
          (fun network ->
            Xapi_network_sriov_helpers.is_sriov_network ~__context ~self:network
          )
          (Db.Network.get_all ~__context)
        |> List.sort (fun a b ->
            compare
              (List.length (Db.Network.get_PIFs ~__context ~self:a))
              (List.length (Db.Network.get_PIFs ~__context ~self:b))
        )
      in
      match sriov_networks with
      | n1 :: n2 :: _ ->
          (* n1 only have sriov on h'' *)
          let pif = List.hd (Db.Network.get_PIFs ~__context ~self:n1) in
          Db.PIF.set_currently_attached ~__context ~self:pif ~value:false ;
          assert_grouping_of_sriov ~__context ~network:n1
            ~expection_groups:[[(h'', 0L)]] ;
          let pif =
            List.find
              (fun self -> h'' = Db.PIF.get_host ~__context ~self)
              (Db.Network.get_PIFs ~__context ~self:n2)
          in
          Db.PIF.set_currently_attached ~__context ~self:pif ~value:false ;
          assert_grouping_of_sriov ~__context ~network:n2
            ~expection_groups:[[(h', 8L)]; [(h'', 0L)]]
      | _ ->
          Alcotest.fail
            "Test-failure: Unexpected number of sriov network in test"
  )

let test_group_hosts_netsriov_with_allocated () =
  on_pool_of_intel_i350 (fun __context _ h' h'' ->
      let sriov_networks =
        List.find_all
          (fun network ->
            Xapi_network_sriov_helpers.is_sriov_network ~__context ~self:network
          )
          (Db.Network.get_all ~__context)
        |> List.sort (fun a b ->
            compare
              (List.length (Db.Network.get_PIFs ~__context ~self:a))
              (List.length (Db.Network.get_PIFs ~__context ~self:b))
        )
      in
      match sriov_networks with
      (* we create 2 sriov networks,one include h and h'' and the other only has h'' *)
      | _ :: n2 :: _ -> (
          (* n2 has sriovs on h' and h'' *)
          let network_on_h =
            List.find
              (fun network ->
                let pifs = Db.Network.get_PIFs ~__context ~self:network in
                List.exists
                  (fun pif -> h' = Db.PIF.get_host ~__context ~self:pif)
                  pifs
              )
              sriov_networks
          in
          let vm = make_vm_with_vif ~__context ~network:network_on_h in
          match
            Xapi_network_sriov_helpers.get_local_underlying_pif ~__context
              ~network:network_on_h ~host:h'
          with
          | None ->
              Alcotest.fail
                "Test-failure: Cannot get underlying pif from sr-iov network"
          | Some pif ->
              let pci = Db.PIF.get_PCI ~__context ~self:pif in
              make_allocated_vfs ~__context ~vm ~pci ~num:2L ;
              assert_grouping_of_sriov ~__context ~network:n2
                ~expection_groups:[[(h'', 8L)]; [(h', 6L)]]
        )
      | _ ->
          Alcotest.fail
            "Test-failure: Unexpected number of sriov network in test"
  )

let on_pool_of_anti_affinity placement
    (f : Context.t -> API.ref_host -> API.ref_host -> API.ref_host -> 'a) =
  let __context = T.make_test_database () in
  let h1 =
    match Db.Host.get_all ~__context with
    | h :: _ ->
        h
    | [] ->
        T.make_host ~__context ()
  in
  (* Make two more hosts *)
  let h2 = T.make_host ~__context () in
  let h3 = T.make_host ~__context () in
  let g = T.make_vm_group ~__context ~placement () in
  f __context h1 h2 h3 g

let test_get_group_key_anti_affinity () =
  on_pool_of_anti_affinity `anti_affinity (fun __context _ _ _ g ->
      let vm = T.make_vm ~__context () in
      Db.VM.set_groups ~__context ~self:vm ~value:[g] ;
      match Xapi_vm_helpers.get_group_key ~__context ~vm with
      | `AntiAffinity _ ->
          ()
      | _ ->
          Alcotest.fail "Test-failure: Unexpected Group Key in test"
  )

let test_get_group_key_normal_group () =
  on_pool_of_anti_affinity `normal (fun __context _ _ _ g ->
      let vm = T.make_vm ~__context () in
      Db.VM.set_groups ~__context ~self:vm ~value:[g] ;
      match Xapi_vm_helpers.get_group_key ~__context ~vm with
      | `Other ->
          ()
      | _ ->
          Alcotest.fail "Test-failure: Unexpected Group Key in test"
  )

let test_get_group_key_vgpu () =
  on_pool_of_intel_i350 (fun __context _ _ _ ->
      let group = List.hd (Db.GPU_group.get_all ~__context) in
      let vm = make_vm_with_vgpu_in_group ~__context VGPU_T.k100 group in
      match Xapi_vm_helpers.get_group_key ~__context ~vm with
      | `VGPU _ ->
          ()
      | _ ->
          Alcotest.fail "Test-failure: Unexpected Group Key in test"
  )

let test_get_group_key_netsriov () =
  on_pool_of_intel_i350 (fun __context _ _ _ ->
      let sriov_network =
        List.find
          (fun network ->
            Xapi_network_sriov_helpers.is_sriov_network ~__context ~self:network
          )
          (Db.Network.get_all ~__context)
      in
      let vm = make_vm_with_vif ~__context ~network:sriov_network in
      match Xapi_vm_helpers.get_group_key ~__context ~vm with
      | `Netsriov _ ->
          ()
      | _ ->
          Alcotest.fail "Test-failure: Unexpected Group Key in test"
  )

let test_get_group_key_vgpu_and_netsriov () =
  on_pool_of_intel_i350 (fun __context _ _ _ ->
      let group = List.hd (Db.GPU_group.get_all ~__context) in
      let vm = make_vm_with_vgpu_in_group ~__context VGPU_T.k100 group in
      let sriov_network =
        List.find
          (fun network ->
            Xapi_network_sriov_helpers.is_sriov_network ~__context ~self:network
          )
          (Db.Network.get_all ~__context)
      in
      let (_ : API.ref_VIF) =
        T.make_vif ~__context ~vM:vm ~network:sriov_network ()
      in
      match Xapi_vm_helpers.get_group_key ~__context ~vm with
      | `VGPU _ ->
          ()
      | _ ->
          Alcotest.fail "Test-failure: Unexpected Group Key in test"
  )

let test_get_group_key_anti_affinity_and_vgpu_and_netsriov () =
  on_pool_of_intel_i350 (fun __context _ _ _ ->
      let group =
        match Db.GPU_group.get_all ~__context with
        | g :: _ ->
            g
        | [] ->
            Alcotest.fail "Can not find any GPU_group"
      in
      let vm = make_vm_with_vgpu_in_group ~__context VGPU_T.k100 group in
      let sriov_network =
        List.find
          (fun network ->
            Xapi_network_sriov_helpers.is_sriov_network ~__context ~self:network
          )
          (Db.Network.get_all ~__context)
      in
      let (_ : API.ref_VIF) =
        T.make_vif ~__context ~vM:vm ~network:sriov_network ()
      in
      let anti_affinity_group =
        T.make_vm_group ~__context ~placement:`anti_affinity ()
      in
      Db.VM.set_groups ~__context ~self:vm ~value:[anti_affinity_group] ;
      match Xapi_vm_helpers.get_group_key ~__context ~vm with
      | `AntiAffinity _ ->
          ()
      | _ ->
          Alcotest.fail "Test-failure: Unexpected Group Key in test"
  )

module VMAntiAffinityRankedGrpTest = struct
  type vm_state = Running | Starting | Migrating | Suspended | Paused | Halted

  type vm_info = {
      name: string option
    ; host: string option
    ; group: string option
    ; state: vm_state
  }

  type test_case = {
      description: string
    ; vm_to_start: vm_info
    ; other_vms: vm_info list
    ; hosts: string option list
    ; affinity_host: string option
    ; expected: string option list list
  }

  let vm_to_start = Some "vm"

  let vm1 = Some "vm1"

  let vm2 = Some "vm2"

  let vm3 = Some "vm3"

  let vm4 = Some "vm4"

  let vm5 = Some "vm5"

  let vm6 = Some "vm6"

  let h1 = Some "h1"

  let h2 = Some "h2"

  let h3 = Some "h3"

  let anti_affinity = Some "anti-affinity"

  let other_group = Some "other-group"

  let test_cases =
    [
      {
        description= "No other VM"
      ; vm_to_start=
          {name= vm_to_start; host= None; group= anti_affinity; state= Halted}
      ; other_vms= []
      ; hosts= [h1; h2; h3]
      ; affinity_host= None
      ; expected= [[h1; h2; h3]]
      }
    ; {
        description= "VMs not in group"
      ; vm_to_start=
          {name= vm_to_start; host= None; group= anti_affinity; state= Halted}
      ; other_vms=
          [
            {name= vm1; host= h2; group= None; state= Running}
          ; {name= vm2; host= h3; group= None; state= Running}
          ; {name= vm3; host= h3; group= None; state= Running}
          ]
      ; hosts= [h1; h2; h3]
      ; affinity_host= None
      ; expected= [[h1; h2; h3]]
      }
    ; {
        description= "VMs in other group"
      ; vm_to_start=
          {name= vm_to_start; host= None; group= anti_affinity; state= Halted}
      ; other_vms=
          [
            {name= vm1; host= h2; group= other_group; state= Running}
          ; {name= vm2; host= h3; group= other_group; state= Running}
          ; {name= vm3; host= h3; group= other_group; state= Running}
          ]
      ; hosts= [h1; h2; h3]
      ; affinity_host= None
      ; expected= [[h1; h2; h3]]
      }
    ; {
        description= "3 running VMs (h1(0) h2(1) h3(2))"
      ; vm_to_start=
          {name= vm_to_start; host= None; group= anti_affinity; state= Halted}
      ; other_vms=
          [
            {name= vm1; host= h2; group= anti_affinity; state= Running}
          ; {name= vm2; host= h3; group= anti_affinity; state= Running}
          ; {name= vm3; host= h3; group= anti_affinity; state= Running}
          ]
      ; hosts= [h1; h2; h3]
      ; affinity_host= None
      ; expected= [[h1]; [h2]; [h3]]
      }
    ; {
        description= "3 running VMs (h1(1) h2(1) h3(1))"
      ; vm_to_start=
          {name= vm_to_start; host= None; group= anti_affinity; state= Halted}
      ; other_vms=
          [
            {name= vm1; host= h1; group= anti_affinity; state= Running}
          ; {name= vm2; host= h2; group= anti_affinity; state= Running}
          ; {name= vm3; host= h3; group= anti_affinity; state= Running}
          ]
      ; hosts= [h1; h2; h3]
      ; affinity_host= None
      ; expected= [[h1; h2; h3]]
      }
    ; {
        description= "3 running VMs (h1(0) h2(0) h3(3))"
      ; vm_to_start=
          {name= vm_to_start; host= None; group= anti_affinity; state= Halted}
      ; other_vms=
          [
            {name= vm1; host= h3; group= anti_affinity; state= Running}
          ; {name= vm2; host= h3; group= anti_affinity; state= Running}
          ; {name= vm3; host= h3; group= anti_affinity; state= Running}
          ]
      ; hosts= [h1; h2; h3]
      ; affinity_host= None
      ; expected= [[h1; h2]; [h3]]
      }
    ; {
        description= "3 starting VMs (h1(0) h2(1) h3(2))"
      ; vm_to_start=
          {name= vm_to_start; host= None; group= anti_affinity; state= Halted}
      ; other_vms=
          [
            {name= vm1; host= h2; group= anti_affinity; state= Starting}
          ; {name= vm2; host= h3; group= anti_affinity; state= Starting}
          ; {name= vm3; host= h3; group= anti_affinity; state= Starting}
          ]
      ; hosts= [h1; h2; h3]
      ; affinity_host= None
      ; expected= [[h1]; [h2]; [h3]]
      }
    ; {
        description= "3 starting VMs (h1(1) h2(1) h3(1))"
      ; vm_to_start=
          {name= vm_to_start; host= None; group= anti_affinity; state= Halted}
      ; other_vms=
          [
            {name= vm1; host= h1; group= anti_affinity; state= Starting}
          ; {name= vm2; host= h2; group= anti_affinity; state= Starting}
          ; {name= vm3; host= h3; group= anti_affinity; state= Starting}
          ]
      ; hosts= [h1; h2; h3]
      ; affinity_host= None
      ; expected= [[h1; h2; h3]]
      }
    ; {
        description= "3 starting VMs (h1(0) h2(0) h3(3))"
      ; vm_to_start=
          {name= vm_to_start; host= None; group= anti_affinity; state= Halted}
      ; other_vms=
          [
            {name= vm1; host= h3; group= anti_affinity; state= Starting}
          ; {name= vm2; host= h3; group= anti_affinity; state= Starting}
          ; {name= vm3; host= h3; group= anti_affinity; state= Starting}
          ]
      ; hosts= [h1; h2; h3]
      ; affinity_host= None
      ; expected= [[h1; h2]; [h3]]
      }
    ; {
        description= "3 migrating VMs (h1(0) h2(1) h3(2))"
      ; vm_to_start=
          {name= vm_to_start; host= None; group= anti_affinity; state= Halted}
      ; other_vms=
          [
            {name= vm1; host= h2; group= anti_affinity; state= Migrating}
          ; {name= vm2; host= h3; group= anti_affinity; state= Migrating}
          ; {name= vm3; host= h3; group= anti_affinity; state= Migrating}
          ]
      ; hosts= [h1; h2; h3]
      ; affinity_host= None
      ; expected= [[h1]; [h2]; [h3]]
      }
    ; {
        description= "3 migrating VMs (h1(0) h2(0) h3(3))"
      ; vm_to_start=
          {name= vm_to_start; host= None; group= anti_affinity; state= Halted}
      ; other_vms=
          [
            {name= vm1; host= h3; group= anti_affinity; state= Migrating}
          ; {name= vm2; host= h3; group= anti_affinity; state= Migrating}
          ; {name= vm3; host= h3; group= anti_affinity; state= Migrating}
          ]
      ; hosts= [h1; h2; h3]
      ; affinity_host= None
      ; expected= [[h1; h2]; [h3]]
      }
    ; {
        description= "3 stopped VMs"
      ; vm_to_start=
          {name= vm_to_start; host= None; group= anti_affinity; state= Halted}
      ; other_vms=
          [
            {name= vm1; host= None; group= anti_affinity; state= Halted}
          ; {name= vm2; host= None; group= anti_affinity; state= Halted}
          ; {name= vm3; host= None; group= anti_affinity; state= Halted}
          ]
      ; hosts= [h1; h2; h3]
      ; affinity_host= None
      ; expected= [[h1; h2; h3]]
      }
    ; {
        description= "3 suspended VMs"
      ; vm_to_start=
          {name= vm_to_start; host= None; group= anti_affinity; state= Halted}
      ; other_vms=
          [
            {name= vm1; host= None; group= anti_affinity; state= Suspended}
          ; {name= vm2; host= None; group= anti_affinity; state= Suspended}
          ; {name= vm3; host= None; group= anti_affinity; state= Suspended}
          ]
      ; hosts= [h1; h2; h3]
      ; affinity_host= None
      ; expected= [[h1; h2; h3]]
      }
    ; {
        description= "3 paused VMs (h1(0) h2(1) h3(2))"
      ; vm_to_start=
          {name= vm_to_start; host= None; group= anti_affinity; state= Halted}
      ; other_vms=
          [
            {name= vm1; host= h2; group= anti_affinity; state= Paused}
          ; {name= vm2; host= h3; group= anti_affinity; state= Paused}
          ; {name= vm3; host= h3; group= anti_affinity; state= Paused}
          ]
      ; hosts= [h1; h2; h3]
      ; affinity_host= None
      ; expected= [[h1; h2; h3]]
      }
    ; {
        description= "3 running VMs with affinity-host"
      ; vm_to_start=
          {name= vm_to_start; host= None; group= anti_affinity; state= Halted}
      ; other_vms=
          [
            {name= vm1; host= h1; group= anti_affinity; state= Running}
          ; {name= vm2; host= h2; group= anti_affinity; state= Running}
          ; {name= vm3; host= h3; group= anti_affinity; state= Running}
          ]
      ; hosts= [h1; h2; h3]
      ; affinity_host= h1
      ; expected= [[h1]; [h2; h3]]
      }
    ; {
        description= "6 running VMs (h1(1) h2(2) h3(3))"
      ; vm_to_start=
          {name= vm_to_start; host= None; group= anti_affinity; state= Halted}
      ; other_vms=
          [
            {name= vm1; host= h1; group= anti_affinity; state= Running}
          ; {name= vm2; host= h2; group= anti_affinity; state= Running}
          ; {name= vm3; host= h2; group= anti_affinity; state= Running}
          ; {name= vm4; host= h3; group= anti_affinity; state= Running}
          ; {name= vm5; host= h3; group= anti_affinity; state= Running}
          ; {name= vm6; host= h3; group= anti_affinity; state= Running}
          ]
      ; hosts= [h1; h2; h3]
      ; affinity_host= None
      ; expected= [[h1]; [h2]; [h3]]
      }
    ; {
        description= "6 running VMs (h1(2) h2(2) h3(2))"
      ; vm_to_start=
          {name= vm_to_start; host= None; group= anti_affinity; state= Halted}
      ; other_vms=
          [
            {name= vm1; host= h1; group= anti_affinity; state= Running}
          ; {name= vm2; host= h1; group= anti_affinity; state= Running}
          ; {name= vm3; host= h2; group= anti_affinity; state= Running}
          ; {name= vm4; host= h2; group= anti_affinity; state= Running}
          ; {name= vm5; host= h3; group= anti_affinity; state= Running}
          ; {name= vm6; host= h3; group= anti_affinity; state= Running}
          ]
      ; hosts= [h1; h2; h3]
      ; affinity_host= None
      ; expected= [[h1; h2; h3]]
      }
    ]

  let make_hosts ~__context ~hosts =
    match hosts with
    | fst :: others ->
        let host1 =
          match Db.Host.get_all ~__context with
          | h :: _ ->
              h
          | _ ->
              T.make_host ~__context ()
        in
        Db.Host.set_name_label ~__context ~self:host1 ~value:(Option.get fst) ;
        List.iter
          (fun h ->
            let _ = T.make_host ~__context ~name_label:(Option.get h) () in
            ()
          )
          others
    | [] ->
        ()

  let make_vm_based_on_vm_info ~__context ~vm_info =
    let vm =
      T.make_vm ~__context
        ~name_label:(Option.value vm_info.name ~default:(Option.get vm_to_start))
        ()
    in
    ( match vm_info.group with
    | None ->
        ()
    | Some group_name ->
        let group =
          match Db.VM_group.get_by_name_label ~__context ~label:group_name with
          | g :: _ ->
              g
          | [] ->
              T.make_vm_group ~__context ~placement:`anti_affinity
                ~name_label:group_name ()
        in
        Db.VM.set_groups ~__context ~self:vm ~value:[group]
    ) ;
    ( match vm_info.host with
    | None ->
        ()
    | Some host_name -> (
        let host =
          match Db.Host.get_by_name_label ~__context ~label:host_name with
          | h :: _ ->
              h
          | [] ->
              Alcotest.fail "Can not find any host by name_label"
        in
        match vm_info.state with
        | Running ->
            Db.VM.set_power_state ~__context ~self:vm ~value:`Running ;
            Db.VM.set_resident_on ~__context ~self:vm ~value:host
        | Starting ->
            Db.VM.set_power_state ~__context ~self:vm ~value:`Halted ;
            Db.VM.set_scheduled_to_be_resident_on ~__context ~self:vm
              ~value:host
        | Migrating ->
            Db.VM.set_power_state ~__context ~self:vm ~value:`Running ;
            Db.VM.set_scheduled_to_be_resident_on ~__context ~self:vm
              ~value:host ;
            let other_hosts =
              Db.Host.get_all ~__context
              |> List.filter (fun h ->
                  Db.Host.get_name_label ~__context ~self:h <> host_name
              )
            in
            let other = match other_hosts with h :: _ -> h | [] -> Ref.null in
            Db.VM.set_resident_on ~__context ~self:vm ~value:other
        | Suspended ->
            Db.VM.set_power_state ~__context ~self:vm ~value:`Suspended
        | Paused ->
            Db.VM.set_power_state ~__context ~self:vm ~value:`Paused ;
            Db.VM.set_resident_on ~__context ~self:vm ~value:host
        | Halted ->
            Db.VM.set_power_state ~__context ~self:vm ~value:`Halted
      )
    ) ;
    vm

  let check_anti_affinity_grouping ~__context ~vm ~group expected_grouping =
    let host_lists = rank_hosts_by_placement ~__context ~vm ~group in
    assert_equivalent_for_grouping expected_grouping host_lists

  let test {vm_to_start; other_vms; hosts; affinity_host; expected; _} () =
    let __context = T.make_test_database () in
    make_hosts ~__context ~hosts ;
    let vm = make_vm_based_on_vm_info ~__context ~vm_info:vm_to_start in
    let _ =
      List.map
        (fun vm -> make_vm_based_on_vm_info ~__context ~vm_info:vm)
        other_vms
    in
    Db.VM.set_affinity ~__context ~self:vm
      ~value:
        ( match affinity_host with
        | None ->
            Ref.null
        | Some host_name -> (
          match Db.Host.get_by_name_label ~__context ~label:host_name with
          | h :: _ ->
              h
          | [] ->
              Alcotest.fail "Can not find any host by name_label"
        )
        ) ;
    let group =
      match Db.VM.get_groups ~__context ~self:vm with
      | g :: _ ->
          g
      | [] ->
          Alcotest.fail "The VM is not associated with any group"
    in
    check_anti_affinity_grouping ~__context ~vm ~group
      (List.map
         (fun list ->
           List.map
             (fun h ->
               match
                 Db.Host.get_by_name_label ~__context ~label:(Option.get h)
               with
               | h :: _ ->
                   h
               | [] ->
                   Alcotest.fail "Can not find any host by name_label"
             )
             list
         )
         expected
      )

  let generate_tests case = (case.description, `Quick, test case)

  let tests = List.map generate_tests test_cases
end

let test =
  [
    ("test_gpus_available_succeeds", `Quick, test_gpus_available_succeeds)
  ; ( "test_gpus_available_fails_no_pgpu"
    , `Quick
    , test_gpus_available_fails_no_pgpu
    )
  ; ( "test_gpus_available_fails_disabled_type"
    , `Quick
    , test_gpus_available_fails_disabled_type
    )
  ; ( "test_gpus_available_fails_no_capacity"
    , `Quick
    , test_gpus_available_fails_no_capacity
    )
  ; ( "test_gpus_available_fails_passed_through"
    , `Quick
    , test_gpus_available_fails_passed_through
    )
  ; ( "test_gpus_available_fails_passthrough_all_passed_through"
    , `Quick
    , test_gpus_available_fails_passthrough_all_passed_through
    )
  ; ( "test_gpus_available_fails_type_conflict"
    , `Quick
    , test_gpus_available_fails_type_conflict
    )
  ; ( "test_gpus_available_fails_unread_type"
    , `Quick
    , test_gpus_available_fails_unread_type
    )
  ; ( "test_gpus_available_full_and_type_conflict"
    , `Quick
    , test_gpus_available_full_and_type_conflict
    )
  ; ("test_group_hosts_bf", `Quick, test_group_hosts_bf)
  ; ("test_group_hosts_df", `Quick, test_group_hosts_df)
  ; ("test_is_sriov_network_succeeds", `Quick, test_is_sriov_network_succeeds)
  ; ( "test_netsriov_available_succeeds"
    , `Quick
    , test_netsriov_available_succeeds
    )
  ; ( "test_netsriov_available_fails_no_netsriov"
    , `Quick
    , test_netsriov_available_fails_no_netsriov
    )
  ; ( "test_netsriov_available_fails_no_capacity"
    , `Quick
    , test_netsriov_available_fails_no_capacity
    )
  ; ("test_group_hosts_netsriov", `Quick, test_group_hosts_netsriov)
  ; ( "test_group_hosts_netsriov_unattached"
    , `Quick
    , test_group_hosts_netsriov_unattached
    )
  ; ( "test_group_hosts_netsriov_with_allocated"
    , `Quick
    , test_group_hosts_netsriov_with_allocated
    )
  ; ( "test_get_group_key_anti_affinity"
    , `Quick
    , test_get_group_key_anti_affinity
    )
  ; ("test_get_group_key_normal_group", `Quick, test_get_group_key_normal_group)
  ; ("test_get_group_key_vgpu", `Quick, test_get_group_key_vgpu)
  ; ("test_get_group_key_netsriov", `Quick, test_get_group_key_netsriov)
  ; ( "test_get_group_key_vgpu_and_netsriov"
    , `Quick
    , test_get_group_key_vgpu_and_netsriov
    )
  ; ( "test_get_group_key_anti_affinity_and_vgpu_and_netsriov"
    , `Quick
    , test_get_group_key_anti_affinity_and_vgpu_and_netsriov
    )
  ]

let () =
  Suite_init.harness_init () ;
  Alcotest.run "Test VM Helpers suite"
    [("Test_vm_helpers", test @ VMAntiAffinityRankedGrpTest.tests)]
