(*
 * Copyright (C) Cloud Software Group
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

(* An evacuation plan counts the GPUs it gives its VMs across the whole plan:
   a VM sees what the VMs before it in the plan were given, and a VM that no
   longer fits is named in the plan as one that cannot move.

   The comment above a case names a fault that compiles and turns the case
   red. Three ways of writing the fold compile: the total rebuilt for each VM
   (today's behaviour: every VM is placed), each VM's own placements counted
   twice (VMs refused on a host with room), and the right one. *)

module H = Xapi_host

let profile = 47L

(* A partition-backed type, one vGPU per partition *)
let partition_type ~__context =
  let t =
    Test_common.make_vgpu_type ~__context ~implementation:`nvidia
      ~partition_slices:1L ~partition_max_vgpus:1L ~partition_profile_id:profile
      ()
  in
  Db.VGPU_type.set_compatible_types_on_pgpu ~__context ~self:t ~value:[t] ;
  t

(* Four of it fit on a whole GPU *)
let time_sliced_type ~__context =
  let t =
    Test_common.make_vgpu_type ~__context ~implementation:`nvidia
      ~size:(Int64.div Constants.pgpu_default_size 4L)
      ()
  in
  Db.VGPU_type.set_compatible_types_on_pgpu ~__context ~self:t ~value:[t] ;
  t

let gpu ~__context ~group ~host ?(mode = `enabled) types =
  Test_common.make_pgpu ~__context ~host ~gPU_group:group ~partition_mode:mode
    ~supported_VGPU_types:types ~enabled_VGPU_types:types ()

(* A divided GPU with [free] empty partitions *)
let divided_gpu ~__context ~group ~host ~free vgpu_type =
  let pgpu = gpu ~__context ~group ~host [vgpu_type] in
  for slot = 0 to free - 1 do
    let (_ : API.ref_GPU_partition) =
      Test_common.make_gpu_partition ~__context ~pGPU:pgpu ~profile:"1g"
        ~vendor_slot_id:(Int64.of_int slot) ~profile_id:profile ()
    in
    ()
  done ;
  pgpu

let uuid n = Printf.sprintf "00000000-0000-0000-0000-%012d" n

(* A VM running on [source] with one vGPU of each of [types], in [group] *)
let running_vm ~__context ~group ~source ~uuid:n types =
  let vm = Test_common.make_vm ~__context ~power_state:`Running () in
  Db.VM.set_uuid ~__context ~self:vm ~value:(uuid n) ;
  List.iteri
    (fun i vgpu_type ->
      let (_ : API.ref_VGPU) =
        Test_common.make_vgpu ~__context ~vM:vm ~gPU_group:group
          ~device:(string_of_int i) ~_type:vgpu_type ~resident_on:source ()
      in
      ()
    )
    types ;
  vm

let plan_of entries =
  let plans = Hashtbl.create 10 in
  List.iter (fun (vm, plan) -> Hashtbl.replace plans vm plan) entries ;
  plans

let string_of_plan = function
  | H.Migrate host ->
      "Migrate " ^ Ref.string_of host
  | H.Error (code, params) ->
      String.concat "," (code :: params)

let plan_t = Alcotest.testable (Fmt.of_to_string string_of_plan) ( = )

let migrate_t = Alcotest.(list string)

(* The plan's entry for [vm]; a VM the plan has lost fails the case *)
let plan_for plans vm =
  match Hashtbl.find_opt plans vm with
  | Some plan ->
      plan
  | None ->
      Alcotest.failf "the plan has no entry for VM %s" (Ref.string_of vm)

(* The VMs the plan still migrates, in the given order *)
let migrated plans vms =
  List.filter
    (fun vm ->
      match plan_for plans vm with H.Migrate _ -> true | H.Error _ -> false
    )
    vms
  |> List.map Ref.string_of

let check_migrated msg ~plans ~vms expected =
  Alcotest.check migrate_t msg
    (List.map Ref.string_of expected)
    (migrated plans vms)

(* A refused VM is named, with the error a start would raise *)
let check_refused ~__context msg ~plans ?(code = Api_errors.vm_requires_vgpu) vm
    =
  match plan_for plans vm with
  | H.Error (c, first :: _) ->
      Alcotest.(check string) (msg ^ ": the error") code c ;
      Alcotest.(check string)
        (msg ^ ": the error names the VM")
        (Ref.string_of vm) first
  | p ->
      Alcotest.failf "%s: expected %s for VM %s, got %s" msg code
        (Db.VM.get_uuid ~__context ~self:vm)
        (string_of_plan p)

type pool = {
    __context: Context.t
  ; group: API.ref_GPU_group
  ; source: API.ref_PGPU
  ; destination: API.ref_host
}

let make_pool () =
  let __context = Test_common.make_test_database () in
  let group = Test_common.make_gpu_group ~__context () in
  let source_host = Test_common.make_host ~__context () in
  let source = gpu ~__context ~group ~host:source_host [] in
  let destination = Test_common.make_host ~__context () in
  {__context; group; source; destination}

(* Three VMs and one free partition, the VMs given [uuids] in the order they
   are made. Returns the VMs in that order and the plan after the count. *)
let three_vms_one_partition uuids =
  let p = make_pool () in
  let __context = p.__context in
  let t = partition_type ~__context in
  let (_ : API.ref_PGPU) =
    divided_gpu ~__context ~group:p.group ~host:p.destination ~free:1 t
  in
  let vms =
    List.map
      (fun n ->
        running_vm ~__context ~group:p.group ~source:p.source ~uuid:n [t]
      )
      uuids
  in
  let plans =
    plan_of (List.map (fun vm -> (vm, H.Migrate p.destination)) vms)
  in
  H.count_gpus_across_plan ~__context plans ;
  (__context, vms, plans)

(* Fault: the total is rebuilt for each VM: all three are placed *)
let test_one_partition_places_one_vm () =
  let __context, vms, plans = three_vms_one_partition [1; 2; 3] in
  match vms with
  | [a; b; c] ->
      check_migrated "only the first by uuid moves" ~plans ~vms [a] ;
      check_refused ~__context "the second" ~plans b ;
      check_refused ~__context "the third" ~plans c
  | _ ->
      Alcotest.fail "three VMs"

(* The same pool with the uuids in reverse. Fault: a total that is not
   carried, or that counts a VM's own placement twice, gives three or none;
   an order taken from the table rather than from the uuids places another *)
let test_reverse_order_still_places_one_vm () =
  let __context, vms, plans = three_vms_one_partition [3; 2; 1] in
  match vms with
  | [a; b; c] ->
      check_migrated "only the first by uuid moves, made last" ~plans ~vms [c] ;
      check_refused ~__context "the second" ~plans b ;
      check_refused ~__context "the third" ~plans a
  | _ ->
      Alcotest.fail "three VMs"

(* The same plan counted again refuses the same VMs. Fault: the order
   depends on the table's *)
let test_the_same_plan_refuses_the_same_vms () =
  let p = make_pool () in
  let __context = p.__context in
  let t = partition_type ~__context in
  let (_ : API.ref_PGPU) =
    divided_gpu ~__context ~group:p.group ~host:p.destination ~free:1 t
  in
  let vms =
    List.map
      (fun n ->
        running_vm ~__context ~group:p.group ~source:p.source ~uuid:n [t]
      )
      [5; 2; 9; 4]
  in
  let count entries =
    let plans = plan_of entries in
    H.count_gpus_across_plan ~__context plans ;
    migrated plans vms
  in
  let entries = List.map (fun vm -> (vm, H.Migrate p.destination)) vms in
  let first = count entries in
  Alcotest.(check int) "one VM moves" 1 (List.length first) ;
  Alcotest.check migrate_t "entered in reverse: the same VM moves" first
    (count (List.rev entries)) ;
  Alcotest.check migrate_t "it is the first by uuid"
    [Ref.string_of (List.nth vms 1)]
    first

(* Fault: each VM's own placements counted twice: with a partition for each,
   VMs are refused *)
let test_room_for_every_vm_places_every_vm () =
  let p = make_pool () in
  let __context = p.__context in
  let t = partition_type ~__context in
  let (_ : API.ref_PGPU) =
    divided_gpu ~__context ~group:p.group ~host:p.destination ~free:3 t
  in
  let vms =
    List.map
      (fun n ->
        running_vm ~__context ~group:p.group ~source:p.source ~uuid:n [t]
      )
      [1; 2; 3]
  in
  let plans =
    plan_of (List.map (fun vm -> (vm, H.Migrate p.destination)) vms)
  in
  H.count_gpus_across_plan ~__context plans ;
  check_migrated "three partitions: all three move" ~plans ~vms vms ;
  (* and with two, the first two by uuid *)
  let p = make_pool () in
  let __context = p.__context in
  let t = partition_type ~__context in
  let (_ : API.ref_PGPU) =
    divided_gpu ~__context ~group:p.group ~host:p.destination ~free:2 t
  in
  let vms =
    List.map
      (fun n ->
        running_vm ~__context ~group:p.group ~source:p.source ~uuid:n [t]
      )
      [3; 1; 2]
  in
  let plans =
    plan_of (List.map (fun vm -> (vm, H.Migrate p.destination)) vms)
  in
  H.count_gpus_across_plan ~__context plans ;
  check_migrated "two partitions: the first two by uuid move" ~plans ~vms
    (List.tl vms)

(* A VM with two vGPUs and room for one is refused, and keeps nothing.
   Fault: the placements of a refused VM's first vGPUs stay in the total, and
   the VM after it is refused too *)
let test_a_refused_vm_keeps_no_partition () =
  let p = make_pool () in
  let __context = p.__context in
  let t = partition_type ~__context in
  let (_ : API.ref_PGPU) =
    divided_gpu ~__context ~group:p.group ~host:p.destination ~free:1 t
  in
  let two =
    running_vm ~__context ~group:p.group ~source:p.source ~uuid:1 [t; t]
  in
  let one = running_vm ~__context ~group:p.group ~source:p.source ~uuid:2 [t] in
  let plans =
    plan_of [(two, H.Migrate p.destination); (one, H.Migrate p.destination)]
  in
  H.count_gpus_across_plan ~__context plans ;
  check_refused ~__context "two vGPUs, one partition" ~plans two ;
  check_migrated "the VM after it has the partition" ~plans ~vms:[two; one]
    [one]

(* Fault: a VM that is not moving is counted, or a VM without a vGPU, or a
   refusal already in the plan, is changed *)
let test_only_moving_vms_with_vgpus_are_counted () =
  let p = make_pool () in
  let __context = p.__context in
  let t = partition_type ~__context in
  let (_ : API.ref_PGPU) =
    divided_gpu ~__context ~group:p.group ~host:p.destination ~free:1 t
  in
  let stays =
    running_vm ~__context ~group:p.group ~source:p.source ~uuid:1 [t]
  in
  let no_gpu =
    running_vm ~__context ~group:p.group ~source:p.source ~uuid:2 []
  in
  let moves =
    running_vm ~__context ~group:p.group ~source:p.source ~uuid:3 [t]
  in
  let refusal = H.Error (Api_errors.vm_requires_sr, ["sr"]) in
  let plans =
    plan_of
      [
        (stays, refusal)
      ; (no_gpu, H.Migrate p.destination)
      ; (moves, H.Migrate p.destination)
      ]
  in
  H.count_gpus_across_plan ~__context plans ;
  Alcotest.check plan_t "a refusal is kept" refusal (plan_for plans stays) ;
  Alcotest.check plan_t "a VM without a vGPU is not touched"
    (H.Migrate p.destination) (plan_for plans no_gpu) ;
  Alcotest.check plan_t "the VM that is not moving takes no partition"
    (H.Migrate p.destination) (plan_for plans moves)

(* Fault: the total is per plan rather than per GPU: a VM is refused by what
   another host's GPU gave *)
let test_each_destination_has_its_own_room () =
  let p = make_pool () in
  let __context = p.__context in
  let t = partition_type ~__context in
  let other = Test_common.make_host ~__context () in
  List.iter
    (fun host ->
      let (_ : API.ref_PGPU) =
        divided_gpu ~__context ~group:p.group ~host ~free:1 t
      in
      ()
    )
    [p.destination; other] ;
  let vm n =
    running_vm ~__context ~group:p.group ~source:p.source ~uuid:n [t]
  in
  let a = vm 1 and b = vm 2 and c = vm 3 in
  let plans =
    plan_of
      [
        (a, H.Migrate p.destination)
      ; (b, H.Migrate other)
      ; (c, H.Migrate p.destination)
      ]
  in
  H.count_gpus_across_plan ~__context plans ;
  check_migrated "one VM on each host" ~plans ~vms:[a; b; c] [a; b] ;
  check_refused ~__context "the second for the first host" ~plans c

(* Not only divided GPUs: a time-sliced type is counted across the plan too.
   Fault: the pass is limited to partition-backed types *)
let test_time_sliced_vgpus_are_counted_across_the_plan () =
  let p = make_pool () in
  let __context = p.__context in
  let t = time_sliced_type ~__context in
  let (_ : API.ref_PGPU) =
    gpu ~__context ~group:p.group ~host:p.destination ~mode:`disabled [t]
  in
  let vms =
    List.map
      (fun n ->
        running_vm ~__context ~group:p.group ~source:p.source ~uuid:n [t]
      )
      [5; 4; 3; 2; 1]
  in
  let plans =
    plan_of (List.map (fun vm -> (vm, H.Migrate p.destination)) vms)
  in
  H.count_gpus_across_plan ~__context plans ;
  match vms with
  | fifth :: first_four ->
      check_migrated "four fit on the GPU" ~plans ~vms first_four ;
      check_refused ~__context "the fifth by uuid" ~plans fifth
  | [] ->
      Alcotest.fail "five VMs"

(* A whole GPU passed through is given to one VM of the plan *)
let test_a_whole_gpu_is_given_once () =
  let p = make_pool () in
  let __context = p.__context in
  let t =
    Xapi_vgpu_type.find_or_create ~__context Xapi_vgpu_type.passthrough_gpu
  in
  let pCI =
    Test_common.make_pci ~__context ~host:p.destination ~functions:1L ()
  in
  let (_ : API.ref_PGPU) =
    Test_common.make_pgpu ~__context ~pCI ~host:p.destination ~gPU_group:p.group
      ~supported_VGPU_types:[t] ~enabled_VGPU_types:[t] ()
  in
  let a = running_vm ~__context ~group:p.group ~source:p.source ~uuid:1 [t] in
  let b = running_vm ~__context ~group:p.group ~source:p.source ~uuid:2 [t] in
  let plans =
    plan_of [(a, H.Migrate p.destination); (b, H.Migrate p.destination)]
  in
  H.count_gpus_across_plan ~__context plans ;
  check_migrated "one GPU, one VM" ~plans ~vms:[a; b] [a] ;
  check_refused ~__context "the second" ~plans ~code:Api_errors.vm_requires_gpu
    b

(* A pool with no GPU: the plan is the same, entry for entry, and nothing is
   written. Fault: a VM without a vGPU is touched, or the pass reorders or
   drops entries *)
let test_a_pool_without_gpus_keeps_its_plan () =
  let __context = Test_common.make_test_database () in
  let hosts = List.init 3 (fun _ -> Test_common.make_host ~__context ()) in
  let vms =
    List.init 6 (fun n ->
        let vm = Test_common.make_vm ~__context ~power_state:`Running () in
        Db.VM.set_uuid ~__context ~self:vm ~value:(uuid (6 - n)) ;
        vm
    )
  in
  let entries =
    List.mapi
      (fun i vm ->
        if i mod 3 = 2 then
          (vm, H.Error (Api_errors.host_not_enough_free_memory, ["x"]))
        else
          (vm, H.Migrate (List.nth hosts (i mod 3)))
      )
      vms
  in
  let plans = plan_of entries in
  let before = Hashtbl.to_seq plans |> List.of_seq |> List.sort compare in
  H.count_gpus_across_plan ~__context plans ;
  let after = Hashtbl.to_seq plans |> List.of_seq |> List.sort compare in
  Alcotest.(check (list (pair string plan_t)))
    "the same plan"
    (List.map (fun (vm, p) -> (Ref.string_of vm, p)) before)
    (List.map (fun (vm, p) -> (Ref.string_of vm, p)) after) ;
  Alcotest.(check int)
    "no vGPU was made" 0
    (List.length (Db.VGPU.get_all ~__context))

(* The dry run writes nothing: no vGPU is scheduled anywhere. Fault: the pass
   reserves *)
let test_the_count_writes_nothing () =
  let __context, vms, _ = three_vms_one_partition [1; 2; 3] in
  List.iter
    (fun vm ->
      List.iter
        (fun self ->
          Alcotest.(check bool)
            "not scheduled" false
            (Db.is_valid_ref __context
               (Db.VGPU.get_scheduled_to_be_resident_on ~__context ~self)
            ) ;
          Alcotest.(check bool)
            "no partition scheduled" false
            (Db.is_valid_ref __context
               (Db.VGPU.get_scheduled_to_be_resident_on_partition ~__context
                  ~self
               )
            )
        )
        (Db.VM.get_VGPUs ~__context ~self:vm)
    )
    vms

(* Vgpuops.plan_vgpus, the entry point: it returns the total with the VM's
   placements added, and leaves it alone when it raises *)
let test_plan_vgpus_carries_the_total () =
  let p = make_pool () in
  let __context = p.__context in
  let t = partition_type ~__context in
  let pgpu =
    divided_gpu ~__context ~group:p.group ~host:p.destination ~free:2 t
  in
  let a = running_vm ~__context ~group:p.group ~source:p.source ~uuid:1 [t] in
  let b = running_vm ~__context ~group:p.group ~source:p.source ~uuid:2 [t] in
  let c = running_vm ~__context ~group:p.group ~source:p.source ~uuid:3 [t] in
  let pairs_t = Alcotest.(list (pair string string)) in
  let strings = List.map (fun (v, p) -> (Ref.string_of v, Ref.string_of p)) in
  let after_a =
    Vgpuops.plan_vgpus ~__context ~pre_allocate_list:[] a p.destination
  in
  Alcotest.check pairs_t "a's vGPU on the GPU"
    (strings
       (List.map (fun v -> (v, pgpu)) (Db.VM.get_VGPUs ~__context ~self:a))
    )
    (strings after_a) ;
  let after_b =
    Vgpuops.plan_vgpus ~__context ~pre_allocate_list:after_a b p.destination
  in
  Alcotest.(check int) "b added to a" 2 (List.length after_b) ;
  Alcotest.check pairs_t "a's placement kept" (strings after_a)
    (strings (List.tl after_b)) ;
  ( match
      Vgpuops.plan_vgpus ~__context ~pre_allocate_list:after_b c p.destination
    with
  | _ ->
      Alcotest.fail "c fits only if the total is dropped"
  | exception Api_errors.Server_error (code, _) ->
      Alcotest.(check string) "c refused" Api_errors.vm_requires_vgpu code
  ) ;
  (* the same VM on its own still fits: the single-VM check is unchanged *)
  Xapi_vm_helpers.assert_gpus_available ~__context ~self:c ~host:p.destination

let test =
  [
    ("one partition places one VM", `Quick, test_one_partition_places_one_vm)
  ; ( "reverse order still places one VM"
    , `Quick
    , test_reverse_order_still_places_one_vm
    )
  ; ( "the same plan refuses the same VMs"
    , `Quick
    , test_the_same_plan_refuses_the_same_vms
    )
  ; ( "room for every VM places every VM"
    , `Quick
    , test_room_for_every_vm_places_every_vm
    )
  ; ( "a refused VM keeps no partition"
    , `Quick
    , test_a_refused_vm_keeps_no_partition
    )
  ; ( "only moving VMs with vGPUs are counted"
    , `Quick
    , test_only_moving_vms_with_vgpus_are_counted
    )
  ; ( "each destination has its own room"
    , `Quick
    , test_each_destination_has_its_own_room
    )
  ; ( "time-sliced vGPUs are counted across the plan"
    , `Quick
    , test_time_sliced_vgpus_are_counted_across_the_plan
    )
  ; ("a whole GPU is given once", `Quick, test_a_whole_gpu_is_given_once)
  ; ( "a pool without GPUs keeps its plan"
    , `Quick
    , test_a_pool_without_gpus_keeps_its_plan
    )
  ; ("the count writes nothing", `Quick, test_the_count_writes_nothing)
  ; ("plan_vgpus carries the total", `Quick, test_plan_vgpus_carries_the_total)
  ]
