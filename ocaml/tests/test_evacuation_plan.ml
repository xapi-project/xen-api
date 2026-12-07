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

(* The dry run that places a VM's vGPUs carries its total from one VM to the
   next: what one VM is given is not free for the next. *)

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
  [("plan_vgpus carries the total", `Quick, test_plan_vgpus_carries_the_total)]
