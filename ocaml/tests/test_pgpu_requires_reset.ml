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

(* Admission and a GPU found stuck: a PGPU whose requires_reset is set takes
   no VGPU, and says why, on every path that places one: the PGPU's own
   capacity, the GPU group's, a VM's start, and a live import. A PGPU whose
   requires_reset is unset, which is what a health that is not known
   leaves, is counted as before.

   The comment above a case names a fault that compiles and turns the case
   red. *)

open Test_vgpu_common
module H = Xapi_pgpu_helpers

let stuck ~__context pgpu =
  Db.PGPU.set_requires_reset ~__context ~self:pgpu ~value:true

let capacity ~__context pgpu vgpu_type =
  H.get_remaining_capacity_internal ~__context ~self:pgpu
    ~vgpu_type:(Xapi_vgpu_type.find_or_create ~__context vgpu_type)
    ~pre_allocate_list:[]

let string_of_capacity = function
  | Ok n ->
      Printf.sprintf "Ok %Ld" n
  | Error (Vgpu_refusal.Requires_reset _) ->
      "Requires_reset"
  | Error (Vgpu_refusal.Insufficient_capacity _) ->
      "Insufficient_capacity"
  | Error (Vgpu_refusal.Type_not_enabled _) ->
      "Type_not_enabled"
  | Error r ->
      Vgpu_refusal.to_string r

let check_capacity ~__context msg expected pgpu vgpu_type =
  Alcotest.(check string)
    msg expected
    (capacity ~__context pgpu vgpu_type |> string_of_capacity)

let api_error f =
  match f () with
  | _ ->
      "accepted"
  | exception Api_errors.Server_error (code, params) ->
      String.concat " " (code :: params)

let pgpu_requires_reset pgpu =
  String.concat " " [Api_errors.pgpu_requires_reset; Ref.string_of pgpu]

(* One K1 on the local host, in a group of its own *)
let one_card ?(state = default_k1) () =
  let __context = Test_common.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let gPU_group = Test_common.make_gpu_group ~__context () in
  let pgpu = make_pgpu ~__context ~host ~gPU_group state in
  (__context, host, gPU_group, pgpu)

let full_k1 = {default_k1 with resident_VGPU_types= List.init 8 (fun _ -> k100)}

(* {1 The PGPU's own capacity} *)

(* The pair, row one. Fault: no health precondition, or one placed after
   the room is counted: a stuck card with room is admitted *)
let test_stuck_with_room_is_refused () =
  let __context, _, _, pgpu = one_card () in
  stuck ~__context pgpu ;
  check_capacity ~__context "a stuck card with room" "Requires_reset" pgpu k100

(* The pair, row two, the same card unset. Fault: requires_reset read the
   wrong way round, or every card refused *)
let test_not_stuck_counts_as_before () =
  let __context, _, _, pgpu = one_card () in
  check_capacity ~__context "the count of a card that is not stuck" "Ok 8" pgpu
    k100 ;
  check_capacity ~__context "a type of another size" "Ok 4" pgpu k140q

(* The trap of the ticket. Fault: the precondition turns a stuck card into
   "no room" (Ok 0L or Insufficient_capacity): its reason is lost and the
   operator waits for room that never comes *)
let test_stuck_never_reads_as_full () =
  let __context, _, _, pgpu = one_card () in
  stuck ~__context pgpu ;
  match capacity ~__context pgpu k100 with
  | Error (Vgpu_refusal.Requires_reset {pgpu= p}) ->
      Alcotest.(check string)
        "the refusal names the card" (Ref.string_of pgpu) p
  | Ok n ->
      Alcotest.failf "a stuck card degraded to a count of %Ld" n
  | Error r ->
      Alcotest.failf "a stuck card refused for another reason: %s"
        (Vgpu_refusal.to_string r)

(* Fault: the check refuses a healthy card that is full for its health, or
   a full card's refusal changes *)
let test_full_and_not_stuck_is_full () =
  let __context, _, _, pgpu = one_card ~state:full_k1 () in
  check_capacity ~__context "a full card that is not stuck"
    "Insufficient_capacity" pgpu k100

(* Fault: the room is counted before the health: a stuck card that is full
   reads as full, which says "wait" where it should say "reset" *)
let test_full_and_stuck_is_stuck () =
  let __context, _, _, pgpu = one_card ~state:full_k1 () in
  stuck ~__context pgpu ;
  check_capacity ~__context "a full card that is stuck" "Requires_reset" pgpu
    k100

(* Fault: the health is checked before the type: a card that could never
   host the type is reported as stuck, and the operator resets it for
   nothing *)
let test_a_type_reason_comes_first () =
  let __context, _, _, pgpu = one_card () in
  Db.PGPU.set_enabled_VGPU_types ~__context ~self:pgpu ~value:[] ;
  stuck ~__context pgpu ;
  check_capacity ~__context "a stuck card where the type is not enabled"
    "Type_not_enabled" pgpu k100

(* A stuck card is divided, as a stuck verdict needs MIG on, and a divided
   card takes no time-sliced type, stuck or not. Fault: the health is
   checked before the arm's own reasons, so the card is reported as stuck,
   which outranks every other card's reason, and a reset would not let it
   take the type *)
let test_a_divided_card_refuses_a_time_sliced_type_first () =
  let __context, _, _, pgpu = one_card () in
  Db.PGPU.set_partition_mode ~__context ~self:pgpu ~value:`enabled ;
  check_capacity ~__context "a divided card that is not stuck"
    "Insufficient_capacity" pgpu k100 ;
  stuck ~__context pgpu ;
  check_capacity ~__context "a divided card that is stuck"
    "Insufficient_capacity" pgpu k100

(* Fault: the check sits in one arm only, so a whole card passed through
   still lands on a stuck card *)
let test_passthrough_of_a_stuck_card_is_refused () =
  let __context, _, _, pgpu = one_card () in
  check_capacity ~__context "a card free to pass through" "Ok 1" pgpu
    Xapi_vgpu_type.passthrough_gpu ;
  stuck ~__context pgpu ;
  check_capacity ~__context "a stuck card passed through" "Requires_reset" pgpu
    Xapi_vgpu_type.passthrough_gpu

(* A divided card with a free partition. Fault: the check sits in the
   time-sliced arm only *)
let test_a_divided_stuck_card_is_refused () =
  let __context = Test_common.make_test_database () in
  let t =
    Test_common.make_vgpu_type ~__context ~implementation:`nvidia
      ~partition_slices:1L ~partition_max_vgpus:1L ~partition_profile_id:47L ()
  in
  Db.VGPU_type.set_compatible_types_on_pgpu ~__context ~self:t ~value:[t] ;
  let host = Test_common.make_host ~__context () in
  let pgpu =
    Test_common.make_pgpu ~__context ~host ~partition_mode:`enabled
      ~supported_VGPU_types:[t] ~enabled_VGPU_types:[t] ()
  in
  let _ =
    Test_common.make_gpu_partition ~__context ~pGPU:pgpu ~profile:"1g"
      ~vendor_slot_id:3L ~profile_id:47L ()
  in
  let check msg expected =
    Alcotest.(check string)
      msg expected
      (H.get_remaining_capacity_internal ~__context ~self:pgpu ~vgpu_type:t
         ~pre_allocate_list:[]
      |> string_of_capacity
      )
  in
  check "a free partition on a card that is not stuck" "Ok 1" ;
  stuck ~__context pgpu ;
  check "a free partition on a stuck card" "Requires_reset"

(* The API: PGPU.assert_can_run_VGPU raises the health error, and
   PGPU.get_remaining_capacity reads 0, as for every other refusal. Fault:
   the error is mapped to the capacity one *)
let test_the_pgpu_api () =
  let __context, _, gPU_group, pgpu = one_card () in
  stuck ~__context pgpu ;
  let vgpu = make_vgpu ~__context ~gPU_group k100 in
  Alcotest.(check string)
    "PGPU.assert_can_run_VGPU" (pgpu_requires_reset pgpu)
    (api_error (fun () ->
         Xapi_pgpu.assert_can_run_VGPU ~__context ~self:pgpu ~vgpu
     )
    ) ;
  Alcotest.(check int64)
    "PGPU.get_remaining_capacity" 0L
    (Xapi_pgpu.get_remaining_capacity ~__context ~self:pgpu
       ~vgpu_type:(Xapi_vgpu_type.find_or_create ~__context k100)
    )

(* {1 The GPU group} *)

let two_cards ~first ~second =
  let __context = Test_common.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let gPU_group = Test_common.make_gpu_group ~__context () in
  let a = make_pgpu ~__context ~host ~gPU_group first in
  let b = make_pgpu ~__context ~host ~gPU_group second in
  (__context, host, gPU_group, a, b)

let group_capacity ~__context gPU_group =
  Xapi_gpu_group.get_remaining_capacity_internal ~__context ~self:gPU_group
    ~vgpu_type:(Xapi_vgpu_type.find_or_create ~__context k100)
  |> string_of_capacity

(* Fault: the health refusal ranks below "full", so the operator reads that
   the group is full *)
let test_group_stuck_and_full_reports_stuck () =
  let __context, _, gPU_group, a, _ =
    two_cards ~first:default_k1 ~second:full_k1
  in
  stuck ~__context a ;
  Alcotest.(check string)
    "one card stuck with room, one full" "Requires_reset"
    (group_capacity ~__context gPU_group)

(* Fault: a stuck card's room is added to the group's *)
let test_group_counts_only_the_cards_not_stuck () =
  let __context, _, gPU_group, a, _ =
    two_cards ~first:default_k1 ~second:default_k1
  in
  Alcotest.(check string)
    "two cards with room" "Ok 16"
    (group_capacity ~__context gPU_group) ;
  stuck ~__context a ;
  Alcotest.(check string)
    "one of them stuck" "Ok 8"
    (group_capacity ~__context gPU_group)

(* {1 A VM's start} *)

let vm_with_vgpu ~__context gPU_group =
  let vm = Test_common.make_vm ~__context () in
  let vgpu = make_vgpu ~__context ~vm_ref:vm ~gPU_group k100 in
  (vm, vgpu)

let start_check ~__context ~host vm =
  api_error (fun () ->
      Xapi_vm_helpers.assert_gpus_available ~__context ~self:vm ~host
  )

(* Fault: VM.start's placement drops the card's reason and raises the
   generic VM_REQUIRES_VGPU *)
let test_start_on_a_stuck_card_says_so () =
  let __context, host, gPU_group, pgpu = one_card () in
  stuck ~__context pgpu ;
  let vm, _ = vm_with_vgpu ~__context gPU_group in
  Alcotest.(check string)
    "the start's check" (pgpu_requires_reset pgpu)
    (start_check ~__context ~host vm)

(* Fault: as above, the stuck card's reason lost to the full card's *)
let test_start_on_stuck_and_full_says_stuck () =
  let __context, host, gPU_group, a, _ =
    two_cards ~first:default_k1 ~second:full_k1
  in
  stuck ~__context a ;
  let vm, _ = vm_with_vgpu ~__context gPU_group in
  Alcotest.(check string)
    "the start's check" (pgpu_requires_reset a)
    (start_check ~__context ~host vm)

(* The control: a full card that is not stuck keeps the generic error *)
let test_start_on_a_full_card_is_generic () =
  let __context, host, gPU_group, _ = one_card ~state:full_k1 () in
  let vm, _ = vm_with_vgpu ~__context gPU_group in
  let error = start_check ~__context ~host vm in
  Alcotest.(check bool)
    (Printf.sprintf "VM_REQUIRES_VGPU, not %s" error)
    true
    (String.starts_with ~prefix:Api_errors.vm_requires_vgpu error)

(* Fault: the start is placed on the stuck card, or refused while another
   card has room *)
let test_start_goes_to_the_card_not_stuck () =
  let __context, host, gPU_group, a, b =
    two_cards ~first:default_k1 ~second:default_k1
  in
  stuck ~__context a ;
  let vm, vgpu = vm_with_vgpu ~__context gPU_group in
  Alcotest.(check string)
    "the start's check" "accepted"
    (start_check ~__context ~host vm) ;
  let placed =
    Vgpuops.allocate_vgpu_to_gpu ~__context vm host
      (Vgpuops.vgpu_of_ref ~__context vgpu)
  in
  Alcotest.(check (list (pair string string)))
    "placed on the card that is not stuck"
    [(Ref.string_of vgpu, Ref.string_of b)]
    (List.map (fun (v, p) -> (Ref.string_of v, Ref.string_of p)) placed)

(* {1 A live import from another pool} *)

let import_check ~__context vgpu =
  api_error (fun () ->
      Import.assert_can_live_import_vgpu ~__context
        (Db.VGPU.get_record ~__context ~self:vgpu)
  )

(* Fault: the import catches the refusal and raises the generic
   VM_REQUIRES_GPU *)
let test_import_to_a_stuck_card_says_so () =
  let __context, _, gPU_group, pgpu = one_card () in
  stuck ~__context pgpu ;
  let _, vgpu = vm_with_vgpu ~__context gPU_group in
  Alcotest.(check string)
    "the import's check" (pgpu_requires_reset pgpu)
    (import_check ~__context vgpu)

(* Fault: a stuck card stops the import while another card fits *)
let test_import_beside_a_stuck_card_fits () =
  let __context, _, gPU_group, a, _ =
    two_cards ~first:default_k1 ~second:default_k1
  in
  stuck ~__context a ;
  let _, vgpu = vm_with_vgpu ~__context gPU_group in
  Alcotest.(check string)
    "the import's check" "accepted"
    (import_check ~__context vgpu)

(* The control: a full card keeps the generic error *)
let test_import_to_a_full_card_is_generic () =
  let __context, _, gPU_group, _ = one_card ~state:full_k1 () in
  let _, vgpu = vm_with_vgpu ~__context gPU_group in
  let error = import_check ~__context vgpu in
  Alcotest.(check bool)
    (Printf.sprintf "VM_REQUIRES_GPU, not %s" error)
    true
    (String.starts_with ~prefix:Api_errors.vm_requires_gpu error)

(* {1 When the verdict is forgotten} *)

(* Fault: the start step clears nothing, or clears another host's cards *)
let test_forgotten_at_start () =
  let __context, host, gPU_group, pgpu = one_card () in
  let other_host = Test_common.make_host ~__context () in
  let elsewhere = make_pgpu ~__context ~host:other_host ~gPU_group default_k1 in
  stuck ~__context pgpu ;
  stuck ~__context elsewhere ;
  Xapi_gpu_health.forget_at_start ~__context ~host ;
  Alcotest.(check bool)
    "this host's card" false
    (Db.PGPU.get_requires_reset ~__context ~self:pgpu) ;
  Alcotest.(check bool)
    "another host's card" true
    (Db.PGPU.get_requires_reset ~__context ~self:elsewhere) ;
  check_capacity ~__context "this host's card is placed on again" "Ok 8" pgpu
    k100

(* Fault: xapi forgets the verdict before it knows whether the mode
   changed, so a refused change puts a card that is still stuck back into
   service. The change is refused here, as the start's GPU sync has not
   run *)
let test_kept_after_a_refused_mode_change () =
  let __context = Test_common.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let pCI =
    Test_common.make_pci ~__context ~host ~vendor_id:"10de"
      ~driver_name:"nvidia" ()
  in
  let card = Test_common.make_pgpu ~__context ~pCI ~host () in
  stuck ~__context card ;
  let lock =
    Gpu_lock.create
      ~dir:(Test_common.unused_path ())
      ~engaged:Xapi_pgpu.gpu_lock_engaged ()
  in
  let outcome = ref None in
  let ran =
    Xapi_host.with_gpu_partitioning_hold (fun held ->
        outcome :=
          Some
            (Xapi_host.set_mig_mode_on_gpu ~held ~__context ~lock ~card
               ~enable:false
            )
    )
  in
  Alcotest.(check bool) "the hold ran" true (ran = `Ran) ;
  ( match !outcome with
  | Some (Gpu_partition_probe.Mode_refused _) ->
      ()
  | Some _ | None ->
      Alcotest.fail "the mode change was expected to be refused"
  ) ;
  Alcotest.(check bool)
    "requires_reset" true
    (Db.PGPU.get_requires_reset ~__context ~self:card)

(* Fault: a verdict taken of GPU instances that a mode change removed is
   kept, so the card is refused after it was divided again; or it is
   forgotten after a command that changed nothing *)
let test_forgotten_after_a_mode_change () =
  let module P = Gpu_partition_probe in
  let cases =
    [
      ("set", P.Mode_set None, false)
    ; ("unknown", P.Mode_unknown "no answer", false)
    ; ("already", P.Mode_already None, true)
    ; ("refused", P.Mode_refused (P.Lock_refused "shut"), true)
    ; ("instances present", P.Mode_instances_present "gi 1", true)
    ; ("pending a reset", P.Mode_pending "at the next reset", true)
    ]
  in
  List.iter
    (fun (name, outcome, kept) ->
      let __context, _, _, pgpu = one_card () in
      stuck ~__context pgpu ;
      Xapi_gpu_health.forget_after_mode_change ~__context ~card:pgpu outcome ;
      Alcotest.(check bool)
        (Printf.sprintf "requires_reset after %s" name)
        kept
        (Db.PGPU.get_requires_reset ~__context ~self:pgpu)
    )
    cases

let test =
  [
    ( "a stuck card with room is refused"
    , `Quick
    , test_stuck_with_room_is_refused
    )
  ; ( "a card that is not stuck is counted as before"
    , `Quick
    , test_not_stuck_counts_as_before
    )
  ; ("a stuck card never reads as full", `Quick, test_stuck_never_reads_as_full)
  ; ( "a full card that is not stuck is full"
    , `Quick
    , test_full_and_not_stuck_is_full
    )
  ; ("a full card that is stuck is stuck", `Quick, test_full_and_stuck_is_stuck)
  ; ("a type's reason comes first", `Quick, test_a_type_reason_comes_first)
  ; ( "a divided card refuses a time-sliced type first"
    , `Quick
    , test_a_divided_card_refuses_a_time_sliced_type_first
    )
  ; ( "a stuck card is not passed through"
    , `Quick
    , test_passthrough_of_a_stuck_card_is_refused
    )
  ; ( "a divided stuck card is refused"
    , `Quick
    , test_a_divided_stuck_card_is_refused
    )
  ; ("the PGPU API", `Quick, test_the_pgpu_api)
  ; ( "a group of a stuck card and a full one reports the stuck one"
    , `Quick
    , test_group_stuck_and_full_reports_stuck
    )
  ; ( "a group counts only the cards that are not stuck"
    , `Quick
    , test_group_counts_only_the_cards_not_stuck
    )
  ; ( "a start on a stuck card says so"
    , `Quick
    , test_start_on_a_stuck_card_says_so
    )
  ; ( "a start on a stuck card and a full one says stuck"
    , `Quick
    , test_start_on_stuck_and_full_says_stuck
    )
  ; ( "a start on a full card keeps the generic error"
    , `Quick
    , test_start_on_a_full_card_is_generic
    )
  ; ( "a start goes to the card that is not stuck"
    , `Quick
    , test_start_goes_to_the_card_not_stuck
    )
  ; ( "an import to a stuck card says so"
    , `Quick
    , test_import_to_a_stuck_card_says_so
    )
  ; ( "an import beside a stuck card fits"
    , `Quick
    , test_import_beside_a_stuck_card_fits
    )
  ; ( "an import to a full card keeps the generic error"
    , `Quick
    , test_import_to_a_full_card_is_generic
    )
  ; ("the verdict is forgotten at xapi's start", `Quick, test_forgotten_at_start)
  ; ( "the verdict is kept after a refused MIG mode change"
    , `Quick
    , test_kept_after_a_refused_mode_change
    )
  ; ( "the verdict is forgotten after a MIG mode change"
    , `Quick
    , test_forgotten_after_a_mode_change
    )
  ]
