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

(* The GPU-instance id that a start hands to xenopsd for a VGPU booked on a
   partition, and the booking's refusal of a partition that the GPU does not
   show.

   The comment above a case names a fault that compiles and turns the case
   red. *)

module P = Xapi_gpu_partition
module Lifecycle = Gpu.Gpu_partition_lifecycle

let refs () = Alcotest.list (Alcotest_comparators.ref ())

(* A card with one partition row, on the vendor's GPU instance [slot] *)
let card_with_row ~__context ?(state = `present) ?(managed_by = `manual) slot =
  let host = Test_common.make_host ~__context () in
  let pgpu = Test_common.make_pgpu ~__context ~host () in
  let row =
    Test_common.make_gpu_partition ~__context ~pGPU:pgpu ~profile:"1g" ~state
      ~managed_by ~vendor_slot_id:slot ~placement_start:0L ~placement_size:1L ()
  in
  (pgpu, row)

let choosing row ~__context:_ ~self:_ = Some row

let scheduled_partition ~__context ~self =
  Db.VGPU.get_scheduled_to_be_resident_on_partition ~__context ~self

let start_args ~__context ?(resident = Ref.null) ~scheduled extra_args =
  P.start_extra_args ~__context ~scheduled ~resident ~extra_args

(* Fault: the argument names the row's start or its object, not the vendor's
   id of the instance *)
let test_a_start_on_a_present_row_passes_its_instance_id () =
  let __context = Test_common.make_test_database () in
  let _, row = card_with_row ~__context 3L in
  Alcotest.(check string)
    "the id is added after the VGPU's own arguments"
    "other=1,mig-gpu-instance-id=3"
    (start_args ~__context ~scheduled:row "other=1")

(* Fault: an unbooked VGPU also gets an id, or loses its arguments *)
let test_a_start_on_no_row_passes_the_extra_args_as_they_are () =
  let __context = Test_common.make_test_database () in
  Alcotest.(check string)
    "the arguments are unchanged" "other=1"
    (start_args ~__context ~scheduled:Ref.null "other=1")

(* Fault: the booking does not look at the row's state *)
let test_a_start_on_a_pending_row_is_refused () =
  let __context = Test_common.make_test_database () in
  let pgpu, row = card_with_row ~__context ~state:`pending 3L in
  let self =
    Test_common.make_vgpu ~__context ~scheduled_to_be_resident_on:pgpu ()
  in
  ( match P.apply ~__context ~self ~choose:(choosing row) Lifecycle.Reserve with
  | () ->
      Alcotest.fail "the booking was not refused"
  | exception Api_errors.Server_error (code, [_; reason; _])
    when String.equal code Api_errors.gpu_partition_request_refused ->
      Alcotest.(check string)
        "the reason" P.Create_reason.partition_not_present reason
  ) ;
  Alcotest.check (refs ()) "the VGPU holds no partition" [Ref.null]
    [scheduled_partition ~__context ~self]

(* Fault: the refusal is made for every row, so a present row is refused too *)
let test_a_start_on_a_present_row_is_booked () =
  let __context = Test_common.make_test_database () in
  let pgpu, row = card_with_row ~__context 3L in
  let self =
    Test_common.make_vgpu ~__context ~scheduled_to_be_resident_on:pgpu ()
  in
  P.apply ~__context ~self ~choose:(choosing row) Lifecycle.Reserve ;
  Alcotest.check (refs ()) "the VGPU is booked on the row" [row]
    [scheduled_partition ~__context ~self]

(* Fault: the id is dropped from the arguments, as a stale one is, and the
   start goes on with another id than the administrator's *)
let test_an_administrators_own_instance_id_is_refused_at_start () =
  let __context = Test_common.make_test_database () in
  let _, row = card_with_row ~__context 3L in
  match start_args ~__context ~scheduled:row "mig-gpu-instance-id=6" with
  | _ ->
      Alcotest.fail "the start was not refused"
  | exception Api_errors.Server_error (code, [key; value; _])
    when String.equal code Api_errors.value_not_supported ->
      Alcotest.(check (pair string string))
        "the argument and its value"
        ("mig-gpu-instance-id", "6")
        (key, value)

(* Fault: the start does not look at the row's state, so a row that became
   pending or destroying after the booking passes a stale id *)
let test_a_start_on_a_row_no_longer_present_is_refused () =
  let __context = Test_common.make_test_database () in
  let _, row = card_with_row ~__context ~state:`pending 3L in
  match start_args ~__context ~scheduled:row "other=1" with
  | _ ->
      Alcotest.fail "the start was not refused"
  | exception Api_errors.Server_error (code, [_; reason; _])
    when String.equal code Api_errors.gpu_partition_request_refused ->
      Alcotest.(check string)
        "the reason" P.Create_reason.partition_not_present reason

(* Fault: the id is read from the scheduled partition only, so the stored
   config of a running VM loses it at the first refresh after its booking is
   confirmed, and a reboot inside xenopsd starts the vGPU unpinned *)
let test_a_running_vgpu_keeps_its_instance_id () =
  let __context = Test_common.make_test_database () in
  let _, row = card_with_row ~__context 3L in
  Alcotest.(check string)
    "the resident partition's id" "other=1,mig-gpu-instance-id=3"
    (start_args ~__context ~resident:row ~scheduled:Ref.null "other=1")

(* Fault: a refresh of a running VM's config fails because a read has marked
   the partition it runs on pending *)
let test_a_running_vgpu_on_a_row_no_longer_present_is_not_refused () =
  let __context = Test_common.make_test_database () in
  let _, row = card_with_row ~__context ~state:`pending 3L in
  Alcotest.(check string)
    "the id it runs on" "mig-gpu-instance-id=3"
    (start_args ~__context ~resident:row ~scheduled:Ref.null "")

(* Fault: the resident partition wins over the booking, so the destination of
   a move is built with the instance id of the source *)
let test_the_booking_wins_over_the_resident_partition () =
  let __context = Test_common.make_test_database () in
  let _, source = card_with_row ~__context 3L in
  let _, destination = card_with_row ~__context 5L in
  Alcotest.(check string)
    "the booked partition's id" "mig-gpu-instance-id=5"
    (start_args ~__context ~resident:source ~scheduled:destination "")

(* Fault: a resident partition that is gone raises, or pins a stale id *)
let test_a_resident_partition_that_is_gone_pins_nothing () =
  let __context = Test_common.make_test_database () in
  let _, row = card_with_row ~__context 3L in
  Db.GPU_partition.destroy ~__context ~self:row ;
  Alcotest.(check string)
    "the arguments are unchanged" "other=1"
    (start_args ~__context ~resident:row ~scheduled:Ref.null "other=1")

(* Fault: unpinning drops other arguments, or keeps the id *)
let test_unpinning_drops_only_the_instance_id () =
  List.iter
    (fun (given, expected) ->
      Alcotest.(check string) given expected (P.without_instance_id given)
    )
    [
      ("other=1,mig-gpu-instance-id=3", "other=1")
    ; ("mig-gpu-instance-id=3", "")
    ; ("a=1, mig-gpu-instance-id=3 ,b=2", "a=1,b=2")
    ; ("other=1", "other=1")
    ; ("", "")
    ]

(* Fault: an id an administrator set on a running VM's vGPU makes every
   refresh of the VM's config fail, so nothing reaches xenopsd and the VM can
   no longer be migrated *)
let test_a_running_vgpus_refresh_replaces_an_administrators_id () =
  let __context = Test_common.make_test_database () in
  let _, row = card_with_row ~__context 3L in
  Alcotest.(check string)
    "the id it runs on replaces the administrator's"
    "other=1,mig-gpu-instance-id=3"
    (start_args ~__context ~resident:row ~scheduled:Ref.null
       "mig-gpu-instance-id=6,other=1"
    )

(* --- the metadata pushed while a VM moves to another pool --- *)

module Md = Xapi_xenops.Xenopsd_metadata

exception Move_failed

(* A running VM with an NVIDIA vGPU on the partition of GPU instance 3 *)
let vm_on_partition ~__context =
  let pgpu, row = card_with_row ~__context 3L in
  let pci = Test_common.make_pci ~__context () in
  Db.PGPU.set_PCI ~__context ~self:pgpu ~value:pci ;
  let vgpu_type =
    Test_common.make_vgpu_type ~__context ~implementation:`nvidia ()
  in
  let vm = Test_common.make_vm ~__context () in
  Db.VM.set_power_state ~__context ~self:vm ~value:`Running ;
  let _ =
    Test_common.make_vgpu ~__context ~vM:vm ~_type:vgpu_type ~resident_on:pgpu
      ~resident_on_partition:row ()
  in
  vm

let pushed_args ~__context vm =
  (Md.metadata_to_push ~__context ~self:vm).Xenops_interface.Metadata.vgpus
  |> List.map (fun v ->
      match v.Xenops_interface.Vgpu.implementation with
      | Xenops_interface.Vgpu.Nvidia n ->
          n.Xenops_interface.Vgpu.extra_args
      | _ ->
          Alcotest.fail "the vGPU is not an NVIDIA one"
  )

(* Fault: only the refresh before the move pins the destination's instance,
   so a push on an event on the VM during the move, which reads this pool's
   database, pins the source's instance into the metadata the other pool
   receives; or the mark is kept by VM, not by device, and pins another VM *)
let test_a_push_during_a_move_to_another_pool_pins_the_booked_instance () =
  let __context = Test_common.make_test_database () in
  let vm = vm_on_partition ~__context in
  let other = vm_on_partition ~__context in
  let source = ["mig-gpu-instance-id=3"] in
  Alcotest.(check (list string)) "before" source (pushed_args ~__context vm) ;
  Md.while_moving_to_another_pool ~__context ~self:vm
    ~instance_ids:[("0", 5L)]
    (fun () ->
      Alcotest.(check (list string))
        "during the move: the destination's instance" ["mig-gpu-instance-id=5"]
        (pushed_args ~__context vm) ;
      Alcotest.(check (list string))
        "another VM keeps its own" source
        (pushed_args ~__context other)
    ) ;
  Alcotest.(check (list string)) "after" source (pushed_args ~__context vm)

(* Fault: a vGPU the destination booked nothing for (an older pool, which
   cannot book) keeps the source's instance id, which names an instance of
   another card *)
let test_a_vgpu_booked_nothing_elsewhere_is_pinned_to_no_instance () =
  let __context = Test_common.make_test_database () in
  let vm = vm_on_partition ~__context in
  Md.while_moving_to_another_pool ~__context ~self:vm ~instance_ids:[]
    (fun () ->
      Alcotest.(check (list string))
        "no instance id" [""]
        (pushed_args ~__context vm)
  )

(* Fault: the mark outlives a move that fails, so the VM, still running here,
   is pinned to the destination's instance and a reboot inside xenopsd
   starts it on an instance of another card *)
let test_a_failed_move_to_another_pool_pins_again () =
  let __context = Test_common.make_test_database () in
  let vm = vm_on_partition ~__context in
  ( try
      Md.while_moving_to_another_pool ~__context ~self:vm
        ~instance_ids:[("0", 5L)]
        (fun () -> raise Move_failed)
    with Move_failed -> ()
  ) ;
  Alcotest.(check (list string))
    "pinned to its own instance again" ["mig-gpu-instance-id=3"]
    (pushed_args ~__context vm)

(* What each push of [move] carries, in order *)
let recording_push pushes ~__context ~self =
  pushes := pushed_args ~__context self :: !pushes

(* Fault: after a failed move to another pool nothing is pushed until the
   next event on the VM, so xenopsd keeps the other pool's instance id for a
   VM that runs here; or the push is made before the mark is removed and
   sends that id again *)
let test_a_failed_move_to_another_pool_pushes_the_vms_own_instance () =
  let __context = Test_common.make_test_database () in
  let vm = vm_on_partition ~__context in
  let pushes = ref [] in
  ( try
      Md.move ~push:(recording_push pushes) ~__context ~self:vm
        ~destination:(Md.Other_pool [("0", 5L)])
        (fun () -> raise Move_failed)
    with Move_failed -> ()
  ) ;
  Alcotest.(check (list (list string)))
    "the destination's before the move, its own after the failure"
    [["mig-gpu-instance-id=5"]; ["mig-gpu-instance-id=3"]]
    (List.rev !pushes)

(* Fault: a move that succeeds is pushed again, which sends the metadata of a
   VM that has left *)
let test_a_move_to_another_pool_that_succeeds_is_pushed_once () =
  let __context = Test_common.make_test_database () in
  let vm = vm_on_partition ~__context in
  let pushes = ref [] in
  Md.move ~push:(recording_push pushes) ~__context ~self:vm
    ~destination:(Md.Other_pool [("0", 5L)])
    ignore ;
  Alcotest.(check (list (list string)))
    "the destination's, once"
    [["mig-gpu-instance-id=5"]]
    (List.rev !pushes)

(* Fault: the destination's id is added next to the source's, or replaces
   other arguments *)
let test_pinning_replaces_only_the_instance_id () =
  List.iter
    (fun (id, given, expected) ->
      Alcotest.(check string) given expected (P.with_instance_id id given)
    )
    [
      (Some 5L, "other=1,mig-gpu-instance-id=3", "other=1,mig-gpu-instance-id=5")
    ; (Some 5L, "", "mig-gpu-instance-id=5")
    ; (None, "other=1,mig-gpu-instance-id=3", "other=1")
    ; (None, "other=1", "other=1")
    ]

let test =
  [
    ( "a start on a present row passes its GPU-instance id"
    , `Quick
    , test_a_start_on_a_present_row_passes_its_instance_id
    )
  ; ( "a start on no row passes the extra_args as they are"
    , `Quick
    , test_a_start_on_no_row_passes_the_extra_args_as_they_are
    )
  ; ( "a start on a pending row is refused"
    , `Quick
    , test_a_start_on_a_pending_row_is_refused
    )
  ; ( "a start on a present row is booked"
    , `Quick
    , test_a_start_on_a_present_row_is_booked
    )
  ; ( "an administrator's own mig-gpu-instance-id is refused at start"
    , `Quick
    , test_an_administrators_own_instance_id_is_refused_at_start
    )
  ; ( "a start on a row that is no longer present is refused"
    , `Quick
    , test_a_start_on_a_row_no_longer_present_is_refused
    )
  ; ( "a running vGPU keeps its GPU-instance id"
    , `Quick
    , test_a_running_vgpu_keeps_its_instance_id
    )
  ; ( "a running vGPU on a row no longer present is not refused"
    , `Quick
    , test_a_running_vgpu_on_a_row_no_longer_present_is_not_refused
    )
  ; ( "the booking wins over the resident partition"
    , `Quick
    , test_the_booking_wins_over_the_resident_partition
    )
  ; ( "a resident partition that is gone pins nothing"
    , `Quick
    , test_a_resident_partition_that_is_gone_pins_nothing
    )
  ; ( "unpinning drops only the GPU-instance id"
    , `Quick
    , test_unpinning_drops_only_the_instance_id
    )
  ; ( "a running vGPU's refresh replaces an administrator's id"
    , `Quick
    , test_a_running_vgpus_refresh_replaces_an_administrators_id
    )
  ; ( "a push during a move to another pool pins the booked instance"
    , `Quick
    , test_a_push_during_a_move_to_another_pool_pins_the_booked_instance
    )
  ; ( "a vGPU booked nothing elsewhere is pinned to no instance"
    , `Quick
    , test_a_vgpu_booked_nothing_elsewhere_is_pinned_to_no_instance
    )
  ; ( "a failed move to another pool pins again"
    , `Quick
    , test_a_failed_move_to_another_pool_pins_again
    )
  ; ( "a failed move to another pool pushes the VM's own instance"
    , `Quick
    , test_a_failed_move_to_another_pool_pushes_the_vms_own_instance
    )
  ; ( "a move to another pool that succeeds is pushed once"
    , `Quick
    , test_a_move_to_another_pool_that_succeeds_is_pushed_once
    )
  ; ( "pinning replaces only the GPU-instance id"
    , `Quick
    , test_pinning_replaces_only_the_instance_id
    )
  ]
