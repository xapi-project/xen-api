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

let start_args ~__context ~scheduled extra_args =
  let self =
    Test_common.make_vgpu ~__context ~extra_args
      ~scheduled_to_be_resident_on_partition:scheduled ()
  in
  P.start_extra_args ~__context (Db.VGPU.get_record_internal ~__context ~self)

(* Fault: the argument names the row's start or its object, not the vendor's
   id of the instance *)
let test_a_start_on_a_present_row_passes_its_instance_id () =
  let __context = Test_common.make_test_database () in
  let _, row = card_with_row ~__context 3L in
  Alcotest.(check string)
    "the id is added after the VGPU's own arguments"
    "other=1,mig-gpu-instance-id=3"
    (start_args ~__context ~scheduled:row "other=1")

(* Planted fault: the start checks the request as well as the state, so a VM booked
   before the request cannot start *)
let test_a_start_on_a_row_asked_to_be_destroyed_passes_its_instance_id () =
  let __context = Test_common.make_test_database () in
  let _, row = card_with_row ~__context 3L in
  Db.GPU_partition.set_state_intent ~__context ~self:row ~value:`destroying ;
  Alcotest.(check string)
    "the id is added" "mig-gpu-instance-id=3"
    (start_args ~__context ~scheduled:row "")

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

(* Fault: the running VGPU's resident reference is not read, or the refresh
   reads the scheduled one and refuses *)
let test_a_running_vgpu_gets_its_resident_instance_id_and_never_raises () =
  let __context = Test_common.make_test_database () in
  let _, row = card_with_row ~__context 3L in
  let self =
    Test_common.make_vgpu ~__context ~extra_args:"other=1"
      ~resident_on_partition:row ()
  in
  Alcotest.(check string)
    "the resident partition's id" "other=1,mig-gpu-instance-id=3"
    (P.start_extra_args ~__context
       (Db.VGPU.get_record_internal ~__context ~self)
    )

let test =
  [
    ( "a start on a present row passes its GPU-instance id"
    , `Quick
    , test_a_start_on_a_present_row_passes_its_instance_id
    )
  ; ( "a start on a row asked to be destroyed passes its GPU-instance id"
    , `Quick
    , test_a_start_on_a_row_asked_to_be_destroyed_passes_its_instance_id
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
  ; ( "a running VGPU gets its resident instance id and never raises"
    , `Quick
    , test_a_running_vgpu_gets_its_resident_instance_id_and_never_raises
    )
  ]
