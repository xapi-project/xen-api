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

(* With the default chooser no transition can write a partition reference.

   "The reference is still null" is also true of wiring that is never called,
   so each inertness arm has a positive control beside it: the same
   transition with a chooser that picks, writing the reference it should. *)

module Lifecycle = Gpu.Gpu_partition_lifecycle

let ref_t () = Alcotest.testable (Fmt.of_to_string Ref.string_of) ( = )

let check_null msg r = Alcotest.check (ref_t ()) msg Ref.null r

let refs_of ~__context ~self =
  ( Db.VGPU.get_resident_on_partition ~__context ~self
  , Db.VGPU.get_scheduled_to_be_resident_on_partition ~__context ~self
  )

let fresh_vgpu ~__context = Test_common.make_vgpu ~__context ()

(* A partition on a card. A chooser's pick is only written when it is on the
   card the VGPU holds at the card level, so the positive controls below hold
   that card too. *)
let card_and_partition ~__context =
  let pGPU = Test_common.make_pgpu ~__context () in
  (pGPU, Test_common.make_gpu_partition ~__context ~pGPU ())

(* -- inertness ------------------------------------------------------------ *)

let test_every_transition_is_inert () =
  let __context = Test_common.make_test_database () in
  List.iter
    (fun transition ->
      let self = fresh_vgpu ~__context in
      Xapi_gpu_partition.apply ~__context ~self transition ;
      let resident, scheduled = refs_of ~__context ~self in
      let name = Lifecycle.string_of_transition transition in
      check_null (name ^ ": resident_on_partition must stay null") resident ;
      check_null
        (name ^ ": scheduled_to_be_resident_on_partition must stay null")
        scheduled
    )
    Lifecycle.all_transitions

let test_locked_form_is_inert () =
  let __context = Test_common.make_test_database () in
  List.iter
    (fun transition ->
      let self = fresh_vgpu ~__context in
      Xapi_gpu_partition.apply_nolock ~__context ~self transition ;
      let resident, scheduled = refs_of ~__context ~self in
      let name = Lifecycle.string_of_transition transition in
      check_null (name ^ ": resident must stay null (locked form)") resident ;
      check_null (name ^ ": scheduled must stay null (locked form)") scheduled
    )
    Lifecycle.all_transitions

let test_create_is_null_by_construction () =
  let resident, scheduled = Xapi_gpu_partition.initial_refs in
  check_null "a new VGPU holds no resident partition" resident ;
  check_null "a new VGPU holds no scheduled partition" scheduled

let test_no_transition_sets_without_a_chooser () =
  List.iter
    (fun transition ->
      let eff = Lifecycle.outcome_of transition ~chosen:None in
      let is_set = function Lifecycle.Set _ -> true | _ -> false in
      let name = Lifecycle.string_of_transition transition in
      Alcotest.(check bool)
        (name ^ ": resident must not be Set without a chooser")
        false
        (is_set eff.Lifecycle.resident) ;
      Alcotest.(check bool)
        (name ^ ": scheduled must not be Set without a chooser")
        false
        (is_set eff.Lifecycle.scheduled)
    )
    Lifecycle.all_transitions

(* -- positive controls ---------------------------------------------------- *)

let test_reserve_writes_when_a_chooser_picks () =
  let __context = Test_common.make_test_database () in
  let pgpu, partition = card_and_partition ~__context in
  let self =
    Test_common.make_vgpu ~__context ~scheduled_to_be_resident_on:pgpu ()
  in
  let choose ~__context:_ ~self:_ = Some partition in
  Xapi_gpu_partition.apply ~__context ~self ~choose Lifecycle.Reserve ;
  let resident, scheduled = refs_of ~__context ~self in
  Alcotest.check (ref_t ()) "Reserve binds the scheduled reference" partition
    scheduled ;
  check_null "Reserve leaves the resident reference alone" resident

let test_confirm_promotes_when_a_chooser_picks () =
  let __context = Test_common.make_test_database () in
  let pgpu, partition = card_and_partition ~__context in
  let self =
    Test_common.make_vgpu ~__context ~resident_on:pgpu
      ~scheduled_to_be_resident_on_partition:partition ()
  in
  let choose ~__context:_ ~self:_ = Some partition in
  Xapi_gpu_partition.apply ~__context ~self ~choose Lifecycle.Confirm ;
  let resident, scheduled = refs_of ~__context ~self in
  Alcotest.check (ref_t ()) "Confirm binds the resident reference" partition
    resident ;
  check_null "Confirm clears the scheduled reference" scheduled

let test_release_halted_clears_a_bound_reference () =
  let __context = Test_common.make_test_database () in
  let partition = Test_common.make_gpu_partition ~__context () in
  let self =
    Test_common.make_vgpu ~__context ~resident_on_partition:partition
      ~scheduled_to_be_resident_on_partition:partition ()
  in
  Xapi_gpu_partition.apply ~__context ~self Lifecycle.Release_halted ;
  let resident, scheduled = refs_of ~__context ~self in
  check_null "Release_halted clears resident" resident ;
  check_null "Release_halted clears scheduled" scheduled

(* -- the reverse sets are generated, not maintained ------------------------ *)

(* No code maintains GPU_partition.resident_VGPUs, so writing only the VGPU
   side has to populate it. *)
let test_reverse_sets_are_generated () =
  let __context = Test_common.make_test_database () in
  let pgpu, partition = card_and_partition ~__context in
  let self = Test_common.make_vgpu ~__context ~resident_on:pgpu () in
  let choose ~__context:_ ~self:_ = Some partition in
  Xapi_gpu_partition.apply ~__context ~self ~choose Lifecycle.Confirm ;
  let residents =
    Db.GPU_partition.get_resident_VGPUs ~__context ~self:partition
  in
  Alcotest.(check (list (ref_t ())))
    "the reverse set follows the forward write without any code maintaining it"
    [self] residents

(* -- the wake-up of a leaving host ----------------------------------------- *)

(* Runs [f] with a wake-up that counts its calls, and gives the count. After
   it no wake-up is set, which is what a test that sets none sees. *)
let count_wakes f =
  let calls = ref 0 in
  Xapi_gpu_partition.set_evaluation_waker (fun () -> incr calls) ;
  Xapi_stdext_pervasives.Pervasiveext.finally f (fun () ->
      Xapi_gpu_partition.set_evaluation_waker ignore
  ) ;
  !calls

let set_host_status ~__context value =
  let self = Helpers.get_localhost ~__context in
  Db.Host.set_gpu_partitioning_status ~__context ~self ~value

let test_wake_when_the_host_is_leaving () =
  let __context = Test_common.make_test_database () in
  set_host_status ~__context `leaving ;
  let calls =
    count_wakes (fun () ->
        Xapi_gpu_partition.wake_evaluation_if_leaving ~__context
    )
  in
  Alcotest.(check int) "a leaving host is woken once" 1 calls

let test_no_wake_when_the_host_is_active () =
  let __context = Test_common.make_test_database () in
  set_host_status ~__context `active ;
  let calls =
    count_wakes (fun () ->
        Xapi_gpu_partition.wake_evaluation_if_leaving ~__context
    )
  in
  Alcotest.(check int) "an active host is not woken" 0 calls

let test_no_wake_when_the_host_is_inactive () =
  let __context = Test_common.make_test_database () in
  set_host_status ~__context `inactive ;
  let calls =
    count_wakes (fun () ->
        Xapi_gpu_partition.wake_evaluation_if_leaving ~__context
    )
  in
  Alcotest.(check int) "an inactive host is not woken" 0 calls

let test_no_wake_when_the_host_is_entering () =
  let __context = Test_common.make_test_database () in
  set_host_status ~__context `entering ;
  let calls =
    count_wakes (fun () ->
        Xapi_gpu_partition.wake_evaluation_if_leaving ~__context
    )
  in
  Alcotest.(check int) "an entering host is not woken" 0 calls

let test_no_wake_when_the_host_is_not_reported () =
  let __context = Test_common.make_test_database () in
  set_host_status ~__context `not_reported ;
  let calls =
    count_wakes (fun () ->
        Xapi_gpu_partition.wake_evaluation_if_leaving ~__context
    )
  in
  Alcotest.(check int) "a host that reports nothing is not woken" 0 calls

let test_a_failing_waker_does_not_raise () =
  let __context = Test_common.make_test_database () in
  set_host_status ~__context `leaving ;
  Xapi_gpu_partition.set_evaluation_waker (fun () -> failwith "cannot wake") ;
  Xapi_stdext_pervasives.Pervasiveext.finally
    (fun () -> Xapi_gpu_partition.wake_evaluation_if_leaving ~__context)
    (fun () -> Xapi_gpu_partition.set_evaluation_waker ignore)

(* A host reference that is not in the database makes the status read raise *)
let test_a_failing_status_read_does_not_raise () =
  let __context = Test_common.make_test_database () in
  let real = !Xapi_globs.localhost_ref in
  Xapi_globs.localhost_ref := Ref.make () ;
  let calls =
    Xapi_stdext_pervasives.Pervasiveext.finally
      (fun () ->
        count_wakes (fun () ->
            Xapi_gpu_partition.wake_evaluation_if_leaving ~__context
        )
      )
      (fun () -> Xapi_globs.localhost_ref := real)
  in
  Alcotest.(check int) "nothing is woken when the status cannot be read" 0 calls

let test_halting_a_vm_with_a_vgpu_wakes_a_leaving_host () =
  let __context = Test_common.make_test_database () in
  set_host_status ~__context `leaving ;
  let vm = Test_common.make_vm ~__context () in
  let gPU_group = Test_common.make_gpu_group ~__context () in
  let _type =
    Test_common.make_vgpu_type ~__context ~implementation:`nvidia ()
  in
  let (_ : API.ref_VGPU) =
    Test_common.make_vgpu ~__context ~vM:vm ~gPU_group ~_type ()
  in
  let calls =
    count_wakes (fun () ->
        Xapi_vm_lifecycle.force_state_reset ~__context ~self:vm ~value:`Halted
    )
  in
  Alcotest.(check int) "one wake for the halted VM" 1 calls

let test_halting_a_vm_without_a_vgpu_does_not_wake () =
  let __context = Test_common.make_test_database () in
  set_host_status ~__context `leaving ;
  let vm = Test_common.make_vm ~__context () in
  let calls =
    count_wakes (fun () ->
        Xapi_vm_lifecycle.force_state_reset ~__context ~self:vm ~value:`Halted
    )
  in
  Alcotest.(check int) "a VM with no vGPU wakes nothing" 0 calls

(* -- the wake-up of a host with an owed card ------------------------------- *)

(* A card of the local host whose request is [requested] and was applied
   [applied] times *)
let make_card ?host ~__context ~requested ~applied () =
  let host =
    match host with Some h -> h | None -> Helpers.get_localhost ~__context
  in
  let pgpu = Test_common.make_pgpu ~__context ~host () in
  Db.PGPU.set_partition_requested ~__context ~self:pgpu ~value:requested ;
  Db.PGPU.set_partition_applied ~__context ~self:pgpu ~value:applied ;
  pgpu

(* A VM with a vGPU, as the release block of a state reset looks for *)
let make_vm_with_a_vgpu ~__context =
  let vm = Test_common.make_vm ~__context () in
  let gPU_group = Test_common.make_gpu_group ~__context () in
  let _type =
    Test_common.make_vgpu_type ~__context ~implementation:`nvidia ()
  in
  let (_ : API.ref_VGPU) =
    Test_common.make_vgpu ~__context ~vM:vm ~gPU_group ~_type ()
  in
  vm

let wakes_when_the_vm_is_reset ~__context ~vm value =
  count_wakes (fun () ->
      Xapi_vm_lifecycle.force_state_reset ~__context ~self:vm ~value
  )

(* Planted fault: [wake_evaluation_if_waiting] wakes only a leaving host *)
let test_a_release_wakes_when_a_card_is_owed () =
  let __context = Test_common.make_test_database () in
  set_host_status ~__context `active ;
  let (_ : API.ref_PGPU) = make_card ~__context ~requested:2L ~applied:1L () in
  let vm = make_vm_with_a_vgpu ~__context in
  Alcotest.(check int)
    "one wake for the halted VM" 1
    (wakes_when_the_vm_is_reset ~__context ~vm `Halted)

(* Planted fault: [wake_evaluation_if_waiting] wakes whatever the cards say *)
let test_a_release_wakes_nothing_when_no_card_is_owed () =
  let __context = Test_common.make_test_database () in
  set_host_status ~__context `active ;
  let (_ : API.ref_PGPU) = make_card ~__context ~requested:2L ~applied:2L () in
  let vm = make_vm_with_a_vgpu ~__context in
  Alcotest.(check int)
    "no wake for the halted VM" 0
    (wakes_when_the_vm_is_reset ~__context ~vm `Halted)

(* Planted fault: [wake_evaluation_if_waiting] looks only at the cards, and
   this host has none *)
let test_a_release_on_a_leaving_host_wakes () =
  let __context = Test_common.make_test_database () in
  set_host_status ~__context `leaving ;
  let vm = make_vm_with_a_vgpu ~__context in
  Alcotest.(check int)
    "one wake for the halted VM" 1
    (wakes_when_the_vm_is_reset ~__context ~vm `Halted)

(* A suspend leaves through the release block of a halt. The calls of a
   migration away are in [pool_migrate] and [migrate_send], which these tests
   cannot run. Planted fault: the call in the release block is removed *)
let test_a_suspend_wakes_when_a_card_is_owed () =
  let __context = Test_common.make_test_database () in
  set_host_status ~__context `active ;
  let (_ : API.ref_PGPU) = make_card ~__context ~requested:2L ~applied:1L () in
  let vm = make_vm_with_a_vgpu ~__context in
  Alcotest.(check int)
    "one wake for the suspended VM" 1
    (wakes_when_the_vm_is_reset ~__context ~vm `Suspended)

(* Planted fault: [wake_evaluation_if_waiting] asks for the owed cards of every
   host, and not of this one *)
let test_an_owed_card_of_another_host_wakes_nothing () =
  let __context = Test_common.make_test_database () in
  set_host_status ~__context `active ;
  let other = Test_common.make_host2 ~__context () in
  let (_ : API.ref_PGPU) =
    make_card ~host:other ~__context ~requested:2L ~applied:1L ()
  in
  let vm = make_vm_with_a_vgpu ~__context in
  Alcotest.(check int)
    "no wake for the halted VM" 0
    (wakes_when_the_vm_is_reset ~__context ~vm `Halted)

(* Planted fault: the wake that fails is not caught *)
let test_a_failed_wake_does_not_fail_the_reset () =
  let __context = Test_common.make_test_database () in
  set_host_status ~__context `active ;
  let (_ : API.ref_PGPU) = make_card ~__context ~requested:2L ~applied:1L () in
  let vm = make_vm_with_a_vgpu ~__context in
  Xapi_gpu_partition.set_evaluation_waker (fun () -> failwith "cannot wake") ;
  Xapi_stdext_pervasives.Pervasiveext.finally
    (fun () ->
      Xapi_vm_lifecycle.force_state_reset ~__context ~self:vm ~value:`Halted
    )
    (fun () -> Xapi_gpu_partition.set_evaluation_waker ignore) ;
  Alcotest.(check string)
    "the VM is halted" "Halted"
    (API.vm_power_state_to_string (Db.VM.get_power_state ~__context ~self:vm))

(* A reboot leaves the VM running: its state is never reset to halted, so it
   does not reach the release block. Planted fault: the call is moved out of
   the block that tests the state *)
let test_a_reboot_wakes_nothing () =
  let __context = Test_common.make_test_database () in
  set_host_status ~__context `active ;
  let (_ : API.ref_PGPU) = make_card ~__context ~requested:2L ~applied:1L () in
  let vm = make_vm_with_a_vgpu ~__context in
  Alcotest.(check int)
    "no wake for the running VM" 0
    (wakes_when_the_vm_is_reset ~__context ~vm `Running)

(* A partition of the local host that is asked to be destroyed *)
let make_partition_asked_to_be_destroyed ~__context =
  let pgpu = make_card ~__context ~requested:2L ~applied:2L () in
  Test_common.make_gpu_partition ~__context ~pGPU:pgpu ~state_intent:`destroying
    ()

(* Planted fault: [wake_evaluation_if_waiting] looks only at the cards' owed
   requests and the host's status *)
let test_a_release_wakes_when_a_partition_is_asked_to_be_destroyed () =
  let __context = Test_common.make_test_database () in
  set_host_status ~__context `active ;
  let (_ : API.ref_GPU_partition) =
    make_partition_asked_to_be_destroyed ~__context
  in
  let vm = make_vm_with_a_vgpu ~__context in
  Alcotest.(check int)
    "one wake for the halted VM" 1
    (wakes_when_the_vm_is_reset ~__context ~vm `Halted)

(* Planted fault: the wake of a failed start is removed from
   [clear_reservations] *)
let test_a_failed_start_wakes_when_a_partition_is_asked_to_be_destroyed () =
  let __context = Test_common.make_test_database () in
  set_host_status ~__context `active ;
  let (_ : API.ref_GPU_partition) =
    make_partition_asked_to_be_destroyed ~__context
  in
  let vm = make_vm_with_a_vgpu ~__context in
  Alcotest.(check int)
    "one wake for the aborted start" 1
    (count_wakes (fun () ->
         Api_server_common.Forwarder.VM.clear_reservations ~__context ~vm
     )
    )

(* Planted fault: [destroy_owed] is true of any partition *)
let test_a_release_wakes_nothing_when_no_partition_is_asked_to_be_destroyed () =
  let __context = Test_common.make_test_database () in
  set_host_status ~__context `active ;
  let pgpu = make_card ~__context ~requested:2L ~applied:2L () in
  let (_ : API.ref_GPU_partition) =
    Test_common.make_gpu_partition ~__context ~pGPU:pgpu ()
  in
  let vm = make_vm_with_a_vgpu ~__context in
  Alcotest.(check int)
    "no wake for the halted VM" 0
    (wakes_when_the_vm_is_reset ~__context ~vm `Halted)

(* Planted fault: [destroy_owed] is true of a host whose cards hold no such
   partition *)
let test_a_row_asked_to_be_destroyed_on_another_host_wakes_nothing () =
  let __context = Test_common.make_test_database () in
  set_host_status ~__context `active ;
  let other = Test_common.make_host2 ~__context () in
  let pgpu = make_card ~host:other ~__context ~requested:2L ~applied:2L () in
  let (_ : API.ref_GPU_partition) =
    Test_common.make_gpu_partition ~__context ~pGPU:pgpu
      ~state_intent:`destroying ()
  in
  let vm = make_vm_with_a_vgpu ~__context in
  Alcotest.(check int)
    "no wake for the halted VM" 0
    (wakes_when_the_vm_is_reset ~__context ~vm `Halted)

(* A VM whose one vGPU is booked on [partition] *)
let make_vm_booked_on ~__context partition =
  let vm = Test_common.make_vm ~__context () in
  let gPU_group = Test_common.make_gpu_group ~__context () in
  let _type =
    Test_common.make_vgpu_type ~__context ~implementation:`nvidia ()
  in
  let vgpu =
    Test_common.make_vgpu ~__context ~vM:vm ~gPU_group ~_type
      ~scheduled_to_be_resident_on_partition:partition ()
  in
  (vm, vgpu)

(* Planted fault: [clear_reservations] does not call [abort_booking] *)
let test_a_failed_start_gives_back_the_booked_partition () =
  let __context = Test_common.make_test_database () in
  set_host_status ~__context `active ;
  let pgpu = make_card ~__context ~requested:2L ~applied:2L () in
  let partition = Test_common.make_gpu_partition ~__context ~pGPU:pgpu () in
  let vm, vgpu = make_vm_booked_on ~__context partition in
  Api_server_common.Forwarder.VM.clear_reservations ~__context ~vm ;
  check_null "the scheduled partition is given back"
    (Db.VGPU.get_scheduled_to_be_resident_on_partition ~__context ~self:vgpu)

(* Planted fault: the host's uuid in the log line of [abort_booking] is read
   from a null reference *)
let test_a_failed_start_on_another_hosts_card_wakes_nothing () =
  let __context = Test_common.make_test_database () in
  set_host_status ~__context `active ;
  let other = Test_common.make_host2 ~__context () in
  let pgpu = make_card ~host:other ~__context ~requested:2L ~applied:2L () in
  let partition =
    Test_common.make_gpu_partition ~__context ~pGPU:pgpu
      ~state_intent:`destroying ()
  in
  let vm, vgpu = make_vm_booked_on ~__context partition in
  let wakes =
    count_wakes (fun () ->
        Api_server_common.Forwarder.VM.clear_reservations ~__context ~vm
    )
  in
  check_null "the scheduled partition is given back"
    (Db.VGPU.get_scheduled_to_be_resident_on_partition ~__context ~self:vgpu) ;
  Alcotest.(check int) "no wake for a card of another host" 0 wakes

let test =
  [
    ( "every transition is inert with the default chooser"
    , `Quick
    , test_every_transition_is_inert
    )
  ; ("the locked form is inert too", `Quick, test_locked_form_is_inert)
  ; ( "a created VGPU holds no partition"
    , `Quick
    , test_create_is_null_by_construction
    )
  ; ( "no transition can Set without a chooser"
    , `Quick
    , test_no_transition_sets_without_a_chooser
    )
  ; ( "POSITIVE CONTROL: Reserve writes when a chooser picks"
    , `Quick
    , test_reserve_writes_when_a_chooser_picks
    )
  ; ( "POSITIVE CONTROL: Confirm promotes when a chooser picks"
    , `Quick
    , test_confirm_promotes_when_a_chooser_picks
    )
  ; ( "POSITIVE CONTROL: Release_halted clears a bound reference"
    , `Quick
    , test_release_halted_clears_a_bound_reference
    )
  ; ("the reverse sets are generated", `Quick, test_reverse_sets_are_generated)
  ; ("a leaving host is woken", `Quick, test_wake_when_the_host_is_leaving)
  ; ("an active host is not woken", `Quick, test_no_wake_when_the_host_is_active)
  ; ( "an inactive host is not woken"
    , `Quick
    , test_no_wake_when_the_host_is_inactive
    )
  ; ( "an entering host is not woken"
    , `Quick
    , test_no_wake_when_the_host_is_entering
    )
  ; ( "a host that reports nothing is not woken"
    , `Quick
    , test_no_wake_when_the_host_is_not_reported
    )
  ; ( "a failing waker does not raise"
    , `Quick
    , test_a_failing_waker_does_not_raise
    )
  ; ( "a failing status read does not raise"
    , `Quick
    , test_a_failing_status_read_does_not_raise
    )
  ; ( "halting a VM with a vGPU wakes a leaving host"
    , `Quick
    , test_halting_a_vm_with_a_vgpu_wakes_a_leaving_host
    )
  ; ( "halting a VM without a vGPU wakes nothing"
    , `Quick
    , test_halting_a_vm_without_a_vgpu_does_not_wake
    )
  ; ( "a VM's release wakes the evaluation when a card of the host is owed"
    , `Quick
    , test_a_release_wakes_when_a_card_is_owed
    )
  ; ( "a VM's release wakes nothing when no card is owed and the host is not \
       leaving"
    , `Quick
    , test_a_release_wakes_nothing_when_no_card_is_owed
    )
  ; ( "a VM's release on a leaving host wakes the evaluation"
    , `Quick
    , test_a_release_on_a_leaving_host_wakes
    )
  ; ( "a VM's suspend wakes the evaluation when a card of the host is owed"
    , `Quick
    , test_a_suspend_wakes_when_a_card_is_owed
    )
  ; ( "a card of another host that is owed wakes nothing"
    , `Quick
    , test_an_owed_card_of_another_host_wakes_nothing
    )
  ; ( "a failed wake does not fail the VM's state reset"
    , `Quick
    , test_a_failed_wake_does_not_fail_the_reset
    )
  ; ( "a VM reboot does not wake the evaluation"
    , `Quick
    , test_a_reboot_wakes_nothing
    )
  ; ( "a VM's release wakes the evaluation when a partition of the host is \
       asked to be destroyed"
    , `Quick
    , test_a_release_wakes_when_a_partition_is_asked_to_be_destroyed
    )
  ; ( "a failed start wakes the evaluation when a partition of the host is \
       asked to be destroyed"
    , `Quick
    , test_a_failed_start_wakes_when_a_partition_is_asked_to_be_destroyed
    )
  ; ( "a VM's release wakes nothing when no partition is asked to be destroyed"
    , `Quick
    , test_a_release_wakes_nothing_when_no_partition_is_asked_to_be_destroyed
    )
  ; ( "a row asked to be destroyed on another host wakes nothing"
    , `Quick
    , test_a_row_asked_to_be_destroyed_on_another_host_wakes_nothing
    )
  ; ( "a failed start gives back the booked partition"
    , `Quick
    , test_a_failed_start_gives_back_the_booked_partition
    )
  ; ( "a failed start on a card of another host wakes nothing"
    , `Quick
    , test_a_failed_start_on_another_hosts_card_wakes_nothing
    )
  ]
