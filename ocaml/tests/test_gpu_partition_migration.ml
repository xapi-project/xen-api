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

(* Moving a VGPU's partition booking from one host to another.

   A move is Reserve on the destination, then Confirm when the VM lands, or
   Abort if it does not. Each step below makes the same database writes as the
   site that runs it in a migration: the card-level reference beside the
   partition one, then the transition, no GPU needed.

   Occupancy is read from the references (Xapi_gpu_partition.occupants), so
   "the source is released" and "the destination is held" are checked by
   asking each partition who occupies it, not by reading the VGPU's fields. *)

module P = Xapi_gpu_partition
module Lifecycle = Gpu.Gpu_partition_lifecycle

let ref_t () = Alcotest.testable (Fmt.of_to_string Ref.string_of) ( = )

let refs_t () = Alcotest.(list (ref_t ()))

let reservation_t =
  Alcotest.testable (Fmt.of_to_string P.string_of_reservation) ( = )

type side = {
    host: API.ref_host
  ; pgpu: API.ref_PGPU
  ; partition: API.ref_GPU_partition
}

(* The GPU-instance profile of every partition below and of the type that
   takes a share of one: a partition is booked only for a type it serves *)
let side_profile_id = 47L

let make_side ~__context () =
  let host = Test_common.make_host ~__context () in
  let pgpu = Test_common.make_pgpu ~__context ~host () in
  let partition =
    Test_common.make_gpu_partition ~__context ~pGPU:pgpu
      ~profile_id:side_profile_id ()
  in
  {host; pgpu; partition}

(* A type that takes a share of a partition, and one that takes none. *)
let partition_type ~__context =
  Test_common.make_vgpu_type ~__context ~partition_slices:1L
    ~partition_profile_id:side_profile_id ()

let time_sliced_type ~__context = Test_common.make_vgpu_type ~__context ()

(* Two hosts with a partition each, and a VGPU running on the first. *)
let make_pool ~__context =
  let a = make_side ~__context () in
  let b = make_side ~__context () in
  let vgpu =
    Test_common.make_vgpu ~__context
      ~_type:(partition_type ~__context)
      ~resident_on:a.pgpu ~resident_on_partition:a.partition ()
  in
  (a, b, vgpu)

(* A placement policy that always picks [partition]. *)
let picks partition = P.Placed_by (fun ~__context:_ ~self:_ -> Some partition)

let finds_nothing = P.Placed_by P.choose_none

(* -- the steps of a move, as the migration path writes them ---------------- *)

(* allocate_vm_to_host -> Vgpuops.allocate_vgpu_to_gpu *)
let reserve ~__context ~self ~dest placement =
  Db.VGPU.set_scheduled_to_be_resident_on ~__context ~self ~value:dest.pgpu ;
  P.reserve_nolock ~__context ~self placement

(* VGPU.atomic_set_resident_on, once the VM is running on the destination *)
let confirm ~__context ~self ~dest =
  Db.VGPU.set_resident_on ~__context ~self ~value:dest.pgpu ;
  Db.VGPU.set_scheduled_to_be_resident_on ~__context ~self ~value:Ref.null ;
  P.apply_nolock ~__context ~self ~choose:P.choose_reserved Lifecycle.Confirm

(* clear_reservations, which runs after every move, successful or not *)
let clear ~__context ~self =
  Db.VGPU.set_scheduled_to_be_resident_on ~__context ~self ~value:Ref.null ;
  P.apply_nolock ~__context ~self Lifecycle.Abort

let move ~__context ~self ~dest =
  let r = reserve ~__context ~self ~dest (picks dest.partition) in
  Alcotest.check reservation_t "the destination is reserved"
    (P.Reserved dest.partition) r ;
  confirm ~__context ~self ~dest ;
  clear ~__context ~self

let occupants ~__context side = P.occupants ~__context ~self:side.partition

let check_holds ~__context msg side self =
  Alcotest.check (refs_t ()) msg [self] (occupants ~__context side)

let check_free ~__context msg side =
  Alcotest.check (refs_t ()) msg [] (occupants ~__context side)

let refs_of ~__context ~self =
  ( Db.VGPU.get_resident_on_partition ~__context ~self
  , Db.VGPU.get_scheduled_to_be_resident_on_partition ~__context ~self
  )

(* -- a successful move ---------------------------------------------------- *)

let test_successful_move () =
  let __context = Test_common.make_test_database () in
  let a, b, self = make_pool ~__context in
  check_holds ~__context "before: the source is held" a self ;
  check_free ~__context "before: the destination is free" b ;
  let r = reserve ~__context ~self ~dest:b (picks b.partition) in
  Alcotest.check reservation_t "reserve binds the destination"
    (P.Reserved b.partition) r ;
  (* Destination first: between the two steps the VGPU holds both, so neither
     partition can be given to another VM. *)
  check_holds ~__context "mid-move: the source is still held" a self ;
  check_holds ~__context "mid-move: the destination is held" b self ;
  confirm ~__context ~self ~dest:b ;
  clear ~__context ~self ;
  check_free ~__context "after: the source is released" a ;
  check_holds ~__context "after: the destination is held" b self ;
  Alcotest.(check (pair (ref_t ()) (ref_t ())))
    "after: resident on the destination, nothing scheduled"
    (b.partition, Ref.null) (refs_of ~__context ~self)

(* -- an abandoned move ---------------------------------------------------- *)

let test_abort_after_reserve () =
  let __context = Test_common.make_test_database () in
  let a, b, self = make_pool ~__context in
  let (_ : P.reservation) =
    reserve ~__context ~self ~dest:b (picks b.partition)
  in
  clear ~__context ~self ;
  check_free ~__context "the destination reservation is released" b ;
  check_holds ~__context "the source is still held" a self

let test_abort_before_reserve () =
  let __context = Test_common.make_test_database () in
  let a, b, self = make_pool ~__context in
  clear ~__context ~self ;
  check_holds ~__context "the source is still held" a self ;
  check_free ~__context "nothing was reserved at the destination" b

(* -- a destination with nothing free --------------------------------------- *)

let test_no_free_partition_refuses_before_releasing () =
  let __context = Test_common.make_test_database () in
  let a, b, self = make_pool ~__context in
  let before = refs_of ~__context ~self in
  let r = reserve ~__context ~self ~dest:b finds_nothing in
  Alcotest.check reservation_t "a policy that finds nothing refuses"
    P.No_free_partition r ;
  Alcotest.(check (pair (ref_t ()) (ref_t ())))
    "no partition reference was written" before (refs_of ~__context ~self) ;
  check_holds ~__context "the source is still held" a self ;
  check_free ~__context "nothing is held at the destination" b

(* A pick that cannot be bound - here a partition on another card than the
   one reserved at the card level - is no placement, and must refuse rather
   than let the move go ahead holding nothing at the destination. *)
let test_unbindable_pick_refuses () =
  let __context = Test_common.make_test_database () in
  let a, b, self = make_pool ~__context in
  let elsewhere = make_side ~__context () in
  let r = reserve ~__context ~self ~dest:b (picks elsewhere.partition) in
  Alcotest.check reservation_t "a pick off the reserved card refuses"
    P.No_free_partition r ;
  check_holds ~__context "the source is still held" a self ;
  check_free ~__context "the stray pick is not held" elsewhere

(* A pick that is not a present row serving the VGPU's type is no placement:
   it is refused as No_free_partition, never raised, and nothing is written.
   Fault: the check is left out (the partition is booked), or the pending
   row's refusal from the presence check escapes as an exception *)
let test_a_pick_that_cannot_be_booked_refuses () =
  let refuses msg spoil =
    let __context = Test_common.make_test_database () in
    let a, b, self = make_pool ~__context in
    spoil ~__context b.partition ;
    let r =
      try reserve ~__context ~self ~dest:b (picks b.partition)
      with e -> Alcotest.failf "%s: raised %s" msg (Printexc.to_string e)
    in
    Alcotest.check reservation_t msg P.No_free_partition r ;
    Alcotest.(check (ref_t ()))
      (msg ^ ": nothing is scheduled")
      Ref.null
      (snd (refs_of ~__context ~self)) ;
    check_holds ~__context (msg ^ ": the source is still held") a self
  in
  refuses "a pending partition" (fun ~__context self ->
      Db.GPU_partition.set_state ~__context ~self ~value:`pending
  ) ;
  refuses "a partition being destroyed" (fun ~__context self ->
      Db.GPU_partition.set_state ~__context ~self ~value:`destroying
  ) ;
  refuses "a partition of another profile" (fun ~__context self ->
      Db.GPU_partition.set_profile_id ~__context ~self ~value:35L
  ) ;
  refuses "a partition whose profile is not known" (fun ~__context self ->
      Db.GPU_partition.set_profile_id ~__context ~self ~value:(-1L)
  ) ;
  refuses "a partition that is gone" (fun ~__context self ->
      Db.GPU_partition.destroy ~__context ~self
  ) ;
  (* and a type whose profile is not known is served by no partition *)
  let __context = Test_common.make_test_database () in
  let _, b, self = make_pool ~__context in
  Db.VGPU_type.set_partition_profile_id ~__context
    ~self:(Db.VGPU.get_type ~__context ~self)
    ~value:(-1L) ;
  Alcotest.check reservation_t "a type whose profile is not known"
    P.No_free_partition
    (reserve ~__context ~self ~dest:b (picks b.partition))

(* Confirm records where the VM already runs. A read may have marked the
   reserved partition pending since it was booked; Confirm must still promote
   it, not raise after the card-level references are written. Fault: the
   presence check applies to Confirm, which then raises with resident_on on
   the destination card and the partition references unchanged *)
let test_confirm_promotes_a_partition_marked_pending () =
  let __context = Test_common.make_test_database () in
  let a, b, self = make_pool ~__context in
  Alcotest.check reservation_t "the destination is reserved"
    (P.Reserved b.partition)
    (reserve ~__context ~self ~dest:b (picks b.partition)) ;
  Db.GPU_partition.set_state ~__context ~self:b.partition ~value:`pending ;
  ( try P.confirm_nolock ~__context ~self ~pgpu:b.pgpu
    with e -> Alcotest.failf "Confirm raised %s" (Printexc.to_string e)
  ) ;
  Alcotest.(check (pair (ref_t ()) (ref_t ())))
    "resident on the destination partition, nothing scheduled"
    (b.partition, Ref.null) (refs_of ~__context ~self) ;
  Alcotest.(check (ref_t ()))
    "and on the destination card" b.pgpu
    (Db.VGPU.get_resident_on ~__context ~self) ;
  check_free ~__context "the source is released" a

(* -- no placement policy: today's behaviour ------------------------------- *)

(* With no policy a move must neither bind anything nor be refused: every
   migration on the current tree takes this path, and refusing here would
   refuse them all. A VGPU holding no partition stays that way. *)
let test_unplaced_move_is_unchanged () =
  let __context = Test_common.make_test_database () in
  let _, b, _ = make_pool ~__context in
  let self = Test_common.make_vgpu ~__context () in
  let r = reserve ~__context ~self ~dest:b P.Unplaced in
  Alcotest.check reservation_t "no policy: nothing asked, nothing refused"
    P.Not_placed r ;
  confirm ~__context ~self ~dest:b ;
  clear ~__context ~self ;
  Alcotest.(check (pair (ref_t ()) (ref_t ())))
    "no partition reference is ever written" (Ref.null, Ref.null)
    (refs_of ~__context ~self) ;
  check_free ~__context "the destination partition is untouched" b

(* Positive control for the one above: the same steps, with a VGPU that
   already holds a partition, do move nothing when no policy is asked - so
   "unchanged" is not a property of an empty fixture. *)
let test_unplaced_move_leaves_a_held_partition_alone () =
  let __context = Test_common.make_test_database () in
  let a, b, self = make_pool ~__context in
  let r = reserve ~__context ~self ~dest:b P.Unplaced in
  Alcotest.check reservation_t "no policy" P.Not_placed r ;
  check_free ~__context "nothing is reserved at the destination" b ;
  check_holds ~__context "the source is held as before" a self

(* -- the moved reference, from the destination's point of view ------------- *)

let test_wrong_host_mid_move () =
  let __context = Test_common.make_test_database () in
  let a, b, self = make_pool ~__context in
  let (_ : P.reservation) =
    reserve ~__context ~self ~dest:b (picks b.partition)
  in
  let resolves binding on_host =
    P.resolve_ref ~__context ~self binding ~on_host
  in
  let res_t =
    Alcotest.testable (Fmt.of_to_string P.string_of_resolution) ( = )
  in
  Alcotest.check res_t
    "the resident reference is on the wrong host for the destination"
    P.Wrong_host
    (resolves P.Resident b.host) ;
  Alcotest.check res_t "the reservation is live on the destination"
    (P.Live b.partition)
    (resolves P.Scheduled b.host) ;
  Alcotest.check res_t "the reservation is on the wrong host for the source"
    P.Wrong_host
    (resolves P.Scheduled a.host)

(* -- the leak test -------------------------------------------------------- *)

(* A source that is never released leaks one partition per move, which only
   shows in aggregate. Move back and forth and count. *)
let test_capacity_unchanged_after_repeated_moves () =
  let __context = Test_common.make_test_database () in
  let a, b, self = make_pool ~__context in
  let held () =
    List.length (occupants ~__context a) + List.length (occupants ~__context b)
  in
  for i = 1 to 10 do
    let dest, src =
      if i mod 2 = 1 then
        (b, a)
      else
        (a, b)
    in
    move ~__context ~self ~dest ;
    Alcotest.(check int)
      (Printf.sprintf "after move %d exactly one partition is held" i)
      1 (held ()) ;
    check_holds ~__context
      (Printf.sprintf "after move %d the destination holds it" i)
      dest self ;
    check_free ~__context
      (Printf.sprintf "after move %d the source is free" i)
      src
  done

(* -- a VGPU whose type runs on no partition --------------------------------- *)

(* A policy applies to the VM as a whole, but only some of its vGPUs may run
   on partitions. One whose type takes no share must be neither refused nor
   handed to the policy, which could only answer None for it. *)
let test_no_partition_needed_is_not_refused () =
  let __context = Test_common.make_test_database () in
  let a, b, _ = make_pool ~__context in
  let self =
    Test_common.make_vgpu ~__context
      ~_type:(time_sliced_type ~__context)
      ~resident_on:a.pgpu ()
  in
  let asked = ref false in
  let policy =
    P.Placed_by
      (fun ~__context:_ ~self:_ ->
        asked := true ;
        None
      )
  in
  let r = reserve ~__context ~self ~dest:b policy in
  Alcotest.check reservation_t "a type with no share needs no partition"
    P.No_partition_needed r ;
  Alcotest.(check bool) "the policy is not asked" false !asked ;
  Alcotest.(check (pair (ref_t ()) (ref_t ())))
    "no partition reference is written" (Ref.null, Ref.null)
    (refs_of ~__context ~self) ;
  check_free ~__context "the destination partition is untouched" b

(* -- a pick that is dropped though the reference already names it ----------- *)

(* Reading the reference back cannot tell a written pick from one that was
   dropped when the reference held that value already: here a leftover
   reservation of P on card X, while the card-level reservation is now on
   another card, so the pick of P is not admitted. *)
let test_dropped_pick_is_not_reserved_by_coincidence () =
  let __context = Test_common.make_test_database () in
  let a, b, self = make_pool ~__context in
  Db.VGPU.set_scheduled_to_be_resident_on_partition ~__context ~self
    ~value:a.partition ;
  let r = reserve ~__context ~self ~dest:b (picks a.partition) in
  Alcotest.check reservation_t "a pick off the reserved card refuses"
    P.No_free_partition r

(* -- through Vgpuops, as the migration path calls it ------------------------ *)

module Through_vgpuops = struct
  module T = Test_common

  (* The profile id of the destination's partition and of the type *)
  let profile_id = 47L

  (* A divided destination card with one free partition and one free SR-IOV
     function, so that admission gives it room. mxgpu reserves a function
     without an RPC. *)
  let make_dest ~__context ~vgpu_type ~group =
    let host = T.make_host ~__context ~name_label:"dest" () in
    let pf = T.make_pci ~__context ~host ~pci_id:"0000:0b:00.0" () in
    let (_ : API.ref_PCI) =
      T.make_pci ~__context ~host ~physical_function:pf ~pci_id:"0000:0b:00.1"
        ()
    in
    let pgpu =
      T.make_pgpu ~__context ~host ~pCI:pf ~gPU_group:group ~size:8L
        ~supported_VGPU_types:[vgpu_type] ~enabled_VGPU_types:[vgpu_type]
        ~supported_VGPU_max_capacities:[(vgpu_type, 8L)]
        ~partition_mode:`enabled ()
    in
    let partition = T.make_gpu_partition ~__context ~pGPU:pgpu ~profile_id () in
    (host, partition)

  let setup ~partition_slices =
    let __context = T.make_test_database () in
    let group = T.make_gpu_group ~__context () in
    let vgpu_type =
      T.make_vgpu_type ~__context ~implementation:`mxgpu ~size:1L
        ~partition_slices ~partition_max_vgpus:1L
        ~partition_profile_id:profile_id ()
    in
    let host, partition = make_dest ~__context ~vgpu_type ~group in
    let source_partition = T.make_gpu_partition ~__context () in
    let vm = T.make_vm ~__context () in
    let self =
      T.make_vgpu ~__context ~vM:vm ~gPU_group:group ~_type:vgpu_type
        ~resident_on_partition:source_partition ()
    in
    (__context, host, partition, source_partition, vm, self)

  let create_vgpus ~__context ~placement host vm =
    Vgpuops.create_vgpus ~placement ~__context host
      (vm, Db.VM.get_record ~__context ~self:vm)
      true

  let test_finds_nothing_raises () =
    let __context, host, _, source_partition, vm, self =
      setup ~partition_slices:1L
    in
    let raised =
      try
        create_vgpus ~__context ~placement:finds_nothing host vm ;
        None
      with Api_errors.Server_error (code, _) -> Some code
    in
    Alcotest.(check (option string))
      "the reservation is refused as a card with no capacity"
      (Some Api_errors.vm_requires_vgpu) raised ;
    Alcotest.(check (pair (ref_t ()) (ref_t ())))
      "the source partition is still held and nothing is scheduled"
      (source_partition, Ref.null)
      (refs_of ~__context ~self)

  (* Whether this thread could take the global lock now. The mutex is not
     re-entrant, so try_lock fails both when another thread holds it and when
     this one does. *)
  let global_lock_held () =
    if Mutex.try_lock Helpers.__internal_mutex then (
      Mutex.unlock Helpers.__internal_mutex ;
      false
    ) else
      true

  (* A policy that picks [partition] and records whether the global lock was
     held when it was asked. *)
  let probe_lock seen partition =
    P.Placed_by
      (fun ~__context:_ ~self:_ ->
        seen := Some (global_lock_held ()) ;
        Some partition
      )

  (* The check that a partition is free and the write that takes it must not
     interleave with another reservation, so the policy runs under the lock. *)
  let test_live_migration_reserves_under_the_lock () =
    let __context, host, partition, _, vm, _ = setup ~partition_slices:1L in
    let seen = ref None in
    let snapshot = Db.VM.get_record ~__context ~self:vm in
    Api_server_common.Forwarder.VM.allocate_vm_to_host_locked
      ~placement:(probe_lock seen partition)
      ~__context ~vm ~host ~snapshot () ;
    Alcotest.(check (option bool))
      "the policy is asked with the global lock held" (Some true) !seen ;
    Alcotest.(check bool)
      "and the lock is released after" false (global_lock_held ())

  (* Control: the bare reservation takes no lock of its own, so the probe can
     tell the difference and the test above can fail. *)
  let test_bare_reservation_takes_no_lock () =
    let __context, host, partition, _, vm, _ = setup ~partition_slices:1L in
    let seen = ref None in
    let snapshot = Db.VM.get_record ~__context ~self:vm in
    Api_server_common.Forwarder.VM.allocate_vm_to_host
      ~placement:(probe_lock seen partition)
      ~__context ~vm ~host ~snapshot () ;
    Alcotest.(check (option bool))
      "without the wrapper the policy is asked unlocked" (Some false) !seen

  (* Positive control: the same fixture reserves when the policy picks, so
     the refusal above is the policy's answer, not a broken fixture. *)
  let test_a_pick_reserves () =
    let __context, host, partition, source_partition, vm, self =
      setup ~partition_slices:1L
    in
    create_vgpus ~__context ~placement:(picks partition) host vm ;
    Alcotest.(check (pair (ref_t ()) (ref_t ())))
      "the destination partition is scheduled, the source still held"
      (source_partition, partition)
      (refs_of ~__context ~self)
end

(* -- a failure after the domain has moved ---------------------------------- *)

module After_the_move = struct
  exception Migration_failed

  exception Settle_failed

  (* A VM whose VGPU runs on [a] and has [b]'s partition reserved, as when
     the source starts the migration. *)
  let setup () =
    let __context = Test_common.make_test_database () in
    let a, b, self = make_pool ~__context in
    let vm = Test_common.make_vm ~__context () in
    Db.VGPU.set_VM ~__context ~self ~value:vm ;
    let r = reserve ~__context ~self ~dest:b (picks b.partition) in
    Alcotest.check reservation_t "fixture: the destination is reserved"
      (P.Reserved b.partition) r ;
    (__context, a, b, vm, self)

  (* What the master runs for the source's call, without the RPC. *)
  let settle_directly calls : P.settle =
   fun ~__context ~self ~pgpu ->
    incr calls ;
    P.confirm_nolock ~__context ~self ~pgpu

  (* Run [f] as the source's migration, catching what it re-raises. *)
  let on_source ~__context ~vm ~settle f =
    try
      P.with_booking_settled_if_moved ~settle ~__context ~vm f ;
      None
    with e -> Some e

  let check_on_destination ~__context msg (a, b, self) =
    check_free ~__context (msg ^ ": the source is released") a ;
    check_holds ~__context (msg ^ ": the destination is held") b self

  (* The race the settle closes: the master's Abort first, then the
     destination's Confirm late. *)
  let test_moved_then_failed_settles () =
    let __context, a, b, vm, self = setup () in
    let calls = ref 0 in
    let raised =
      on_source ~__context ~vm ~settle:(settle_directly calls)
        (fun ~mark_moved -> mark_moved () ; raise Migration_failed
      )
    in
    Alcotest.(check bool)
      "the migration's own error is re-raised" true
      (raised = Some Migration_failed) ;
    Alcotest.(check int) "the VGPU is settled once" 1 !calls ;
    clear ~__context ~self ;
    check_on_destination ~__context "after the master's Abort" (a, b, self) ;
    confirm ~__context ~self ~dest:b ;
    check_on_destination ~__context "after the destination's late Confirm"
      (a, b, self)

  (* Control: without the settle, the same order leaves the booking on the
     source while the domain runs on the destination - the bug itself, so the
     test above can fail. *)
  let test_unsettled_abort_first_strands_the_booking () =
    let __context, a, b, _, self = setup () in
    clear ~__context ~self ;
    confirm ~__context ~self ~dest:b ;
    check_holds ~__context "the source is still held" a self ;
    check_free ~__context "the destination looks free" b

  (* The destination's Confirm first, then the settle: nothing is scheduled
     any more, so it is not called and the booking stays put. *)
  let test_confirm_first_then_settle_is_harmless () =
    let __context, a, b, vm, self = setup () in
    confirm ~__context ~self ~dest:b ;
    let calls = ref 0 in
    let (_ : exn option) =
      on_source ~__context ~vm ~settle:(settle_directly calls)
        (fun ~mark_moved -> mark_moved () ; raise Migration_failed
      )
    in
    Alcotest.(check int) "nothing left to settle" 0 !calls ;
    clear ~__context ~self ;
    check_on_destination ~__context "after both" (a, b, self)

  let test_not_moved_is_not_settled () =
    let __context, a, b, vm, self = setup () in
    let calls = ref 0 in
    let (_ : exn option) =
      on_source ~__context ~vm ~settle:(settle_directly calls)
        (fun ~mark_moved:_ -> raise Migration_failed
      )
    in
    Alcotest.(check int) "a failure before the move settles nothing" 0 !calls ;
    clear ~__context ~self ;
    check_holds ~__context "the source is still held" a self ;
    check_free ~__context "the destination reservation is released" b

  let test_success_is_not_settled () =
    let __context, _, _, vm, _ = setup () in
    let calls = ref 0 in
    let raised =
      on_source ~__context ~vm ~settle:(settle_directly calls)
        (fun ~mark_moved -> mark_moved ()
      )
    in
    Alcotest.(check bool) "nothing raised" true (raised = None) ;
    Alcotest.(check int) "a successful migration settles nothing" 0 !calls

  let test_settle_failure_keeps_the_original_error () =
    let __context, _, _, vm, _ = setup () in
    let settle ~__context:_ ~self:_ ~pgpu:_ = raise Settle_failed in
    let raised =
      on_source ~__context ~vm ~settle (fun ~mark_moved ->
          mark_moved () ; raise Migration_failed
      )
    in
    Alcotest.(check bool)
      "the migration's error, not the settle's" true
      (raised = Some Migration_failed)

  (* A vGPU reserved on the card with no partition (a whole-GPU vGPU, or one
     placed with no policy) is settled on the card too. Fault: only a
     partition reservation is settled, so the destination's Confirm, dropped
     when the master's cleanup clears the reservation first, is the only one,
     and the vGPU stays recorded on the source card while it runs on the
     destination *)
  let test_unplaced_is_settled_on_its_card () =
    let __context = Test_common.make_test_database () in
    let _, b, _ = make_pool ~__context in
    let vm = Test_common.make_vm ~__context () in
    let self = Test_common.make_vgpu ~__context ~vM:vm () in
    let (_ : P.reservation) = reserve ~__context ~self ~dest:b P.Unplaced in
    let calls = ref 0 in
    let (_ : exn option) =
      on_source ~__context ~vm ~settle:(settle_directly calls)
        (fun ~mark_moved -> mark_moved () ; raise Migration_failed
      )
    in
    Alcotest.(check int) "settled once" 1 !calls ;
    clear ~__context ~self ;
    Alcotest.(check (pair (ref_t ()) (ref_t ())))
      "resident on the destination card, on no partition" (b.pgpu, Ref.null)
      ( Db.VGPU.get_resident_on ~__context ~self
      , Db.VGPU.get_resident_on_partition ~__context ~self
      )
end

let test =
  [
    ( "after the move: a failure settles the booking on the destination"
    , `Quick
    , After_the_move.test_moved_then_failed_settles
    )
  ; ( "CONTROL after the move: unsettled, Abort first strands the booking"
    , `Quick
    , After_the_move.test_unsettled_abort_first_strands_the_booking
    )
  ; ( "after the move: Confirm first, then the settle, is harmless"
    , `Quick
    , After_the_move.test_confirm_first_then_settle_is_harmless
    )
  ; ( "after the move: a failure before the move settles nothing"
    , `Quick
    , After_the_move.test_not_moved_is_not_settled
    )
  ; ( "after the move: a successful migration settles nothing"
    , `Quick
    , After_the_move.test_success_is_not_settled
    )
  ; ( "after the move: a failing settle keeps the migration's error"
    , `Quick
    , After_the_move.test_settle_failure_keeps_the_original_error
    )
  ; ( "after the move: a vGPU with no partition is settled on its card"
    , `Quick
    , After_the_move.test_unplaced_is_settled_on_its_card
    )
  ; ( "a VGPU whose type needs no partition is neither refused nor asked about"
    , `Quick
    , test_no_partition_needed_is_not_refused
    )
  ; ( "a dropped pick is not Reserved because the reference already named it"
    , `Quick
    , test_dropped_pick_is_not_reserved_by_coincidence
    )
  ; ( "through Vgpuops: a policy that finds nothing refuses the reservation"
    , `Quick
    , Through_vgpuops.test_finds_nothing_raises
    )
  ; ( "POSITIVE CONTROL through Vgpuops: a policy that picks reserves"
    , `Quick
    , Through_vgpuops.test_a_pick_reserves
    )
  ; ( "a live intra-pool migration reserves under the global lock"
    , `Quick
    , Through_vgpuops.test_live_migration_reserves_under_the_lock
    )
  ; ( "CONTROL: the bare reservation takes no lock"
    , `Quick
    , Through_vgpuops.test_bare_reservation_takes_no_lock
    )
  ; ( "a pick that cannot be booked refuses, never raises"
    , `Quick
    , test_a_pick_that_cannot_be_booked_refuses
    )
  ; ( "Confirm promotes a reserved partition a read marked pending"
    , `Quick
    , test_confirm_promotes_a_partition_marked_pending
    )
  ; ( "a successful move: destination first, source released after"
    , `Quick
    , test_successful_move
    )
  ; ( "abort after the reserve releases the destination"
    , `Quick
    , test_abort_after_reserve
    )
  ; ( "abort before the reserve keeps the source"
    , `Quick
    , test_abort_before_reserve
    )
  ; ( "a destination with nothing free refuses before releasing anything"
    , `Quick
    , test_no_free_partition_refuses_before_releasing
    )
  ; ("a pick that cannot be bound refuses", `Quick, test_unbindable_pick_refuses)
  ; ( "with no policy a move is unchanged"
    , `Quick
    , test_unplaced_move_is_unchanged
    )
  ; ( "POSITIVE CONTROL: with no policy a held partition stays put"
    , `Quick
    , test_unplaced_move_leaves_a_held_partition_alone
    )
  ; ( "mid-move the resident reference is Wrong_host"
    , `Quick
    , test_wrong_host_mid_move
    )
  ; ( "capacity is unchanged after repeated moves (the leak test)"
    , `Quick
    , test_capacity_unchanged_after_repeated_moves
    )
  ]
