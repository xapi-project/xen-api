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

(* GPU_partition.create: the host's part, driven with a read of the card, a
   hold and a run that the tests give; the coordinator's guards that need no
   host; and the profile sets that a read of the card records.

   Each case is its own test. The comment above a case names a fault that
   compiles and turns the case red. *)

module P = Xapi_gpu_partition
module C = Xapi_gpu_converge
module H = Test_gpu_partition_helper
module Wire = Gpumon_interface.Partition_helper.V1_0
module Geometry = Wire.Geometry
module Probe = Wire.Probe

let refs () = Alcotest.list (Alcotest_comparators.ref ())

(* -- the card and what it reads -------------------------------------- *)

let profile ?(remaining = 1) ~id name starts size : Geometry.profile =
  {
    profile_id= id
  ; name
  ; name_status= None
  ; instance_count= 7
  ; remaining= Value remaining
  ; placements= List.map (fun start -> {Geometry.start; size}) starts
  ; signature= Null
  }

let one_g = profile ~id:19 "1g" [0; 1; 2; 3; 4; 5; 6] 1

let two_g = profile ~id:14 "2g" [0; 2; 4; 6] 2

let instance ~profile_name ~start ~size : Geometry.gpu_instance =
  {
    gi_id= 1
  ; profile_id= 14
  ; profile_name
  ; name_status= None
  ; placement= {start; size}
  ; compute_instances= []
  }

let with_profiles profiles =
  H.with_data (fun d ->
      {
        d with
        Probe.geometry=
          Option.map
            (fun (g : Geometry.t) -> {g with Geometry.profiles= Value profiles})
            d.Probe.geometry
      }
  )

(* A card with its MIG mode on, showing [shows] and the catalogue [profiles] *)
let on_card ?(profiles = [one_g; two_g]) ?(shows = []) () =
  match shows with
  | [] ->
      with_profiles profiles H.mig_on_none_carved
  | _ :: _ ->
      H.with_geometry Geometry.Profiles_status.Ok (Value shows) H.partitions
      |> with_profiles profiles

(* A card with its MIG mode off *)
let off_card ?(profiles = [one_g; two_g]) () =
  with_profiles profiles H.none_carved

let reads ?(vfs = Some 16) replies ~held:_ ~__context:_ ~card:_ =
  Ok (H.observed ~vfs replies)

let reads_nothing ~held:_ ~__context:_ ~card:_ =
  Alcotest.fail "the card was read"

(* the hold's witness is a [unit] here: the host's is abstract *)
let holds f = f () ; `Ran

let busy _ = `Busy

(* The run makes every pending row of the card *)
let made ~held:_ ~__context ~host:_ ~pgpu =
  List.iter
    (fun self -> Db.GPU_partition.set_state ~__context ~self ~value:`present)
    (Db.PGPU.get_partitions ~__context ~self:pgpu) ;
  P.Made

let owed why ~held:_ ~__context:_ ~host:_ ~pgpu:_ = P.Waiting why

let declined error ~held:_ ~__context:_ ~host:_ ~pgpu:_ = P.Declined error

let unfinished error ~held:_ ~__context:_ ~host:_ ~pgpu:_ = P.Unfinished error

let never_run ~held:_ ~__context:_ ~host:_ ~pgpu:_ =
  Alcotest.fail "the run was asked for"

(* A host with one NVIDIA card bound to the nvidia driver, divided, whose
   stored intent is [intent] *)
let scene ?(intent = `enabled) ~__context () =
  let host = Test_common.make_host ~__context () in
  let pgpu = H.gpu ~__context ~host ~partition_mode:`enabled H.card in
  Db.PGPU.set_partition_mode_intent ~__context ~self:pgpu ~value:intent ;
  pgpu

let create ~__context ?(profile = "1g") ?(start = -1L)
    ?(resolves = C.resolves_enabled) ~read ~hold ~run pgpu =
  P.create ~__context ~pGPU:pgpu ~profile ~placement_start:start ~read ~hold
    ~run ~resolves_enabled:resolves

let rows ~__context pgpu = Db.PGPU.get_partitions ~__context ~self:pgpu

let no_rows ~__context msg pgpu =
  Alcotest.check (refs ()) msg [] (rows ~__context pgpu)

(* The reason and the message of a refusal of the request on the card *)
let refusal_of f =
  match f () with
  | _ ->
      Alcotest.fail "the call was not refused"
  | exception Api_errors.Server_error (code, [_; reason; message])
    when String.equal code Api_errors.gpu_partition_request_refused ->
      (reason, message)
  | exception e ->
      Alcotest.fail ("another error: " ^ Printexc.to_string e)

(* Checks the reason, and gives the message *)
let refused_as msg reason f =
  let got, message = refusal_of f in
  Alcotest.(check string) (msg ^ ": the reason") reason got ;
  message

let mentions msg ~affix message =
  Alcotest.(check bool)
    (Printf.sprintf "%s: the message mentions %S" msg affix)
    true
    (Astring.String.is_infix ~affix message)

let does_not_mention msg ~affix message =
  Alcotest.(check bool)
    (Printf.sprintf "%s: the message does not mention %S" msg affix)
    false
    (Astring.String.is_infix ~affix message)

let a_row ~__context ?(state = `present) ?(start = 0L) ?(size = 1L) pgpu =
  Test_common.make_gpu_partition ~__context ~pGPU:pgpu ~profile:"1g" ~state
    ~placement_start:start ~placement_size:size ~profile_id:19L ()

let state_of ~__context self =
  API.gpu_partition_state_to_string (Db.GPU_partition.get_state ~__context ~self)

(* -- the row that create inserts ------------------------------------- *)

(* Fault: the row is inserted [present], or [xapi_managed], or without the
   catalogue's profile id, or with the vendor slot of another row *)
let test_inserts_a_pending_manual_row () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let row =
    create ~__context
      ~read:(reads [on_card ()])
      ~hold:holds ~run:(owed "a VM runs") pgpu
  in
  Alcotest.check (refs ()) "the card holds the new row alone" [row]
    (rows ~__context pgpu) ;
  let get f = f ~__context ~self:row in
  Alcotest.(check string) "state" "pending" (state_of ~__context row) ;
  Alcotest.(check string)
    "managed by" "manual"
    (API.gpu_partition_managed_by_to_string
       (get Db.GPU_partition.get_managed_by)
    ) ;
  Alcotest.(check string) "profile" "1g" (get Db.GPU_partition.get_profile) ;
  Alcotest.(check int64) "profile id" 19L (get Db.GPU_partition.get_profile_id) ;
  Alcotest.(check int64)
    "vendor slot id" 0L
    (get Db.GPU_partition.get_vendor_slot_id) ;
  Alcotest.(check int64)
    "placement size" 1L
    (get Db.GPU_partition.get_placement_size)

(* Fault: create stores the intent [enabled], or counts a request on the card,
   as the per-card setter does *)
let test_writes_no_intent_field () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let intent = Db.PGPU.get_partition_mode_intent ~__context ~self:pgpu in
  let fence = Db.PGPU.get_partition_last_write ~__context ~self:pgpu in
  let (_ : API.ref_GPU_partition) =
    create ~__context
      ~read:(reads [on_card ()])
      ~hold:holds ~run:(owed "a VM runs") pgpu
  in
  Alcotest.(check string)
    "the intent is as it was"
    (API.partition_mode_intent_to_string intent)
    (API.partition_mode_intent_to_string
       (Db.PGPU.get_partition_mode_intent ~__context ~self:pgpu)
    ) ;
  Alcotest.(check string)
    "the last write is as it was" fence
    (Db.PGPU.get_partition_last_write ~__context ~self:pgpu)

(* -- the intent -------------------------------------------------------- *)

(* Fault: the guard is dropped, or its message names no call *)
let test_refused_when_the_card_does_not_resolve_enabled () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~intent:`disabled ~__context () in
  let message =
    refused_as "intent disabled" "card_not_enabled" (fun () ->
        create ~__context ~read:reads_nothing ~hold:holds ~run:never_run pgpu
    )
  in
  mentions "intent disabled" ~affix:"pgpu-param-set" message ;
  mentions "intent disabled" ~affix:"partition-mode-intent=enabled" message ;
  mentions "intent disabled"
    ~affix:(Db.PGPU.get_uuid ~__context ~self:pgpu)
    message ;
  no_rows ~__context "nothing is written" pgpu

(* Fault: [adopted] is counted as [enabled] by the guard *)
let test_refused_when_the_card_resolves_adopted () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~intent:`adopted ~__context () in
  let (_ : string) =
    refused_as "intent adopted" "card_not_enabled" (fun () ->
        create ~__context ~read:reads_nothing ~hold:holds ~run:never_run pgpu
    )
  in
  no_rows ~__context "nothing is written" pgpu

(* Fault: the host trusts the coordinator's view and never asks its own *)
let test_rechecks_the_intent_on_the_host () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~intent:`enabled ~__context () in
  let host_sees_another_intent ~__context:_ ~pgpu:_ = false in
  let (_ : string) =
    refused_as "the host's view" "card_not_enabled" (fun () ->
        create ~__context ~resolves:host_sees_another_intent ~read:reads_nothing
          ~hold:holds ~run:never_run pgpu
    )
  in
  no_rows ~__context "nothing is written" pgpu

(* -- the rows the read does not show --------------------------------- *)

(* Fault: the guard is dropped, or the message names a reboot *)
let test_refused_for_rows_without_partitions () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let row = a_row ~__context ~start:4L pgpu in
  let message =
    refused_as "a row the card does not show" "partitions_not_on_card"
      (fun () ->
        create ~__context
          ~read:(reads [on_card ()])
          ~hold:holds ~run:never_run pgpu
    )
  in
  let uuid = Db.GPU_partition.get_uuid ~__context ~self:row in
  mentions "a row the card does not show" ~affix:uuid message ;
  mentions "a row the card does not show" ~affix:"partition-mode-intent=enabled"
    message ;
  mentions "a row the card does not show" ~affix:"xe pgpu-scan host-uuid="
    message ;
  mentions "a row the card does not show" ~affix:"xe gpu-partition-destroy"
    message ;
  does_not_mention "a row the card does not show" ~affix:"reboot" message ;
  Alcotest.check (refs ()) "the row is kept, and no row is added" [row]
    (rows ~__context pgpu)

(* Fault: a row being destroyed is left out of the guard's rows *)
let test_counts_a_destroying_row_in_its_way () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let row = a_row ~__context ~state:`destroying ~start:0L pgpu in
  let message =
    refused_as "a destroying row" "partitions_not_on_card" (fun () ->
        create ~__context
          ~read:(reads [on_card ()])
          ~hold:holds ~run:never_run pgpu
    )
  in
  mentions "a destroying row"
    ~affix:(Db.GPU_partition.get_uuid ~__context ~self:row)
    message ;
  Alcotest.(check string)
    "the row is still destroying" "destroying" (state_of ~__context row)

(* Fault: the guard counts only the destroying rows, so a row still to be
   made does not stop a create, or a row is added on top of it *)
let test_refused_while_an_owed_row_is_not_made () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let owed_row = a_row ~__context ~state:`pending ~start:4L pgpu in
  let message =
    refused_as "an owed row" "partitions_not_on_card" (fun () ->
        create ~__context
          ~read:(reads [on_card ()])
          ~hold:holds ~run:never_run pgpu
    )
  in
  mentions "an owed row"
    ~affix:(Db.GPU_partition.get_uuid ~__context ~self:owed_row)
    message ;
  Alcotest.check (refs ()) "the owed row is kept, and no row is added"
    [owed_row] (rows ~__context pgpu) ;
  Alcotest.(check string)
    "the owed row is still pending" "pending"
    (state_of ~__context owed_row)

(* -- the place --------------------------------------------------------- *)

(* Fault: the guard compares starts and not the ranges, or looks at the read
   alone and not at the card's rows *)
let test_refuses_a_placement_that_overlaps_a_hand_made_partition () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let hand_made = instance ~profile_name:"2g" ~start:0 ~size:2 in
  let (_ : string) =
    refused_as "a start inside a partition" "in_use_on_card" (fun () ->
        create ~__context ~profile:"1g" ~start:1L
          ~read:(reads [on_card ~shows:[hand_made] ()])
          ~hold:holds ~run:never_run pgpu
    )
  in
  match rows ~__context pgpu with
  | [_] ->
      ()
  | [] | _ :: _ :: _ ->
      Alcotest.fail "only the hand-made partition's row is on the card"

(* Fault: the lowest free start is replaced by the first of the profile's
   placements, or by the highest *)
let test_picks_the_lowest_free_start () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let hand_made = instance ~profile_name:"2g" ~start:0 ~size:2 in
  let row =
    create ~__context
      ~read:(reads [on_card ~shows:[hand_made] ()])
      ~hold:holds ~run:(owed "a VM runs") pgpu
  in
  Alcotest.(check int64)
    "the profile's lowest start that no partition covers" 2L
    (Db.GPU_partition.get_placement_start ~__context ~self:row)

(* Fault: the asked start is ignored *)
let test_creates_at_a_given_valid_free_start () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let row =
    create ~__context ~start:3L
      ~read:(reads [on_card ()])
      ~hold:holds ~run:(owed "a VM runs") pgpu
  in
  Alcotest.(check int64)
    "the row is at the asked start" 3L
    (Db.GPU_partition.get_placement_start ~__context ~self:row)

(* Fault: any start is accepted, or the valid starts are not listed *)
let test_refuses_a_start_that_is_not_a_placement_and_lists_them () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let message =
    refused_as "a start between two placements" "placement_not_valid" (fun () ->
        create ~__context ~profile:"2g" ~start:1L
          ~read:(reads [on_card ()])
          ~hold:holds ~run:never_run pgpu
    )
  in
  mentions "a start between two placements" ~affix:"0, 2, 4, 6" message ;
  no_rows ~__context "nothing is written" pgpu

(* Fault: an occupied valid start gives [placement_not_valid], or none *)
let test_refuses_a_valid_start_that_overlaps_a_partition_as_in_use () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let hand_made = instance ~profile_name:"2g" ~start:2 ~size:2 in
  let (_ : string) =
    refused_as "a valid start over a partition" "in_use_on_card" (fun () ->
        create ~__context ~profile:"1g" ~start:3L
          ~read:(reads [on_card ~shows:[hand_made] ()])
          ~hold:holds ~run:never_run pgpu
    )
  in
  ()

(* The guard that the host's check of a place ends in: a row of the card in
   any state is in the way. The host's own check of the rows ends a call
   before a [pending] row can reach it, so the guard is called as it is. Fault:
   the guard looks at the places of the read alone *)
let test_refuses_a_valid_start_that_overlaps_a_pending_row_as_in_use () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let (_ : string) =
    refused_as "a valid start over a row" "in_use_on_card" (fun () ->
        P.assert_placement ~card:pgpu
          ~taken:[(3, 1)]
          ~requested:(Some 3) one_g.placements
    )
  in
  ()

(* Fault: the guard answers a full card with [placement_not_valid] *)
let test_refuses_a_profile_with_no_free_place () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let whole = instance ~profile_name:"7g" ~start:0 ~size:7 in
  let (_ : string) =
    refused_as "no free place" "profile_unavailable" (fun () ->
        create ~__context
          ~read:(reads [on_card ~shows:[whole] ()])
          ~hold:holds ~run:never_run pgpu
    )
  in
  ()

(* -- the profile -------------------------------------------------------- *)

(* Fault: the host trusts the profile name without the card's catalogue *)
let test_refused_for_a_profile_the_card_does_not_report () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let (_ : string) =
    refused_as "a profile of no card" "profile_unsupported" (fun () ->
        create ~__context ~profile:"9g"
          ~read:(reads [on_card ()])
          ~hold:holds ~run:never_run pgpu
    )
  in
  no_rows ~__context "nothing is written" pgpu

(* Fault: a profile with no instance left is offered, because it is listed *)
let test_refused_for_a_profile_with_none_remaining () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let full = profile ~remaining:0 ~id:14 "2g" [0; 2; 4; 6] 2 in
  let (_ : string) =
    refused_as "none remaining" "profile_unavailable" (fun () ->
        create ~__context ~profile:"2g"
          ~read:(reads [on_card ~profiles:[one_g; full] ()])
          ~hold:holds ~run:never_run pgpu
    )
  in
  no_rows ~__context "nothing is written" pgpu

(* The guard of the stored sets, which the host's create asks. Fault:
   [remaining] is not asked, or is asked first *)
let test_the_guard_of_the_stored_sets_tells_the_two_refusals_apart () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let ask profile =
    refused_as profile
      ( if String.equal profile "9g" then
          "profile_unsupported"
        else
          "profile_unavailable"
      )
      (fun () ->
        P.assert_profile_offered ~card:pgpu ~profile ~supported:["1g"; "2g"]
          ~remaining:["1g"]
      )
  in
  let (_ : string) = ask "9g" in
  let (_ : string) = ask "2g" in
  P.assert_profile_offered ~card:pgpu ~profile:"1g" ~supported:["1g"; "2g"]
    ~remaining:["1g"]

(* The guard that the coordinator asks. Fault: the guard accepts any profile *)
let test_the_supported_guard_refuses_a_profile_the_card_does_not_list () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let (_ : string) =
    refused_as "unlisted" "profile_unsupported" (fun () ->
        P.assert_profile_supported ~card:pgpu ~profile:"9g"
          ~supported:["1g"; "2g"]
    )
  in
  ()

(* The case after a destroy: the stored room is empty. Fault: the guard also
   asks for room *)
let test_the_supported_guard_accepts_a_listed_profile_with_no_stored_room () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  P.assert_profile_supported ~card:pgpu ~profile:"2g" ~supported:["1g"; "2g"]

(* -- the card ----------------------------------------------------------- *)

let make_passthrough_vgpu ~__context ~implementation pgpu =
  let vm = Test_common.make_vm ~__context () in
  let _type = Test_common.make_vgpu_type ~__context ~implementation () in
  let (_ : API.ref_VGPU) =
    Test_common.make_vgpu ~__context ~vM:vm ~_type ~resident_on:pgpu ()
  in
  vm

(* Fault: the guard reads only the vGPUs, or only the PCI device's VMs *)
let test_refused_on_a_card_attached_to_a_vm () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let vm = Test_common.make_vm ~__context () in
  Db.PCI.add_attached_VMs ~__context
    ~self:(Db.PGPU.get_PCI ~__context ~self:pgpu)
    ~value:vm ;
  Alcotest.check_raises "a VM has the whole card"
    (Api_errors.Server_error (Api_errors.pgpu_in_use_by_vm, [Ref.string_of vm]))
    (fun () -> Xapi_pgpu.assert_not_passed_through ~__context ~self:pgpu)

let test_refused_on_a_card_with_a_pass_through_vgpu () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let vm = make_passthrough_vgpu ~__context ~implementation:`passthrough pgpu in
  Alcotest.check_raises "a pass-through vGPU holds the card"
    (Api_errors.Server_error (Api_errors.pgpu_in_use_by_vm, [Ref.string_of vm]))
    (fun () -> Xapi_pgpu.assert_not_passed_through ~__context ~self:pgpu)

(* Fault: every resident vGPU blocks *)
let test_a_shared_vgpu_does_not_block () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let (_ : API.ref_VM) =
    make_passthrough_vgpu ~__context ~implementation:`nvidia pgpu
  in
  Xapi_pgpu.assert_not_passed_through ~__context ~self:pgpu

(* Fault: a MIG-off card is divided by create *)
let test_refused_on_an_undivided_card () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let (_ : string) =
    refused_as "MIG off" "wrong_partition_mode" (fun () ->
        create ~__context
          ~read:(reads [off_card ()])
          ~hold:holds ~run:never_run pgpu
    )
  in
  no_rows ~__context "nothing is written" pgpu

(* Fault: a card that cannot be divided passes the coordinator's guard, or is
   refused with the reason of an undivided card *)
let test_refused_on_a_card_that_cannot_be_divided () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  Db.PGPU.set_partition_mode ~__context ~self:pgpu ~value:`not_supported ;
  let (_ : string) =
    refused_as "not supported" "not_divisible" (fun () ->
        Xapi_pgpu.assert_card_can_be_divided ~__context ~self:pgpu
    )
  in
  Db.PGPU.set_partition_mode ~__context ~self:pgpu ~value:`enabled ;
  Xapi_pgpu.assert_card_can_be_divided ~__context ~self:pgpu

(* -- what the run did ---------------------------------------------------- *)

(* Fault: the row is returned before the run, or is not the one inserted *)
let test_returns_a_present_row_once_the_run_makes_the_partition () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let row =
    create ~__context ~read:(reads [on_card ()]) ~hold:holds ~run:made pgpu
  in
  Alcotest.check (refs ()) "the row is the card's" [row] (rows ~__context pgpu) ;
  Alcotest.(check string)
    "the row is present" "present" (state_of ~__context row)

(* Fault: an owed run is answered as a refusal, or the row is deleted *)
let test_returns_a_pending_row_when_the_run_is_owed () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let row =
    create ~__context
      ~read:(reads [on_card ()])
      ~hold:holds
      ~run:(owed "a VM runs on the card")
      pgpu
  in
  Alcotest.check (refs ()) "the row is the card's" [row] (rows ~__context pgpu) ;
  Alcotest.(check string)
    "the row is pending" "pending" (state_of ~__context row)

(* The run says it made the partition, and leaves the row pending *)
let says_made_but_leaves_the_row ~held:_ ~__context:_ ~host:_ ~pgpu:_ = P.Made

(* Fault: drop the state check after Made, so that the create is reported done
   on a row that is still pending *)
let test_a_create_whose_run_ends_with_the_row_pending_is_not_reported_done () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  ( match
      create ~__context
        ~read:(reads [on_card ()])
        ~hold:holds ~run:says_made_but_leaves_the_row pgpu
    with
  | _ ->
      Alcotest.fail "the create was reported done"
  | exception Api_errors.Server_error (code, [_; reason; message])
    when String.equal code Api_errors.gpu_partition_operation_incomplete ->
      Alcotest.(check string) "the reason" "partitions_not_restored" reason ;
      mentions "the row is pending" ~affix:"was not made" message
  ) ;
  match rows ~__context pgpu with
  | [row] ->
      Alcotest.(check string)
        "the row is kept, pending" "pending" (state_of ~__context row)
  | [] | _ :: _ :: _ ->
      Alcotest.fail "the card does not hold exactly the one row"

let a_refusal =
  Api_errors.Server_error
    (Api_errors.gpu_partition_request_refused, ["card"; "step"; "declined"])

(* Fault: the row is kept after a refusal, or the error is not the run's *)
let test_a_refused_create_deletes_its_row_and_changes_nothing () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let kept = a_row ~__context ~start:4L pgpu in
  let hand_made = instance ~profile_name:"1g" ~start:4 ~size:1 in
  Alcotest.check_raises "the run's own refusal" a_refusal (fun () ->
      ignore
        (create ~__context
           ~read:(reads [on_card ~shows:[hand_made] ()])
           ~hold:holds ~run:(declined a_refusal) pgpu
        )
  ) ;
  Alcotest.check (refs ()) "the card holds the row it held before" [kept]
    (rows ~__context pgpu)

let an_incomplete_run =
  Api_errors.Server_error
    ( Api_errors.gpu_partition_operation_incomplete
    , ["card"; "rollback_failed"; "call again"]
    )

(* Fault: an unfinished run deletes the row, as a declined one does *)
let test_an_incomplete_create_keeps_its_row_pending () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  Alcotest.check_raises "the run's own error" an_incomplete_run (fun () ->
      ignore
        (create ~__context
           ~read:(reads [on_card ()])
           ~hold:holds
           ~run:(unfinished an_incomplete_run)
           pgpu
        )
  ) ;
  match rows ~__context pgpu with
  | [row] ->
      Alcotest.(check string)
        "the row stays pending" "pending" (state_of ~__context row)
  | [] | _ :: _ :: _ ->
      Alcotest.fail "the card does not hold exactly the one row"

(* Fault: a busy hold runs the body anyway, or raises another error *)
let test_a_busy_host_answers_other_operation_in_progress () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  Alcotest.check_raises "busy" (P.pgpu_busy pgpu) (fun () ->
      ignore
        (create ~__context ~read:reads_nothing ~hold:busy ~run:never_run pgpu)
  ) ;
  no_rows ~__context "nothing is written" pgpu

(* -- the profile sets ---------------------------------------------------- *)

let reply_of replies =
  (H.observed ~vfs:(Some 16) replies).Gpu_partition_helper.reply

let sets ~__context pgpu =
  ( Db.PGPU.get_supported_partition_profiles ~__context ~self:pgpu
  , Db.PGPU.get_remaining_partition_profiles ~__context ~self:pgpu
  )

let names = Alcotest.(pair (list string) (list string))

(* Fault: the sets are a constant list *)
let test_the_profile_sets_come_from_the_card () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let record profiles =
    Gpu_partition_helper.record_profile_sets ~__context ~self:pgpu
      (reply_of [on_card ~profiles ()])
  in
  record [one_g; two_g] ;
  Alcotest.check names "a card with two profiles"
    (["1g"; "2g"], ["1g"; "2g"])
    (sets ~__context pgpu) ;
  record [profile ~id:5 "3g" [0] 3] ;
  Alcotest.check names "the same card, read with another catalogue"
    (["3g"], ["3g"]) (sets ~__context pgpu)

(* Fault: remaining is the supported set *)
let test_the_profile_sets_differ_on_a_partly_divided_card () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  let full = profile ~remaining:0 ~id:14 "2g" [0; 2; 4; 6] 2 in
  let shown = instance ~profile_name:"2g" ~start:0 ~size:2 in
  Gpu_partition_helper.record_profile_sets ~__context ~self:pgpu
    (reply_of [on_card ~profiles:[one_g; full] ~shows:[shown] ()]) ;
  Alcotest.check names "every profile is supported; one has room"
    (["1g"; "2g"], ["1g"])
    (sets ~__context pgpu)

(* Fault: a read without a catalogue empties the sets *)
let test_a_null_catalogue_leaves_the_profile_sets_unchanged () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  Db.PGPU.set_supported_partition_profiles ~__context ~self:pgpu ~value:["kept"] ;
  Db.PGPU.set_remaining_partition_profiles ~__context ~self:pgpu ~value:["kept"] ;
  Gpu_partition_helper.record_profile_sets ~__context ~self:pgpu
    (reply_of [H.mig_on_none_carved]) ;
  Alcotest.check names "the stored sets stay" (["kept"], ["kept"])
    (sets ~__context pgpu)

(* Fault: a card that cannot be divided has its sets written from nothing *)
let test_a_card_that_cannot_be_divided_leaves_the_profile_sets_unchanged () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  Db.PGPU.set_supported_partition_profiles ~__context ~self:pgpu ~value:["kept"] ;
  Gpu_partition_helper.record_profile_sets ~__context ~self:pgpu
    (reply_of [H.not_applicable]) ;
  Alcotest.check names "the stored sets stay" (["kept"], [])
    (sets ~__context pgpu)

(* Fault: remaining is computed from the instance counts while MIG is off *)
let test_remaining_is_empty_when_mig_is_off () =
  let __context = Test_common.make_test_database () in
  let pgpu = scene ~__context () in
  Gpu_partition_helper.record_profile_sets ~__context ~self:pgpu
    (reply_of [off_card ()]) ;
  Alcotest.check names "the card's profiles are supported, none remains"
    (["1g"; "2g"], [])
    (sets ~__context pgpu)

(* -- the audit span ------------------------------------------------------ *)

module Audit = Xapi_gpu_audit

let audited ~__context =
  ignore (Test_common.make_observer ~__context ~enabled:true ~purpose:[] ())

let audit_record f =
  match Audit.For_test.capture f with
  | ended, [record] ->
      (ended, record)
  | _, records ->
      Alcotest.failf "%d audit spans, expected one" (List.length records)

let audit_error (record : Audit.For_test.record) =
  match record.outcome with
  | Api_error (code, params) ->
      (code, params)
  | Succeeded _ | Failed _ ->
      Alcotest.fail "the failure was not recorded"

(* Fault: the hook is removed, or the made row is not named on success *)
let test_audit_names_the_made_row () =
  let __context = Test_common.make_test_database () in
  audited ~__context ;
  let pgpu = scene ~__context () in
  let ended, record =
    audit_record (fun () ->
        create ~__context ~profile:"2g"
          ~read:(reads [on_card ()])
          ~hold:holds ~run:made pgpu
    )
  in
  let row = match ended with Ok row -> row | Error e -> raise e in
  Alcotest.(check string)
    "the span" "gpu_partition.create"
    (Audit.span_name record.event) ;
  let get key = List.assoc_opt key record.attributes in
  Alcotest.(check (option string))
    "the profile asked for" (Some "2g")
    (get "xs.gpu_partition.profile") ;
  Alcotest.(check (option string))
    "the card"
    (Some (Db.PGPU.get_uuid ~__context ~self:pgpu))
    (get "xs.pgpu.uuid") ;
  match record.outcome with
  | Succeeded result ->
      Alcotest.(check (option string))
        "the made row's uuid"
        (Some (Db.GPU_partition.get_uuid ~__context ~self:row))
        (List.assoc_opt "xs.gpu_partition.uuid" result) ;
      Alcotest.(check (option string))
        "the made row's state" (Some "present")
        (List.assoc_opt "xs.gpu_partition.state" result)
  | Api_error _ | Failed _ ->
      Alcotest.fail "a create that succeeded was recorded as failed"

(* Fault: a busy refusal, which runs no body, leaves no record *)
let test_audit_records_a_busy_refusal () =
  let __context = Test_common.make_test_database () in
  audited ~__context ;
  let pgpu = scene ~__context () in
  let _, record =
    audit_record (fun () ->
        create ~__context ~read:reads_nothing ~hold:busy ~run:never_run pgpu
    )
  in
  let code, _ = audit_error record in
  Alcotest.(check string)
    "the error" Api_errors.other_operation_in_progress code

(* Fault: the run's refusal is recorded as a success, or with another reason *)
let test_audit_records_a_declined_run () =
  let __context = Test_common.make_test_database () in
  audited ~__context ;
  let pgpu = scene ~__context () in
  let _, record =
    audit_record (fun () ->
        create ~__context
          ~read:(reads [on_card ()])
          ~hold:holds ~run:(declined a_refusal) pgpu
    )
  in
  Alcotest.(check (pair string (list string)))
    "the refusal and its reason"
    (Api_errors.gpu_partition_request_refused, ["card"; "step"; "declined"])
    (audit_error record)

(* Fault: an unfinished run is recorded as a success *)
let test_audit_records_an_unfinished_run () =
  let __context = Test_common.make_test_database () in
  audited ~__context ;
  let pgpu = scene ~__context () in
  let _, record =
    audit_record (fun () ->
        create ~__context
          ~read:(reads [on_card ()])
          ~hold:holds
          ~run:(unfinished an_incomplete_run)
          pgpu
    )
  in
  let code, _ = audit_error record in
  Alcotest.(check string)
    "the error" Api_errors.gpu_partition_operation_incomplete code

(* Fault: the span is recorded with the audit label switched off *)
let test_audit_off () =
  let __context = Test_common.make_test_database () in
  Test_common.make_observer ~__context ~enabled:false ~purpose:["audit"] ()
  |> ignore ;
  let pgpu = scene ~__context () in
  match
    Audit.For_test.capture (fun () ->
        create ~__context ~read:(reads [on_card ()]) ~hold:holds ~run:made pgpu
    )
  with
  | Ok _, [] ->
      ()
  | Ok _, _ :: _ ->
      Alcotest.fail "a span with the label switched off"
  | Error e, _ ->
      raise e

let test =
  [
    ( "create inserts a pending manual row"
    , `Quick
    , test_inserts_a_pending_manual_row
    )
  ; ("create writes no intent field", `Quick, test_writes_no_intent_field)
  ; ( "create refused on a card not resolving enabled names the per-card setter"
    , `Quick
    , test_refused_when_the_card_does_not_resolve_enabled
    )
  ; ( "create refused on a card resolving adopted"
    , `Quick
    , test_refused_when_the_card_resolves_adopted
    )
  ; ( "create rechecks the intent on the host"
    , `Quick
    , test_rechecks_the_intent_on_the_host
    )
  ; ( "create refused for rows without partitions names the converging calls, \
       never a reboot"
    , `Quick
    , test_refused_for_rows_without_partitions
    )
  ; ( "a create on a card holding an owed row is refused until that row is made"
    , `Quick
    , test_refused_while_an_owed_row_is_not_made
    )
  ; ( "create counts a destroying row in its way"
    , `Quick
    , test_counts_a_destroying_row_in_its_way
    )
  ; ( "create refuses a placement that overlaps a hand-made partition"
    , `Quick
    , test_refuses_a_placement_that_overlaps_a_hand_made_partition
    )
  ; ( "create refused for a profile the card does not report"
    , `Quick
    , test_refused_for_a_profile_the_card_does_not_report
    )
  ; ( "create refused for a profile with none remaining"
    , `Quick
    , test_refused_for_a_profile_with_none_remaining
    )
  ; ( "the guard of the stored sets tells the two refusals apart"
    , `Quick
    , test_the_guard_of_the_stored_sets_tells_the_two_refusals_apart
    )
  ; ( "the supported guard refuses a profile the card does not list"
    , `Quick
    , test_the_supported_guard_refuses_a_profile_the_card_does_not_list
    )
  ; ( "the supported guard accepts a listed profile with no stored room"
    , `Quick
    , test_the_supported_guard_accepts_a_listed_profile_with_no_stored_room
    )
  ; ( "create refused on a card attached to a VM"
    , `Quick
    , test_refused_on_a_card_attached_to_a_vm
    )
  ; ( "create refused on a card with a pass-through vGPU"
    , `Quick
    , test_refused_on_a_card_with_a_pass_through_vgpu
    )
  ; ( "a shared vGPU does not block create"
    , `Quick
    , test_a_shared_vgpu_does_not_block
    )
  ; ( "create refused on an undivided card"
    , `Quick
    , test_refused_on_an_undivided_card
    )
  ; ( "create refused on a card that cannot be divided"
    , `Quick
    , test_refused_on_a_card_that_cannot_be_divided
    )
  ; ( "create returns a present row once the run makes the partition"
    , `Quick
    , test_returns_a_present_row_once_the_run_makes_the_partition
    )
  ; ( "create returns a pending row when the run is owed"
    , `Quick
    , test_returns_a_pending_row_when_the_run_is_owed
    )
  ; ( "a create whose run ends with the row still pending is not reported done"
    , `Quick
    , test_a_create_whose_run_ends_with_the_row_pending_is_not_reported_done
    )
  ; ( "a refused create deletes its row and changes nothing"
    , `Quick
    , test_a_refused_create_deletes_its_row_and_changes_nothing
    )
  ; ( "an incomplete create keeps its row pending and answers the run's error"
    , `Quick
    , test_an_incomplete_create_keeps_its_row_pending
    )
  ; ( "a busy host answers OTHER_OPERATION_IN_PROGRESS for the card"
    , `Quick
    , test_a_busy_host_answers_other_operation_in_progress
    )
  ; ( "the profile sets come from the card, never from a constant"
    , `Quick
    , test_the_profile_sets_come_from_the_card
    )
  ; ( "the profile sets differ correctly on a partly-divided card"
    , `Quick
    , test_the_profile_sets_differ_on_a_partly_divided_card
    )
  ; ( "a null catalogue leaves the profile sets unchanged"
    , `Quick
    , test_a_null_catalogue_leaves_the_profile_sets_unchanged
    )
  ; ( "a card that cannot be divided leaves the profile sets unchanged"
    , `Quick
    , test_a_card_that_cannot_be_divided_leaves_the_profile_sets_unchanged
    )
  ; ( "remaining is empty when MIG is off"
    , `Quick
    , test_remaining_is_empty_when_mig_is_off
    )
  ; ( "create at a given valid free start inserts the row there"
    , `Quick
    , test_creates_at_a_given_valid_free_start
    )
  ; ( "create at a start that is not one of the profile's placements is \
       refused and lists the valid starts"
    , `Quick
    , test_refuses_a_start_that_is_not_a_placement_and_lists_them
    )
  ; ( "create at a valid start that overlaps a partition is refused as in use"
    , `Quick
    , test_refuses_a_valid_start_that_overlaps_a_partition_as_in_use
    )
  ; ( "create at a valid start that overlaps a pending row is refused as in use"
    , `Quick
    , test_refuses_a_valid_start_that_overlaps_a_pending_row_as_in_use
    )
  ; ( "create without a start picks the lowest free one"
    , `Quick
    , test_picks_the_lowest_free_start
    )
  ; ( "create refuses a profile with no free place"
    , `Quick
    , test_refuses_a_profile_with_no_free_place
    )
  ; ("audit: the span names the made row", `Quick, test_audit_names_the_made_row)
  ; ("audit: a busy refusal", `Quick, test_audit_records_a_busy_refusal)
  ; ("audit: a declined run", `Quick, test_audit_records_a_declined_run)
  ; ("audit: an unfinished run", `Quick, test_audit_records_an_unfinished_run)
  ; ("audit: label off, no span", `Quick, test_audit_off)
  ]
