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

(* The reader of which vGPUs hold each partition of a GPU, shared by admission
   and the choice of a partition.

   The comment above a case names a fault that compiles and turns the case
   red. *)

module O = Xapi_gpu_partition_occupancy
module C = Gpu.Gpu_capacity

(* The profile id of a 1-slice partition, as a read of the GPU gives it *)
let p1 = 47L

let p2 = 35L

let partition_type ~__context ?(profile_id = p1) ?(max_vgpus = 1L) () =
  Test_common.make_vgpu_type ~__context ~implementation:`nvidia
    ~partition_slices:1L ~partition_max_vgpus:max_vgpus
    ~partition_profile_id:profile_id ()

let time_sliced_type ~__context () =
  Test_common.make_vgpu_type ~__context ~implementation:`nvidia
    ~size:(Int64.div Constants.pgpu_default_size 4L)
    ()

let card ~__context ?(mode = `enabled) () =
  let host = Test_common.make_host ~__context () in
  Test_common.make_pgpu ~__context ~host ~partition_mode:mode ()

let row ~__context ~pgpu ?(state = `present) ?(profile_id = p1) slot =
  Test_common.make_gpu_partition ~__context ~pGPU:pgpu ~profile:"1g" ~state
    ~vendor_slot_id:slot ~profile_id ()

let request ~__context vgpu_type =
  match O.request_of ~__context ~vgpu_type with
  | Ok r ->
      r
  | Error why ->
      Alcotest.failf "the type has no request: %s" why

(* Each partition as "<vendor slot>:<occupants>", 0 for an empty one *)
let occupancy ~__context instances =
  List.map
    (fun ((i : O.instance), partition) ->
      let slot =
        Db.GPU_partition.get_vendor_slot_id ~__context ~self:partition
      in
      match i.occupancy with
      | C.Empty ->
          Printf.sprintf "%Ld:0" slot
      | C.Bound {occupants; _} ->
          Printf.sprintf "%Ld:%d" slot occupants
    )
    instances

let check_occupancy ~__context ?pre_allocated ~pgpu vgpu_type expected msg =
  O.instances ~__context ~pgpu ?pre_allocated (request ~__context vgpu_type)
  |> occupancy ~__context
  |> Alcotest.(check (list string)) msg expected

let record ~__context self =
  Db.GPU_partition.get_record_internal ~__context ~self

(* Fault: an unknown id (-1) on both sides matches, or ids are not compared *)
let test_serves_needs_both_ids_known_and_equal () =
  let __context = Test_common.make_test_database () in
  let pgpu = card ~__context () in
  let known = record ~__context (row ~__context ~pgpu 0L) in
  let unknown = record ~__context (row ~__context ~pgpu ~profile_id:(-1L) 1L) in
  let check msg expected type_profile_id r =
    Alcotest.(check bool) msg expected (O.serves ~type_profile_id r)
  in
  check "equal known ids" true p1 known ;
  check "another profile" false p2 known ;
  check "a type whose id is not known" false (-1L) known ;
  check "neither id known" false (-1L) unknown ;
  check "a row whose id is not known" false p1 unknown

(* Fault: a type with no known profile id or weight is counted anyway *)
let test_request_of_refuses_what_cannot_be_counted () =
  let __context = Test_common.make_test_database () in
  let is_error msg vgpu_type =
    Alcotest.(check bool)
      msg true
      (Result.is_error (O.request_of ~__context ~vgpu_type))
  in
  is_error "a time-sliced type" (time_sliced_type ~__context ()) ;
  is_error "a profile id not known yet"
    (partition_type ~__context ~profile_id:(-1L) ()) ;
  is_error "no vGPUs per partition in the manifest"
    (partition_type ~__context ~max_vgpus:0L ()) ;
  let t = partition_type ~__context ~max_vgpus:2L () in
  let r = request ~__context t in
  Alcotest.(check int64) "profile" p1 r.profile ;
  Alcotest.(check int) "weight" 2 r.weight

(* Fault: scheduled vGPUs are not counted, or only resident ones are *)
let test_occupants_are_resident_and_scheduled () =
  let __context = Test_common.make_test_database () in
  let pgpu = card ~__context () in
  let t = partition_type ~__context ~max_vgpus:4L () in
  let a = row ~__context ~pgpu 0L in
  let b = row ~__context ~pgpu 1L in
  let _empty = row ~__context ~pgpu 2L in
  let _ =
    Test_common.make_vgpu ~__context ~_type:t ~resident_on:pgpu
      ~resident_on_partition:a ()
  in
  let _ =
    Test_common.make_vgpu ~__context ~_type:t ~scheduled_to_be_resident_on:pgpu
      ~scheduled_to_be_resident_on_partition:b ()
  in
  let _ =
    Test_common.make_vgpu ~__context ~_type:t ~scheduled_to_be_resident_on:pgpu
      ~scheduled_to_be_resident_on_partition:b ()
  in
  check_occupancy ~__context ~pgpu t ["0:1"; "1:2"; "2:0"]
    "one resident on 0, two scheduled on 1, none on 2"

(* Fault: the vGPU being moved is left out of the partition it still runs on,
   so a same-host live migrate is sent where the driver refuses it, or it is
   counted once on a partition it is both resident on and scheduled to *)
let test_a_moving_vgpu_holds_both_partitions () =
  let __context = Test_common.make_test_database () in
  let pgpu = card ~__context () in
  let t = partition_type ~__context () in
  let a = row ~__context ~pgpu 0L in
  let b = row ~__context ~pgpu 1L in
  let _ =
    Test_common.make_vgpu ~__context ~_type:t ~resident_on:pgpu
      ~resident_on_partition:a ~scheduled_to_be_resident_on:pgpu
      ~scheduled_to_be_resident_on_partition:b ()
  in
  check_occupancy ~__context ~pgpu t ["0:1"; "1:1"]
    "resident on 0 and scheduled to 1" ;
  let c = row ~__context ~pgpu 2L in
  let _ =
    Test_common.make_vgpu ~__context ~_type:t ~resident_on:pgpu
      ~resident_on_partition:c ~scheduled_to_be_resident_on:pgpu
      ~scheduled_to_be_resident_on_partition:c ()
  in
  check_occupancy ~__context ~pgpu t ["0:1"; "1:1"; "2:2"]
    "resident on and scheduled to 2 takes two slots"

(* Fault: a row the GPU's last read did not show, or one being destroyed, is
   offered *)
let test_only_present_rows_count () =
  let __context = Test_common.make_test_database () in
  let pgpu = card ~__context () in
  let t = partition_type ~__context () in
  let _ = row ~__context ~pgpu ~state:`pending 0L in
  let _ = row ~__context ~pgpu ~state:`destroying 1L in
  let _ = row ~__context ~pgpu 2L in
  check_occupancy ~__context ~pgpu t ["2:0"] "only the present row"

(* Fault: the profile guard is missing, so a row of another profile or of an
   unknown one is offered *)
let test_only_rows_that_serve_the_type_are_listed () =
  let __context = Test_common.make_test_database () in
  let pgpu = card ~__context () in
  let t = partition_type ~__context () in
  let _ = row ~__context ~pgpu ~profile_id:p2 0L in
  let _ = row ~__context ~pgpu ~profile_id:(-1L) 1L in
  let _ = row ~__context ~pgpu 2L in
  check_occupancy ~__context ~pgpu t ["2:0"]
    "only the row of the type's profile"

(* Fault: a partition-backed vGPU the GPU holds with no partition booked is
   not counted, or is packed next to another where the driver may not have put
   it, so the GPU looks emptier than it is; or, with no empty partition left,
   it is given a guessed slot *)
let test_an_unbound_holder_takes_a_whole_empty_partition () =
  let __context = Test_common.make_test_database () in
  let pgpu = card ~__context () in
  let t = partition_type ~__context ~max_vgpus:2L () in
  let a = row ~__context ~pgpu 0L in
  let _b = row ~__context ~pgpu 1L in
  let _ =
    Test_common.make_vgpu ~__context ~_type:t ~resident_on:pgpu
      ~resident_on_partition:a ()
  in
  let _unbound =
    Test_common.make_vgpu ~__context ~_type:t ~scheduled_to_be_resident_on:pgpu
      ()
  in
  check_occupancy ~__context ~pgpu t ["0:1"; "1:2"]
    "it takes all of the empty partition" ;
  let _time_sliced =
    Test_common.make_vgpu ~__context
      ~_type:(time_sliced_type ~__context ())
      ~resident_on:pgpu ()
  in
  check_occupancy ~__context ~pgpu t ["0:1"; "1:2"]
    "a time-sliced vGPU holds no partition" ;
  let _second =
    Test_common.make_vgpu ~__context ~_type:t ~resident_on:pgpu ()
  in
  check_occupancy ~__context ~pgpu t []
    "with no empty partition left, no slot is guessed and none is offered"

let is_unreadable = function C.Unreadable _ -> true | _ -> false

(* Fault: a vGPU the GPU holds that cannot be placed is left out, so its
   partition is offered to another type *)
let test_a_holder_that_cannot_be_placed_makes_the_gpu_unjudgeable () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context () in
  let r = request ~__context t in
  let check msg pgpu =
    Alcotest.(check bool)
      (msg ^ ": cannot be judged")
      true
      (is_unreadable (O.geometry ~__context ~pgpu r)) ;
    Alcotest.(check int)
      (msg ^ ": no partition offered")
      0
      (List.length (O.instances ~__context ~pgpu r))
  in
  let unknown_profile = card ~__context () in
  let _ = row ~__context ~pgpu:unknown_profile 0L in
  let _ =
    Test_common.make_vgpu ~__context
      ~_type:(partition_type ~__context ~profile_id:(-1L) ())
      ~resident_on:unknown_profile ()
  in
  check "a type whose profile id is not known" unknown_profile ;
  let no_room = card ~__context () in
  let a = row ~__context ~pgpu:no_room 0L in
  let _ =
    Test_common.make_vgpu ~__context ~_type:t ~resident_on:no_room
      ~resident_on_partition:a ()
  in
  let _ = Test_common.make_vgpu ~__context ~_type:t ~resident_on:no_room () in
  check "no partition left for it" no_room

(* Booked rows next to unbooked vGPUs of two types of one profile, each type
   two to a partition: row 0 empty, row 1 holds a booked T, row 2 a booked Y,
   and an unbooked T and an unbooked Y run on the card. The driver may have put
   the unbooked T on row 1 and the unbooked Y on row 0, which leaves no room for
   T anywhere. Fault: the second unbooked vGPU, finding no empty row, is given a
   best-fit slot, so one slot for T is counted that the card may not have *)
let test_unbooked_holders_with_no_empty_row_left_are_not_guessed () =
  let __context = Test_common.make_test_database () in
  let pgpu = card ~__context () in
  let t = partition_type ~__context ~max_vgpus:2L () in
  let y = partition_type ~__context ~max_vgpus:2L () in
  let _row0 = row ~__context ~pgpu 0L in
  let row1 = row ~__context ~pgpu 1L in
  let row2 = row ~__context ~pgpu 2L in
  let _ =
    Test_common.make_vgpu ~__context ~_type:t ~resident_on:pgpu
      ~resident_on_partition:row1 ()
  in
  let _ =
    Test_common.make_vgpu ~__context ~_type:y ~resident_on:pgpu
      ~resident_on_partition:row2 ()
  in
  (* resident holders are placed before scheduled ones *)
  let _ = Test_common.make_vgpu ~__context ~_type:t ~resident_on:pgpu () in
  let _ =
    Test_common.make_vgpu ~__context ~_type:y ~scheduled_to_be_resident_on:pgpu
      ()
  in
  let r = request ~__context t in
  Alcotest.(check bool)
    "the card cannot be judged" true
    (is_unreadable (O.geometry ~__context ~pgpu r)) ;
  Alcotest.(check int)
    "no partition is offered" 0
    (List.length (O.instances ~__context ~pgpu r))

(* Fault: a vGPU destroyed while the GPU is read is looked up again and its
   absence escapes as an exception, so the GPU is refused for a database race
   instead of being counted without it *)
let test_a_vgpu_destroyed_while_reading_holds_nothing () =
  let __context = Test_common.make_test_database () in
  let pgpu = card ~__context () in
  let t = partition_type ~__context () in
  let _ = row ~__context ~pgpu 0L in
  let gone = Ref.make () in
  check_occupancy ~__context ~pgpu ~pre_allocated:[gone] t ["0:0"]
    "it takes no slot" ;
  Alcotest.(check (option int))
    "the GPU is judged without it" (Some 1)
    (C.free_slots
       (O.geometry ~__context ~pgpu ~pre_allocated:[gone] (request ~__context t))
       (request ~__context t)
    )

(* Fault: the dry run's placements are ignored, so a VM's second vGPU is
   admitted to the slot its first one took *)
let test_pre_allocated_vgpus_are_placed_in_turn () =
  let __context = Test_common.make_test_database () in
  let pgpu = card ~__context () in
  let t = partition_type ~__context () in
  let _ = row ~__context ~pgpu 0L in
  let _ = row ~__context ~pgpu 1L in
  let first = Test_common.make_vgpu ~__context ~_type:t () in
  check_occupancy ~__context ~pgpu ~pre_allocated:[first] t ["0:1"; "1:0"]
    "the first takes partition 0" ;
  let second = Test_common.make_vgpu ~__context ~_type:t () in
  check_occupancy ~__context ~pgpu ~pre_allocated:[first; second] t
    ["0:1"; "1:1"] "the second takes partition 1"

let string_of_geometry = function
  | C.Partitions l ->
      Printf.sprintf "Partitions(%d)" (List.length l)
  | C.None_carved ->
      "None_carved"
  | C.Unreadable _ ->
      "Unreadable"
  | C.Not_applicable ->
      "Not_applicable"

(* Fault: the geometry follows "are there rows" instead of the stored mode, so
   rows kept on an undivided GPU are counted, or a GPU of unknown division is
   counted as empty *)
let test_geometry_follows_the_stored_mode () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context () in
  let r = request ~__context t in
  let check mode expected =
    let pgpu = card ~__context ~mode () in
    let _ = row ~__context ~pgpu 0L in
    Alcotest.(check string)
      (API.partition_mode_to_string mode)
      expected
      (O.geometry ~__context ~pgpu r |> string_of_geometry)
  in
  check `enabled "Partitions(1)" ;
  check `unknown "Unreadable" ;
  check `possibly_enabled "Unreadable" ;
  check `disabled "None_carved" ;
  check `enable_on_reboot "None_carved" ;
  check `disable_on_reboot "None_carved" ;
  check `not_supported "Not_applicable" ;
  check `not_checked "Not_applicable" ;
  check `not_in_use "Not_applicable"

(* Fault: admission and the chooser read the GPU differently, so a GPU said to
   have room has no partition to choose (the promise of gpu_capacity.mli) *)
let test_free_slots_and_the_chooser_agree () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context () in
  let other = partition_type ~__context ~max_vgpus:2L () in
  let r = request ~__context t in
  let agree msg pgpu =
    let free =
      C.free_slots (O.geometry ~__context ~pgpu r) r |> Option.value ~default:0
    in
    let chosen =
      C.choose_instance ~geometry:(O.instances ~__context ~pgpu r) ~request:r
    in
    Alcotest.(check bool) msg (free > 0) (Option.is_some chosen)
  in
  let empty = card ~__context () in
  agree "no rows" empty ;
  let one_free = card ~__context () in
  let _ = row ~__context ~pgpu:one_free 0L in
  agree "one free row" one_free ;
  let taken = card ~__context () in
  let a = row ~__context ~pgpu:taken 0L in
  let _ =
    Test_common.make_vgpu ~__context ~_type:other ~resident_on:taken
      ~resident_on_partition:a ()
  in
  agree "the only row bound to another type" taken

(* Fault: the vGPU a partition is being chosen for is counted as a holder with
   no partition, so it takes the GPU's only free partition from itself; or its
   resident binding is left out with the reservation, so a vGPU moving within
   one GPU is offered the partition it still runs on *)
let test_the_vgpu_being_placed_is_left_out_once () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context () in
  let r = request ~__context t in
  let offered ~pgpu ?placing () =
    O.instances ~__context ~pgpu ?placing r |> occupancy ~__context
  in
  (* A start: the card holds the vGPU as scheduled, with no partition yet *)
  let pgpu = card ~__context () in
  let _ = row ~__context ~pgpu 0L in
  let starting =
    Test_common.make_vgpu ~__context ~_type:t ~scheduled_to_be_resident_on:pgpu
      ()
  in
  Alcotest.(check (list string))
    "without placing, its reservation takes the only partition" ["0:1"]
    (offered ~pgpu ()) ;
  Alcotest.(check (list string))
    "placing it, the partition is free for it" ["0:0"]
    (offered ~pgpu ~placing:starting ()) ;
  Alcotest.(check bool)
    "and the geometry has room for it" true
    (C.free_slots (O.geometry ~__context ~pgpu ~placing:starting r) r = Some 1) ;
  (* Another vGPU's reservation still counts when one is being placed *)
  let other =
    Test_common.make_vgpu ~__context ~_type:t ~scheduled_to_be_resident_on:pgpu
      ()
  in
  Alcotest.(check (list string))
    "another vGPU's reservation is still counted" ["0:1"]
    (offered ~pgpu ~placing:other ()) ;
  (* A move within one GPU: resident on row 0, scheduled to the same card *)
  let pgpu = card ~__context () in
  let a = row ~__context ~pgpu 0L in
  let _ = row ~__context ~pgpu 1L in
  let moving =
    Test_common.make_vgpu ~__context ~_type:t ~resident_on:pgpu
      ~resident_on_partition:a ~scheduled_to_be_resident_on:pgpu ()
  in
  Alcotest.(check (list string))
    "a moving vGPU keeps its resident partition" ["0:1"; "1:0"]
    (offered ~pgpu ~placing:moving ())

let test =
  [
    ( "serves needs both ids known and equal"
    , `Quick
    , test_serves_needs_both_ids_known_and_equal
    )
  ; ( "request_of refuses what cannot be counted"
    , `Quick
    , test_request_of_refuses_what_cannot_be_counted
    )
  ; ( "occupants are resident and scheduled vGPUs"
    , `Quick
    , test_occupants_are_resident_and_scheduled
    )
  ; ( "a moving vGPU holds both partitions"
    , `Quick
    , test_a_moving_vgpu_holds_both_partitions
    )
  ; ("only present rows count", `Quick, test_only_present_rows_count)
  ; ( "only rows that serve the type are listed"
    , `Quick
    , test_only_rows_that_serve_the_type_are_listed
    )
  ; ( "an unbound holder takes a whole empty partition"
    , `Quick
    , test_an_unbound_holder_takes_a_whole_empty_partition
    )
  ; ( "a holder that cannot be placed makes the GPU unjudgeable"
    , `Quick
    , test_a_holder_that_cannot_be_placed_makes_the_gpu_unjudgeable
    )
  ; ( "unbooked holders with no empty row left are not guessed"
    , `Quick
    , test_unbooked_holders_with_no_empty_row_left_are_not_guessed
    )
  ; ( "a vGPU destroyed while reading holds nothing"
    , `Quick
    , test_a_vgpu_destroyed_while_reading_holds_nothing
    )
  ; ( "pre-allocated vGPUs are placed in turn"
    , `Quick
    , test_pre_allocated_vgpus_are_placed_in_turn
    )
  ; ( "the geometry follows the stored mode"
    , `Quick
    , test_geometry_follows_the_stored_mode
    )
  ; ( "free slots and the chooser agree"
    , `Quick
    , test_free_slots_and_the_chooser_agree
    )
  ; ( "the vGPU being placed is left out once"
    , `Quick
    , test_the_vgpu_being_placed_is_left_out_once
    )
  ]
