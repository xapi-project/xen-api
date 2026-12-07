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

(* A GPU with no room for a vGPU type says why. The capacity is still zero,
   but the reason reaches the log instead of being dropped.

   The comment above a case names a fault that compiles and turns the case
   red. *)

module H = Xapi_pgpu_helpers

let profile = 47L

let partition_type ~__context ?(profile_id = profile) ?(max_vgpus = 1L) () =
  let t =
    Test_common.make_vgpu_type ~__context ~implementation:`nvidia
      ~partition_slices:1L ~partition_max_vgpus:max_vgpus
      ~partition_profile_id:profile_id ()
  in
  Db.VGPU_type.set_compatible_types_on_pgpu ~__context ~self:t ~value:[t] ;
  t

let card ~__context ?(mode = `enabled) ?supported types =
  let host = Test_common.make_host ~__context () in
  let supported = Option.value ~default:types supported in
  Test_common.make_pgpu ~__context ~host ~partition_mode:mode
    ~supported_VGPU_types:supported ~enabled_VGPU_types:types ()

let row ~__context ~pgpu ?(profile_id = profile) slot =
  Test_common.make_gpu_partition ~__context ~pGPU:pgpu ~profile:"1g"
    ~vendor_slot_id:slot ~profile_id ()

let resident ~__context ~pgpu ?partition vgpu_type =
  Test_common.make_vgpu ~__context ~_type:vgpu_type ~resident_on:pgpu
    ?resident_on_partition:partition ()

let contains ~sub s = Astring.String.is_infix ~affix:sub s

(* The capacity, and the lines it logged *)
let logged ~__context pgpu vgpu_type =
  let lines = ref [] in
  let capacity =
    H.get_remaining_capacity_logged
      ~log:(fun line -> lines := line :: !lines)
      ~__context ~self:pgpu ~vgpu_type ~pre_allocate_list:[]
  in
  (capacity, List.rev !lines)

let check_one_line msg ~names = function
  | [line] ->
      List.iter
        (fun sub ->
          if not (contains ~sub line) then
            Alcotest.failf "%s: %S does not name %S" msg line sub
        )
        names
  | lines ->
      Alcotest.failf "%s: expected one line, got %d" msg (List.length lines)

(* Fault: the zero is returned with the reason dropped, as PGPU's
   get_remaining_capacity did *)
let test_a_full_gpu_logs_why () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context () in
  let pgpu = card ~__context [t] in
  let partition = row ~__context ~pgpu 0L in
  let _ = resident ~__context ~pgpu ~partition t in
  let capacity, lines = logged ~__context pgpu t in
  Alcotest.(check int64) "no room" 0L capacity ;
  check_one_line "full" lines
    ~names:
      [
        Ref.string_of pgpu
      ; Ref.string_of t
      ; Api_errors.pgpu_insufficient_capacity_for_vgpu
      ]

(* Fault: only a full GPU is logged, or every refusal is logged as one *)
let test_a_type_reason_is_logged_as_itself () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context () in
  let other = partition_type ~__context ~profile_id:35L () in
  let pgpu = card ~__context [other] in
  let capacity, lines = logged ~__context pgpu t in
  Alcotest.(check int64) "no room" 0L capacity ;
  check_one_line "not supported" lines
    ~names:[Ref.string_of pgpu; Api_errors.vgpu_type_not_supported]

(* The error path. Fault: a failure while deciding escapes, or is dropped *)
let test_a_failure_while_deciding_is_logged () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context () in
  let gone : API.ref_PGPU = Ref.make () in
  let capacity, lines = logged ~__context gone t in
  Alcotest.(check int64) "no room" 0L capacity ;
  check_one_line "unexpected" lines
    ~names:[Ref.string_of gone; "unexpected failure while deciding"]

(* Fault: a GPU with room logs, or its room is lost *)
let test_room_is_not_logged () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context ~max_vgpus:2L () in
  let pgpu = card ~__context [t] in
  let _ = row ~__context ~pgpu 0L in
  let capacity, lines = logged ~__context pgpu t in
  Alcotest.(check int64) "room" 2L capacity ;
  Alcotest.(check (list string)) "nothing logged" [] lines

(* PGPU.get_remaining_capacity is the logged count: zero on a refusal, the
   count otherwise, and a failure while deciding never escapes. Fault: it
   raises, or counts differently from the helper *)
let test_the_api_call_is_the_logged_count () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context () in
  let pgpu = card ~__context [t] in
  let api vgpu_type self =
    Xapi_pgpu.get_remaining_capacity ~__context ~self ~vgpu_type
  in
  Alcotest.(check int64) "no partition" 0L (api t pgpu) ;
  let _ = row ~__context ~pgpu 0L in
  Alcotest.(check int64) "one partition" 1L (api t pgpu) ;
  Alcotest.(check int64) "a GPU that is gone" 0L (api t (Ref.make ()))

(*--- why a divided GPU has no free partition ---*)

let request ?(weight = 1) vgpu_type : Xapi_gpu_partition_occupancy.request =
  {profile; vgpu_type; weight}

let instance ?(profile = profile) occupancy :
    Xapi_gpu_partition_occupancy.instance =
  {profile; occupancy}

let ours : API.ref_VGPU_type = Ref.make ()

let theirs : API.ref_VGPU_type = Ref.make ()

let none_of_profile =
  "no free partition: the GPU has no partition of profile 47"

let taken ~of_ ~other ~full =
  Printf.sprintf
    "no free partition: the GPU's %d partitions of profile 47 are all taken \
     (held by another type: %d, full: %d)"
    of_ other full

(* Fault: "none exists" and "all are taken" are told the same way, or a
   partition of another profile is counted as one of ours *)
let test_no_free_partition_names_the_cause () =
  let open Gpu.Gpu_capacity in
  let check msg expected req instances =
    Alcotest.(check string) msg expected (H.no_free_partition req instances)
  in
  check "no partition at all" none_of_profile (request ours) [] ;
  check "only another profile" none_of_profile (request ours)
    [instance ~profile:35L Empty] ;
  check "held by another type"
    (taken ~of_:1 ~other:1 ~full:0)
    (request ours)
    [instance (Bound {vgpu_type= theirs; occupants= 1})] ;
  check "full of the type"
    (taken ~of_:1 ~other:0 ~full:1)
    (request ~weight:2 ours)
    [instance (Bound {vgpu_type= ours; occupants= 2})] ;
  check "both, and another profile left out"
    (taken ~of_:2 ~other:1 ~full:1)
    (request ours)
    [
      instance (Bound {vgpu_type= theirs; occupants= 1})
    ; instance ~profile:35L Empty
    ; instance (Bound {vgpu_type= ours; occupants= 1})
    ]

let room ~__context pgpu vgpu_type =
  match H.partition_room ~__context ~self:pgpu ~vgpu_type ~pre_allocated:[] with
  | Ok n ->
      Printf.sprintf "Ok %Ld" n
  | Error why ->
      why

(* The reason is the one admission gives, read from the GPU's partitions.
   Fault: the cause is worked out from something other than the partitions
   that admission counts *)
let test_a_divided_gpu_says_why_it_has_no_room () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context () in
  let other = partition_type ~__context () in
  let check msg expected pgpu =
    Alcotest.(check string) msg expected (room ~__context pgpu t)
  in
  let pgpu = card ~__context [t; other] in
  check "no partition" none_of_profile pgpu ;
  let _ = row ~__context ~pgpu ~profile_id:35L 0L in
  check "a partition of another profile" none_of_profile pgpu ;
  let pgpu = card ~__context [t; other] in
  let partition = row ~__context ~pgpu 0L in
  let _ = resident ~__context ~pgpu ~partition other in
  check "held by another type" (taken ~of_:1 ~other:1 ~full:0) pgpu ;
  let partition = row ~__context ~pgpu 1L in
  let _ = resident ~__context ~pgpu ~partition t in
  check "and one full" (taken ~of_:2 ~other:1 ~full:1) pgpu ;
  let _ = row ~__context ~pgpu 2L in
  check "a free one" "Ok 1" pgpu

(* The other reasons are kept apart from "no free partition". Fault: every
   zero is said to be a missing partition *)
let test_the_other_reasons_are_not_a_missing_partition () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context () in
  let check msg expected pgpu =
    Alcotest.(check string) msg expected (room ~__context pgpu t)
  in
  check "undivided" "the GPU is not divided (partition mode disabled)"
    (card ~__context ~mode:`disabled [t]) ;
  let maybe = card ~__context ~mode:`possibly_enabled [t] in
  let _ = row ~__context ~pgpu:maybe 0L in
  let why = room ~__context maybe t in
  if not (contains ~sub:"cannot be counted" why) then
    Alcotest.failf "may be divided: %S" why ;
  let unknown = partition_type ~__context ~profile_id:(-1L) () in
  let pgpu = card ~__context [unknown] in
  let _ = row ~__context ~pgpu 0L in
  match
    H.partition_room ~__context ~self:pgpu ~vgpu_type:unknown ~pre_allocated:[]
  with
  | Ok n ->
      Alcotest.failf "a type of unknown profile is given %Ld" n
  | Error why ->
      if contains ~sub:"no free partition" why then
        Alcotest.failf "a type of unknown profile: %S" why

(*--- a reservation that finds no free partition ---*)

(* A divided card in a GPU group with one free partition, so that admission
   gives it room and the placement policy is asked. mxgpu needs no driver
   compatibility check. *)
let booking () =
  let __context = Test_common.make_test_database () in
  let group = Test_common.make_gpu_group ~__context () in
  let vgpu_type =
    Test_common.make_vgpu_type ~__context ~implementation:`mxgpu ~size:1L
      ~partition_slices:1L ~partition_max_vgpus:1L ~partition_profile_id:profile
      ()
  in
  let host = Test_common.make_host ~__context () in
  let pgpu =
    Test_common.make_pgpu ~__context ~host ~gPU_group:group ~size:8L
      ~supported_VGPU_types:[vgpu_type] ~enabled_VGPU_types:[vgpu_type]
      ~partition_mode:`enabled ()
  in
  let partition = row ~__context ~pgpu 0L in
  let vm = Test_common.make_vm ~__context () in
  let vgpu =
    Test_common.make_vgpu ~__context ~vM:vm ~gPU_group:group ~_type:vgpu_type ()
  in
  (__context, host, pgpu, partition, vgpu_type, vm, vgpu)

let book ~__context ~placement host vm vgpu =
  let lines = ref [] in
  let result =
    try
      let _ =
        Vgpuops.allocate_vgpu_to_gpu ~placement
          ~log:(fun line -> lines := line :: !lines)
          ~__context vm host
          (Vgpuops.vgpu_of_ref ~__context vgpu)
      in
      Ok ()
    with Api_errors.Server_error (code, _) -> Error code
  in
  (result, List.rev !lines)

(* The refusal is unchanged, and the line names what the error does not.
   Fault: the reservation's refusal is raised with nothing logged, as
   before *)
let test_a_reservation_with_no_free_partition_logs_why () =
  let __context, host, pgpu, _, vgpu_type, vm, vgpu = booking () in
  let result, lines =
    book ~__context
      ~placement:Xapi_gpu_partition.(Placed_by choose_none)
      host vm vgpu
  in
  Alcotest.(check (result unit string))
    "refused as before" (Error Api_errors.vm_requires_vgpu) result ;
  check_one_line "no free partition" lines
    ~names:
      [
        "no free partition"
      ; "found none"
      ; Ref.string_of vm
      ; Ref.string_of vgpu
      ; Ref.string_of vgpu_type
      ; Ref.string_of pgpu
      ; "partition profile 47"
      ]

(* A pick off the card admission chose is dropped, and is refused the same
   way. Fault: the line says only that no partition was free, sending support
   to look for room the card may have *)
let test_a_dropped_pick_is_logged_as_one () =
  let __context, host, pgpu, _, _, vm, vgpu = booking () in
  let elsewhere =
    row ~__context
      ~pgpu:(card ~__context [Db.VGPU.get_type ~__context ~self:vgpu])
      0L
  in
  let result, lines =
    book ~__context
      ~placement:
        (Xapi_gpu_partition.Placed_by
           (fun ~__context:_ ~self:_ -> Some elsewhere)
        )
      host vm vgpu
  in
  Alcotest.(check (result unit string))
    "refused as before" (Error Api_errors.vm_requires_vgpu) result ;
  check_one_line "dropped pick" lines
    ~names:["no free partition"; Ref.string_of pgpu; "could not be bound"]

(* Control: the same card books when the policy picks its partition, and
   then nothing is logged. Fault: the line is logged on every booking *)
let test_a_booking_logs_nothing () =
  let __context, host, _, partition, _, vm, vgpu = booking () in
  let result, lines =
    book ~__context
      ~placement:
        (Xapi_gpu_partition.Placed_by
           (fun ~__context:_ ~self:_ -> Some partition)
        )
      host vm vgpu
  in
  Alcotest.(check (result unit string)) "booked" (Ok ()) result ;
  Alcotest.(check (list string)) "nothing logged" [] lines

let test =
  [
    ( "a reservation with no free partition logs why"
    , `Quick
    , test_a_reservation_with_no_free_partition_logs_why
    )
  ; ( "a dropped pick is logged as one"
    , `Quick
    , test_a_dropped_pick_is_logged_as_one
    )
  ; ("a booking logs nothing", `Quick, test_a_booking_logs_nothing)
  ; ( "no free partition names the cause"
    , `Quick
    , test_no_free_partition_names_the_cause
    )
  ; ( "a divided GPU says why it has no room"
    , `Quick
    , test_a_divided_gpu_says_why_it_has_no_room
    )
  ; ( "the other reasons are not a missing partition"
    , `Quick
    , test_the_other_reasons_are_not_a_missing_partition
    )
  ; ("a full GPU logs why", `Quick, test_a_full_gpu_logs_why)
  ; ( "a type reason is logged as itself"
    , `Quick
    , test_a_type_reason_is_logged_as_itself
    )
  ; ( "a failure while deciding is logged"
    , `Quick
    , test_a_failure_while_deciding_is_logged
    )
  ; ("room is not logged", `Quick, test_room_is_not_logged)
  ; ( "the API call is the logged count"
    , `Quick
    , test_the_api_call_is_the_logged_count
    )
  ]
