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

(* How much room a GPU has for a vGPU type, by the type's kind and the GPU's
   stored partition mode: a partition-backed type counts the GPU's free
   partitions, and a time-sliced type keeps the old count on a GPU that is not
   divided.

   The comment above a case names a fault that compiles and turns the case
   red. *)

module H = Xapi_pgpu_helpers

let p1 = 47L

let p2 = 35L

let partition_type ~__context ?(profile_id = p1) ?(max_vgpus = 1L) () =
  let t =
    Test_common.make_vgpu_type ~__context ~implementation:`nvidia
      ~partition_slices:1L ~partition_max_vgpus:max_vgpus
      ~partition_profile_id:profile_id ()
  in
  (* as for every NVIDIA type: compatible on a GPU with itself only *)
  Db.VGPU_type.set_compatible_types_on_pgpu ~__context ~self:t ~value:[t] ;
  t

(* Four of it fit on a whole GPU *)
let time_sliced_type ~__context () =
  let t =
    Test_common.make_vgpu_type ~__context ~implementation:`nvidia
      ~size:(Int64.div Constants.pgpu_default_size 4L)
      ()
  in
  Db.VGPU_type.set_compatible_types_on_pgpu ~__context ~self:t ~value:[t] ;
  t

let card ~__context ?(mode = `enabled) types =
  let host = Test_common.make_host ~__context () in
  Test_common.make_pgpu ~__context ~host ~partition_mode:mode
    ~supported_VGPU_types:types ~enabled_VGPU_types:types ()

let row ~__context ~pgpu ?(profile_id = p1) slot =
  Test_common.make_gpu_partition ~__context ~pGPU:pgpu ~profile:"1g"
    ~vendor_slot_id:slot ~profile_id ()

let resident ~__context ~pgpu ?partition vgpu_type =
  Test_common.make_vgpu ~__context ~_type:vgpu_type ~resident_on:pgpu
    ?resident_on_partition:partition ()

let capacity ~__context ?(pre_allocate_list = []) pgpu vgpu_type =
  H.get_remaining_capacity_internal ~__context ~self:pgpu ~vgpu_type
    ~pre_allocate_list

let string_of_capacity = function
  | Ok n ->
      Printf.sprintf "Ok %Ld" n
  | Error (Vgpu_refusal.Insufficient_capacity _) ->
      "Insufficient_capacity"
  | Error (Vgpu_refusal.Type_incompatible_with_running _) ->
      "Type_incompatible_with_running"
  | Error (Vgpu_refusal.Type_definition_unavailable _) ->
      "Type_definition_unavailable"
  | Error r ->
      Vgpu_refusal.to_string r

let check ~__context ?pre_allocate_list msg expected pgpu vgpu_type =
  Alcotest.(check string)
    msg expected
    (capacity ~__context ?pre_allocate_list pgpu vgpu_type |> string_of_capacity)

(* The pair, row one. Fault: the arm is chosen by "does the GPU have rows",
   or the abstract per-card count is kept: a GPU switched to divided with
   nothing divided yet is given room *)
let test_a_divided_gpu_with_no_partition_has_no_room () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context () in
  let pgpu = card ~__context [t] in
  check ~__context "refused" "Insufficient_capacity" pgpu t

(* The pair, row two, the same fixture with a partition. Fault: every
   partition-backed type is refused, which also passes row one *)
let test_a_divided_gpu_counts_its_free_slots () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context ~max_vgpus:2L () in
  let pgpu = card ~__context [t] in
  let _ = row ~__context ~pgpu 0L in
  check ~__context "one empty partition of two slots" "Ok 2" pgpu t ;
  let _ = row ~__context ~pgpu 1L in
  check ~__context "two empty partitions" "Ok 4" pgpu t

(* The pair for a time-sliced type. Fault: a time-sliced type is placed on a
   GPU that is or may still be divided, where its emulator never starts, or
   refused on an undivided one *)
let test_a_time_sliced_type_needs_an_undivided_gpu () =
  let __context = Test_common.make_test_database () in
  let t = time_sliced_type ~__context () in
  check ~__context "divided" "Insufficient_capacity"
    (card ~__context ~mode:`enabled [t])
    t ;
  check ~__context "to be undivided at the next reboot" "Insufficient_capacity"
    (card ~__context ~mode:`disable_on_reboot [t])
    t ;
  check ~__context "divided, and not read as undivided since"
    "Insufficient_capacity"
    (card ~__context ~mode:`possibly_enabled [t])
    t ;
  check ~__context "a failed read with no sign of a division: the old count"
    "Ok 4"
    (card ~__context ~mode:`unknown [t])
    t ;
  check ~__context "undivided: the old count" "Ok 4"
    (card ~__context ~mode:`disabled [t])
    t ;
  check ~__context "not in use: the old count" "Ok 4"
    (card ~__context ~mode:`not_in_use [t])
    t

(* Fault: a partition-backed type is counted on a GPU that is not divided, or
   whose division is not known *)
let test_a_partition_backed_type_needs_a_divided_gpu () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context () in
  List.iter
    (fun mode ->
      let pgpu = card ~__context ~mode [t] in
      let _ = row ~__context ~pgpu 0L in
      check ~__context
        (API.partition_mode_to_string mode)
        "Insufficient_capacity" pgpu t
    )
    [
      `disabled
    ; `enable_on_reboot
    ; `disable_on_reboot
    ; `unknown
    ; `possibly_enabled
    ; `not_in_use
    ; `not_checked
    ; `not_supported
    ]

(* Two tenants, one instance. Fault: the vGPU on the only instance is not
   counted, so a second tenant is admitted and its emulator dies *)
let test_the_second_tenant_of_the_only_instance_is_refused () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context () in
  let pgpu = card ~__context [t] in
  let a = row ~__context ~pgpu 0L in
  check ~__context "the first fits" "Ok 1" pgpu t ;
  let _ = resident ~__context ~pgpu ~partition:a t in
  check ~__context "the second is refused" "Insufficient_capacity" pgpu t

(* Fault: the vGPU being moved is left out of its own partition, and a
   same-host live migrate is sent to the partition it still runs on *)
let test_a_same_host_move_needs_another_partition () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context () in
  let pgpu = card ~__context [t] in
  let a = row ~__context ~pgpu 0L in
  let moving = resident ~__context ~pgpu ~partition:a t in
  ignore moving ;
  check ~__context "its own partition is taken" "Insufficient_capacity" pgpu t ;
  let _ = row ~__context ~pgpu 1L in
  check ~__context "another partition is free" "Ok 1" pgpu t

(* Fault: the profile guard is missing: a partition of another profile, or
   one whose profile id is not known, is counted *)
let test_only_partitions_of_the_types_profile_count () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context () in
  let pgpu = card ~__context [t] in
  let _ = row ~__context ~pgpu ~profile_id:p2 0L in
  let _ = row ~__context ~pgpu ~profile_id:(-1L) 1L in
  check ~__context "no partition of the type's profile" "Insufficient_capacity"
    pgpu t

(* Fault: a type whose partition profile is not known yet is matched to any
   partition *)
let test_a_type_of_unknown_profile_is_refused () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context ~profile_id:(-1L) () in
  let pgpu = card ~__context [t] in
  let _ = row ~__context ~pgpu ~profile_id:(-1L) 0L in
  let _ = row ~__context ~pgpu 1L in
  check ~__context "refused, not Unexpected" "Insufficient_capacity" pgpu t

(* The mixed-type case, on a GPU with one 2-slice partition and two 1-slice
   ones. Fault: the type check across the GPU is kept
   for partition-backed types, so two types never share a divided GPU; or it is
   dropped and the GPU-wide count admits a type whose only partition is
   bound to another *)
let test_two_types_share_a_divided_gpu_by_partition () =
  let __context = Test_common.make_test_database () in
  let dc2_48q = partition_type ~__context ~profile_id:p2 ~max_vgpus:1L () in
  let dc2_24q = partition_type ~__context ~profile_id:p2 ~max_vgpus:2L () in
  let pgpu = card ~__context [dc2_48q; dc2_24q] in
  let two_slice = row ~__context ~pgpu ~profile_id:p2 0L in
  let _ = row ~__context ~pgpu 1L in
  let _ = row ~__context ~pgpu 2L in
  let _ = resident ~__context ~pgpu ~partition:two_slice dc2_48q in
  check ~__context "the only 2-slice partition is bound to the other type"
    "Insufficient_capacity" pgpu dc2_24q ;
  let _ = row ~__context ~pgpu ~profile_id:p2 3L in
  check ~__context "a free 2-slice partition" "Ok 2" pgpu dc2_24q

(* Fault: the relaxed type check also lets a partition-backed type onto a GPU
   that runs a whole-card vGPU *)
let test_a_whole_card_vgpu_still_rules_out_a_partition_backed_type () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context () in
  let whole = time_sliced_type ~__context () in
  let pgpu = card ~__context [t; whole] in
  let _ = row ~__context ~pgpu 0L in
  let _ = resident ~__context ~pgpu whole in
  check ~__context "refused for the running type"
    "Type_incompatible_with_running" pgpu t

(* Fault: the dry run's earlier placements on the GPU are not counted, so a
   VM with two vGPUs is admitted to a GPU with room for one *)
let test_a_dry_runs_placements_are_counted () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context () in
  let pgpu = card ~__context [t] in
  let _ = row ~__context ~pgpu 0L in
  let first = Test_common.make_vgpu ~__context ~_type:t () in
  check ~__context
    ~pre_allocate_list:[(first, pgpu)]
    "no room for the second" "Insufficient_capacity" pgpu t ;
  let elsewhere = card ~__context [t] in
  check ~__context
    ~pre_allocate_list:[(first, elsewhere)]
    "a placement on another GPU does not count" "Ok 1" pgpu t

(* Fault: a partition-backed vGPU the GPU holds with no partition booked
   (nothing books one until the chooser is wired in) is not counted *)
let test_a_vgpu_held_with_no_partition_is_counted () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context () in
  let pgpu = card ~__context [t] in
  let _ = row ~__context ~pgpu 0L in
  let _ = resident ~__context ~pgpu t in
  check ~__context "its slot is taken" "Insufficient_capacity" pgpu t

(* A GPU whose partition request rules out the type's kind, on a host where
   partitioning is engaged *)

let engage ~__context ?(status = `active) ?(reason = "") pgpu =
  let host = Db.PGPU.get_host ~__context ~self:pgpu in
  Db.Host.set_gpu_partitioning_status ~__context ~self:host ~value:status ;
  Db.Host.set_gpu_partitioning_reason ~__context ~self:host ~value:reason

let ask ~__context pgpu value =
  Db.PGPU.set_partition_mode_intent ~__context ~self:pgpu ~value

(* The pair for a GPU to be divided. Fault: the request is not read, so time-
   sliced vGPUs keep landing on a GPU that waits for them to leave; or it is
   read on a host where partitioning is not engaged *)
let test_a_gpu_to_be_divided_takes_no_time_sliced_vgpu () =
  let __context = Test_common.make_test_database () in
  let t = time_sliced_type ~__context () in
  let pgpu = card ~__context ~mode:`disabled [t] in
  ask ~__context pgpu `enabled ;
  check ~__context "partitioning not engaged: the old count" "Ok 4" pgpu t ;
  engage ~__context pgpu ;
  check ~__context "engaged: skipped" "Insufficient_capacity" pgpu t ;
  engage ~__context ~status:`entering pgpu ;
  check ~__context "entering: skipped" "Insufficient_capacity" pgpu t

(* The pair for a GPU to be undivided. Fault: the request is not read, or the
   wrong kind is ruled out *)
let test_a_gpu_to_be_undivided_takes_no_partition_backed_vgpu () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context () in
  let pgpu = card ~__context [t] in
  let _ = row ~__context ~pgpu 0L in
  engage ~__context pgpu ;
  ask ~__context pgpu `enabled ;
  check ~__context "asked to be divided: counted" "Ok 1" pgpu t ;
  ask ~__context pgpu `disabled ;
  check ~__context "asked to be undivided: skipped" "Insufficient_capacity" pgpu
    t

(* Fault: a host whose partitioning is not wanted is read by the GPU's own
   request, so a forced-off or pool-disabled host keeps taking partition-
   backed vGPUs while it leaves; or it refuses the other kind too *)
let test_a_host_not_wanted_asks_every_gpu_to_be_undivided () =
  let __context = Test_common.make_test_database () in
  let mig = partition_type ~__context () in
  let ts = time_sliced_type ~__context () in
  let divided = card ~__context [mig] in
  let _ = row ~__context ~pgpu:divided 0L in
  ask ~__context divided `enabled ;
  engage ~__context ~status:`leaving ~reason:"forced_off" divided ;
  check ~__context "partition-backed: skipped" "Insufficient_capacity" divided
    mig ;
  let undivided = card ~__context ~mode:`disabled [ts] in
  ask ~__context undivided `enabled ;
  engage ~__context ~status:`leaving ~reason:"pool_disabled" undivided ;
  check ~__context "time-sliced: still placed" "Ok 4" undivided ts

(* Fault: an inherited request is read as no request, so a GPU that follows
   its group, or that holds partition rows, is not drained *)
let test_an_inherited_request_follows_the_group_and_the_rows () =
  let __context = Test_common.make_test_database () in
  let t = time_sliced_type ~__context () in
  let group =
    Test_common.make_gpu_group ~__context ~partition_mode_intent:`enabled ()
  in
  let follows_group = card ~__context ~mode:`disabled [t] in
  Db.PGPU.set_GPU_group ~__context ~self:follows_group ~value:group ;
  engage ~__context follows_group ;
  check ~__context "its group asks it to be divided" "Insufficient_capacity"
    follows_group t ;
  let holds_rows = card ~__context ~mode:`disabled [t] in
  let _ = row ~__context ~pgpu:holds_rows 0L in
  engage ~__context holds_rows ;
  check ~__context "it holds partition rows" "Insufficient_capacity" holds_rows
    t ;
  let neither = card ~__context ~mode:`disabled [t] in
  engage ~__context neither ;
  check ~__context "neither: undivided, the old count" "Ok 4" neither t

(* Fault: the skip also reaches a whole GPU passed through, whose count must
   not change *)
let test_a_whole_gpu_passed_through_is_not_skipped () =
  let __context = Test_common.make_test_database () in
  let pt =
    Test_common.make_vgpu_type ~__context ~implementation:`passthrough ()
  in
  let host = Test_common.make_host ~__context () in
  let pCI = Test_common.make_pci ~__context ~host ~functions:1L () in
  let pgpu =
    Test_common.make_pgpu ~__context ~host ~pCI ~partition_mode:`disabled
      ~supported_VGPU_types:[pt] ~enabled_VGPU_types:[pt] ()
  in
  ask ~__context pgpu `enabled ;
  engage ~__context pgpu ;
  check ~__context "passed through: the old count" "Ok 1" pgpu pt

(* A type an import created and whose definition has not been read: size 0
   and no partition fields, so its kind is not known *)
let unread_type ~__context () =
  let t = Test_common.make_vgpu_type ~__context ~implementation:`nvidia () in
  Db.VGPU_type.set_compatible_types_on_pgpu ~__context ~self:t ~value:[t] ;
  t

(* Fault: the size is checked after the GPU's mode or request, so the type is
   refused as a time-sliced one on a divided GPU, or one to be divided, and
   the operator is sent to undivide a GPU; or it is not checked, and the
   undivided GPU divides by 0 *)
let test_a_type_not_read_yet_is_named_whatever_the_gpu () =
  let __context = Test_common.make_test_database () in
  let t = unread_type ~__context () in
  List.iter
    (fun mode ->
      check ~__context
        (API.partition_mode_to_string mode)
        "Type_definition_unavailable"
        (card ~__context ~mode [t])
        t
    )
    [
      `disabled
    ; `not_in_use
    ; `unknown
    ; `enabled
    ; `disable_on_reboot
    ; `possibly_enabled
    ] ;
  let pgpu = card ~__context ~mode:`disabled [t] in
  ask ~__context pgpu `enabled ;
  engage ~__context pgpu ;
  check ~__context "to be divided" "Type_definition_unavailable" pgpu t

(* Fault: every type of size 0 is refused, before the arms, so a partition-
   backed type is judged by a size it does not use. The test types have size
   0, which no type read from the driver has, so this is pinned on purpose. A
   whole GPU passed through, also of size 0, is covered by "a whole GPU passed
   through is not skipped". *)
let test_a_partition_backed_type_is_not_judged_by_its_size () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context () in
  Alcotest.(check int64) "size" 0L (Db.VGPU_type.get_size ~__context ~self:t) ;
  let pgpu = card ~__context [t] in
  let _ = row ~__context ~pgpu 0L in
  check ~__context "counted from its partition" "Ok 1" pgpu t

(* The same card at admission: booked rows next to an unbooked vGPU of each of
   two types of one profile, each type two to a partition. Fault: the reader
   guesses a slot for the second unbooked vGPU and admits one more T that the
   card may have no room for *)
let test_unbooked_vgpus_of_two_types_next_to_booked_rows_are_refused () =
  let __context = Test_common.make_test_database () in
  let t = partition_type ~__context ~max_vgpus:2L () in
  let y = partition_type ~__context ~max_vgpus:2L () in
  let pgpu = card ~__context [t; y] in
  let _row0 = row ~__context ~pgpu 0L in
  let row1 = row ~__context ~pgpu 1L in
  let row2 = row ~__context ~pgpu 2L in
  let _ = resident ~__context ~pgpu ~partition:row1 t in
  let _ = resident ~__context ~pgpu ~partition:row2 y in
  let _ = resident ~__context ~pgpu t in
  let _ =
    Test_common.make_vgpu ~__context ~_type:y ~scheduled_to_be_resident_on:pgpu
      ()
  in
  check ~__context "refused, not one slot guessed" "Insufficient_capacity" pgpu
    t

let test =
  [
    ( "a divided GPU with no partition has no room"
    , `Quick
    , test_a_divided_gpu_with_no_partition_has_no_room
    )
  ; ( "a divided GPU counts its free slots"
    , `Quick
    , test_a_divided_gpu_counts_its_free_slots
    )
  ; ( "a time-sliced type needs an undivided GPU"
    , `Quick
    , test_a_time_sliced_type_needs_an_undivided_gpu
    )
  ; ( "a partition-backed type needs a divided GPU"
    , `Quick
    , test_a_partition_backed_type_needs_a_divided_gpu
    )
  ; ( "the second tenant of the only instance is refused"
    , `Quick
    , test_the_second_tenant_of_the_only_instance_is_refused
    )
  ; ( "a same-host move needs another partition"
    , `Quick
    , test_a_same_host_move_needs_another_partition
    )
  ; ( "only partitions of the type's profile count"
    , `Quick
    , test_only_partitions_of_the_types_profile_count
    )
  ; ( "a type of unknown profile is refused"
    , `Quick
    , test_a_type_of_unknown_profile_is_refused
    )
  ; ( "two types share a divided GPU by partition"
    , `Quick
    , test_two_types_share_a_divided_gpu_by_partition
    )
  ; ( "a whole-card vGPU still rules out a partition-backed type"
    , `Quick
    , test_a_whole_card_vgpu_still_rules_out_a_partition_backed_type
    )
  ; ( "a dry run's placements are counted"
    , `Quick
    , test_a_dry_runs_placements_are_counted
    )
  ; ( "a vGPU held with no partition is counted"
    , `Quick
    , test_a_vgpu_held_with_no_partition_is_counted
    )
  ; ( "a GPU to be divided takes no time-sliced vGPU"
    , `Quick
    , test_a_gpu_to_be_divided_takes_no_time_sliced_vgpu
    )
  ; ( "a GPU to be undivided takes no partition-backed vGPU"
    , `Quick
    , test_a_gpu_to_be_undivided_takes_no_partition_backed_vgpu
    )
  ; ( "a host not wanted asks every GPU to be undivided"
    , `Quick
    , test_a_host_not_wanted_asks_every_gpu_to_be_undivided
    )
  ; ( "an inherited request follows the group and the rows"
    , `Quick
    , test_an_inherited_request_follows_the_group_and_the_rows
    )
  ; ( "a whole GPU passed through is not skipped"
    , `Quick
    , test_a_whole_gpu_passed_through_is_not_skipped
    )
  ; ( "a type not read yet is named, whatever the GPU"
    , `Quick
    , test_a_type_not_read_yet_is_named_whatever_the_gpu
    )
  ; ( "a partition-backed type is not judged by its size"
    , `Quick
    , test_a_partition_backed_type_is_not_judged_by_its_size
    )
  ; ( "unbooked vGPUs of two types next to booked rows are refused"
    , `Quick
    , test_unbooked_vgpus_of_two_types_next_to_booked_rows_are_refused
    )
  ]
