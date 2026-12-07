(*
 * Copyright (C) 2026 Cloud Software Group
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

open Gpu_partition_probe
module Geometry = Gpumon_interface.Partition_helper.V1_0.Geometry
module R = Xapi_gpu_partition_reconcile

let instance ?(gi_id = 1) ?(profile_id = 47) ?(profile_name = "MIG 1g.24gb")
    ?(size = 1) start : Geometry.gpu_instance =
  {
    gi_id
  ; profile_id
  ; profile_name
  ; name_status= None
  ; placement= {start; size}
  ; compute_instances= []
  }

(* A row of the GPU, as the planner reads it, with [instance]'s vendor id and
   profile id *)
let row ?(profile = "MIG 1g.24gb") ?(size = 1) ?(profile_id = 47L) start : R.row
    =
  ( Ref.make ()
  , {
      Db_actions.gPU_partition_uuid= ""
    ; gPU_partition_PGPU= Ref.null
    ; gPU_partition_profile= profile
    ; gPU_partition_vendor_slot_id= 1L
    ; gPU_partition_placement_start= Int64.of_int start
    ; gPU_partition_placement_size= Int64.of_int size
    ; gPU_partition_resident_VGPUs= []
    ; gPU_partition_scheduled_VGPUs= []
    ; gPU_partition_state= `present
    ; gPU_partition_managed_by= `manual
    ; gPU_partition_profile_id= profile_id
    }
  )

let divided gpu_instances = Partitions {mode= Enabled; gpu_instances}

(* Partitions and rows are compared by profile and placement start *)
let key (gi : Geometry.gpu_instance) = (gi.profile_name, gi.placement.start)

let row_key ((_, r) : R.row) =
  (r.gPU_partition_profile, Int64.to_int r.gPU_partition_placement_start)

let plans name ~rows ?(create = []) ?(withheld = []) ?(unseen = [])
    ?(shown = []) ?(renumbered = []) ?(identified = []) read =
  Alcotest.test_case name `Quick @@ fun () ->
  let plan = R.plan_manual ~rows read in
  let keys = Alcotest.(list (pair string int)) in
  Alcotest.(check (triple keys keys (pair keys keys)))
    "partitions to create, withheld, and rows unseen and shown"
    (create, withheld, (unseen, shown))
    ( List.map key plan.create
    , List.map key plan.withheld
    , (List.map row_key plan.unseen, List.map row_key plan.shown)
    ) ;
  Alcotest.(check (list (pair (pair string int) int64)))
    "rows renumbered, with their new vendor ids" renumbered
    (List.map (fun (row, id) -> (row_key row, id)) plan.renumbered) ;
  Alcotest.(check (list (pair (pair string int) int64)))
    "rows given a profile id, with that id" identified
    (List.map (fun (row, id) -> (row_key row, id)) plan.identified)

let planning =
  [
    plans "a divided GPU without rows gets a row per GPU instance" ~rows:[]
      (divided [instance 0; instance ~gi_id:2 1])
      ~create:[("MIG 1g.24gb", 0); ("MIG 1g.24gb", 1)]
  ; plans "an unchanged division creates nothing"
      ~rows:[row 0]
      (divided [instance 0])
      ~shown:[("MIG 1g.24gb", 0)]
  ; plans "only a GPU instance without a row gets one"
      ~rows:[row 0]
      (divided [instance 0; instance ~gi_id:2 1])
      ~create:[("MIG 1g.24gb", 1)]
      ~shown:[("MIG 1g.24gb", 0)]
  ; plans "the same profile at another placement is another partition"
      ~rows:[row 0]
      (divided [instance ~gi_id:2 4])
      ~create:[("MIG 1g.24gb", 4)]
      ~unseen:[("MIG 1g.24gb", 0)]
  ; plans "a GPU whose MIG mode ends at its next reset is read as divided"
      ~rows:[]
      (Partitions {mode= Disable_on_reboot; gpu_instances= [instance 0]})
      ~create:[("MIG 1g.24gb", 0)]
  ; plans "an unreadable GPU gets no row and names none"
      ~rows:[row 0]
      (Unreadable {mode= Some Enabled; reason= Xapi Card_busy})
  ; plans "an undivided GPU gets no row and keeps its rows"
      ~rows:[row 0]
      (None_carved {mode= Disabled})
      ~unseen:[("MIG 1g.24gb", 0)]
  ; plans "a GPU that cannot be divided gets no row and keeps its rows"
      ~rows:[row 0]
      Not_applicable
      ~unseen:[("MIG 1g.24gb", 0)]
  ; plans "another profile at a row's start is withheld and renumbers nothing"
      ~rows:[row ~profile:"MIG 2g.48gb" ~size:2 ~profile_id:35L 0]
      (divided [instance ~gi_id:2 0])
      ~withheld:[("MIG 1g.24gb", 0)]
      ~unseen:[("MIG 2g.48gb", 0)]
  ; plans "a partition over part of a row is withheld, the others recorded"
      ~rows:[row ~profile:"MIG 2g.48gb" ~size:6 0]
      (divided [instance ~size:3 3; instance ~gi_id:2 ~size:3 6])
      ~create:[("MIG 1g.24gb", 6)]
      ~withheld:[("MIG 1g.24gb", 3)]
      ~unseen:[("MIG 2g.48gb", 0)]
  ; plans "a partition over one listed before it is withheld" ~rows:[]
      (divided [instance ~size:2 0; instance ~gi_id:2 1])
      ~create:[("MIG 1g.24gb", 0)]
      ~withheld:[("MIG 1g.24gb", 1)]
  ; plans "a reply that lists a GPU instance twice gets one row" ~rows:[]
      (divided [instance 0; instance 0])
      ~create:[("MIG 1g.24gb", 0)]
      ~withheld:[("MIG 1g.24gb", 0)]
  ; plans "only the partition made again renumbers its row"
      ~rows:[row 0; row 1]
      (divided [instance 0; instance ~gi_id:7 1])
      ~shown:[("MIG 1g.24gb", 0); ("MIG 1g.24gb", 1)]
      ~renumbered:[(("MIG 1g.24gb", 1), 7L)]
  ; plans "a row without a profile id is given the read's"
      ~rows:[row ~profile_id:(-1L) 0]
      (divided [instance 0])
      ~shown:[("MIG 1g.24gb", 0)]
      ~identified:[(("MIG 1g.24gb", 0), 47L)]
  ; plans "a row whose profile id differs from the read's is given the read's"
      ~rows:[row ~profile_id:12L 0]
      (divided [instance 0])
      ~shown:[("MIG 1g.24gb", 0)]
      ~identified:[(("MIG 1g.24gb", 0), 47L)]
  ; plans "a row whose profile id equals the read's is not given one"
      ~rows:[row ~profile_id:47L 0]
      (divided [instance 0])
      ~shown:[("MIG 1g.24gb", 0)]
  ; plans "a row is not given a negative profile id by the read"
      ~rows:[row ~profile_id:12L 0]
      (divided [instance ~profile_id:(-5) 0])
      ~shown:[("MIG 1g.24gb", 0)]
  ; plans "a partition listed twice is matched by its first listing"
      ~rows:[row 0]
      (divided [instance 0; instance ~gi_id:2 0])
      ~shown:[("MIG 1g.24gb", 0)]
  ]

(* Each row of the GPU: its profile and vendor slot id, then its placement *)
let rows ~__context ~self =
  Db.PGPU.get_partitions ~__context ~self
  |> List.map (fun self ->
      Db.GPU_partition.
        ( (get_profile ~__context ~self, get_vendor_slot_id ~__context ~self)
        , ( get_placement_start ~__context ~self
          , get_placement_size ~__context ~self
          )
        )
  )
  |> List.sort compare

let rows_testable = Alcotest.(list (pair (pair string int64) (pair int64 int64)))

let uuids ~__context ~self =
  Db.PGPU.get_partitions ~__context ~self
  |> List.map (fun self -> Db.GPU_partition.get_uuid ~__context ~self)
  |> List.sort String.compare

let the_rows_name_each_gpu_instance () =
  let __context = Test_common.make_test_database () in
  let self = Test_common.make_pgpu ~__context () in
  R.apply_manual ~new_rows:`Record ~__context ~self
    (divided
       [
         instance ~gi_id:3 0
       ; instance ~gi_id:5 ~profile_name:"MIG 2g.48gb" ~size:2 2
       ]
    ) ;
  Alcotest.check rows_testable
    "profile, vendor slot id and placement of each row"
    [(("MIG 1g.24gb", 3L), (0L, 1L)); (("MIG 2g.48gb", 5L), (2L, 2L))]
    (rows ~__context ~self)

let reading_the_same_division_again_keeps_the_rows () =
  let __context = Test_common.make_test_database () in
  let self = Test_common.make_pgpu ~__context () in
  let read = divided [instance 0; instance ~gi_id:2 1] in
  R.apply_manual ~new_rows:`Record ~__context ~self read ;
  let before = uuids ~__context ~self in
  R.apply_manual ~new_rows:`Record ~__context ~self read ;
  Alcotest.(check (list string))
    "the rows' uuids" before (uuids ~__context ~self)

let a_partition_made_again_gives_its_row_the_new_vendor_id () =
  let __context = Test_common.make_test_database () in
  let self = Test_common.make_pgpu ~__context () in
  R.apply_manual ~new_rows:`Record ~__context ~self
    (divided [instance ~gi_id:3 0]) ;
  let before = uuids ~__context ~self in
  R.apply_manual ~new_rows:`Record ~__context ~self
    (divided [instance ~gi_id:8 0]) ;
  Alcotest.(check (pair (list string) rows_testable))
    "the row's uuid; its profile, vendor slot id and placement"
    (before, [(("MIG 1g.24gb", 8L), (0L, 1L))])
    (uuids ~__context ~self, rows ~__context ~self)

(* The rows of a GPU after one of them, 2g at 0:2, and then [read] *)
let rows_kept_after read =
  let __context = Test_common.make_test_database () in
  let self = Test_common.make_pgpu ~__context () in
  let (_ : API.ref_GPU_partition) =
    Test_common.make_gpu_partition ~__context ~pGPU:self ~profile:"MIG 2g.48gb"
      ~placement_start:0L ~placement_size:2L ()
  in
  let before = uuids ~__context ~self in
  R.apply_manual ~new_rows:`Record ~__context ~self read ;
  Alcotest.(check (list string))
    "the rows' uuids" before (uuids ~__context ~self)

let an_unreadable_gpu_keeps_its_rows () =
  rows_kept_after (Unreadable {mode= Some Enabled; reason= Xapi Card_busy})

let a_row_that_a_good_read_no_longer_shows_is_kept () =
  rows_kept_after (None_carved {mode= Enabled})

let another_gpus_identical_division_gets_its_own_rows () =
  let __context = Test_common.make_test_database () in
  let first = Test_common.make_pgpu ~__context () in
  let self = Test_common.make_pgpu ~__context () in
  let read = divided [instance 0] in
  R.apply_manual ~new_rows:`Record ~__context ~self:first read ;
  R.apply_manual ~new_rows:`Record ~__context ~self read ;
  Alcotest.check rows_testable "the second GPU's rows"
    [(("MIG 1g.24gb", 1L), (0L, 1L))]
    (rows ~__context ~self)

(* The state and managed_by of each row of the GPU, by vendor slot id *)
let states ~__context ~self =
  Db.PGPU.get_partitions ~__context ~self
  |> List.map (fun self ->
      Db.GPU_partition.
        ( get_vendor_slot_id ~__context ~self
        , (get_state ~__context ~self, get_managed_by ~__context ~self)
        )
  )
  |> List.sort compare

let states_testable :
    (int64 * (API.gpu_partition_state * API.gpu_partition_managed_by)) list
    Alcotest.testable =
  Alcotest.(
    list
      (pair int64
         (pair
            (testable (Fmt.of_to_string API.gpu_partition_state_to_string) ( = ))
            (testable
               (Fmt.of_to_string API.gpu_partition_managed_by_to_string)
               ( = )
            )
         )
      )
  )

(* A GPU with a row, 2g at 0:2 with vendor slot id 7, in [state] *)
let gpu_with_row state =
  let __context = Test_common.make_test_database () in
  let self = Test_common.make_pgpu ~__context () in
  let (_ : API.ref_GPU_partition) =
    Test_common.make_gpu_partition ~__context ~pGPU:self ~profile:"MIG 2g.48gb"
      ~vendor_slot_id:7L ~placement_start:0L ~placement_size:2L ~state ()
  in
  (__context, self)

let two_g = instance ~gi_id:7 ~profile_name:"MIG 2g.48gb" ~size:2 0

let new_row_is_present () =
  let __context = Test_common.make_test_database () in
  let self = Test_common.make_pgpu ~__context () in
  R.apply_manual ~new_rows:`Record ~__context ~self
    (divided [instance ~gi_id:3 0]) ;
  Alcotest.check states_testable "the new row is present and manual"
    [(3L, (`present, `manual))]
    (states ~__context ~self)

let shown_row_stays_present () =
  let __context, self = gpu_with_row `present in
  R.apply_manual ~new_rows:`Record ~__context ~self (divided [two_g]) ;
  Alcotest.check states_testable "the shown row"
    [(7L, (`present, `manual))]
    (states ~__context ~self)

let unseen_row_becomes_pending () =
  let __context, self = gpu_with_row `present in
  R.apply_manual ~new_rows:`Record ~__context ~self (None_carved {mode= Enabled}) ;
  Alcotest.check states_testable "the row the read did not show"
    [(7L, (`pending, `manual))]
    (states ~__context ~self)

let pending_row_shown_again_becomes_present () =
  let __context, self = gpu_with_row `pending in
  R.apply_manual ~new_rows:`Record ~__context ~self (divided [two_g]) ;
  Alcotest.check states_testable "the row shown again"
    [(7L, (`present, `manual))]
    (states ~__context ~self)

let renumbered_row_is_present () =
  let __context, self = gpu_with_row `pending in
  R.apply_manual ~new_rows:`Record ~__context ~self
    (divided [instance ~gi_id:9 ~profile_name:"MIG 2g.48gb" ~size:2 0]) ;
  Alcotest.check states_testable "the renumbered row"
    [(9L, (`present, `manual))]
    (states ~__context ~self)

let unreadable_card_keeps_states () =
  let __context, self = gpu_with_row `pending in
  R.apply_manual ~new_rows:`Record ~__context ~self
    (Unreadable {mode= Some Enabled; reason= Xapi Card_busy}) ;
  Alcotest.check states_testable "the row of the card that could not be read"
    [(7L, (`pending, `manual))]
    (states ~__context ~self)

let a_destroying_row_keeps_its_state () =
  let __context, self = gpu_with_row `destroying in
  R.apply_manual ~new_rows:`Record ~__context ~self (divided [two_g]) ;
  Alcotest.check states_testable "the row that is being destroyed"
    [(7L, (`destroying, `manual))]
    (states ~__context ~self)

let a_destroying_row_that_is_not_shown_keeps_its_state () =
  let __context, self = gpu_with_row `destroying in
  R.apply_manual ~new_rows:`Record ~__context ~self (None_carved {mode= Enabled}) ;
  Alcotest.check states_testable "the row that is being destroyed"
    [(7L, (`destroying, `manual))]
    (states ~__context ~self)

let a_gpu_that_cannot_be_divided_makes_its_rows_pending () =
  let __context, self = gpu_with_row `present in
  R.apply_manual ~new_rows:`Record ~__context ~self Not_applicable ;
  Alcotest.check states_testable "the row of the GPU that cannot be divided"
    [(7L, (`pending, `manual))]
    (states ~__context ~self)

(* The generation of the database moves on every write *)
let generation ~__context =
  let db = Xapi_database.Db_ref.get_database (Context.database_of __context) in
  Xapi_database.Db_cache_types.(Manifest.generation (Database.manifest db))

let quiet_pass_writes_nothing () =
  let __context, self = gpu_with_row `present in
  let read = divided [two_g] in
  R.apply_manual ~new_rows:`Record ~__context ~self read ;
  let before = generation ~__context in
  R.apply_manual ~new_rows:`Record ~__context ~self read ;
  Alcotest.(check int64)
    "the database generation after a second read of the same division" before
    (generation ~__context)

(* The profile id of each row of the GPU, by vendor slot id *)
let profile_ids ~__context ~self =
  Db.PGPU.get_partitions ~__context ~self
  |> List.map (fun self ->
      Db.GPU_partition.
        (get_vendor_slot_id ~__context ~self, get_profile_id ~__context ~self)
  )
  |> List.sort compare

let profile_ids_testable = Alcotest.(list (pair int64 int64))

let a_new_row_gets_the_reads_profile_id () =
  let __context = Test_common.make_test_database () in
  let self = Test_common.make_pgpu ~__context () in
  R.apply_manual ~new_rows:`Record ~__context ~self
    (divided [instance ~gi_id:3 0]) ;
  Alcotest.check profile_ids_testable "the new row's profile id"
    [(3L, 47L)]
    (profile_ids ~__context ~self)

let a_row_without_a_profile_id_gets_it_from_a_good_read () =
  let __context, self = gpu_with_row `present in
  Alcotest.check profile_ids_testable "the row before the read"
    [(7L, -1L)]
    (profile_ids ~__context ~self) ;
  R.apply_manual ~new_rows:`Record ~__context ~self (divided [two_g]) ;
  Alcotest.check profile_ids_testable "the row after the read"
    [(7L, 47L)]
    (profile_ids ~__context ~self)

let gpu_with_profile_id profile_id =
  let __context = Test_common.make_test_database () in
  let self = Test_common.make_pgpu ~__context () in
  let (_ : API.ref_GPU_partition) =
    Test_common.make_gpu_partition ~__context ~pGPU:self ~profile:"MIG 2g.48gb"
      ~vendor_slot_id:7L ~placement_start:0L ~placement_size:2L ~profile_id ()
  in
  (__context, self)

let a_row_whose_profile_id_differs_from_the_read_takes_the_reads () =
  let __context, self = gpu_with_profile_id 12L in
  R.apply_manual ~new_rows:`Record ~__context ~self (divided [two_g]) ;
  Alcotest.check profile_ids_testable "the row after a read with another id"
    [(7L, 47L)]
    (profile_ids ~__context ~self)

let a_row_whose_profile_id_equals_the_reads_keeps_it () =
  let __context, self = gpu_with_profile_id 47L in
  R.apply_manual ~new_rows:`Record ~__context ~self (divided [two_g]) ;
  Alcotest.check profile_ids_testable "the row after a read of the same id"
    [(7L, 47L)]
    (profile_ids ~__context ~self)

let a_negative_profile_id_in_a_read_is_never_written () =
  let __context, self = gpu_with_profile_id 12L in
  R.apply_manual ~new_rows:`Record ~__context ~self
    (divided
       [
         instance ~gi_id:7 ~profile_id:(-5) ~profile_name:"MIG 2g.48gb" ~size:2 0
       ]
    ) ;
  Alcotest.check profile_ids_testable "the row after a read with a negative id"
    [(7L, 12L)]
    (profile_ids ~__context ~self)

let a_new_row_from_a_negative_profile_id_has_none () =
  let __context = Test_common.make_test_database () in
  let self = Test_common.make_pgpu ~__context () in
  R.apply_manual ~new_rows:`Record ~__context ~self
    (divided [instance ~gi_id:3 ~profile_id:(-5) 0]) ;
  Alcotest.check profile_ids_testable "the new row's profile id"
    [(3L, -1L)]
    (profile_ids ~__context ~self)

(* A profile of a catalogue: its id, name, instance count, and placements of
   one size *)
let profile ~id ~count ~size name starts : Geometry.profile =
  {
    profile_id= id
  ; name
  ; name_status= None
  ; instance_count= count
  ; remaining= Null
  ; placements= List.map (fun start -> {Geometry.start; size}) starts
  ; signature= Null
  }

(* The two reference cards' catalogues, as the helper read them: the
   Blackwell card in placement units of 3, the A30 in units of 1 *)
let blackwell =
  [
    profile ~id:47 ~count:4 ~size:3 "MIG 1g.24gb+gfx" [0; 3; 6; 9]
  ; profile ~id:21 ~count:1 ~size:3 "MIG 1g.24gb+me" [0; 3; 6; 9]
  ; profile ~id:35 ~count:2 ~size:6 "MIG 2g.48gb+gfx" [0; 6]
  ; profile ~id:32 ~count:1 ~size:12 "MIG 4g.96gb+gfx" [0]
  ]

let a30 =
  [
    profile ~id:14 ~count:4 ~size:1 "MIG 1g.6gb" [0; 1; 2; 3]
  ; profile ~id:21 ~count:1 ~size:1 "MIG 1g.6gb+me" [0; 1; 2; 3]
  ; profile ~id:5 ~count:2 ~size:2 "MIG 2g.12gb" [0; 2]
  ; profile ~id:6 ~count:1 ~size:2 "MIG 2g.12gb+me" [0; 2]
  ; profile ~id:0 ~count:1 ~size:4 "MIG 4g.24gb" [0]
  ]

(* The size of a profile's placements, which are all of one size *)
let size_of (p : Geometry.profile) =
  match p.placements with {size; _} :: _ -> size | [] -> 1

(* A row of a reference card's profile, with a uuid that names its start *)
let card_row (p : Geometry.profile) start : R.row =
  let ref, r =
    row ~profile:p.name ~size:(size_of p)
      ~profile_id:(Int64.of_int p.profile_id)
      start
  in
  (ref, {r with Db_actions.gPU_partition_uuid= Printf.sprintf "row-%d" start})

let find_profile catalogue name =
  List.find (fun (p : Geometry.profile) -> String.equal p.name name) catalogue

(* A partition of a reference card's profile *)
let card_instance ?(gi_id = 1) (p : Geometry.profile) start =
  instance ~gi_id ~profile_id:p.profile_id ~profile_name:p.name
    ~size:(size_of p) start

let string_of_unfit = function
  | R.Place_taken gi ->
      Printf.sprintf "place taken by %s" (R.string_of_instance gi)
  | R.Overlaps uuid ->
      "overlaps " ^ uuid
  | R.Profile_not_offered ->
      "profile not offered"
  | R.Placement_not_offered ->
      "placement not offered"
  | R.Over_instance_count count ->
      Printf.sprintf "over the instance count %d" count

(* The answer of [fit], as the rows to make again by (start, profile id), or
   the rows that cannot be, by start, and why *)
let fit_answer = function
  | Ok kept ->
      Ok (List.map (fun {R.start; profile_id; _} -> (start, profile_id)) kept)
  | Error unsatisfiable ->
      Error
        (List.map
           (fun ({R.start; _}, why) -> (start, string_of_unfit why))
           unsatisfiable
        )

let fit_testable =
  Alcotest.(result (list (pair int (option int))) (list (pair int string)))

let fits name ~rows ?catalogue ?(kept = []) read =
  Alcotest.test_case name `Quick @@ fun () ->
  Alcotest.check fit_testable "the rows to make again, by start and profile id"
    (Ok kept)
    (fit_answer (R.fit ~rows ~catalogue read))

let refuses name ~rows ?catalogue read ~unfit =
  Alcotest.test_case name `Quick @@ fun () ->
  Alcotest.check fit_testable "the rows that cannot be made again, and why"
    (Error unfit)
    (fit_answer (R.fit ~rows ~catalogue read))

(* The same rows and read answer the same, so a pass that finds the card as it
   should be finds it so again *)
let fit_twice_is_the_same () =
  let rows = [card_row (find_profile blackwell "MIG 1g.24gb+gfx") 0] in
  let read =
    divided [card_instance (find_profile blackwell "MIG 1g.24gb+gfx") 0]
  in
  let once () = fit_answer (R.fit ~rows ~catalogue:(Some blackwell) read) in
  Alcotest.check
    Alcotest.(pair fit_testable fit_testable)
    "two answers" (Ok [], Ok [])
    (once (), once ())

(* A card that is as the kept rows want it needs nothing, on both reference
   cards with the same code *)
let fixed_point name catalogue ~profile starts =
  let p = find_profile catalogue profile in
  fits name
    ~rows:(List.map (card_row p) starts)
    ~catalogue
    (divided (List.mapi (fun i start -> card_instance ~gi_id:i p start) starts))

let destroying ((self, r) : R.row) : R.row =
  (self, {r with Db_actions.gPU_partition_state= `destroying})

let restoring =
  [
    fits "a row that a GPU without partitions does not show is restored"
      ~rows:[row 0]
      (None_carved {mode= Disabled})
      ~kept:[(0, Some 47)]
  ; fits "a row that the read shows is not restored"
      ~rows:[row 0]
      (divided [instance 0])
  ; fits "a row that is missing is restored beside a row that is shown"
      ~rows:[row 0; row 2]
      (divided [instance 0])
      ~kept:[(2, Some 47)]
  ; fits "a partition that overlaps no row is recorded and the row restored"
      ~rows:[row 0]
      (divided [instance ~gi_id:2 4])
      ~kept:[(0, Some 47)]
  ; refuses "a row whose place a hand-made partition holds is not left out"
      ~rows:[row ~size:2 0]
      (divided [instance ~gi_id:2 ~profile_name:"other" 1])
      ~unfit:[(0, {|place taken by "other" at 1:1|})]
    (* Planted fault: refusing only the rows that do not fit, and making the
       others, is the rebuild in part that [fit] must not answer *)
  ; refuses "a row that fits beside one that does not is not made either"
      ~rows:[row ~size:2 0; row 4]
      (divided [instance ~gi_id:2 ~profile_name:"other" 1])
      ~unfit:[(0, {|place taken by "other" at 1:1|})]
  ; fits "a row that is being destroyed is not restored"
      ~rows:[destroying (row 0)]
      (None_carved {mode= Disabled})
  ; fits "a row that stores no profile id is restored without one"
      ~rows:[row ~profile_id:(-1L) 0]
      (None_carved {mode= Disabled})
      ~kept:[(0, None)]
  ; fits "a row keeps its stored profile id and placement start"
      ~rows:[row ~profile_id:19L 4]
      (None_carved {mode= Disabled})
      ~kept:[(4, Some 19)]
  ; fits "the rows of a GPU that cannot be read are not restored"
      ~rows:[row 0]
      (Unreadable {mode= Some Enabled; reason= Xapi Card_busy})
  ; plans "a partition made again at a row's place is matched to the row"
      ~rows:[row 0]
      (divided [instance ~gi_id:7 0])
      ~shown:[("MIG 1g.24gb", 0)]
      ~renumbered:[(("MIG 1g.24gb", 0), 7L)]
  ]

let bw = find_profile blackwell

let a = find_profile a30

let mig_off = None_carved {mode= Disabled}

let fitting =
  [
    fixed_point "a Blackwell card with its kept rows shown needs nothing"
      blackwell ~profile:"MIG 1g.24gb+gfx" [0; 3; 6; 9]
  ; fixed_point "an A30 card with its kept rows shown needs nothing" a30
      ~profile:"MIG 1g.6gb" [0; 1; 2; 3]
  ; Alcotest.test_case "the same rows and read fit the same, twice" `Quick
      fit_twice_is_the_same
  ; fits "a Blackwell card after a reboot makes its four kept rows again"
      ~rows:(List.map (card_row (bw "MIG 1g.24gb+gfx")) [0; 3; 6; 9])
      ~catalogue:blackwell mig_off
      ~kept:[(0, Some 47); (3, Some 47); (6, Some 47); (9, Some 47)]
    (* Planted fault: checking placements by first fit, not by the stored
       starts, would refuse this layout, as a 1g at 0 and at 2 leave no place
       for the 2g *)
  ; fits "an A30 after a reboot makes a 2g at 0 and two 1g at 2 and 3 again"
      ~rows:
        [
          card_row (a "MIG 2g.12gb") 0
        ; card_row (a "MIG 1g.6gb") 2
        ; card_row (a "MIG 1g.6gb") 3
        ]
      ~catalogue:a30 mig_off
      ~kept:[(0, Some 5); (2, Some 14); (3, Some 14)]
    (* Planted fault: dropping the instance count check lets both rows
       through, and the helper's create then refuses after the mode step *)
  ; refuses "two Blackwell rows of a profile that the card holds once"
      ~rows:[card_row (bw "MIG 1g.24gb+me") 0; card_row (bw "MIG 1g.24gb+me") 3]
      ~catalogue:blackwell mig_off
      ~unfit:[(3, "over the instance count 1")]
  ; refuses "two A30 rows of a profile that the card holds once"
      ~rows:[card_row (a "MIG 1g.6gb+me") 0; card_row (a "MIG 1g.6gb+me") 1]
      ~catalogue:a30 mig_off
      ~unfit:[(1, "over the instance count 1")]
  ; refuses "a kept row counts with the card's partitions of its profile"
      ~rows:[card_row (bw "MIG 1g.24gb+me") 3]
      ~catalogue:blackwell
      (divided [card_instance ~gi_id:4 (bw "MIG 1g.24gb+me") 0])
      ~unfit:[(3, "over the instance count 1")]
  ; refuses "an A30 row at a start its profile does not offer"
      ~rows:[card_row (a "MIG 2g.12gb") 1]
      ~catalogue:a30 mig_off
      ~unfit:[(1, "placement not offered")]
  ; refuses "a Blackwell row at a start its profile does not offer"
      ~rows:[card_row (bw "MIG 1g.24gb+gfx") 1]
      ~catalogue:blackwell mig_off
      ~unfit:[(1, "placement not offered")]
    (* Planted fault: looking the profile up by its name too refuses the row
       of a profile that the driver has renamed *)
  ; fits "a row whose profile the driver now names otherwise is made by its id"
      ~rows:[row ~profile:"MIG 1g.24gb" ~size:3 ~profile_id:47L 0]
      ~catalogue:blackwell mig_off
      ~kept:[(0, Some 47)]
  ; refuses "a row whose profile id the catalogue does not hold"
      ~rows:[row ~profile:"MIG 1g.24gb+gfx" ~size:3 ~profile_id:99L 0]
      ~catalogue:blackwell mig_off
      ~unfit:[(0, "profile not offered")]
  ; refuses "two kept rows that overlap"
      ~rows:
        [card_row (bw "MIG 2g.48gb+gfx") 0; card_row (bw "MIG 1g.24gb+gfx") 3]
      ~catalogue:blackwell mig_off
      ~unfit:[(3, "overlaps row-0")]
  ; refuses "every row that does not fit is named, each with its first reason"
      ~rows:
        [
          card_row (a "MIG 1g.6gb") 0
        ; card_row (a "MIG 2g.12gb") 1
        ; card_row (a "MIG 1g.6gb+me") 3
        ]
      ~catalogue:a30
      (divided [instance ~gi_id:2 ~profile_id:14 ~profile_name:"MIG 1g.6gb" 3])
      ~unfit:
        [
          (1, "placement not offered")
        ; (3, {|place taken by "MIG 1g.6gb" at 3:1|})
        ]
    (* Planted fault: judging a row against every row before it, fitting or
       not, blames the 1g at 2 for the 2g that cannot start at 1 *)
  ; refuses "a row that cannot be made is not the reason another cannot"
      ~rows:[card_row (a "MIG 2g.12gb") 1; card_row (a "MIG 1g.6gb") 2]
      ~catalogue:a30 mig_off
      ~unfit:[(1, "placement not offered")]
    (* Planted fault: keeping the database's order names the rows in another
       order from one read to the next *)
  ; fits "the rows to make are by placement start, whatever the rows' order"
      ~rows:[card_row (a "MIG 1g.6gb") 3; card_row (a "MIG 1g.6gb") 0]
      ~catalogue:a30 mig_off
      ~kept:[(0, Some 14); (3, Some 14)]
    (* Planted fault: comparing a flagged name refuses every row of the
       profile *)
  ; fits "a profile whose name the helper flags is matched by its id"
      ~rows:[card_row (bw "MIG 1g.24gb+gfx") 0]
      ~catalogue:
        [
          {
            (bw "MIG 1g.24gb+gfx") with
            Geometry.name= "?"
          ; name_status= Some (Known Invalid)
          }
        ]
      mig_off
      ~kept:[(0, Some 47)]
  ; fits "a row that stores no profile id is not judged by the catalogue"
      ~rows:[row ~profile:"MIG 1g.24gb+gfx" ~size:3 ~profile_id:(-1L) 1]
      ~catalogue:blackwell mig_off
      ~kept:[(1, None)]
  ; fits "a profile that lists no placement and no count does not judge them"
      ~rows:
        [card_row (bw "MIG 1g.24gb+gfx") 1; card_row (bw "MIG 1g.24gb+gfx") 4]
      ~catalogue:
        [
          {
            (bw "MIG 1g.24gb+gfx") with
            Geometry.placements= []
          ; instance_count= 0
          }
        ]
      mig_off
      ~kept:[(1, Some 47); (4, Some 47)]
    (* Planted fault: judging rows against an empty catalogue makes each of
       them a profile not offered, so a card with MIG off is never rebuilt
       after a reboot *)
  ; fits "an empty catalogue with MIG off judges no row"
      ~rows:
        [card_row (bw "MIG 1g.24gb+gfx") 0; card_row (bw "MIG 1g.24gb+gfx") 3]
      ~catalogue:[] mig_off
      ~kept:[(0, Some 47); (3, Some 47)]
  ; fits "an empty catalogue with MIG on judges no row"
      ~rows:[card_row (a "MIG 1g.6gb") 1]
      ~catalogue:[]
      (divided [card_instance (a "MIG 1g.6gb") 0])
      ~kept:[(1, Some 14)]
  ; refuses "an empty catalogue still lets the places judge the rows"
      ~rows:[card_row (a "MIG 1g.6gb") 0]
      ~catalogue:[]
      (divided [instance ~gi_id:2 ~profile_id:99 ~profile_name:"other" 0])
      ~unfit:[(0, {|place taken by "other" at 0:1|})]
  ; fits "without a catalogue only the places judge the rows"
      ~rows:[card_row (a "MIG 1g.6gb+me") 0; card_row (a "MIG 1g.6gb+me") 1]
      mig_off
      ~kept:[(0, Some 21); (1, Some 21)]
  ]

(* The vGPU types' profile ids: a type row in the database, as the type scan
   stores one, with the [type_id] that a read names it by *)
let type_profile ?(type_id = 1561) gi_profile_id : Geometry.type_profile =
  {type_id; gi_profile_id; max_instance_per_gi= None}

let make_type ~__context ?(type_id = "1561") partition_profile_id =
  Test_common.make_vgpu_type ~__context
    ~internal_config:[("type_id", type_id)]
    ~partition_profile_id ()

let stored_type_profile_id ~__context self =
  Db.VGPU_type.get_partition_profile_id ~__context ~self

let planned_ids ~__context read =
  let rows =
    Db.VGPU_type.get_internal_records_where ~__context
      ~expr:Xapi_database.Db_filter_types.True
  in
  R.plan_type_profile_ids ~rows read
  |> List.map (fun ((self, _), id) -> (self, id))

let a_type_gets_the_reads_profile_id_when_none_is_stored () =
  let __context = Test_common.make_test_database () in
  let self = make_type ~__context (-1L) in
  R.apply_type_profiles ~__context [type_profile (Value 47)] ;
  Alcotest.check Alcotest.int64 "the type's profile id after the read" 47L
    (stored_type_profile_id ~__context self)

let a_type_whose_stored_profile_id_equals_the_reads_is_not_written () =
  let __context = Test_common.make_test_database () in
  let self = make_type ~__context 47L in
  Alcotest.check
    Alcotest.(list (pair (Alcotest_comparators.ref ()) int64))
    "the types the plan writes" []
    (planned_ids ~__context [type_profile (Value 47)]) ;
  Alcotest.check Alcotest.int64 "the type's profile id after the read" 47L
    (stored_type_profile_id ~__context self)

let a_stored_profile_id_that_the_read_contradicts_is_overwritten () =
  let __context = Test_common.make_test_database () in
  let self = make_type ~__context 12L in
  R.apply_type_profiles ~__context [type_profile (Value 47)] ;
  Alcotest.check Alcotest.int64 "the type's profile id after the read" 47L
    (stored_type_profile_id ~__context self)

let a_time_sliced_type_keeps_no_profile_id_and_is_not_written () =
  let __context = Test_common.make_test_database () in
  let self = make_type ~__context (-1L) in
  Alcotest.check
    Alcotest.(list (pair (Alcotest_comparators.ref ()) int64))
    "the types the plan writes" []
    (planned_ids ~__context [type_profile Null]) ;
  R.apply_type_profiles ~__context [type_profile Null] ;
  Alcotest.check Alcotest.int64 "the type's profile id after the read" (-1L)
    (stored_type_profile_id ~__context self)

let a_read_that_gives_no_profile_id_never_erases_one_in_a_type () =
  let __context = Test_common.make_test_database () in
  let self = make_type ~__context 12L in
  R.apply_type_profiles ~__context [type_profile Null] ;
  Alcotest.check Alcotest.int64 "the type's profile id after the read" 12L
    (stored_type_profile_id ~__context self)

let a_negative_profile_id_never_overwrites_one_in_a_type () =
  let __context = Test_common.make_test_database () in
  let self = make_type ~__context 12L in
  Alcotest.check
    Alcotest.(list (pair (Alcotest_comparators.ref ()) int64))
    "the types the plan writes" []
    (planned_ids ~__context [type_profile (Value (-5))]) ;
  R.apply_type_profiles ~__context [type_profile (Value (-5))] ;
  Alcotest.check Alcotest.int64 "the type's profile id after the read" 12L
    (stored_type_profile_id ~__context self)

let a_negative_profile_id_is_not_written_to_a_type_without_one () =
  let __context = Test_common.make_test_database () in
  let self = make_type ~__context (-1L) in
  R.apply_type_profiles ~__context [type_profile (Value (-5))] ;
  Alcotest.check Alcotest.int64 "the type's profile id after the read" (-1L)
    (stored_type_profile_id ~__context self)

let a_type_that_the_read_does_not_mention_is_left_alone () =
  let __context = Test_common.make_test_database () in
  let other = make_type ~__context ~type_id:"1518" 12L in
  let named = make_type ~__context (-1L) in
  R.apply_type_profiles ~__context [type_profile (Value 47)] ;
  Alcotest.check
    Alcotest.(pair int64 int64)
    "the profile ids of the type not mentioned, and of the one named" (12L, 47L)
    ( stored_type_profile_id ~__context other
    , stored_type_profile_id ~__context named
    )

(* A read that names type_id 0 does not reach a type without a type_id.
   Planted fault: the type's missing type_id defaulting to 0 *)
let a_type_without_a_type_id_is_left_alone () =
  let __context = Test_common.make_test_database () in
  let self = Test_common.make_vgpu_type ~__context () in
  R.apply_type_profiles ~__context [type_profile ~type_id:0 (Value 47)] ;
  Alcotest.check Alcotest.int64 "the type's profile id after the read" (-1L)
    (stored_type_profile_id ~__context self)

(* The profile names that a read of a renamed profile leaves on the rows,
   and how many rows the GPU holds *)
let a_row_of_a_renamed_profile_takes_the_new_name () =
  let __context, self = gpu_with_profile_id 47L in
  let renamed_two_g =
    instance ~gi_id:7 ~profile_id:47 ~profile_name:"MIG 2g.48gb+gfx" ~size:2 0
  in
  R.apply_manual ~new_rows:`Record ~__context ~self (divided [renamed_two_g]) ;
  Alcotest.(check (list (pair string string)))
    "the GPU's rows, by profile name and state"
    [("MIG 2g.48gb+gfx", "present")]
    (Db.PGPU.get_partitions ~__context ~self
    |> List.map (fun self ->
        ( Db.GPU_partition.get_profile ~__context ~self
        , match Db.GPU_partition.get_state ~__context ~self with
          | `present ->
              "present"
          | `pending ->
              "pending"
          | `destroying ->
              "destroying"
        )
    )
    )

(* The row of a renamed profile and its partition, as [plan_manual] sees
   them: shown, renamed and nothing to create *)
let renames name ~rows ?(shown = []) ?(renamed = []) ?(withheld = []) read =
  Alcotest.test_case name `Quick @@ fun () ->
  let plan = R.plan_manual ~rows read in
  let keys = Alcotest.(list (pair string int)) in
  Alcotest.(check (triple keys keys (list (pair (pair string int) string))))
    "rows shown, partitions withheld, and rows renamed with their new names"
    (shown, withheld, renamed)
    ( List.map row_key plan.shown
    , List.map key plan.withheld
    , List.map (fun (row, name) -> (row_key row, name)) plan.renamed
    )

let renaming =
  [
    (* Planted fault: matching by name alone leaves the row unseen and its
       partition withheld, and the card is refused at its next read *)
    renames
      "a partition of a renamed profile is the row's, which takes the name"
      ~rows:[row ~profile:"MIG 1g.24gb" ~size:3 ~profile_id:47L 0]
      (divided
         [instance ~profile_id:47 ~profile_name:"MIG 1g.24gb+gfx" ~size:3 0]
      )
      ~shown:[("MIG 1g.24gb", 0)]
      ~renamed:[(("MIG 1g.24gb", 0), "MIG 1g.24gb+gfx")]
  ; renames "a row with no profile id is matched by its name alone"
      ~rows:[row ~profile:"MIG 1g.24gb" ~size:3 ~profile_id:(-1L) 0]
      (divided
         [instance ~profile_id:47 ~profile_name:"MIG 1g.24gb+gfx" ~size:3 0]
      )
      ~withheld:[("MIG 1g.24gb+gfx", 0)]
  ; renames "a partition with no profile id is matched by its name alone"
      ~rows:[row ~profile:"MIG 1g.24gb" ~size:3 ~profile_id:47L 0]
      (divided
         [instance ~profile_id:(-1) ~profile_name:"MIG 1g.24gb+gfx" ~size:3 0]
      )
      ~withheld:[("MIG 1g.24gb+gfx", 0)]
  ; renames "another profile at the row's place is not the row's partition"
      ~rows:[row ~profile:"MIG 1g.24gb" ~size:3 ~profile_id:14L 0]
      (divided
         [instance ~profile_id:47 ~profile_name:"MIG 1g.24gb+gfx" ~size:3 0]
      )
      ~withheld:[("MIG 1g.24gb+gfx", 0)]
  ; renames "a row whose name the read gives needs no new name"
      ~rows:[row ~profile:"MIG 1g.24gb+gfx" ~size:3 ~profile_id:47L 0]
      (divided
         [instance ~profile_id:47 ~profile_name:"MIG 1g.24gb+gfx" ~size:3 0]
      )
      ~shown:[("MIG 1g.24gb+gfx", 0)]
    (* the row made again under the new name is the card as it should be *)
  ; fits "a row made again under its profile's new name needs nothing"
      ~rows:[row ~profile:"MIG 1g.24gb" ~size:3 ~profile_id:47L 0]
      ~catalogue:blackwell
      (divided
         [instance ~profile_id:47 ~profile_name:"MIG 1g.24gb+gfx" ~size:3 0]
      )
  ]

let applying =
  Alcotest.
    [
      test_case "a row of a renamed profile takes the new name" `Quick
        a_row_of_a_renamed_profile_takes_the_new_name
    ; test_case "the rows name each GPU instance" `Quick
        the_rows_name_each_gpu_instance
    ; test_case "reading the same division again keeps the rows" `Quick
        reading_the_same_division_again_keeps_the_rows
    ; test_case "a partition made again gives its row the new vendor id" `Quick
        a_partition_made_again_gives_its_row_the_new_vendor_id
    ; test_case "an unreadable GPU keeps its rows" `Quick
        an_unreadable_gpu_keeps_its_rows
    ; test_case "a row that a good read no longer shows is kept" `Quick
        a_row_that_a_good_read_no_longer_shows_is_kept
    ; test_case "another GPU's identical division gets its own rows" `Quick
        another_gpus_identical_division_gets_its_own_rows
    ; test_case "a new row is present" `Quick new_row_is_present
    ; test_case "a shown row stays present" `Quick shown_row_stays_present
    ; test_case "an unseen row becomes pending" `Quick
        unseen_row_becomes_pending
    ; test_case "a pending row shown again becomes present" `Quick
        pending_row_shown_again_becomes_present
    ; test_case "a renumbered row is present" `Quick renumbered_row_is_present
    ; test_case "an unreadable card keeps the states" `Quick
        unreadable_card_keeps_states
    ; test_case "a destroying row keeps its state" `Quick
        a_destroying_row_keeps_its_state
    ; test_case "a destroying row that is not shown keeps its state" `Quick
        a_destroying_row_that_is_not_shown_keeps_its_state
    ; test_case "a GPU that cannot be divided makes its rows pending" `Quick
        a_gpu_that_cannot_be_divided_makes_its_rows_pending
    ; test_case "a new row gets the read's profile id" `Quick
        a_new_row_gets_the_reads_profile_id
    ; test_case "a row without a profile id gets it from a good read" `Quick
        a_row_without_a_profile_id_gets_it_from_a_good_read
    ; test_case "a row whose profile id differs from the read takes the read's"
        `Quick a_row_whose_profile_id_differs_from_the_read_takes_the_reads
    ; test_case "a row whose profile id equals the read's keeps it" `Quick
        a_row_whose_profile_id_equals_the_reads_keeps_it
    ; test_case "a negative profile id in a read is never written" `Quick
        a_negative_profile_id_in_a_read_is_never_written
    ; test_case "a new row from a negative profile id has none" `Quick
        a_new_row_from_a_negative_profile_id_has_none
    ; test_case "a quiet pass writes nothing" `Quick quiet_pass_writes_nothing
    ; test_case "a type gets the read's profile id when none is stored" `Quick
        a_type_gets_the_reads_profile_id_when_none_is_stored
    ; test_case "a type whose profile id equals the read's is not written"
        `Quick a_type_whose_stored_profile_id_equals_the_reads_is_not_written
    ; test_case "a profile id that the read contradicts is overwritten" `Quick
        a_stored_profile_id_that_the_read_contradicts_is_overwritten
    ; test_case "a time-sliced type keeps no profile id and is not written"
        `Quick a_time_sliced_type_keeps_no_profile_id_and_is_not_written
    ; test_case "a read that gives no profile id never erases one in a type"
        `Quick a_read_that_gives_no_profile_id_never_erases_one_in_a_type
    ; test_case "a negative profile id never overwrites one in a type" `Quick
        a_negative_profile_id_never_overwrites_one_in_a_type
    ; test_case "a negative profile id is not written to a type without one"
        `Quick a_negative_profile_id_is_not_written_to_a_type_without_one
    ; test_case "a type that the read does not mention is left alone" `Quick
        a_type_that_the_read_does_not_mention_is_left_alone
    ; test_case "a type without a type id is left alone" `Quick
        a_type_without_a_type_id_is_left_alone
    ]

let test = planning @ restoring @ fitting @ renaming @ applying
