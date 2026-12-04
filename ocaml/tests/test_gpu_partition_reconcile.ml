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

let instance ?(gi_id = 1) ?(profile_name = "MIG 1g.24gb") ?(size = 1) start :
    Geometry.gpu_instance =
  {
    gi_id
  ; profile_id= 47
  ; profile_name
  ; name_status= None
  ; placement= {start; size}
  ; compute_instances= []
  }

(* A row of the GPU, as the planner reads it, with [instance]'s vendor id *)
let row ?(profile = "MIG 1g.24gb") ?(size = 1) start : R.row =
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
    }
  )

let divided gpu_instances = Partitions {mode= Enabled; gpu_instances}

(* Partitions and rows are compared by profile and placement start *)
let key (gi : Geometry.gpu_instance) = (gi.profile_name, gi.placement.start)

let row_key ((_, r) : R.row) =
  (r.gPU_partition_profile, Int64.to_int r.gPU_partition_placement_start)

let plans name ~rows ?(create = []) ?(withheld = []) ?(unseen = [])
    ?(renumbered = []) read =
  Alcotest.test_case name `Quick @@ fun () ->
  let plan = R.plan_manual ~rows read in
  let keys = Alcotest.(list (pair string int)) in
  Alcotest.(check (triple keys keys keys))
    "partitions to create, withheld, and rows unseen" (create, withheld, unseen)
    ( List.map key plan.create
    , List.map key plan.withheld
    , List.map row_key plan.unseen
    ) ;
  Alcotest.(check (list (pair (pair string int) int64)))
    "rows renumbered, with their new vendor ids" renumbered
    (List.map (fun (row, id) -> (row_key row, id)) plan.renumbered)

let planning =
  [
    plans "a divided GPU without rows gets a row per GPU instance" ~rows:[]
      (divided [instance 0; instance ~gi_id:2 1])
      ~create:[("MIG 1g.24gb", 0); ("MIG 1g.24gb", 1)]
  ; plans "an unchanged division creates nothing"
      ~rows:[row 0]
      (divided [instance 0])
  ; plans "only a GPU instance without a row gets one"
      ~rows:[row 0]
      (divided [instance 0; instance ~gi_id:2 1])
      ~create:[("MIG 1g.24gb", 1)]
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
      ~rows:[row ~profile:"MIG 2g.48gb" ~size:2 0]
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
      ~renumbered:[(("MIG 1g.24gb", 1), 7L)]
  ; plans "a partition listed twice is matched by its first listing"
      ~rows:[row 0]
      (divided [instance 0; instance ~gi_id:2 0])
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
  R.apply_manual ~__context ~self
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
  R.apply_manual ~__context ~self read ;
  let before = uuids ~__context ~self in
  R.apply_manual ~__context ~self read ;
  Alcotest.(check (list string))
    "the rows' uuids" before (uuids ~__context ~self)

let a_partition_made_again_gives_its_row_the_new_vendor_id () =
  let __context = Test_common.make_test_database () in
  let self = Test_common.make_pgpu ~__context () in
  R.apply_manual ~__context ~self (divided [instance ~gi_id:3 0]) ;
  let before = uuids ~__context ~self in
  R.apply_manual ~__context ~self (divided [instance ~gi_id:8 0]) ;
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
  R.apply_manual ~__context ~self read ;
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
  R.apply_manual ~__context ~self:first read ;
  R.apply_manual ~__context ~self read ;
  Alcotest.check rows_testable "the second GPU's rows"
    [(("MIG 1g.24gb", 1L), (0L, 1L))]
    (rows ~__context ~self)

let applying =
  Alcotest.
    [
      test_case "the rows name each GPU instance" `Quick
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
    ]

(* The rows and the names of the messages after [read] of a GPU on the
   test's host, holding [rows] rows first, as [recording] says *)
let recorded ?(rows = 0) recording read =
  let __context = Test_common.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let self = Test_common.make_pgpu ~__context ~host () in
  for i = 1 to rows do
    let (_ : API.ref_GPU_partition) =
      Test_common.make_gpu_partition ~__context ~pGPU:self
        ~profile:"MIG 2g.48gb"
        ~placement_start:(Int64.of_int (10 * i))
        ~placement_size:2L ()
    in
    ()
  done ;
  let sent = ref [] in
  let send ~msg:(name, _) ~cls:_ ~obj_uuid:_ ~body:_ = sent := name :: !sent in
  R.apply_manual ~send ~recording ~__context ~self read ;
  (List.length (Db.PGPU.get_partitions ~__context ~self), List.rev !sent)

let records name ?rows recording read expected =
  Alcotest.test_case name `Quick @@ fun () ->
  Alcotest.(check (pair int (list string)))
    "rows after the read; messages" expected
    (recorded ?rows recording read)

let messaging =
  let read = divided [instance 0; instance ~gi_id:2 1] in
  [
    records "a first recording says xapi now keeps them" R.Record read
      (2, ["GPU_PARTITIONS_ADOPTED"])
  ; records "a GPU that had rows records quietly" ~rows:1 R.Record read (3, [])
  ; records "a read that adopts leaves the message to adoption" R.Record_quietly
      read (2, [])
  ; records "withheld partitions are named, and no row is made" R.Withhold read
      (0, ["GPU_PARTITIONS_WITHHELD"])
  ; records "nothing to withhold sends nothing" R.Withhold
      (None_carved {mode= Enabled})
      (0, [])
  ; records "a withholding read keeps the rows it has" ~rows:1 R.Withhold read
      (1, ["GPU_PARTITIONS_WITHHELD"])
  ]

let test = planning @ applying @ messaging
