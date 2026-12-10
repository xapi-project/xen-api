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

(* The GPU_partition class is declared but nothing populates it yet. What can
   be checked without a driver is the shape of the declaration: that the three
   set-valued ends of its relations are maintained by the database from the
   reference on the other end, so that no code ever writes them; and what a
   VGPU's reference to a partition means once the partition, its card or its
   host has changed under it. *)

let refs () = Alcotest.list (Alcotest_comparators.ref ())

let test_partitions_of_pgpu () =
  let __context = Test_common.make_test_database () in
  let pGPU = Test_common.make_pgpu ~__context () in
  let partition = Test_common.make_gpu_partition ~__context ~pGPU () in
  Alcotest.check (refs ()) "PGPU.partitions follows GPU_partition.PGPU"
    [partition]
    (Db.PGPU.get_partitions ~__context ~self:pGPU) ;
  Db.GPU_partition.set_PGPU ~__context ~self:partition ~value:Ref.null ;
  Alcotest.check (refs ())
    "PGPU.partitions empties when the reference is cleared" []
    (Db.PGPU.get_partitions ~__context ~self:pGPU)

let test_resident_vgpus () =
  let __context = Test_common.make_test_database () in
  let partition = Test_common.make_gpu_partition ~__context () in
  let vgpu = Test_common.make_vgpu ~__context () in
  Alcotest.check (refs ()) "a fresh partition has no resident VGPUs" []
    (Db.GPU_partition.get_resident_VGPUs ~__context ~self:partition) ;
  Db.VGPU.set_resident_on_partition ~__context ~self:vgpu ~value:partition ;
  Alcotest.check (refs ())
    "GPU_partition.resident_VGPUs follows VGPU.resident_on_partition" [vgpu]
    (Db.GPU_partition.get_resident_VGPUs ~__context ~self:partition)

let test_scheduled_vgpus () =
  let __context = Test_common.make_test_database () in
  let partition = Test_common.make_gpu_partition ~__context () in
  let vgpu = Test_common.make_vgpu ~__context () in
  Db.VGPU.set_scheduled_to_be_resident_on_partition ~__context ~self:vgpu
    ~value:partition ;
  Alcotest.check (refs ())
    "GPU_partition.scheduled_VGPUs follows \
     VGPU.scheduled_to_be_resident_on_partition"
    [vgpu]
    (Db.GPU_partition.get_scheduled_VGPUs ~__context ~self:partition) ;
  Alcotest.check (refs ()) "a reservation is not also an occupancy" []
    (Db.GPU_partition.get_resident_VGPUs ~__context ~self:partition)

(* -- resolve_ref: what a partition reference means now -------------------- *)

(* Runs [f] with xapi taking the GPU lock on this host or not, as [engaged]
   says, and puts the setting back *)
let with_lock_engaged engaged f =
  let set value =
    match Xapi_pgpu.set_gpu_lock_engaged ~timeout:Mtime.Span.zero value with
    | Ok previous ->
        previous
    | Error message ->
        Alcotest.fail message
  in
  let previous = set engaged in
  Fun.protect ~finally:(fun () -> ignore (set previous)) f

(* [destroy] refuses a card on a host where xapi does not take the GPU lock:
   the tests of what it does after that run with the lock taken, and the tests
   of that refusal call [Xapi_gpu_partition.destroy] itself *)
module P = struct
  include Xapi_gpu_partition

  let destroy ~__context ~self ~read ~write ~hold ~card_occupied ~mark =
    with_lock_engaged true (fun () ->
        Xapi_gpu_partition.destroy ~__context ~self ~read ~write ~hold
          ~card_occupied ~mark
    )
end

module Lifecycle = Gpu.Gpu_partition_lifecycle
module Order = Gpu.Gpu_partition_order

let resolution () =
  Alcotest.testable (Fmt.of_to_string P.string_of_resolution) ( = )

let both = [P.Resident; P.Scheduled]

(* A host with a card divided into one partition. *)
type card = {
    host: API.ref_host
  ; pgpu: API.ref_PGPU
  ; partition: API.ref_GPU_partition
}

let make_card ~__context ?(host = Test_common.make_host ~__context ()) () =
  (* a pool whose hosts are all at the master's version *)
  Db.Host.set_software_version ~__context ~self:host
    ~value:
      (Db.Host.get_software_version ~__context ~self:!Xapi_globs.localhost_ref) ;
  let pgpu = Test_common.make_pgpu ~__context ~host () in
  let partition = Test_common.make_gpu_partition ~__context ~pGPU:pgpu () in
  {host; pgpu; partition}

(* A VGPU bound to [card]'s partition through [binding] alone. *)
let make_bound ~__context card binding =
  let partition = card.partition in
  match binding with
  | P.Resident ->
      Test_common.make_vgpu ~__context ~resident_on:card.pgpu
        ~resident_on_partition:partition ()
  | P.Scheduled ->
      Test_common.make_vgpu ~__context ~scheduled_to_be_resident_on:card.pgpu
        ~scheduled_to_be_resident_on_partition:partition ()

let check_resolves ~__context msg expected ~self binding ~on_host =
  Alcotest.check (resolution ())
    (Printf.sprintf "%s (%s)" msg (P.string_of_binding binding))
    expected
    (P.resolve_ref ~__context ~self binding ~on_host)

let test_live () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  List.iter
    (fun binding ->
      let self = make_bound ~__context card binding in
      check_resolves ~__context "exists, on this host: the reference holds"
        (P.Live card.partition) ~self binding ~on_host:card.host
    )
    both

let test_unbound () =
  let __context = Test_common.make_test_database () in
  let host = Test_common.make_host ~__context () in
  let self = Test_common.make_vgpu ~__context () in
  List.iter
    (fun binding ->
      check_resolves ~__context "a null reference is no binding, not Destroyed"
        P.Unbound ~self binding ~on_host:host
    )
    both

(* The premise of the whole guard: destroying a partition does not clear the
   references to it. If the first check fails, the database has started
   clearing them and the premise has moved, not the code. *)
let test_destroyed_partition () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let resident = make_bound ~__context card P.Resident in
  let scheduled = make_bound ~__context card P.Scheduled in
  Db.GPU_partition.destroy ~__context ~self:card.partition ;
  Alcotest.check (refs ())
    "the resident reference is still non-null after its partition is destroyed"
    [card.partition]
    [Db.VGPU.get_resident_on_partition ~__context ~self:resident] ;
  Alcotest.check (refs ())
    "the scheduled reference is still non-null after its partition is destroyed"
    [card.partition]
    [
      Db.VGPU.get_scheduled_to_be_resident_on_partition ~__context
        ~self:scheduled
    ] ;
  check_resolves ~__context "a reference to a destroyed partition" P.Destroyed
    ~self:resident P.Resident ~on_host:card.host ;
  check_resolves ~__context "a reference to a destroyed partition" P.Destroyed
    ~self:scheduled P.Scheduled ~on_host:card.host

let test_destroyed_card () =
  let __context = Test_common.make_test_database () in
  List.iter
    (fun binding ->
      let card = make_card ~__context () in
      let self = make_bound ~__context card binding in
      Db.PGPU.destroy ~__context ~self:card.pgpu ;
      check_resolves ~__context "a partition whose card is gone is gone with it"
        P.Destroyed ~self binding ~on_host:card.host
    )
    both

(* The case that looks right: the partition is a valid row, just not on the
   host the VM is on. *)
let test_wrong_host () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let elsewhere = Test_common.make_host ~__context () in
  List.iter
    (fun binding ->
      let self = make_bound ~__context card binding in
      Alcotest.(check bool)
        "the partition is a valid row" true
        (Db.is_valid_ref __context card.partition) ;
      check_resolves ~__context "a valid partition on another host" P.Wrong_host
        ~self binding ~on_host:elsewhere
    )
    both

(* -- clearing destroyed references -------------------------------------- *)

let test_clear_is_scheduled () =
  Alcotest.(check bool)
    "the garbage collector clears destroyed references" true
    (List.mem_assoc "VGPU partition refs" Db_gc_util.gc_subtask_list)

let test_clear_keeps_the_vgpu () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let vm = Test_common.make_vm ~__context () in
  let self =
    Test_common.make_vgpu ~__context ~vM:vm ~resident_on:card.pgpu
      ~resident_on_partition:card.partition
      ~scheduled_to_be_resident_on_partition:card.partition ()
  in
  Db.GPU_partition.destroy ~__context ~self:card.partition ;
  Db_gc_util.gc_VGPU_partition_refs ~__context ;
  Alcotest.(check bool)
    "the VGPU still exists" true
    (Db.is_valid_ref __context self) ;
  Alcotest.check (refs ()) "the VGPU still belongs to its VM" [vm]
    [Db.VGPU.get_VM ~__context ~self] ;
  Alcotest.check (refs ()) "the VM still has the VGPU" [self]
    (Db.VM.get_VGPUs ~__context ~self:vm) ;
  List.iter
    (fun binding ->
      check_resolves ~__context "a cleared reference is null" P.Unbound ~self
        binding ~on_host:card.host
    )
    both

let test_clear_leaves_the_rest_alone () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let elsewhere = Test_common.make_host ~__context () in
  let live = make_bound ~__context card P.Resident in
  let unbound = Test_common.make_vgpu ~__context () in
  Db_gc_util.gc_VGPU_partition_refs ~__context ;
  check_resolves ~__context "a live reference is kept" (P.Live card.partition)
    ~self:live P.Resident ~on_host:card.host ;
  check_resolves ~__context
    "a reference on another host survives, so resume can say why" P.Wrong_host
    ~self:live P.Resident ~on_host:elsewhere ;
  check_resolves ~__context "an unbound VGPU stays unbound" P.Unbound
    ~self:unbound P.Resident ~on_host:card.host

(* One re-division strands every reference on the card, so clearing runs
   over many at once. It must clear exactly the destroyed ones and lose no
   VGPU. *)
let test_clear_at_fleet_scale () =
  let __context = Test_common.make_test_database () in
  let hosts = List.init 4 (fun _ -> Test_common.make_host ~__context ()) in
  let cards =
    List.concat_map
      (fun host ->
        List.init 4 (fun _ -> Test_common.make_pgpu ~__context ~host ())
      )
      hosts
  in
  let partitions =
    List.concat_map
      (fun pgpu ->
        List.init 7 (fun _ ->
            (pgpu, Test_common.make_gpu_partition ~__context ~pGPU:pgpu ())
        )
      )
      cards
    |> Array.of_list
  in
  let n = 1000 in
  let vgpus =
    List.init n (fun i ->
        let pgpu, partition = partitions.(i mod Array.length partitions) in
        let host = Db.PGPU.get_host ~__context ~self:pgpu in
        let self =
          if i mod 3 = 0 then
            Test_common.make_vgpu ~__context ~scheduled_to_be_resident_on:pgpu
              ~scheduled_to_be_resident_on_partition:partition ()
          else
            Test_common.make_vgpu ~__context ~resident_on:pgpu
              ~resident_on_partition:partition ()
        in
        ( self
        , host
        , partition
        , if i mod 3 = 0 then
            P.Scheduled
          else
            P.Resident
        )
    )
  in
  (* Re-divide every card on the first two hosts, and lose one card of the
     third outright. *)
  let doomed_hosts = [List.nth hosts 0; List.nth hosts 1] in
  let lost_card = List.nth cards 8 in
  let doomed =
    Array.to_list partitions
    |> List.filter (fun (pgpu, _) ->
        List.mem (Db.PGPU.get_host ~__context ~self:pgpu) doomed_hosts
    )
    |> List.map snd
  in
  List.iter (fun self -> Db.GPU_partition.destroy ~__context ~self) doomed ;
  Db.PGPU.destroy ~__context ~self:lost_card ;
  let lost =
    Array.to_list partitions
    |> List.filter (fun (pgpu, _) -> pgpu = lost_card)
    |> List.map snd
  in
  let destroyed partition =
    List.mem partition doomed || List.mem partition lost
  in
  let expected_cleared =
    List.length (List.filter (fun (_, _, p, _) -> destroyed p) vgpus)
  in
  Alcotest.(check bool)
    "the scenario strands some references and keeps others" true
    (expected_cleared > 0 && expected_cleared < n) ;
  Db_gc_util.gc_VGPU_partition_refs ~__context ;
  Alcotest.(check int)
    "no VGPU is destroyed" n
    (List.length (Db.VGPU.get_all ~__context)) ;
  let cleared, kept =
    List.fold_left
      (fun (cleared, kept) (self, host, partition, binding) ->
        match P.resolve_ref ~__context ~self binding ~on_host:host with
        | P.Unbound when destroyed partition ->
            (cleared + 1, kept)
        | P.Live p when p = partition && not (destroyed partition) ->
            (cleared, kept + 1)
        | other ->
            Alcotest.failf "VGPU %s: %s after clearing" (Ref.string_of self)
              (P.string_of_resolution other)
      )
      (0, 0) vgpus
  in
  Alcotest.(check int)
    "every destroyed reference is cleared" expected_cleared cleared ;
  Alcotest.(check int)
    "every live reference is kept" (n - expected_cleared) kept

(* -- the partitions of a card that is gone ------------------------------ *)

(* After PGPUs, so that a gone host's cards are gone in the same pass; and
   after the references to their partitions are cleared, so that no row is
   destroyed while a VGPU still references it *)
let around_the_sweep = ["PGPUs"; "VGPU partition refs"; "GPU_partitions"]

let test_sweep_is_scheduled () =
  Alcotest.(check (list string))
    "the garbage collector's subtasks around the sweep" around_the_sweep
    (List.filter
       (fun name -> List.mem name around_the_sweep)
       (List.map fst Db_gc_util.gc_subtask_list)
    )

let test_sweep_destroys_the_partitions_of_a_card_gone () =
  let __context = Test_common.make_test_database () in
  let gone = make_card ~__context () in
  let kept = make_card ~__context () in
  Db.PGPU.destroy ~__context ~self:gone.pgpu ;
  Db_gc_util.gc_GPU_partitions ~__context ;
  Alcotest.(check (pair bool bool))
    "whether the partitions of the card gone and of the card kept are rows"
    (false, true)
    ( Db.is_valid_ref __context gone.partition
    , Db.is_valid_ref __context kept.partition
    )

let test_sweep_destroys_a_referenced_row_in_one_pass () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let self = make_bound ~__context card P.Resident in
  Db.PGPU.destroy ~__context ~self:card.pgpu ;
  List.iter
    (fun (name, gc) -> if List.mem name around_the_sweep then gc ~__context)
    Db_gc_util.gc_subtask_list ;
  Alcotest.(check (pair bool (resolution ())))
    "whether the row exists, and what the VGPU's reference resolves to"
    (false, P.Unbound)
    ( Db.is_valid_ref __context card.partition
    , P.resolve_ref ~__context ~self P.Resident ~on_host:card.host
    )

(* -- what the lifecycle writes ------------------------------------------ *)

let pick partition ~__context:_ ~self:_ = Some partition

let test_reserve_refuses_another_card () =
  let __context = Test_common.make_test_database () in
  let reserved = make_card ~__context () in
  let other = make_card ~__context ~host:reserved.host () in
  let self =
    Test_common.make_vgpu ~__context ~scheduled_to_be_resident_on:reserved.pgpu
      ()
  in
  P.apply ~__context ~self ~choose:(pick other.partition) Lifecycle.Reserve ;
  check_resolves ~__context
    "a partition on another card than the reservation is not written" P.Unbound
    ~self P.Scheduled ~on_host:reserved.host ;
  (* positive control: the same transition, on the right card *)
  P.apply ~__context ~self ~choose:(pick reserved.partition) Lifecycle.Reserve ;
  check_resolves ~__context "a partition on the reserved card is written"
    (P.Live reserved.partition) ~self P.Scheduled ~on_host:reserved.host

let test_reserve_refuses_destroyed () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let self =
    Test_common.make_vgpu ~__context ~scheduled_to_be_resident_on:card.pgpu ()
  in
  Db.GPU_partition.destroy ~__context ~self:card.partition ;
  P.apply ~__context ~self ~choose:(pick card.partition) Lifecycle.Reserve ;
  check_resolves ~__context "a destroyed partition is not written" P.Unbound
    ~self P.Scheduled ~on_host:card.host

(* -- occupancy ---------------------------------------------------------- *)

let test_occupants () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let running = make_bound ~__context card P.Resident in
  let reserved = make_bound ~__context card P.Scheduled in
  let both_refs =
    Test_common.make_vgpu ~__context ~resident_on_partition:card.partition
      ~scheduled_to_be_resident_on_partition:card.partition ()
  in
  let sorted l = List.sort compare l in
  Alcotest.check (refs ()) "live bindings occupy the partition, once each"
    (sorted [running; reserved; both_refs])
    (sorted (P.occupants ~__context ~self:card.partition)) ;
  Db.GPU_partition.destroy ~__context ~self:card.partition ;
  Alcotest.check (refs ()) "a destroyed partition has no occupants" []
    (P.occupants ~__context ~self:card.partition)

(* -- destroy: a row whose partition is not on the card ------------------- *)

module Geometry = Gpumon_interface.Partition_helper.V1_0.Geometry

let instance ~profile_name ~start ~size : Geometry.gpu_instance =
  {
    gi_id= 1
  ; profile_id= 47
  ; profile_name
  ; name_status= None
  ; placement= {start; size}
  ; compute_instances= []
  }

(* A row for the profile "2g" at placement 0, the only row of the card: the
   card's own row is replaced *)
let make_row ~__context card =
  Db.GPU_partition.destroy ~__context ~self:card.partition ;
  Test_common.make_gpu_partition ~__context ~pGPU:card.pgpu ~profile:"2g"
    ~placement_start:0L ~placement_size:2L ()

(* The observation of a GPU whose helper writes [replies], with the VF count
   that [num_vfs] answers, by default 16 *)
let observe ?(exit = 0) ?(num_vfs = fun _ -> Ok (Some 16)) replies =
  Test_gpu_partition_helper.ok_or_fail
  @@ Gpu_partition_helper.observe_card ~num_vfs
       ~read_card:(fun bdf ->
         Gpu_partition_probe.decode
           (Gpu_partition_probe.request ~page_size:4096 bdf)
           (Ok
              {
                Gpu_partition_probe.exit= Some exit
              ; stdout= Test_gpu_partition_helper.lines replies
              }
           )
       )
       (Xcp_pci.address_of_string Test_gpu_partition_helper.card)

let vfs count _ = Ok count

let partitions_reply gpu_instances =
  Test_gpu_partition_helper.(
    with_geometry Wire.Geometry.Profiles_status.Ok (Value gpu_instances)
      partitions
  )

let shows_partitions ?num_vfs gpu_instances =
  observe ?num_vfs [partitions_reply gpu_instances]

let shows_the_row () =
  shows_partitions [instance ~profile_name:"2g" ~start:0 ~size:2]

let shows_another () =
  shows_partitions [instance ~profile_name:"1g" ~start:4 ~size:1]

(* What the reads of one observation give: [observation] is a function so
   that its phantom types are not weak *)
let reads observation ~held:_ ~__context:_ ~card:_ = Ok (observation ())

let reads_nothing ~held:_ ~__context:_ ~card:_ =
  Alcotest.fail "the card was read"

let writes_nothing ~held:_ ~__context:_ ~card:_ ~profile_id:_ ~start:_ =
  Alcotest.fail "the card was written"

(* the hold's witness is a [unit] here: the host's is abstract *)
let holds f = f () ; `Ran

let hold_never_taken _ = Alcotest.fail "the hold was taken"

let row_exists ~__context row = Db.is_valid_ref __context row

let check_refused ~__context msg code args row f =
  Alcotest.check_raises msg (Api_errors.Server_error (code, args)) f ;
  Alcotest.(check bool)
    (msg ^ ": the row is kept")
    true
    (row_exists ~__context row)

let mark ~__context row =
  let (_ : bool) =
    P.mark_destroying ~__context ~self:row ~expected_state:`present
      ~expected_state_intent:`present
  in
  ()

(* No VM runs on the card, unless a test says so *)
let nothing_runs ~__context:_ ~card:_ = false

let destroy_with_mark ~mark ~__context ~self ~read ~write ~hold =
  P.destroy ~mark ~__context ~self ~read ~write ~hold
    ~card_occupied:nothing_runs

let destroy ~__context ~self ~read ~write ~hold =
  destroy_with_mark ~mark:P.mark_on_coordinator ~__context ~self ~read ~write
    ~hold

let intent_of ~__context row =
  Db.GPU_partition.get_state_intent ~__context ~self:row

let check_intent ~__context msg expected row =
  Alcotest.(check string)
    msg
    (API.gpu_partition_state_intent_to_string expected)
    (API.gpu_partition_state_intent_to_string (intent_of ~__context row))

(* The host's part of the setter: it takes the stored request, if it is still
   there, and destroys the row under its hold *)
let destroy_on_request_with_mark ~mark ~__context row ~read ~write ~hold =
  with_lock_engaged true (fun () ->
      P.destroy_on_request ~mark ~__context ~self:row ~read ~write ~hold
        ~card_occupied:nothing_runs
  )

let destroy_on_request ~__context row ~read ~write ~hold =
  destroy_on_request_with_mark ~mark:P.mark_on_coordinator ~__context row ~read
    ~write ~hold

(* The coordinator's setter, whose forward is the host's part *)
let set_intent ~__context row ~value ~read ~write ~hold =
  P.set_state_intent ~__context ~self:row ~value ~forward:(fun () ->
      destroy_on_request ~__context row ~read ~write ~hold
  )

let test_destroy_card_gone () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.PGPU.destroy ~__context ~self:card.pgpu ;
  destroy ~__context ~self:row ~read:reads_nothing ~write:writes_nothing
    ~hold:hold_never_taken ;
  Alcotest.(check bool)
    "the row is deleted, with no read and no hold" false
    (row_exists ~__context row)

let test_destroy_row_not_shown () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  destroy ~__context ~self:row ~read:(reads shows_another) ~write:writes_nothing
    ~hold:holds ;
  Alcotest.(check bool) "the row is deleted" false (row_exists ~__context row)

let test_destroy_card_none_carved () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let none_carved () = observe [Test_gpu_partition_helper.mig_on_none_carved] in
  destroy ~__context ~self:row ~read:(reads none_carved) ~write:writes_nothing
    ~hold:holds ;
  Alcotest.(check bool)
    "a card that can be divided and is not has no partition: the row is deleted"
    false
    (row_exists ~__context row)

let test_destroy_card_not_applicable () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  destroy ~__context ~self:row
    ~read:(reads (fun () -> observe [Test_gpu_partition_helper.not_applicable]))
    ~write:writes_nothing ~hold:holds ;
  Alcotest.(check bool)
    "a card that cannot be divided has no partition: the row is deleted" false
    (row_exists ~__context row)

(* The card shows a 1g partition at 1, which the row of 2g at 0 overlaps: the
   row keeps it from being recorded until the row goes *)
let test_destroy_records_withheld () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.PGPU.set_partition_mode_intent ~__context ~self:card.pgpu ~value:`enabled ;
  let withheld = instance ~profile_name:"1g" ~start:1 ~size:1 in
  destroy ~__context ~self:row
    ~read:(reads (fun () -> shows_partitions [withheld]))
    ~write:writes_nothing ~hold:holds ;
  let profiles =
    Db.PGPU.get_partitions ~__context ~self:card.pgpu
    |> List.map (fun self -> Db.GPU_partition.get_profile ~__context ~self)
  in
  Alcotest.(check (list string))
    "the partition the row withheld is now a row" ["1g"] profiles

(* The destroy records what the card shows after the row goes, and it records
   only what the card's request lets it record. Planted fault: the delete
   records with no look at the request, as [apply_manual] does when it is not
   told to withhold *)
let destroy_and_list_the_recorded ~request =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.PGPU.set_partition_mode_intent ~__context ~self:card.pgpu ~value:request ;
  let hand_made = instance ~profile_name:"1g" ~start:1 ~size:1 in
  destroy ~__context ~self:row
    ~read:(reads (fun () -> shows_partitions [hand_made]))
    ~write:writes_nothing ~hold:holds ;
  Db.PGPU.get_partitions ~__context ~self:card.pgpu
  |> List.map (fun self -> Db.GPU_partition.get_profile ~__context ~self)

let test_destroy_records_nothing_on_a_card_whose_request_is_disabled () =
  Alcotest.(check (list string))
    "the partition the row withheld stays without a row" []
    (destroy_and_list_the_recorded ~request:`disabled)

let test_destroy_of_the_last_row_records_nothing_on_an_inherited_card () =
  Alcotest.(check (list string))
    "an inherited card with no row left records nothing" []
    (destroy_and_list_the_recorded ~request:`inherited)

let test_destroy_live_occupant () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let vm = Test_common.make_vm ~__context () in
  let _vgpu =
    Test_common.make_vgpu ~__context ~vM:vm ~resident_on:card.pgpu
      ~resident_on_partition:row ()
  in
  check_refused ~__context "a partition a VM uses"
    Api_errors.gpu_partition_in_use_by_vm
    [Ref.string_of row; Ref.string_of vm]
    row
    (fun () ->
      destroy ~__context ~self:row ~read:(reads shows_another)
        ~write:writes_nothing ~hold:holds
    )

(* Two VMs use the row: each is its own parameter after the partition's, as
   references, never one joined string. The VMs' order is not fixed *)
let test_destroy_two_occupants () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let use_row () =
    let vm = Test_common.make_vm ~__context () in
    let _vgpu =
      Test_common.make_vgpu ~__context ~vM:vm ~resident_on:card.pgpu
        ~resident_on_partition:row ()
    in
    vm
  in
  let vm1 = use_row () in
  let vm2 = use_row () in
  let refused =
    try
      destroy ~__context ~self:row ~read:(reads shows_another)
        ~write:writes_nothing ~hold:holds ;
      None
    with Api_errors.Server_error (code, args) -> Some (code, args)
  in
  match refused with
  | Some (code, partition :: vms) ->
      Alcotest.(check string)
        "the error is the in-use one" Api_errors.gpu_partition_in_use_by_vm code ;
      Alcotest.(check string)
        "the first parameter is the partition" (Ref.string_of row) partition ;
      Alcotest.(check (list string))
        "each VM is a parameter of its own"
        (List.sort compare [Ref.string_of vm1; Ref.string_of vm2])
        (List.sort compare vms)
  | Some (_, []) | None ->
      Alcotest.fail "the delete was not refused with parameters"

let helper_unavailable ~__context card reason message =
  Api_errors.(
    Server_error
      ( gpu_partition_helper_unavailable
      , [
          Ref.string_of (Db.PGPU.get_host ~__context ~self:card.pgpu)
        ; reason
        ; message
        ]
      )
  )

let test_destroy_unreadable () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let reason = Gpu_partition_probe.Xapi Helper_crashed in
  let name = Gpu_partition_probe.string_of_reason reason in
  Alcotest.check_raises "an unreadable card"
    (helper_unavailable ~__context card name
       ("the GPU could not be read: " ^ name)
    )
    (fun () ->
      destroy ~__context ~self:row
        ~read:
          (reads (fun () ->
               Gpu_partition_probe.decode
                 (Gpu_partition_probe.request ~page_size:4096
                    Test_gpu_partition_helper.card
                 )
                 (Error Helper_crashed)
               |> fun reply ->
               Test_gpu_partition_helper.ok_or_fail
               @@ Gpu_partition_helper.observe_card ~num_vfs:(vfs (Some 16))
                    ~read_card:(fun _ -> reply)
                    (Xcp_pci.address_of_string Test_gpu_partition_helper.card)
           )
          )
        ~write:writes_nothing ~hold:holds
    ) ;
  Alcotest.(check bool) "the row is kept" true (row_exists ~__context row)

let test_destroy_start_sync_held_back () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let why = "this start's GPU sync was held back" in
  Alcotest.check_raises "a read the start sync gate does not allow"
    (helper_unavailable ~__context card "card_not_read" why) (fun () ->
      destroy ~__context ~self:row
        ~read:(fun ~held:_ ~__context:_ ~card:_ -> Error why)
        ~write:writes_nothing ~hold:holds
  ) ;
  Alcotest.(check bool) "the row is kept" true (row_exists ~__context row)

let test_destroy_hold_busy () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  check_refused ~__context "a hold busy past its bound"
    Api_errors.other_operation_in_progress
    [
      "host"
    ; Ref.string_of card.host
    ; "apply_gpu_partitioning"
    ; Ref.string_of Ref.null
    ]
    row
    (fun () ->
      destroy ~__context ~self:row ~read:reads_nothing ~write:writes_nothing
        ~hold:(fun _ -> `Busy
      )
    )

(* -- destroy: a partition still on the card ------------------------------ *)

let state_of ~__context row = Db.GPU_partition.get_state ~__context ~self:row

let check_state ~__context msg expected row =
  Alcotest.(check string)
    msg
    (API.gpu_partition_state_to_string expected)
    (API.gpu_partition_state_to_string (state_of ~__context row))

(* A card read that answers each call with the next of these, and fails when
   it is read more often *)
let reads_in_turn answers =
  let left = ref answers in
  fun ~held:_ ~__context:_ ~card:_ ->
    match !left with
    | answer :: rest ->
        left := rest ;
        answer
    | [] ->
        Alcotest.fail "the card was read more often than expected"

let none_carved () = observe [Test_gpu_partition_helper.mig_on_none_carved]

(* A write that keeps what it was asked to remove, and answers [outcome] *)
let writes (outcome : Gpu_partition_probe.destroy_outcome) calls ~held:_
    ~__context:_ ~card:_ ~profile_id ~start =
  calls := !calls @ [(profile_id, start)] ;
  outcome

let removed = Alcotest.(list (pair int int))

let unavailable_unknown ~__context card message =
  helper_unavailable ~__context card "destroy_outcome_unknown"
    (message ^ "; call destroy again")

let refused_with ~__context card reason message =
  Api_errors.(
    Server_error
      (gpu_partition_request_refused, [Ref.string_of card.pgpu; reason; message])
  )

let test_destroy_on_card () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let calls = ref [] in
  destroy ~__context ~self:row
    ~read:(reads_in_turn [Ok (shows_the_row ()); Ok (none_carved ())])
    ~write:(writes Reported calls) ~hold:holds ;
  Alcotest.check removed "the helper is asked for the card's own profile id"
    [(47, 0)]
    !calls ;
  Alcotest.(check bool) "the row is deleted" false (row_exists ~__context row)

(* The card as it reads after the destroy: MIG on, none carved, and a catalogue
   in which "2g" has room left *)
let none_carved_with_room () =
  observe
    [
      Test_gpu_partition_helper.(
        with_profiles [profile ~id:47 "2g" [0; 2; 4] 2] mig_on_none_carved
      )
    ]

(* Planted fault: [destroy] drops the reads' profile sets, as [seen_of] alone
   does. The stored remaining profiles then stay as they were before the
   destroy, and understate the card until the next scan *)
let test_destroy_stores_the_remaining_profiles_that_the_read_after_it_shows () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.PGPU.set_remaining_partition_profiles ~__context ~self:card.pgpu
    ~value:["stale"] ;
  destroy ~__context ~self:row
    ~read:(reads_in_turn [Ok (shows_the_row ()); Ok (none_carved_with_room ())])
    ~write:(writes Reported (ref []))
    ~hold:holds ;
  Alcotest.(check (list string))
    "the remaining profiles are those of the card after the destroy" ["2g"]
    (Db.PGPU.get_remaining_partition_profiles ~__context ~self:card.pgpu)

(* Planted fault: only the read after the removal stores the profile sets, so
   a destroy that is refused after its first read leaves the stored ones as
   they were *)
let test_a_refused_destroy_stores_the_profile_sets_its_read_shows () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.PGPU.set_remaining_partition_profiles ~__context ~self:card.pgpu
    ~value:["stale"] ;
  let shows_the_row_and_one_profile () =
    observe
      [
        Test_gpu_partition_helper.(
          with_profiles
            [profile ~id:19 "1g" [0] 1]
            (partitions_reply [instance ~profile_name:"2g" ~start:0 ~size:2])
        )
      ]
  in
  Alcotest.check_raises "the destroy is incomplete"
    Api_errors.(
      Server_error
        ( gpu_partition_operation_incomplete
        , [
            Ref.string_of card.pgpu
          ; "ci_destroyed_gi_kept"
          ; "its GPU instance stayed; call destroy again"
          ]
        )
    )
    (fun () ->
      destroy ~__context ~self:row
        ~read:(reads_in_turn [Ok (shows_the_row_and_one_profile ())])
        ~write:(writes (Incomplete "its GPU instance stayed") (ref []))
        ~hold:holds
    ) ;
  Alcotest.(check (list string))
    "the remaining profiles are those the refused destroy's read showed" ["1g"]
    (Db.PGPU.get_remaining_partition_profiles ~__context ~self:card.pgpu)

let test_destroy_marks_before_card_step () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let seen = ref None in
  let write ~held:_ ~__context ~card:_ ~profile_id:_ ~start:_ =
    seen := Some (state_of ~__context row) ;
    Gpu_partition_probe.Reported
  in
  destroy ~__context ~self:row
    ~read:(reads_in_turn [Ok (shows_the_row ()); Ok (none_carved ())])
    ~write ~hold:holds ;
  Alcotest.(check (option string))
    "the row is destroying when the card step runs" (Some "destroying")
    (Option.map API.gpu_partition_state_to_string !seen)

let test_destroy_deletes_before_re_read () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let row_gone_at_re_read = ref None in
  let reads_after_delete =
    let first = ref true in
    fun ~held:_ ~__context ~card:_ ->
      if !first then (
        first := false ;
        Ok (shows_the_row ())
      ) else (
        row_gone_at_re_read := Some (not (row_exists ~__context row)) ;
        Ok (none_carved ())
      )
  in
  destroy ~__context ~self:row ~read:reads_after_delete
    ~write:(writes Reported (ref []))
    ~hold:holds ;
  Alcotest.(check (option bool))
    "the card is read again, and the row is gone then" (Some true)
    !row_gone_at_re_read ;
  Alcotest.(check bool)
    "the row is gone at the end" false
    (row_exists ~__context row)

let test_destroy_re_read_fails () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  destroy ~__context ~self:row
    ~read:(reads_in_turn [Ok (shows_the_row ()); Error "not read"])
    ~write:(writes Reported (ref []))
    ~hold:holds ;
  Alcotest.(check bool)
    "the row is deleted on the helper's report" false
    (row_exists ~__context row)

(* A read after the destroy that raises is not an error of the destroy, which
   the helper reported done *)
let test_destroy_re_read_raises () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let first = ref true in
  let read ~held:_ ~__context:_ ~card:_ =
    if !first then (
      first := false ;
      Ok (shows_the_row ())
    ) else
      failwith "the database could not be read"
  in
  P.destroy ~mark:P.mark_on_coordinator ~__context ~self:row ~read
    ~write:(writes Reported (ref []))
    ~hold:holds ~card_occupied:nothing_runs ;
  Alcotest.(check bool)
    "the row is deleted on the helper's report" false
    (row_exists ~__context row)

let test_destroy_on_card_records_withheld () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.PGPU.set_partition_mode_intent ~__context ~self:card.pgpu ~value:`enabled ;
  let withheld = instance ~profile_name:"1g" ~start:1 ~size:1 in
  destroy ~__context ~self:row
    ~read:
      (reads_in_turn [Ok (shows_the_row ()); Ok (shows_partitions [withheld])])
    ~write:(writes Reported (ref []))
    ~hold:holds ;
  let profiles =
    Db.PGPU.get_partitions ~__context ~self:card.pgpu
    |> List.map (fun self -> Db.GPU_partition.get_profile ~__context ~self)
  in
  Alcotest.(check (list string))
    "the partition the row withheld is a row after the destroy" ["1g"] profiles

(* The helper refuses before it changes the card: the row is as it was *)
let refusal_gives_the_row_back name refusal =
  let test () =
    let __context = Test_common.make_test_database () in
    let card = make_card ~__context () in
    let row = make_row ~__context card in
    Alcotest.check_raises "the destroy is refused"
      (refused_with ~__context card
         (Gpu_partition_probe.refusal_reason refusal)
         (Gpu_partition_probe.refusal_message refusal)
      )
      (fun () ->
        destroy ~__context ~self:row
          ~read:(reads_in_turn [Ok (shows_the_row ())])
          ~write:(writes (Refused refusal) (ref []))
          ~hold:holds
      ) ;
    check_state ~__context "the row is present again" `present row ;
    Alcotest.(check bool) "the row is kept" true (row_exists ~__context row)
  in
  (name, `Quick, test)

let test_destroy_partly_done () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  mark ~__context row ;
  Alcotest.check_raises "the destroy is incomplete"
    Api_errors.(
      Server_error
        ( gpu_partition_operation_incomplete
        , [
            Ref.string_of card.pgpu
          ; "ci_destroyed_gi_kept"
          ; "its GPU instance stayed; call destroy again"
          ]
        )
    )
    (fun () ->
      destroy ~__context ~self:row
        ~read:(reads_in_turn [Ok (shows_the_row ())])
        ~write:(writes (Incomplete "its GPU instance stayed") (ref []))
        ~hold:holds
    ) ;
  check_state ~__context "the row stays destroying" `destroying row

let test_destroy_partly_done_stays_destroying () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  check_state ~__context "the row starts present" `present row ;
  let raised =
    try
      destroy ~__context ~self:row
        ~read:(reads_in_turn [Ok (shows_the_row ())])
        ~write:(writes (Incomplete "its GPU instance stayed") (ref []))
        ~hold:holds ;
      false
    with Api_errors.Server_error _ -> true
  in
  Alcotest.(check bool) "the destroy is refused" true raised ;
  check_state ~__context "the mark is kept" `destroying row

let test_destroy_unknown_outcome_stays_destroying () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  check_state ~__context "the row starts present" `present row ;
  Alcotest.check_raises "the destroy cannot say what happened"
    (unavailable_unknown ~__context card "no answer") (fun () ->
      destroy ~__context ~self:row
        ~read:(reads_in_turn [Ok (shows_the_row ()); Error "not read"])
        ~write:(writes (Unknown_outcome "no answer") (ref []))
        ~hold:holds
  ) ;
  check_state ~__context "the mark is kept" `destroying row

let test_destroy_unknown_outcome () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  mark ~__context row ;
  Alcotest.check_raises "the destroy cannot say what happened"
    (unavailable_unknown ~__context card "no answer") (fun () ->
      destroy ~__context ~self:row
        ~read:(reads_in_turn [Ok (shows_the_row ()); Error "not read"])
        ~write:(writes (Unknown_outcome "no answer") (ref []))
        ~hold:holds
  ) ;
  check_state ~__context "the row stays destroying" `destroying row

let test_destroy_unknown_outcome_partition_still_shown () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  mark ~__context row ;
  Alcotest.check_raises "the card still shows the partition"
    (unavailable_unknown ~__context card "no answer") (fun () ->
      destroy ~__context ~self:row
        ~read:(reads_in_turn [Ok (shows_the_row ()); Ok (shows_the_row ())])
        ~write:(writes (Unknown_outcome "no answer") (ref []))
        ~hold:holds
  ) ;
  check_state ~__context "the row stays destroying" `destroying row

let test_destroy_unknown_outcome_partition_gone () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  mark ~__context row ;
  destroy ~__context ~self:row
    ~read:(reads_in_turn [Ok (shows_the_row ()); Ok (none_carved ())])
    ~write:(writes (Unknown_outcome "no report") (ref []))
    ~hold:holds ;
  Alcotest.(check bool)
    "a good read that no longer shows the partition deletes the row" false
    (row_exists ~__context row)

let test_destroy_recall_partition_gone () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.GPU_partition.set_state ~__context ~self:row ~value:`destroying ;
  destroy ~__context ~self:row ~read:(reads shows_another) ~write:writes_nothing
    ~hold:holds ;
  Alcotest.(check bool) "the row is deleted" false (row_exists ~__context row)

let test_destroy_recall_retries () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.GPU_partition.set_state ~__context ~self:row ~value:`destroying ;
  let calls = ref [] in
  destroy ~__context ~self:row
    ~read:(reads_in_turn [Ok (shows_the_row ()); Ok (none_carved ())])
    ~write:(writes Reported calls) ~hold:holds ;
  Alcotest.check removed "the card step runs once more" [(47, 0)] !calls ;
  Alcotest.(check bool) "the row is deleted" false (row_exists ~__context row)

let test_destroy_hold_busy_leaves_the_row_as_it_was () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  check_refused ~__context "a hold busy past its bound"
    Api_errors.other_operation_in_progress
    [
      "host"
    ; Ref.string_of card.host
    ; "apply_gpu_partitioning"
    ; Ref.string_of Ref.null
    ]
    row
    (fun () ->
      destroy ~__context ~self:row ~read:reads_nothing ~write:writes_nothing
        ~hold:(fun _ -> `Busy
      )
    ) ;
  check_state ~__context "no mark is written: the row is as it was" `present row

(* The refusal of a call on a host where xapi does not take the GPU lock: the
   helper-unavailable error with the reason [partitioning_not_active] and a
   message that names the setting to change *)
let check_not_active ~__context card f =
  match f () with
  | () ->
      Alcotest.fail "the call was not refused"
  | exception Api_errors.Server_error (code, [host; reason; message]) ->
      Alcotest.(check string)
        "the error" Api_errors.gpu_partition_helper_unavailable code ;
      Alcotest.(check string)
        "the host"
        (Ref.string_of (Db.PGPU.get_host ~__context ~self:card.pgpu))
        host ;
      Alcotest.(check string) "the reason" "partitioning_not_active" reason ;
      let self = Helpers.get_pool ~__context in
      let pool = Db.Pool.get_uuid ~__context ~self in
      Alcotest.(check bool)
        "the message names the setting, with the pool's uuid" true
        (Astring.String.is_infix
           ~affix:(Printf.sprintf "uuid=%s gpu-partitioning=enabled" pool)
           message
        )

let test_destroy_lock_engaged_proceeds () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  with_lock_engaged true (fun () ->
      Xapi_gpu_partition.destroy ~mark:P.mark_on_coordinator ~__context
        ~self:row ~read:(reads shows_another) ~write:writes_nothing ~hold:holds
        ~card_occupied:nothing_runs
  ) ;
  Alcotest.(check bool)
    "the lock is engaged: the card is read and the row is deleted" false
    (row_exists ~__context row)

let test_destroy_lock_not_engaged_present () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  check_not_active ~__context card (fun () ->
      with_lock_engaged false (fun () ->
          Xapi_gpu_partition.destroy ~mark:P.mark_on_coordinator ~__context
            ~self:row ~read:reads_nothing ~write:writes_nothing
            ~hold:hold_never_taken ~card_occupied:nothing_runs
      )
  ) ;
  check_state ~__context "a present row stays present" `present row

let test_destroy_lock_not_engaged_pending () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.GPU_partition.set_state ~__context ~self:row ~value:`pending ;
  check_not_active ~__context card (fun () ->
      with_lock_engaged false (fun () ->
          Xapi_gpu_partition.destroy ~mark:P.mark_on_coordinator ~__context
            ~self:row ~read:reads_nothing ~write:writes_nothing
            ~hold:hold_never_taken ~card_occupied:nothing_runs
      )
  ) ;
  check_state ~__context "a pending row stays pending" `pending row

(* Planted fault: a request is not kept when the coordinator cannot forward it *)
let test_the_setter_whose_forward_raises_host_offline_keeps_the_request () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  check_refused ~__context "a host that is not live" Api_errors.host_offline
    [Ref.string_of card.host]
    row
    (fun () ->
      P.set_state_intent ~__context ~self:row ~value:`destroying
        ~forward:(fun () ->
          raise
            (Api_errors.Server_error
               (Api_errors.host_offline, [Ref.string_of card.host])
            )
      )
    ) ;
  check_state ~__context "the row is not marked" `present row ;
  check_intent ~__context "the request is kept" `destroying row

(* Planted fault: the setter marks a pending row itself, as the host's take does *)
let test_the_setter_stores_the_request_on_a_pending_row_without_marking_it () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.GPU_partition.set_state ~__context ~self:row ~value:`pending ;
  P.set_state_intent ~__context ~self:row ~value:`destroying ~forward:(fun () ->
      ()
  ) ;
  check_state ~__context "the row is still pending" `pending row ;
  check_intent ~__context "the request is stored" `destroying row

(* Planted fault: a request is not kept when the host refuses it because GPU
   partitioning is not active there *)
let test_the_setter_with_partitioning_not_active_keeps_the_request () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  check_not_active ~__context card (fun () ->
      P.set_state_intent ~__context ~self:row ~value:`destroying
        ~forward:(fun () ->
          with_lock_engaged false (fun () ->
              P.destroy_on_request ~mark:P.mark_on_coordinator ~__context
                ~self:row ~read:reads_nothing ~write:writes_nothing
                ~hold:hold_never_taken ~card_occupied:nothing_runs
          )
      )
  ) ;
  check_state ~__context "the row is not marked" `present row ;
  check_intent ~__context "the request is kept" `destroying row

(* A destroy that the coordinator could not forward leaves the row as it was:
   the coordinator marks nothing *)
let test_a_destroy_the_coordinator_cannot_forward_leaves_the_row_as_it_was () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  check_refused ~__context "a host that is not live" Api_errors.host_offline
    [Ref.string_of card.host]
    row
    (fun () ->
      P.forward_unless_gone ~__context ~self:row (fun () ->
          raise
            (Api_errors.Server_error
               (Api_errors.host_offline, [Ref.string_of card.host])
            )
      )
    ) ;
  check_state ~__context "the row is as it was" `present row

let test_destroy_entry_read_failure_restores_present () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Alcotest.check_raises "the card is not read"
    (helper_unavailable ~__context card "card_not_read" "not read") (fun () ->
      destroy ~__context ~self:row
        ~read:(reads_in_turn [Error "not read"])
        ~write:writes_nothing ~hold:holds
  ) ;
  check_state ~__context "the mark is given back" `present row

(* A call again that finds the row destroying, as an incomplete destroy or one
   of unknown outcome left it, must not give the mark back when it is refused:
   the card may be half destroyed *)
let test_recall_after_incomplete_finds_busy_hold () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.GPU_partition.set_state ~__context ~self:row ~value:`destroying ;
  check_refused ~__context "a hold busy past its bound"
    Api_errors.other_operation_in_progress
    [
      "host"
    ; Ref.string_of card.host
    ; "apply_gpu_partitioning"
    ; Ref.string_of Ref.null
    ]
    row
    (fun () ->
      destroy ~__context ~self:row ~read:reads_nothing ~write:writes_nothing
        ~hold:(fun _ -> `Busy
      )
    ) ;
  check_state ~__context "the row stays destroying" `destroying row

let test_recall_after_unknown_outcome_failed_entry_read () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.GPU_partition.set_state ~__context ~self:row ~value:`destroying ;
  Alcotest.check_raises "the card is not read"
    (helper_unavailable ~__context card "card_not_read" "not read") (fun () ->
      destroy ~__context ~self:row
        ~read:(reads_in_turn [Error "not read"])
        ~write:writes_nothing ~hold:holds
  ) ;
  check_state ~__context "the row stays destroying" `destroying row

(* A step that destroy does not build is a bug, and is raised as one, before
   anything is written *)
let raises_internal_error_for_a_step_destroy_does_not_build step () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  Alcotest.check_raises "the step is not built by destroy"
    Api_errors.(
      Server_error
        (internal_error, ["a step that GPU_partition.destroy does not build"])
    )
    (fun () ->
      let (_ : (unit, P.stopped) result) =
        P.exec_step ~__context ~card:card.pgpu ~write:(writes_nothing ~held:())
          step
      in
      ()
    )

let test_exec_vf_enable =
  raises_internal_error_for_a_step_destroy_does_not_build Order.Vf_enable

let test_exec_divide =
  raises_internal_error_for_a_step_destroy_does_not_build (Order.Divide ())

let test_exec_restore =
  raises_internal_error_for_a_step_destroy_does_not_build (Order.Restore ())

let test_exec_undivide =
  raises_internal_error_for_a_step_destroy_does_not_build
    (Order.Undivide (instance ~profile_name:"2g" ~start:0 ~size:2))

let test_destroy_rolling_upgrade () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.Pool.add_to_other_config ~__context
    ~self:(Helpers.get_pool ~__context)
    ~key:Xapi_globs.rolling_upgrade_in_progress ~value:"true" ;
  check_refused ~__context "a rolling upgrade"
    Api_errors.not_supported_during_upgrade [] row (fun () ->
      destroy ~__context ~self:row ~read:(reads shows_another)
        ~write:writes_nothing ~hold:holds
  )

(* Deleting the row writes nothing to the card, so a refusal of the order
   that is not about trusting the answer leaves the delete to the reply *)
let check_refusal expected observation =
  match (observation ()).Gpu_partition_helper.state with
  | Error refusal ->
      Alcotest.(check string)
        "the observation's refusal"
        (Order.string_of_refusal expected)
        (Order.string_of_refusal refusal)
  | Ok _ ->
      Alcotest.fail "the observation was not refused"

(* The observation is that of a card that holds partitions without VFs *)
let check_holding observation =
  match (observation ()).Gpu_partition_helper.state with
  | Ok (Order.Holding _) ->
      ()
  | Ok (Order.Vfs_disabled _ | Order.Vfs_enabled _) ->
      Alcotest.fail "the observation was not of a holding GPU"
  | Error refusal ->
      Alcotest.failf "the observation was refused: %s"
        (Order.string_of_refusal refusal)

let deletes_the_row_after ~check observation () =
  check observation ;
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  destroy ~__context ~self:row ~read:(reads observation) ~write:writes_nothing
    ~hold:holds ;
  Alcotest.(check bool) "the row is deleted" false (row_exists ~__context row)

let deletes_the_row_despite expected observation () =
  deletes_the_row_after ~check:(check_refusal expected) observation ()

let deletes_the_row_while_holding observation () =
  deletes_the_row_after ~check:check_holding observation ()

let refused_for_a_refusal_that_cannot_be_trusted expected observation reason
    message () =
  check_refusal expected observation ;
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Alcotest.check_raises "an answer that cannot be trusted"
    (helper_unavailable ~__context card reason message) (fun () ->
      destroy ~__context ~self:row ~read:(reads observation)
        ~write:writes_nothing ~hold:holds
  ) ;
  Alcotest.(check bool) "the row is kept" true (row_exists ~__context row)

(* The VF count differs between the observation's two reads *)
let contradicting () =
  let counts = ref [Some 0; Some 16] in
  let num_vfs _ =
    match !counts with
    | count :: rest ->
        counts := rest ;
        Ok count
    | [] ->
        Alcotest.fail "the VF count was read a third time"
  in
  observe ~num_vfs [Test_gpu_partition_helper.mig_on_none_carved]

let test_destroy_contradiction =
  refused_for_a_refusal_that_cannot_be_trusted Order.Contradiction contradicting
    "card_not_read" "the GPU's reads contradict each other"

(* A divided GPU whose partitions were not read: Partitions_unreadable *)
let partitions_unreadable () =
  observe ~exit:75
    [
      Test_gpu_partition_helper.(
        with_probe ~reason:(Value (Known In_use)) (Known Unreadable) partitions
      )
    ]

let test_destroy_partitions_unreadable =
  refused_for_a_refusal_that_cannot_be_trusted Order.Partitions_unreadable
    partitions_unreadable "in_use" "the GPU could not be read: in_use"

(* The refusal that the order gives for each of these observations is the one
   that the case names: the GPU without SR-IOV, with a pending mode change,
   and so on. A mode that was not read has no reply that shows a readable
   probe, so that state is set on a readable reply *)
let no_sriov () =
  observe ~num_vfs:(vfs None) [Test_gpu_partition_helper.mig_on_none_carved]

let mode_unreadable () =
  {
    (observe [Test_gpu_partition_helper.mig_on_none_carved]) with
    state= Error Order.Mode_unreadable
  }

let not_divisible () = observe [Test_gpu_partition_helper.not_applicable]

let mode_pending () =
  observe
    [
      Test_gpu_partition_helper.(
        none_carved |> with_mig (mig_mode Disabled Enabled)
      )
    ]

(* A card that holds a partition that is not the row's *)
let holds_another_partition () =
  shows_partitions ~num_vfs:(vfs (Some 0))
    [instance ~profile_name:"1g" ~start:4 ~size:1]

(* The card shows the row's partition, and the observation does not allow
   removing it: nothing is written, and the call is refused with the order's
   refusal. The row stays *)
let refused_on_the_card expected (reason, message) observation () =
  check_refusal expected observation ;
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  check_refused ~__context "the card's state does not allow the removal"
    Api_errors.gpu_partition_request_refused
    [Ref.string_of card.pgpu; reason; message]
    row
    (fun () ->
      destroy ~__context ~self:row ~read:(reads observation)
        ~write:writes_nothing ~hold:holds
    ) ;
  check_state ~__context "the row is untouched" `present row

let row_partition = instance ~profile_name:"2g" ~start:0 ~size:2

let row_shown_without_vfs () =
  shows_partitions ~num_vfs:(vfs (Some 0)) [row_partition]

let row_shown_without_sriov () =
  shows_partitions ~num_vfs:(vfs None) [row_partition]

let row_shown_with_a_changing_vf_count () =
  let counts = ref [Some 0; Some 16] in
  let num_vfs _ =
    match !counts with
    | count :: rest ->
        counts := rest ;
        Ok count
    | [] ->
        Alcotest.fail "the VF count was read a third time"
  in
  shows_partitions ~num_vfs [row_partition]

(* The partition is shown, and the card's mode changes at its next reset: the
   reply is decoded as the helper's reply, so that the mode is the decoder's *)
let row_shown_with_a_pending_mode () =
  observe
    [
      Test_gpu_partition_helper.(
        partitions_reply [row_partition] |> with_mig (mig_mode Enabled Disabled)
      )
    ]

(* The card holds the row's partition without VFs: the helper is asked for
   it, the row goes, and a partition that the card shows afterwards is
   recorded *)
let test_destroy_shown_without_vfs () =
  check_holding row_shown_without_vfs ;
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.PGPU.set_partition_mode_intent ~__context ~self:card.pgpu ~value:`enabled ;
  let calls = ref [] in
  let withheld = instance ~profile_name:"1g" ~start:1 ~size:1 in
  destroy ~__context ~self:row
    ~read:
      (reads_in_turn
         [Ok (row_shown_without_vfs ()); Ok (shows_partitions [withheld])]
      )
    ~write:(writes Reported calls) ~hold:holds ;
  Alcotest.check removed "the helper is asked for the card's own profile id"
    [(47, 0)]
    !calls ;
  Alcotest.(check bool) "the row is deleted" false (row_exists ~__context row) ;
  let profiles =
    Db.PGPU.get_partitions ~__context ~self:card.pgpu
    |> List.map (fun self -> Db.GPU_partition.get_profile ~__context ~self)
  in
  Alcotest.(check (list string))
    "the partition that the card shows afterwards is recorded" ["1g"] profiles

let test_destroy_shown_without_sriov =
  refused_on_the_card Order.No_sriov
    ("no_sriov", "the GPU does not support SR-IOV")
    row_shown_without_sriov

let test_destroy_shown_with_a_changing_vf_count =
  refused_on_the_card Order.Contradiction
    ( "contradiction"
    , "two reads of the GPU disagree (for example its VF count changed between \
       them); try again"
    )
    row_shown_with_a_changing_vf_count

let test_destroy_shown_with_a_pending_mode =
  refused_on_the_card Order.Mode_pending
    ( "mode_pending"
    , "the partition mode changes at the GPU's next reset; reset it first"
    )
    row_shown_with_a_pending_mode

let test_destroy_mixed_platform_versions () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Test_common.set_host_version ~__context ~host:!Xapi_globs.localhost_ref
    ~key:Xapi_globs._platform_version "8.4.0" ;
  Test_common.set_host_version ~__context ~host:card.host
    ~key:Xapi_globs._platform_version "8.5.0" ;
  check_refused ~__context "hosts of different platform versions"
    Api_errors.not_supported_during_upgrade [] row (fun () ->
      destroy ~__context ~self:row ~read:(reads shows_another)
        ~write:writes_nothing ~hold:holds
  )

(* A destroy of the card's own partition while another VM runs on the card *)
let busy_card () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let (_ : API.ref_VGPU) =
    Test_common.make_vgpu ~__context ~resident_on:card.pgpu ()
  in
  (__context, card, row)

let destroy_on_busy_card ~__context ~row ~scope ~calls =
  Test_gpu_partition_helper.with_write_scope scope (fun () ->
      P.destroy ~mark:P.mark_on_coordinator ~__context ~self:row
        ~read:(reads_in_turn [Ok (shows_the_row ()); Ok (none_carved ())])
        ~write:(writes Reported calls) ~hold:holds
        ~card_occupied:Xapi_gpu_drain.card_occupied
  )

let test_destroy_whole_card_refuses_a_busy_card () =
  let __context, card, row = busy_card () in
  let calls = ref [] in
  check_refused ~__context "the call is refused as vgpu_resident"
    Api_errors.gpu_partition_request_refused
    [
      Ref.string_of card.pgpu
    ; "vgpu_resident"
    ; "a VM runs on the GPU, and the host allows a write only when none does"
    ]
    row
    (fun () ->
      destroy_on_busy_card ~__context ~row ~scope:Xapi_globs.Whole_card ~calls
    ) ;
  Alcotest.check removed "nothing was written" [] !calls

(* The observation's own refusal is answered before the scope is looked at *)
let test_destroy_whole_card_answers_the_observations_own_refusal () =
  let __context, card, row = busy_card () in
  check_refused ~__context "a mode that is pending, on a card where a VM runs"
    Api_errors.gpu_partition_request_refused
    [
      Ref.string_of card.pgpu
    ; "mode_pending"
    ; "the partition mode changes at the GPU's next reset; reset it first"
    ]
    row
    (fun () ->
      Test_gpu_partition_helper.with_write_scope Xapi_globs.Whole_card
        (fun () ->
          P.destroy ~mark:P.mark_on_coordinator ~__context ~self:row
            ~read:(reads row_shown_with_a_pending_mode)
            ~write:writes_nothing ~hold:holds
            ~card_occupied:Xapi_gpu_drain.card_occupied
      )
    )

let test_destroy_targeted_allows_a_busy_card () =
  let __context, _, row = busy_card () in
  let calls = ref [] in
  destroy_on_busy_card ~__context ~row ~scope:Xapi_globs.Targeted ~calls ;
  Alcotest.check removed "the card's own profile id is written" [(47, 0)] !calls ;
  Alcotest.(check bool) "the row is deleted" false (row_exists ~__context row)

let write_scope =
  Alcotest.testable
    (fun ppf scope ->
      Format.pp_print_string ppf
        (Xapi_globs.string_of_gpu_partitioning_write_scope scope)
    )
    Xapi_globs.equal_gpu_partitioning_write_scope

let test_write_scope_default () =
  Alcotest.check write_scope "targeted is the default" Xapi_globs.Targeted
    !Xapi_globs.gpu_partitioning_write_scope

let test_write_scope_targeted_parses () =
  Alcotest.check write_scope "the key's value targeted" Xapi_globs.Targeted
    (Xapi_globs.gpu_partitioning_write_scope_of_string "targeted")

let test_write_scope_whole_card_parses () =
  Alcotest.check write_scope "the key's value whole-card" Xapi_globs.Whole_card
    (Xapi_globs.gpu_partitioning_write_scope_of_string "whole-card")

(* The partition's own VM is refused as in use before the scope is looked at *)
let test_destroy_whole_card_refuses_the_partitions_own_vm_as_in_use () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let vm = Test_common.make_vm ~__context () in
  let (_ : API.ref_VGPU) =
    Test_common.make_vgpu ~__context ~vM:vm ~resident_on:card.pgpu
      ~resident_on_partition:row ()
  in
  Test_gpu_partition_helper.with_write_scope Xapi_globs.Whole_card (fun () ->
      check_refused ~__context "the partition's own VM"
        Api_errors.gpu_partition_in_use_by_vm
        [Ref.string_of row; Ref.string_of vm]
        row
        (fun () ->
          P.destroy ~mark:P.mark_on_coordinator ~__context ~self:row
            ~read:(reads_in_turn [Ok (shows_the_row ()); Ok (none_carved ())])
            ~write:writes_nothing ~hold:holds
            ~card_occupied:Xapi_gpu_drain.card_occupied
        )
  )

let test_destroy_whole_card_destroys_where_no_vm_runs () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let calls = ref [] in
  Test_gpu_partition_helper.with_write_scope Xapi_globs.Whole_card (fun () ->
      P.destroy ~mark:P.mark_on_coordinator ~__context ~self:row
        ~read:(reads_in_turn [Ok (shows_the_row ()); Ok (none_carved ())])
        ~write:(writes Reported calls) ~hold:holds
        ~card_occupied:Xapi_gpu_drain.card_occupied
  ) ;
  Alcotest.check removed "the card's own profile id is written" [(47, 0)] !calls ;
  Alcotest.(check bool) "the row is deleted" false (row_exists ~__context row)

let test_write_scope_unknown_value () =
  Alcotest.check write_scope "an unknown value gives targeted"
    Xapi_globs.Targeted
    (Xapi_globs.gpu_partitioning_write_scope_of_string "whole_card")

(* -- the request that a partition is destroyed --------------------------- *)

(* A VM that uses the partition *)
let use ~__context card row =
  let vm = Test_common.make_vm ~__context () in
  Test_common.make_vgpu ~__context ~vM:vm ~resident_on:card.pgpu
    ~resident_on_partition:row ()

(* The host's evaluation of the destroys that are owed, on a host whose
   card [card] is, with no VM running unless [card_occupied] says so *)
let finish ?(card_occupied = nothing_runs) ~__context card ~read ~write () =
  P.finish_owed_destroys ~mark:P.mark_on_coordinator ~held:() ~__context
    ~host:card.host ~read ~write ~card_occupied

let settled_or_retry =
  Alcotest.testable
    (fun ppf -> function
      | `Settled ->
          Format.pp_print_string ppf "Settled"
      | `Retry ->
          Format.pp_print_string ppf "Retry"
      )
    (fun a b ->
      match (a, b) with
      | `Settled, `Settled | `Retry, `Retry ->
          true
      | `Settled, `Retry | `Retry, `Settled ->
          false
    )

(* A reservation of the card for a VGPU that is not booked yet *)
let books ~__context card row =
  let self =
    Test_common.make_vgpu ~__context ~scheduled_to_be_resident_on:card.pgpu ()
  in
  P.apply ~__context ~self
    ~choose:(fun ~__context:_ ~self:_ -> Some row)
    Gpu.Gpu_partition_lifecycle.Reserve ;
  Db.VGPU.get_scheduled_to_be_resident_on_partition ~__context ~self

(* Planted fault: the request destroys a partition that a VM uses, or is not kept *)
let test_intent_destroying_on_a_used_partition_is_stored_then_destroyed_after_the_vm_stops
    () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let vgpu = use ~__context card row in
  set_intent ~__context row ~value:`destroying ~read:reads_nothing
    ~write:writes_nothing ~hold:hold_never_taken ;
  Alcotest.(check bool) "the row is kept" true (row_exists ~__context row) ;
  check_state ~__context "the state is as it was" `present row ;
  check_intent ~__context "the request is stored" `destroying row ;
  Db.VGPU.destroy ~__context ~self:vgpu ;
  let calls = ref [] in
  Alcotest.check settled_or_retry "the evaluation settles" `Settled
    (finish ~__context card
       ~read:(reads_in_turn [Ok (shows_the_row ()); Ok (none_carved ())])
       ~write:(writes Reported calls) ()
    ) ;
  Alcotest.check removed "the card's own profile id is written" [(47, 0)] !calls ;
  Alcotest.(check bool) "the row is deleted" false (row_exists ~__context row)

(* Planted fault: the evaluation destroys a row that a VM still uses *)
let test_the_evaluation_leaves_a_stored_request_while_a_vm_uses_the_partition ()
    =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let (_ : API.ref_VGPU) = use ~__context card row in
  Db.GPU_partition.set_state_intent ~__context ~self:row ~value:`destroying ;
  Alcotest.check settled_or_retry "nothing is owed that can be done" `Settled
    (finish ~__context card ~read:reads_nothing ~write:writes_nothing ()) ;
  Alcotest.(check bool) "the row is kept" true (row_exists ~__context row)

(* Planted fault: a booking is admitted on a partition that is asked to be destroyed *)
let test_a_booking_on_a_partition_asked_to_be_destroyed_is_refused () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.GPU_partition.set_state_intent ~__context ~self:row ~value:`destroying ;
  match books ~__context card row with
  | _ ->
      Alcotest.fail "the booking was not refused"
  | exception Api_errors.Server_error (code, [_; reason; message])
    when String.equal code Api_errors.gpu_partition_request_refused ->
      Alcotest.(check string)
        "the reason" P.Create_reason.destroy_requested reason ;
      Alcotest.(check bool)
        "the message names the partition and the way out" true
        (Astring.String.is_infix
           ~affix:
             (Printf.sprintf "the partition %s is to be destroyed"
                (Db.GPU_partition.get_uuid ~__context ~self:row)
             )
           message
        && Astring.String.is_infix ~affix:"state intent to present" message
        )

(* Planted fault: the cancel does not write the intent, or the booking ignores it *)
let test_intent_present_takes_a_stored_request_back_and_books_again () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let (_ : API.ref_VGPU) = use ~__context card row in
  set_intent ~__context row ~value:`destroying ~read:reads_nothing
    ~write:writes_nothing ~hold:hold_never_taken ;
  set_intent ~__context row ~value:`present ~read:reads_nothing
    ~write:writes_nothing ~hold:hold_never_taken ;
  check_intent ~__context "the request is taken back" `present row ;
  Alcotest.check
    (Alcotest_comparators.ref ())
    "a VGPU is booked on the row" row
    (books ~__context card row)

(* Planted fault: the request on a partition that no VM uses waits for a later step *)
let test_intent_destroying_on_an_unused_partition_is_destroyed_in_the_call () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let calls = ref [] in
  set_intent ~__context row ~value:`destroying
    ~read:(reads_in_turn [Ok (shows_the_row ()); Ok (none_carved ())])
    ~write:(writes Reported calls) ~hold:holds ;
  Alcotest.check removed "the card's own profile id is written" [(47, 0)] !calls ;
  Alcotest.(check bool) "the row is deleted" false (row_exists ~__context row)

(* Planted fault: the whole-card scope lets the request through, or names no way out *)
let test_intent_destroying_is_refused_under_the_whole_card_scope () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  ( match
      Test_gpu_partition_helper.with_write_scope Xapi_globs.Whole_card
        (fun () ->
          set_intent ~__context row ~value:`destroying ~read:reads_nothing
            ~write:writes_nothing ~hold:hold_never_taken
      )
    with
  | () ->
      Alcotest.fail "the request was not refused"
  | exception Api_errors.Server_error (code, [pgpu; reason; message])
    when String.equal code Api_errors.gpu_partition_request_refused ->
      Alcotest.(check string) "the card" (Ref.string_of card.pgpu) pgpu ;
      Alcotest.(check string)
        "the reason" P.Create_reason.whole_card_write_scope reason ;
      Alcotest.(check bool)
        "the message names the card's own request" true
        (Astring.String.is_infix
           ~affix:
             (Printf.sprintf "xe pgpu-param-set uuid=%s partition-mode-intent="
                (Db.PGPU.get_uuid ~__context ~self:card.pgpu)
             )
           message
        )
  ) ;
  check_intent ~__context "nothing is stored" `present row

(* Planted fault: whole-card waits only for the partition's own VMs *)
let test_whole_card_waits_while_another_vm_runs_on_the_card () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.GPU_partition.set_state_intent ~__context ~self:row ~value:`destroying ;
  Test_gpu_partition_helper.with_write_scope Xapi_globs.Whole_card (fun () ->
      Alcotest.check settled_or_retry "nothing is done" `Settled
        (finish ~__context card
           ~card_occupied:(fun ~__context:_ ~card:_ -> true)
           ~read:reads_nothing ~write:writes_nothing ()
        )
  ) ;
  Alcotest.(check bool) "the row is kept" true (row_exists ~__context row)

(* Planted fault: whole-card never lets the evaluation destroy *)
let test_whole_card_destroys_once_the_card_is_free () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.GPU_partition.set_state_intent ~__context ~self:row ~value:`destroying ;
  let calls = ref [] in
  Test_gpu_partition_helper.with_write_scope Xapi_globs.Whole_card (fun () ->
      Alcotest.check settled_or_retry "the evaluation settles" `Settled
        (finish ~__context card
           ~read:(reads_in_turn [Ok (shows_the_row ()); Ok (none_carved ())])
           ~write:(writes Reported calls) ()
        )
  ) ;
  Alcotest.(check bool) "the row is deleted" false (row_exists ~__context row)

let helper_refuses = Gpu_partition_probe.(Refused (Helper_refused "no"))

(* Planted fault: a refused destroy gives the request back with the state *)
let test_a_refused_destroy_of_the_request_keeps_the_request () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  ( match
      set_intent ~__context row ~value:`destroying
        ~read:(reads_in_turn [Ok (shows_the_row ())])
        ~write:(writes helper_refuses (ref []))
        ~hold:holds
    with
  | () ->
      Alcotest.fail "the destroy was not refused"
  | exception Api_errors.Server_error _ ->
      ()
  ) ;
  check_state ~__context "the state is given back" `present row ;
  check_intent ~__context "the request is kept" `destroying row

(* Planted fault: the evaluation asks for no retry when a destroy is refused *)
let test_the_evaluation_asks_again_when_a_destroy_is_refused () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.GPU_partition.set_state_intent ~__context ~self:row ~value:`destroying ;
  Alcotest.check settled_or_retry "a retry is asked" `Retry
    (finish ~__context card
       ~read:(reads_in_turn [Ok (shows_the_row ())])
       ~write:(writes helper_refuses (ref []))
       ()
    ) ;
  Alcotest.(check bool) "the row is kept" true (row_exists ~__context row) ;
  let calls = ref [] in
  Alcotest.check settled_or_retry "the next evaluation settles" `Settled
    (finish ~__context card
       ~read:(reads_in_turn [Ok (shows_the_row ()); Ok (none_carved ())])
       ~write:(writes Reported calls) ()
    ) ;
  Alcotest.(check bool) "the row is deleted" false (row_exists ~__context row)

(* Planted fault: the evaluation finishes only a row that a request marked *)
let test_a_destroy_cut_short_by_a_restart_is_finished_by_the_evaluation () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  mark ~__context row ;
  let calls = ref [] in
  Alcotest.check settled_or_retry "the evaluation settles" `Settled
    (finish ~__context card
       ~read:(reads_in_turn [Ok (shows_the_row ()); Ok (none_carved ())])
       ~write:(writes Reported calls) ()
    ) ;
  Alcotest.(check bool) "the row is deleted" false (row_exists ~__context row)

(* Planted fault: a request is taken back while its destroy is under way *)
let test_the_cancel_is_refused_while_the_partition_is_being_destroyed () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  mark ~__context row ;
  ( match
      set_intent ~__context row ~value:`present ~read:reads_nothing
        ~write:writes_nothing ~hold:hold_never_taken
    with
  | () ->
      Alcotest.fail "the cancel was not refused"
  | exception Api_errors.Server_error (code, [_; reason; message])
    when String.equal code Api_errors.gpu_partition_request_refused ->
      Alcotest.(check string)
        "the reason" P.Create_reason.destroy_in_progress reason ;
      Alcotest.(check bool)
        "the message names the partition" true
        (Astring.String.is_infix
           ~affix:
             (Printf.sprintf "the partition %s is being destroyed"
                (Db.GPU_partition.get_uuid ~__context ~self:row)
             )
           message
        )
  ) ;
  check_intent ~__context "the request is kept" `destroying row

(* Planted fault: the request does not delete a row that is only pending *)
let test_intent_destroying_deletes_a_pending_row () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.GPU_partition.set_state ~__context ~self:row ~value:`pending ;
  set_intent ~__context row ~value:`destroying ~read:(reads shows_another)
    ~write:writes_nothing ~hold:holds ;
  Alcotest.(check bool) "the row is deleted" false (row_exists ~__context row)

(* Planted fault: a destroy cut short leaves the row asked of nobody *)
let test_a_plain_destroy_cut_short_is_finished_by_the_evaluation () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  ( match
      destroy ~__context ~self:row
        ~read:(reads_in_turn [Ok (shows_the_row ())])
        ~write:(writes (Incomplete "its GPU instance stayed") (ref []))
        ~hold:holds
    with
  | () ->
      Alcotest.fail "the destroy was not cut short"
  | exception Api_errors.Server_error _ ->
      ()
  ) ;
  let calls = ref [] in
  Alcotest.check settled_or_retry "the evaluation settles" `Settled
    (finish ~__context card
       ~read:(reads_in_turn [Ok (shows_the_row ()); Ok (none_carved ())])
       ~write:(writes Reported calls) ()
    ) ;
  Alcotest.(check bool) "the row is deleted" false (row_exists ~__context row)

(* Planted fault: a refused plain destroy gives back the state and not the intent *)
let test_a_refused_plain_destroy_gives_the_intent_back_and_books_again () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  ( match
      destroy ~__context ~self:row
        ~read:(reads_in_turn [Ok (shows_the_row ())])
        ~write:(writes helper_refuses (ref []))
        ~hold:holds
    with
  | () ->
      Alcotest.fail "the destroy was not refused"
  | exception Api_errors.Server_error _ ->
      ()
  ) ;
  check_intent ~__context "the intent is given back" `present row ;
  Alcotest.check
    (Alcotest_comparators.ref ())
    "a VGPU is booked on the row" row
    (books ~__context card row)

(* Planted fault: the evaluation does not mark the row before it writes to the card, so
   a request to take the destroy back is accepted while the card is written *)
let test_the_cancel_is_refused_while_the_evaluation_destroys_the_partition () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.GPU_partition.set_state_intent ~__context ~self:row ~value:`destroying ;
  let calls = ref [] in
  let cancel = ref None in
  let write ~held:_ ~__context:_ ~card:_ ~profile_id ~start =
    calls := !calls @ [(profile_id, start)] ;
    ( match
        set_intent ~__context row ~value:`present ~read:reads_nothing
          ~write:writes_nothing ~hold:hold_never_taken
      with
    | () ->
        cancel := Some "accepted"
    | exception Api_errors.Server_error (code, [_; reason; _])
      when String.equal code Api_errors.gpu_partition_request_refused ->
        cancel := Some reason
    ) ;
    Gpu_partition_probe.Reported
  in
  Alcotest.check settled_or_retry "the evaluation settles" `Settled
    (finish ~__context card
       ~read:(reads_in_turn [Ok (shows_the_row ()); Ok (none_carved ())])
       ~write ()
    ) ;
  Alcotest.(check (option string))
    "the cancel during the write is refused"
    (Some P.Create_reason.destroy_in_progress) !cancel ;
  Alcotest.check removed "the card's own profile id is written" [(47, 0)] !calls ;
  Alcotest.(check bool) "the row is deleted" false (row_exists ~__context row)

(* Planted fault: a destroy that the host's evaluation finished first, and that
   deleted the row, fails the call that had marked it *)
let test_a_destroy_that_the_evaluation_finished_first_is_not_a_failure () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  P.set_state_intent ~__context ~self:row ~value:`destroying ~forward:(fun () ->
      Db.GPU_partition.destroy ~__context ~self:row ;
      raise
        (Api_errors.Server_error
           (Api_errors.handle_invalid, ["GPU_partition"; Ref.string_of row])
        )
  ) ;
  Alcotest.(check bool) "the row is gone" false (row_exists ~__context row)

(* Planted fault: a row that is deleted before its turn ends the evaluation *)
let test_a_row_deleted_before_its_turn_is_skipped_without_a_retry () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let (_ : API.ref_GPU_partition) = make_row ~__context card in
  let (_ : API.ref_GPU_partition) =
    Test_common.make_gpu_partition ~__context ~pGPU:card.pgpu ~profile:"2g"
      ~placement_start:0L ~placement_size:2L ()
  in
  List.iter
    (fun self ->
      Db.GPU_partition.set_state_intent ~__context ~self ~value:`destroying
    )
    (Db.PGPU.get_partitions ~__context ~self:card.pgpu) ;
  let first, second =
    match Db.PGPU.get_partitions ~__context ~self:card.pgpu with
    | [first; second] ->
        (first, second)
    | rows ->
        Alcotest.failf "the card has %d rows, not two" (List.length rows)
  in
  let reads_first_and_deletes_the_second ~held:_ ~__context ~card:_ =
    if row_exists ~__context second then
      Db.GPU_partition.destroy ~__context ~self:second ;
    Ok (shows_the_row ())
  in
  let reads =
    let later = reads_in_turn [Ok (none_carved ())] in
    let first_read = ref true in
    fun ~held ~__context ~card ->
      if !first_read then (
        first_read := false ;
        reads_first_and_deletes_the_second ~held ~__context ~card
      ) else
        later ~held ~__context ~card
  in
  let calls = ref [] in
  Alcotest.check settled_or_retry "the evaluation settles" `Settled
    (finish ~__context card ~read:reads ~write:(writes Reported calls) ()) ;
  Alcotest.(check bool)
    "the first row is deleted" false
    (row_exists ~__context first) ;
  Alcotest.(check bool)
    "the second row is gone" false
    (row_exists ~__context second)

(* Planted fault: an evaluation that takes the hold as soon as a refused call releases
   it finds the row marked, because the give-back was written after the hold *)
let test_an_evaluation_between_a_refused_destroy_and_its_answer_does_not_take_the_row
    () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let evaluation_writes = ref [] in
  let hold_then_evaluate f =
    match f () with
    | () ->
        `Ran
    | exception e ->
        Alcotest.check settled_or_retry "the evaluation settles" `Settled
          (finish ~__context card ~read:reads_nothing
             ~write:(writes Gpu_partition_probe.Reported evaluation_writes)
             ()
          ) ;
        raise e
  in
  ( match
      destroy ~__context ~self:row
        ~read:(reads_in_turn [Ok (shows_the_row ())])
        ~write:(writes helper_refuses (ref []))
        ~hold:hold_then_evaluate
    with
  | () ->
      Alcotest.fail "the destroy was not refused"
  | exception Api_errors.Server_error _ ->
      ()
  ) ;
  Alcotest.check removed "the evaluation wrote nothing" [] !evaluation_writes ;
  check_state ~__context "the row is present" `present row ;
  check_intent ~__context "the row is not asked to be destroyed" `present row

(* Planted fault: a destroy whose hold is busy past its bound writes the mark before
   it is refused *)
let test_a_destroy_that_waits_past_the_hold_bound_writes_nothing () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  check_refused ~__context "a hold busy past its bound"
    Api_errors.other_operation_in_progress
    [
      "host"
    ; Ref.string_of card.host
    ; "apply_gpu_partitioning"
    ; Ref.string_of Ref.null
    ]
    row
    (fun () ->
      destroy ~__context ~self:row ~read:reads_nothing ~write:writes_nothing
        ~hold:(fun _ -> `Busy
      )
    ) ;
  check_state ~__context "the state is as it was" `present row ;
  check_intent ~__context "the intent is as it was" `present row

(* Planted fault: a setter call whose hold is busy past its bound drops the request *)
let test_a_setter_call_that_waits_past_the_hold_bound_keeps_the_request () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  set_intent ~__context row ~value:`destroying ~read:reads_nothing
    ~write:writes_nothing ~hold:(fun _ -> `Busy
  ) ;
  check_state ~__context "the state is as it was" `present row ;
  check_intent ~__context "the request is stored" `destroying row ;
  let calls = ref [] in
  Alcotest.check settled_or_retry "a later evaluation settles" `Settled
    (finish ~__context card
       ~read:(reads_in_turn [Ok (shows_the_row ()); Ok (none_carved ())])
       ~write:(writes Gpu_partition_probe.Reported calls)
       ()
    ) ;
  Alcotest.(check bool) "the row is deleted" false (row_exists ~__context row)

(* Planted fault: the host destroys the row as a plain destroy does, and not as the
   request says, so that a cancel between the store and the take is lost *)
let test_a_cancel_between_the_setters_store_and_the_card_hosts_take_is_kept () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  P.set_state_intent ~__context ~self:row ~value:`destroying ~forward:(fun () ->
      P.set_state_intent ~__context ~self:row ~value:`present
        ~forward:(fun () -> Alcotest.fail "a cancel is not forwarded"
      ) ;
      destroy_on_request ~__context row ~read:reads_nothing
        ~write:writes_nothing ~hold:holds
  ) ;
  Alcotest.(check bool) "the row is kept" true (row_exists ~__context row) ;
  check_state ~__context "the state is present" `present row ;
  check_intent ~__context "the cancel is kept" `present row

(* Planted fault: the host that carries out the request destroys a row whose GPU is
   gone with no row left to find *)
let test_a_request_on_a_row_whose_card_is_gone_deletes_the_row () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.PGPU.destroy ~__context ~self:card.pgpu ;
  set_intent ~__context row ~value:`destroying ~read:reads_nothing
    ~write:writes_nothing ~hold:hold_never_taken ;
  Alcotest.(check bool) "the row is deleted" false (row_exists ~__context row)

(* Planted fault: a failure other than a refusal ends the pass for the rows after it *)
let test_a_failure_of_one_row_does_not_stop_the_others () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let (_ : API.ref_GPU_partition) = make_row ~__context card in
  let (_ : API.ref_GPU_partition) =
    Test_common.make_gpu_partition ~__context ~pGPU:card.pgpu ~profile:"2g"
      ~placement_start:0L ~placement_size:2L ()
  in
  let rows = Db.PGPU.get_partitions ~__context ~self:card.pgpu in
  List.iter
    (fun self ->
      Db.GPU_partition.set_state_intent ~__context ~self ~value:`destroying
    )
    rows ;
  let first_read = ref true in
  let later = reads_in_turn [Ok (none_carved ())] in
  let reads ~held ~__context ~card =
    if !first_read then (
      first_read := false ;
      failwith "the read failed"
    ) else
      later ~held ~__context ~card
  in
  Alcotest.check settled_or_retry "a retry is asked" `Retry
    (finish ~__context card ~read:reads ~write:writes_nothing ()) ;
  let left = List.filter (row_exists ~__context) rows in
  match left with
  | [self] ->
      check_state ~__context "the row that failed keeps its mark" `destroying
        self
  | [] | _ :: _ :: _ ->
      Alcotest.fail "one row is finished and one is kept"

(* Planted fault: the setter stores a request on a row whose destroy is under way, so
   that the destroy's give-back can erase it while the caller is told the
   request is made *)
let test_the_setter_is_refused_while_the_partition_is_being_destroyed () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  mark ~__context row ;
  Db.GPU_partition.set_state_intent ~__context ~self:row ~value:`present ;
  ( match
      set_intent ~__context row ~value:`destroying ~read:reads_nothing
        ~write:writes_nothing ~hold:hold_never_taken
    with
  | () ->
      Alcotest.fail "the setter was not refused"
  | exception Api_errors.Server_error (code, [_; reason; _])
    when String.equal code Api_errors.gpu_partition_request_refused ->
      Alcotest.(check string)
        "the reason" P.Create_reason.destroy_in_progress reason
  ) ;
  check_intent ~__context "nothing was stored" `present row

(* Planted fault: the host that carries out the request deletes a row whose GPU is gone
   although the request was taken back meanwhile *)
let test_a_cancel_before_a_stored_request_reaches_a_row_whose_card_is_gone_keeps_the_row
    () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  P.set_state_intent ~__context ~self:row ~value:`destroying ~forward:(fun () ->
      P.set_state_intent ~__context ~self:row ~value:`present
        ~forward:(fun () -> Alcotest.fail "a cancel is not forwarded"
      ) ;
      Db.PGPU.destroy ~__context ~self:card.pgpu ;
      destroy_on_request ~__context row ~read:reads_nothing
        ~write:writes_nothing ~hold:hold_never_taken
  ) ;
  Alcotest.(check bool) "the row is kept" true (row_exists ~__context row) ;
  check_intent ~__context "the cancel is kept" `present row

(* The setter with the request [value], where nothing is read or written *)
let set_intent_nowhere ~__context row ~value =
  set_intent ~__context row ~value ~read:reads_nothing ~write:writes_nothing
    ~hold:hold_never_taken

(* Planted fault: a booking is admitted on a partition that is disabled *)
let test_a_booking_on_a_disabled_partition_is_refused_and_its_vm_stays () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let vgpu = use ~__context card row in
  set_intent_nowhere ~__context row ~value:`disabled ;
  ( match books ~__context card row with
  | _ ->
      Alcotest.fail "the booking was not refused"
  | exception Api_errors.Server_error (code, [_; reason; message])
    when String.equal code Api_errors.gpu_partition_request_refused ->
      Alcotest.(check string)
        "the reason" P.Create_reason.partition_disabled reason ;
      Alcotest.(check bool)
        "the message names the partition and the way out" true
        (Astring.String.is_infix
           ~affix:
             (Printf.sprintf "the partition %s is disabled"
                (Db.GPU_partition.get_uuid ~__context ~self:row)
             )
           message
        && Astring.String.is_infix ~affix:"state intent to present" message
        )
  ) ;
  Alcotest.check
    (Alcotest_comparators.ref ())
    "the VGPU stays on the partition" row
    (Db.VGPU.get_resident_on_partition ~__context ~self:vgpu) ;
  check_intent ~__context "the intent is kept" `disabled row

(* Planted fault: the evaluation finds a disabled row to destroy *)
let test_a_disabled_partition_is_not_destroyed_when_its_vm_stops () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let vgpu = use ~__context card row in
  set_intent_nowhere ~__context row ~value:`disabled ;
  Db.VGPU.destroy ~__context ~self:vgpu ;
  let wakes = ref 0 in
  P.set_evaluation_waker (fun () -> incr wakes) ;
  Fun.protect
    ~finally:(fun () -> P.set_evaluation_waker ignore)
    (fun () -> P.wake_evaluation_if_waiting ~__context) ;
  Alcotest.(check int) "the evaluation is not asked for" 0 !wakes ;
  Alcotest.check settled_or_retry "nothing is owed" `Settled
    (finish ~__context card ~read:reads_nothing ~write:writes_nothing ()) ;
  Alcotest.(check bool) "the row is kept" true (row_exists ~__context row) ;
  check_intent ~__context "the intent is kept" `disabled row

(* Planted fault: a request to present is refused on a disabled partition *)
let test_intent_present_takes_a_disabled_partition_back_and_books_again () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  set_intent_nowhere ~__context row ~value:`disabled ;
  set_intent_nowhere ~__context row ~value:`present ;
  check_intent ~__context "the intent is present" `present row ;
  Alcotest.check
    (Alcotest_comparators.ref ())
    "a VGPU is booked on the row" row
    (books ~__context card row)

(* Planted fault: a stored request to destroy stays when the partition is
   disabled *)
let test_a_stored_request_changed_to_disabled_is_not_destroyed () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context ~host:(Helpers.get_localhost ~__context) () in
  let row = make_row ~__context card in
  let vgpu = use ~__context card row in
  set_intent_nowhere ~__context row ~value:`destroying ;
  set_intent_nowhere ~__context row ~value:`disabled ;
  check_intent ~__context "the request is taken back" `disabled row ;
  Db.VGPU.destroy ~__context ~self:vgpu ;
  Alcotest.check settled_or_retry "nothing is owed" `Settled
    (finish ~__context card ~read:reads_nothing ~write:writes_nothing ()) ;
  Alcotest.(check bool) "the row is kept" true (row_exists ~__context row)

(* Planted fault: the change to disabled does not check that the partition is
   being destroyed *)
let test_the_change_to_disabled_is_refused_while_the_partition_is_being_destroyed
    () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  mark ~__context row ;
  Db.GPU_partition.set_state_intent ~__context ~self:row ~value:`present ;
  ( match set_intent_nowhere ~__context row ~value:`disabled with
  | () ->
      Alcotest.fail "the change was not refused"
  | exception Api_errors.Server_error (code, [_; reason; _])
    when String.equal code Api_errors.gpu_partition_request_refused ->
      Alcotest.(check string)
        "the reason" P.Create_reason.destroy_in_progress reason
  ) ;
  check_intent ~__context "nothing was stored" `present row

(* Planted fault: the whole-card scope refuses the change to disabled *)
let test_the_change_to_disabled_is_allowed_under_the_whole_card_scope () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Test_gpu_partition_helper.with_write_scope Xapi_globs.Whole_card (fun () ->
      set_intent_nowhere ~__context row ~value:`disabled
  ) ;
  check_intent ~__context "the intent is disabled" `disabled row

(* Planted fault: a refused plain destroy gives back present for a disabled row *)
let test_a_refused_plain_destroy_of_a_disabled_partition_gives_disabled_back ()
    =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.GPU_partition.set_state_intent ~__context ~self:row ~value:`disabled ;
  let calls = ref [] in
  ( match
      destroy ~__context ~self:row
        ~read:(reads_in_turn [Ok (shows_the_row ())])
        ~write:(writes helper_refuses calls)
        ~hold:holds
    with
  | () ->
      Alcotest.fail "the destroy was not refused"
  | exception Api_errors.Server_error _ ->
      ()
  ) ;
  Alcotest.check removed "the card was written once" [(47, 0)] !calls ;
  check_intent ~__context "the intent is given back" `disabled row

(* Planted fault: a request to destroy a disabled partition is not stored *)
let test_intent_destroying_on_an_unused_disabled_partition_is_destroyed_in_the_call
    () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  set_intent_nowhere ~__context row ~value:`disabled ;
  let calls = ref [] in
  set_intent ~__context row ~value:`destroying
    ~read:(reads_in_turn [Ok (shows_the_row ()); Ok (none_carved ())])
    ~write:(writes Reported calls) ~hold:holds ;
  Alcotest.check removed "the card's own profile id is written" [(47, 0)] !calls ;
  Alcotest.(check bool) "the row is deleted" false (row_exists ~__context row)

(* Planted fault: the host that carries out the request takes a row that was
   changed to disabled meanwhile *)
let test_a_change_to_disabled_between_a_forwarded_request_and_the_card_hosts_take_keeps_the_row
    () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  P.set_state_intent ~__context ~self:row ~value:`destroying ~forward:(fun () ->
      P.set_state_intent ~__context ~self:row ~value:`disabled
        ~forward:(fun () ->
          Alcotest.fail "a change to disabled is not forwarded"
      ) ;
      destroy_on_request ~__context row ~read:reads_nothing
        ~write:writes_nothing ~hold:holds
  ) ;
  Alcotest.(check bool) "the row is kept" true (row_exists ~__context row) ;
  check_state ~__context "the state is present" `present row ;
  check_intent ~__context "the change is kept" `disabled row

(* Planted fault: the host that carries out the request deletes a row whose GPU is
   gone although the partition was disabled meanwhile *)
let test_a_change_to_disabled_before_a_stored_request_reaches_a_row_whose_card_is_gone_keeps_the_row
    () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  P.set_state_intent ~__context ~self:row ~value:`destroying ~forward:(fun () ->
      P.set_state_intent ~__context ~self:row ~value:`disabled
        ~forward:(fun () ->
          Alcotest.fail "a change to disabled is not forwarded"
      ) ;
      Db.PGPU.destroy ~__context ~self:card.pgpu ;
      destroy_on_request ~__context row ~read:reads_nothing
        ~write:writes_nothing ~hold:hold_never_taken
  ) ;
  Alcotest.(check bool) "the row is kept" true (row_exists ~__context row) ;
  check_intent ~__context "the change is kept" `disabled row

(* Planted fault: the forwarder sends a change to disabled to the GPU's host *)
let test_the_forwarder_does_not_forward_a_change_to_disabled () =
  let __context = Test_common.make_test_database () in
  (* the card is on a host other than the coordinator: a call that was forwarded
     would fail *)
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Api_server_common.Forwarder.GPU_partition.set_state_intent ~__context
    ~self:row ~value:`disabled ;
  check_intent ~__context "the intent is disabled" `disabled row

(* The coordinator's mark is a compare-and-set: a writer that came between the
   card host's read and the mark is not overwritten. Planted fault: the
   coordinator marks without comparing what the host read *)
let test_a_mark_refused_because_the_intent_changed_since_it_was_read_leaves_the_row_to_the_writer
    () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.GPU_partition.set_state_intent ~__context ~self:row ~value:`destroying ;
  let cancelled_first ~__context ~self before =
    Db.GPU_partition.set_state_intent ~__context ~self ~value:`present ;
    P.mark_on_coordinator ~__context ~self before
  in
  let calls = ref [] in
  destroy_on_request_with_mark ~mark:cancelled_first ~__context row
    ~read:(reads shows_the_row) ~write:(writes Reported calls) ~hold:holds ;
  Alcotest.check removed "nothing is written to the card" [] !calls ;
  check_state ~__context "the row is not marked" `present row ;
  check_intent ~__context "the cancel stands" `present row

(* Planted fault: a plain destroy that is beaten uses its first read again *)
let test_a_plain_destroy_whose_row_changed_before_its_mark_reads_it_again_and_gives_back_the_newer_request
    () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let first = ref true in
  let request_stored_first ~__context ~self before =
    if !first then (
      first := false ;
      Db.GPU_partition.set_state_intent ~__context ~self ~value:`destroying
    ) ;
    P.mark_on_coordinator ~__context ~self before
  in
  Alcotest.check_raises "the card is not read"
    (helper_unavailable ~__context card "card_not_read" "not read") (fun () ->
      destroy_with_mark ~mark:request_stored_first ~__context ~self:row
        ~read:(reads_in_turn [Error "not read"])
        ~write:writes_nothing ~hold:holds
  ) ;
  check_state ~__context "the mark is given back" `present row ;
  check_intent ~__context "the request stored meanwhile stays" `destroying row

(* Planted fault: the coordinator marks a row that a VGPU uses *)
let test_a_mark_of_a_row_a_vgpu_uses_is_refused_with_the_vm () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let vm = Test_common.make_vm ~__context () in
  let _vgpu =
    Test_common.make_vgpu ~__context ~vM:vm ~resident_on:card.pgpu
      ~resident_on_partition:row ()
  in
  Alcotest.check_raises "the coordinator refuses the mark"
    Api_errors.(
      Server_error
        (gpu_partition_in_use_by_vm, [Ref.string_of row; Ref.string_of vm])
    )
    (fun () ->
      let (_ : bool) =
        P.mark_destroying ~__context ~self:row ~expected_state:`present
          ~expected_state_intent:`present
      in
      ()
    ) ;
  check_state ~__context "the row is as it was" `present row ;
  check_intent ~__context "the intent is as it was" `present row

(* Planted fault: a plain destroy that loses three times is dropped without a
   refusal *)
let test_a_plain_destroy_that_loses_the_race_three_times_is_refused_as_busy () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let marks = ref 0 in
  let always_beaten ~__context:_ ~self:_ _before = incr marks ; false in
  check_refused ~__context "a destroy that is beaten each time"
    Api_errors.other_operation_in_progress
    [
      "host"
    ; Ref.string_of card.host
    ; "apply_gpu_partitioning"
    ; Ref.string_of Ref.null
    ]
    row
    (fun () ->
      destroy_with_mark ~mark:always_beaten ~__context ~self:row
        ~read:(reads shows_the_row) ~write:writes_nothing ~hold:holds
    ) ;
  Alcotest.(check int) "the mark is asked three times" 3 !marks ;
  check_state ~__context "the row is as it was" `present row ;
  check_intent ~__context "the intent is as it was" `present row

(* On the coordinator the card host's mark is the coordinator's own function:
   no call goes through the API, which a unit test has no session for. Planted
   fault: the card host always calls the API, even on the coordinator *)
let test_the_card_hosts_take_on_the_coordinators_own_card_calls_no_api () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.GPU_partition.set_state_intent ~__context ~self:row ~value:`destroying ;
  Alcotest.(check bool)
    "the row is marked" true
    (P.mark_on_coordinator ~__context ~self:row
       {P.state= `present; intent= `destroying}
    ) ;
  check_state ~__context "the row is destroying" `destroying row

(* Planted fault: the give-back writes the state before the intent, so that the
   row is not [destroying] between the two writes, when a cancel on the
   coordinator would be accepted *)
let test_the_give_back_keeps_the_row_destroying_between_its_writes () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.GPU_partition.set_state_intent ~__context ~self:row ~value:`destroying ;
  let before = {P.state= `present; intent= `destroying} in
  let (_ : bool) = P.mark_on_coordinator ~__context ~self:row before in
  let refused = ref [] in
  P.give_back
    ~between:(fun () ->
      (* the check of the cancel and of the setter, which takes no lock *)
      match P.assert_not_destroying ~__context ~self:row with
      | () ->
          refused := "accepted" :: !refused
      | exception Api_errors.Server_error (code, [_; reason; _])
        when String.equal code Api_errors.gpu_partition_request_refused ->
          refused := reason :: !refused
    )
    ~__context ~self:row before ;
  Alcotest.(check (list string))
    "the row is refused between the writes, as destroying"
    [P.Create_reason.destroy_in_progress]
    !refused ;
  check_state ~__context "the state is given back" `present row ;
  check_intent ~__context "the request stored before the mark stays" `destroying
    row

(* Planted fault: the host's take lets the refusal of a mark for a partition
   that a VM books meanwhile escape *)
let test_a_vgpu_booked_between_the_check_and_the_mark_leaves_the_row_untaken ()
    =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.GPU_partition.set_state_intent ~__context ~self:row ~value:`destroying ;
  let booked_first ~__context ~self before =
    let (_ : API.ref_VGPU) = use ~__context card row in
    P.mark_on_coordinator ~__context ~self before
  in
  Alcotest.check settled_or_retry "the row waits: nothing is refused" `Settled
    (P.finish_owed_destroys ~mark:booked_first ~held:() ~__context
       ~host:card.host ~read:reads_nothing ~write:writes_nothing
       ~card_occupied:nothing_runs
    ) ;
  check_state ~__context "the row is not marked" `present row ;
  check_intent ~__context "the request stays" `destroying row

(* Planted fault: a failure of the call for the mark is not counted as a
   failure of the pass *)
let test_a_failed_call_for_the_mark_is_asked_again () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.GPU_partition.set_state_intent ~__context ~self:row ~value:`destroying ;
  let no_answer ~__context:_ ~self:_ _before = failwith "no answer" in
  Alcotest.check settled_or_retry "the pass asks again" `Retry
    (P.finish_owed_destroys ~mark:no_answer ~held:() ~__context ~host:card.host
       ~read:reads_nothing ~write:writes_nothing ~card_occupied:nothing_runs
    ) ;
  check_state ~__context "the row is not marked" `present row ;
  check_intent ~__context "the request stays" `destroying row

(* A change to disabled that came between the card host's read and the mark is
   not overwritten either. Planted fault: the coordinator treats a row that was
   disabled since it was read as still asked to be destroyed *)
let test_a_mark_refused_because_the_row_was_disabled_since_it_was_read_leaves_it_disabled
    () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.GPU_partition.set_state_intent ~__context ~self:row ~value:`destroying ;
  let disabled_first ~__context ~self before =
    Db.GPU_partition.set_state_intent ~__context ~self ~value:`disabled ;
    P.mark_on_coordinator ~__context ~self before
  in
  let calls = ref [] in
  destroy_on_request_with_mark ~mark:disabled_first ~__context row
    ~read:(reads shows_the_row) ~write:(writes Reported calls) ~hold:holds ;
  Alcotest.check removed "nothing is written to the card" [] !calls ;
  check_state ~__context "the row is not marked" `present row ;
  check_intent ~__context "the row stays disabled" `disabled row

let test =
  [
    ("test_partitions_of_pgpu", `Quick, test_partitions_of_pgpu)
  ; ("test_resident_vgpus", `Quick, test_resident_vgpus)
  ; ("test_scheduled_vgpus", `Quick, test_scheduled_vgpus)
  ; ("resolve_ref: live", `Quick, test_live)
  ; ("resolve_ref: unbound", `Quick, test_unbound)
  ; ("resolve_ref: destroyed partition", `Quick, test_destroyed_partition)
  ; ("resolve_ref: destroyed card", `Quick, test_destroyed_card)
  ; ("resolve_ref: wrong host", `Quick, test_wrong_host)
  ; ("clear_destroyed_refs: run by the GC", `Quick, test_clear_is_scheduled)
  ; ( "clear_destroyed_refs: clears the reference, keeps the VGPU"
    , `Quick
    , test_clear_keeps_the_vgpu
    )
  ; ( "clear_destroyed_refs: leaves the rest alone"
    , `Quick
    , test_clear_leaves_the_rest_alone
    )
  ; ("clear_destroyed_refs: fleet scale", `Quick, test_clear_at_fleet_scale)
  ; ("gc_GPU_partitions: run by the GC", `Quick, test_sweep_is_scheduled)
  ; ( "gc_GPU_partitions: destroys only the partitions of a card that is gone"
    , `Quick
    , test_sweep_destroys_the_partitions_of_a_card_gone
    )
  ; ( "gc_GPU_partitions: a gone card's row a VGPU references goes in one pass"
    , `Quick
    , test_sweep_destroys_a_referenced_row_in_one_pass
    )
  ; ( "Reserve: refuses a partition on another card"
    , `Quick
    , test_reserve_refuses_another_card
    )
  ; ( "Reserve: refuses a destroyed partition"
    , `Quick
    , test_reserve_refuses_destroyed
    )
  ; ( "Destroy: whole-card refuses destroying a free partition on a card where \
       a VM runs"
    , `Quick
    , test_destroy_whole_card_refuses_a_busy_card
    )
  ; ( "Destroy: whole-card answers the observation's own refusal on a busy card"
    , `Quick
    , test_destroy_whole_card_answers_the_observations_own_refusal
    )
  ; ( "Destroy: targeted destroys a free partition on a card where a VM runs"
    , `Quick
    , test_destroy_targeted_allows_a_busy_card
    )
  ; ( "Destroy: whole-card destroys a free partition on a card where no VM runs"
    , `Quick
    , test_destroy_whole_card_destroys_where_no_vm_runs
    )
  ; ( "Destroy: whole-card refuses a VM on the partition itself as in use"
    , `Quick
    , test_destroy_whole_card_refuses_the_partitions_own_vm_as_in_use
    )
  ; ("Write scope: targeted is the default", `Quick, test_write_scope_default)
  ; ( "Write scope: the value targeted parses"
    , `Quick
    , test_write_scope_targeted_parses
    )
  ; ( "Write scope: the value whole-card parses"
    , `Quick
    , test_write_scope_whole_card_parses
    )
  ; ( "Write scope: an unknown key value falls back to targeted"
    , `Quick
    , test_write_scope_unknown_value
    )
  ; ("occupants", `Quick, test_occupants)
  ; ("card_gone_row_is_deleted_on_coordinator", `Quick, test_destroy_card_gone)
  ; ("row_not_shown_is_deleted", `Quick, test_destroy_row_not_shown)
  ; ("none_carved_card_deletes_the_row", `Quick, test_destroy_card_none_carved)
  ; ( "not_applicable_card_deletes_the_row"
    , `Quick
    , test_destroy_card_not_applicable
    )
  ; ( "withheld_partition_is_recorded_after_delete"
    , `Quick
    , test_destroy_records_withheld
    )
  ; ( "withheld_partition_stays_unrecorded_after_delete_on_a_disabled_card"
    , `Quick
    , test_destroy_records_nothing_on_a_card_whose_request_is_disabled
    )
  ; ( "withheld_partition_stays_unrecorded_after_the_last_row_of_an_inherited_card"
    , `Quick
    , test_destroy_of_the_last_row_records_nothing_on_an_inherited_card
    )
  ; ( "row_with_live_occupant_is_refused_and_kept"
    , `Quick
    , test_destroy_live_occupant
    )
  ; ( "row_with_two_occupants_lists_each_vm_as_a_parameter"
    , `Quick
    , test_destroy_two_occupants
    )
  ; ("unreadable_card_is_refused_and_kept", `Quick, test_destroy_unreadable)
  ; ( "held_back_start_sync_is_refused"
    , `Quick
    , test_destroy_start_sync_held_back
    )
  ; ("hold_busy_past_bound_is_refused", `Quick, test_destroy_hold_busy)
  ; ("rolling_upgrade_is_refused", `Quick, test_destroy_rolling_upgrade)
  ; ( "mixed_platform_versions_are_refused"
    , `Quick
    , test_destroy_mixed_platform_versions
    )
  ; ( "shown_partition_on_a_gpu_without_vfs_is_destroyed_and_the_row_deleted"
    , `Quick
    , test_destroy_shown_without_vfs
    )
  ; ( "shown_partition_on_a_gpu_without_sriov_is_refused_and_kept"
    , `Quick
    , test_destroy_shown_without_sriov
    )
  ; ( "shown_partition_with_a_changing_vf_count_is_refused_and_kept"
    , `Quick
    , test_destroy_shown_with_a_changing_vf_count
    )
  ; ( "shown_partition_with_a_pending_mode_is_refused_and_kept"
    , `Quick
    , test_destroy_shown_with_a_pending_mode
    )
  ; ( "marked_row_stays_destroying_when_the_destroy_is_partly_done"
    , `Quick
    , test_destroy_partly_done_stays_destroying
    )
  ; ( "marked_row_stays_destroying_when_the_outcome_is_unknown"
    , `Quick
    , test_destroy_unknown_outcome_stays_destroying
    )
  ; ("vf_enable_is_not_built_by_destroy", `Quick, test_exec_vf_enable)
  ; ("divide_is_not_built_by_destroy", `Quick, test_exec_divide)
  ; ("restore_is_not_built_by_destroy", `Quick, test_exec_restore)
  ; ("undivide_is_not_built_by_destroy", `Quick, test_exec_undivide)
  ; ("contradiction_is_refused_and_kept", `Quick, test_destroy_contradiction)
  ; ( "unreadable_partitions_are_refused_and_kept"
    , `Quick
    , test_destroy_partitions_unreadable
    )
  ; ( "no_sriov_deletes_the_row"
    , `Quick
    , deletes_the_row_despite Order.No_sriov no_sriov
    )
  ; ( "unreadable_mode_deletes_the_row"
    , `Quick
    , deletes_the_row_despite Order.Mode_unreadable mode_unreadable
    )
  ; ( "not_divisible_deletes_the_row"
    , `Quick
    , deletes_the_row_despite Order.Not_divisible not_divisible
    )
  ; ( "pending_mode_deletes_the_row"
    , `Quick
    , deletes_the_row_despite Order.Mode_pending mode_pending
    )
  ; ( "another_partition_on_a_gpu_without_vfs_deletes_the_row"
    , `Quick
    , deletes_the_row_while_holding holds_another_partition
    )
  ; ( "on_card_partition_is_destroyed_then_row_deleted"
    , `Quick
    , test_destroy_on_card
    )
  ; ( "a_destroy_stores_the_remaining_profiles_that_the_read_after_it_shows"
    , `Quick
    , test_destroy_stores_the_remaining_profiles_that_the_read_after_it_shows
    )
  ; ( "a_refused_destroy_stores_the_profile_sets_its_read_shows"
    , `Quick
    , test_a_refused_destroy_stores_the_profile_sets_its_read_shows
    )
  ; ( "row_is_destroying_before_the_card_step"
    , `Quick
    , test_destroy_marks_before_card_step
    )
  ; ( "row_deleted_on_verb_report_before_re_read"
    , `Quick
    , test_destroy_deletes_before_re_read
    )
  ; ( "re_read_failure_after_reported_destroy_still_deletes_row"
    , `Quick
    , test_destroy_re_read_fails
    )
  ; ( "re_read_that_raises_after_reported_destroy_still_deletes_row"
    , `Quick
    , test_destroy_re_read_raises
    )
  ; ( "withheld_partition_is_recorded_after_on_card_destroy"
    , `Quick
    , test_destroy_on_card_records_withheld
    )
  ; refusal_gives_the_row_back "verb_refuses_in_use_row_back_to_present"
      (In_use "a vGPU runs on it")
  ; refusal_gives_the_row_back
      "missing_write_verb_is_refused_row_back_to_present" No_write_verb
  ; refusal_gives_the_row_back
      "driver_below_floor_is_refused_row_back_to_present"
      (Driver_too_old "595.79")
  ; refusal_gives_the_row_back "expect_mismatch_is_refused_row_back_to_present"
      (Expect_mismatch "another partition is there")
  ; refusal_gives_the_row_back "gpu_lock_refused_row_back_to_present"
      (Lock_refused "the lock stayed busy")
  ; ( "partly_done_keeps_row_destroying_and_says_incomplete"
    , `Quick
    , test_destroy_partly_done
    )
  ; ( "unknown_outcome_keeps_row_destroying"
    , `Quick
    , test_destroy_unknown_outcome
    )
  ; ( "unknown_outcome_with_partition_still_shown_keeps_row_destroying"
    , `Quick
    , test_destroy_unknown_outcome_partition_still_shown
    )
  ; ( "unknown_outcome_then_good_read_without_partition_deletes_row"
    , `Quick
    , test_destroy_unknown_outcome_partition_gone
    )
  ; ( "recall_on_destroying_row_whose_partition_is_gone_deletes_it"
    , `Quick
    , test_destroy_recall_partition_gone
    )
  ; ( "recall_on_destroying_row_retries_the_card_step"
    , `Quick
    , test_destroy_recall_retries
    )
  ; ( "hold_busy_writes_no_mark"
    , `Quick
    , test_destroy_hold_busy_leaves_the_row_as_it_was
    )
  ; ( "the setter with partitioning not active keeps the request"
    , `Quick
    , test_the_setter_with_partitioning_not_active_keeps_the_request
    )
  ; ( "a destroy the coordinator cannot forward leaves the row as it was"
    , `Quick
    , test_a_destroy_the_coordinator_cannot_forward_leaves_the_row_as_it_was
    )
  ; ("lock_engaged_destroy_proceeds", `Quick, test_destroy_lock_engaged_proceeds)
  ; ( "lock_not_engaged_refuses_and_present_row_stays_present"
    , `Quick
    , test_destroy_lock_not_engaged_present
    )
  ; ( "lock_not_engaged_refuses_and_pending_row_stays_pending"
    , `Quick
    , test_destroy_lock_not_engaged_pending
    )
  ; ( "the setter whose forward raises host_offline keeps the request"
    , `Quick
    , test_the_setter_whose_forward_raises_host_offline_keeps_the_request
    )
  ; ( "the setter stores the request on a pending row without marking it"
    , `Quick
    , test_the_setter_stores_the_request_on_a_pending_row_without_marking_it
    )
  ; ( "recall_after_incomplete_that_finds_busy_hold_keeps_destroying"
    , `Quick
    , test_recall_after_incomplete_finds_busy_hold
    )
  ; ( "recall_after_unknown_outcome_with_failed_entry_read_keeps_destroying"
    , `Quick
    , test_recall_after_unknown_outcome_failed_entry_read
    )
  ; ( "entry_read_failure_restores_present"
    , `Quick
    , test_destroy_entry_read_failure_restores_present
    )
  ; ( "intent destroying on a used partition is stored, then destroyed after \
       the VM stops"
    , `Quick
    , test_intent_destroying_on_a_used_partition_is_stored_then_destroyed_after_the_vm_stops
    )
  ; ( "the evaluation leaves a stored request while a VM uses the partition"
    , `Quick
    , test_the_evaluation_leaves_a_stored_request_while_a_vm_uses_the_partition
    )
  ; ( "a booking on a partition asked to be destroyed is refused"
    , `Quick
    , test_a_booking_on_a_partition_asked_to_be_destroyed_is_refused
    )
  ; ( "intent present takes a stored request back and books again"
    , `Quick
    , test_intent_present_takes_a_stored_request_back_and_books_again
    )
  ; ( "intent destroying on an unused partition is destroyed in the call"
    , `Quick
    , test_intent_destroying_on_an_unused_partition_is_destroyed_in_the_call
    )
  ; ( "intent destroying is refused under the whole-card scope"
    , `Quick
    , test_intent_destroying_is_refused_under_the_whole_card_scope
    )
  ; ( "whole-card waits while another VM runs on the card"
    , `Quick
    , test_whole_card_waits_while_another_vm_runs_on_the_card
    )
  ; ( "whole-card destroys once the card is free"
    , `Quick
    , test_whole_card_destroys_once_the_card_is_free
    )
  ; ( "a refused destroy of the request keeps the request"
    , `Quick
    , test_a_refused_destroy_of_the_request_keeps_the_request
    )
  ; ( "the evaluation asks again when a destroy is refused"
    , `Quick
    , test_the_evaluation_asks_again_when_a_destroy_is_refused
    )
  ; ( "a destroy cut short by a restart is finished by the evaluation"
    , `Quick
    , test_a_destroy_cut_short_by_a_restart_is_finished_by_the_evaluation
    )
  ; ( "the cancel is refused while the partition is being destroyed"
    , `Quick
    , test_the_cancel_is_refused_while_the_partition_is_being_destroyed
    )
  ; ( "intent destroying deletes a pending row"
    , `Quick
    , test_intent_destroying_deletes_a_pending_row
    )
  ; ( "a plain destroy cut short is finished by the evaluation"
    , `Quick
    , test_a_plain_destroy_cut_short_is_finished_by_the_evaluation
    )
  ; ( "a refused plain destroy gives the intent back and books again"
    , `Quick
    , test_a_refused_plain_destroy_gives_the_intent_back_and_books_again
    )
  ; ( "the cancel is refused while the evaluation destroys the partition"
    , `Quick
    , test_the_cancel_is_refused_while_the_evaluation_destroys_the_partition
    )
  ; ( "a destroy that the evaluation finished first is not a failure"
    , `Quick
    , test_a_destroy_that_the_evaluation_finished_first_is_not_a_failure
    )
  ; ( "a row deleted before its turn is skipped without a retry"
    , `Quick
    , test_a_row_deleted_before_its_turn_is_skipped_without_a_retry
    )
  ; ( "an evaluation between a refused destroy and its answer does not take \
       the row"
    , `Quick
    , test_an_evaluation_between_a_refused_destroy_and_its_answer_does_not_take_the_row
    )
  ; ( "a destroy that waits past the hold bound writes nothing"
    , `Quick
    , test_a_destroy_that_waits_past_the_hold_bound_writes_nothing
    )
  ; ( "a setter call that waits past the hold bound keeps the request"
    , `Quick
    , test_a_setter_call_that_waits_past_the_hold_bound_keeps_the_request
    )
  ; ( "a cancel between the setter's store and the card host's take is kept"
    , `Quick
    , test_a_cancel_between_the_setters_store_and_the_card_hosts_take_is_kept
    )
  ; ( "a request on a row whose card is gone deletes the row"
    , `Quick
    , test_a_request_on_a_row_whose_card_is_gone_deletes_the_row
    )
  ; ( "a failure of one row does not stop the others"
    , `Quick
    , test_a_failure_of_one_row_does_not_stop_the_others
    )
  ; ( "the setter is refused while the partition is being destroyed"
    , `Quick
    , test_the_setter_is_refused_while_the_partition_is_being_destroyed
    )
  ; ( "a booking on a disabled partition is refused and its VM stays"
    , `Quick
    , test_a_booking_on_a_disabled_partition_is_refused_and_its_vm_stays
    )
  ; ( "a disabled partition is not destroyed when its VM stops"
    , `Quick
    , test_a_disabled_partition_is_not_destroyed_when_its_vm_stops
    )
  ; ( "intent present takes a disabled partition back and books again"
    , `Quick
    , test_intent_present_takes_a_disabled_partition_back_and_books_again
    )
  ; ( "a stored request changed to disabled is not destroyed"
    , `Quick
    , test_a_stored_request_changed_to_disabled_is_not_destroyed
    )
  ; ( "the change to disabled is refused while the partition is being destroyed"
    , `Quick
    , test_the_change_to_disabled_is_refused_while_the_partition_is_being_destroyed
    )
  ; ( "the change to disabled is allowed under the whole-card scope"
    , `Quick
    , test_the_change_to_disabled_is_allowed_under_the_whole_card_scope
    )
  ; ( "a refused plain destroy of a disabled partition gives disabled back"
    , `Quick
    , test_a_refused_plain_destroy_of_a_disabled_partition_gives_disabled_back
    )
  ; ( "intent destroying on an unused disabled partition is destroyed in the \
       call"
    , `Quick
    , test_intent_destroying_on_an_unused_disabled_partition_is_destroyed_in_the_call
    )
  ; ( "a change to disabled between a forwarded request and the card host's \
       take keeps the row"
    , `Quick
    , test_a_change_to_disabled_between_a_forwarded_request_and_the_card_hosts_take_keeps_the_row
    )
  ; ( "a change to disabled before a stored request reaches a row whose card \
       is gone keeps the row"
    , `Quick
    , test_a_change_to_disabled_before_a_stored_request_reaches_a_row_whose_card_is_gone_keeps_the_row
    )
  ; ( "the forwarder does not forward a change to disabled"
    , `Quick
    , test_the_forwarder_does_not_forward_a_change_to_disabled
    )
  ; ( "a cancel before a stored request reaches a row whose card is gone keeps \
       the row"
    , `Quick
    , test_a_cancel_before_a_stored_request_reaches_a_row_whose_card_is_gone_keeps_the_row
    )
  ; ( "a mark refused because the intent changed since it was read leaves the \
       row to the writer"
    , `Quick
    , test_a_mark_refused_because_the_intent_changed_since_it_was_read_leaves_the_row_to_the_writer
    )
  ; ( "a plain destroy whose row changed before its mark reads it again and \
       gives back the newer request"
    , `Quick
    , test_a_plain_destroy_whose_row_changed_before_its_mark_reads_it_again_and_gives_back_the_newer_request
    )
  ; ( "a mark of a row a vgpu uses is refused with the vm"
    , `Quick
    , test_a_mark_of_a_row_a_vgpu_uses_is_refused_with_the_vm
    )
  ; ( "a plain destroy that loses the race three times is refused as busy"
    , `Quick
    , test_a_plain_destroy_that_loses_the_race_three_times_is_refused_as_busy
    )
  ; ( "the card host's take on the coordinator's own card calls no api"
    , `Quick
    , test_the_card_hosts_take_on_the_coordinators_own_card_calls_no_api
    )
  ; ( "the give-back keeps the row destroying between its writes"
    , `Quick
    , test_the_give_back_keeps_the_row_destroying_between_its_writes
    )
  ; ( "a vgpu booked between the check and the mark leaves the row untaken"
    , `Quick
    , test_a_vgpu_booked_between_the_check_and_the_mark_leaves_the_row_untaken
    )
  ; ( "a failed call for the mark is asked again"
    , `Quick
    , test_a_failed_call_for_the_mark_is_asked_again
    )
  ; ( "a mark refused because the row was disabled since it was read leaves it \
       disabled"
    , `Quick
    , test_a_mark_refused_because_the_row_was_disabled_since_it_was_read_leaves_it_disabled
    )
  ]
