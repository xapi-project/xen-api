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

  let destroy ~__context ~self ~read ~write ~hold ~card_occupied =
    with_lock_engaged true (fun () ->
        Xapi_gpu_partition.destroy ~__context ~self ~read ~write ~hold
          ~card_occupied
    )
end

module Lifecycle = Gpu.Gpu_partition_lifecycle
module Order = Gpu.Gpu_partition_order

let resolution () =
  Alcotest.testable (Fmt.of_to_string P.string_of_resolution) ( = )

let both = [P.Resident; P.Scheduled]

(* A host with a card divided into one partition, the card at layout
   generation [generation]. *)
type card = {
    host: API.ref_host
  ; pgpu: API.ref_PGPU
  ; partition: API.ref_GPU_partition
}

let make_card ~__context ?(host = Test_common.make_host ~__context ())
    ?(generation = 3L) () =
  (* a pool whose hosts are all at the master's version *)
  Db.Host.set_software_version ~__context ~self:host
    ~value:
      (Db.Host.get_software_version ~__context ~self:!Xapi_globs.localhost_ref) ;
  let pgpu =
    Test_common.make_pgpu ~__context ~host
      ~partition_layout_generation:generation ()
  in
  let partition = Test_common.make_gpu_partition ~__context ~pGPU:pgpu () in
  {host; pgpu; partition}

(* A VGPU bound to [card]'s partition through [binding] alone, at the card's
   current generation. *)
let make_bound ~__context ?(generation = 3L) card binding =
  let partition = card.partition in
  match binding with
  | P.Resident ->
      Test_common.make_vgpu ~__context ~resident_on:card.pgpu
        ~resident_on_partition:partition ~partition_layout_generation:generation
        ()
  | P.Scheduled ->
      Test_common.make_vgpu ~__context ~scheduled_to_be_resident_on:card.pgpu
        ~scheduled_to_be_resident_on_partition:partition
        ~partition_layout_generation:generation ()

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
      check_resolves ~__context
        "exists, on this host, same generation: the reference holds"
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

let test_stale_generation () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context ~generation:3L () in
  List.iter
    (fun binding ->
      let self = make_bound ~__context ~generation:3L card binding in
      Db.PGPU.set_partition_layout_generation ~__context ~self:card.pgpu
        ~value:4L ;
      check_resolves ~__context "the card was re-divided after binding"
        P.Stale_generation ~self binding ~on_host:card.host ;
      Db.PGPU.set_partition_layout_generation ~__context ~self:card.pgpu
        ~value:3L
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
      ~scheduled_to_be_resident_on_partition:card.partition
      ~partition_layout_generation:3L ()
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
  let stale = make_bound ~__context ~generation:2L card P.Resident in
  let unbound = Test_common.make_vgpu ~__context () in
  Db_gc_util.gc_VGPU_partition_refs ~__context ;
  check_resolves ~__context "a live reference is kept" (P.Live card.partition)
    ~self:live P.Resident ~on_host:card.host ;
  check_resolves ~__context
    "a reference on another host survives, so resume can say why" P.Wrong_host
    ~self:live P.Resident ~on_host:elsewhere ;
  check_resolves ~__context "a stale reference survives, so resume can say why"
    P.Stale_generation ~self:stale P.Resident ~on_host:card.host ;
  check_resolves ~__context "an unbound VGPU stays unbound" P.Unbound
    ~self:unbound P.Resident ~on_host:card.host ;
  Alcotest.(check int64)
    "clearing does not touch the recorded generation" 2L
    (Db.VGPU.get_partition_layout_generation ~__context ~self:stale)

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
      ~partition_layout_generation:7L ()
  in
  P.apply ~__context ~self ~choose:(pick other.partition) Lifecycle.Reserve ;
  check_resolves ~__context
    "a partition on another card than the reservation is not written" P.Unbound
    ~self P.Scheduled ~on_host:reserved.host ;
  Alcotest.(check int64)
    "a refused pick records no generation" 7L
    (Db.VGPU.get_partition_layout_generation ~__context ~self) ;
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

let test_reserve_records_generation () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context ~generation:5L () in
  let self =
    Test_common.make_vgpu ~__context ~scheduled_to_be_resident_on:card.pgpu ()
  in
  P.apply ~__context ~self ~choose:(pick card.partition) Lifecycle.Reserve ;
  Alcotest.(check int64)
    "binding records the card's generation" 5L
    (Db.VGPU.get_partition_layout_generation ~__context ~self) ;
  check_resolves ~__context "a fresh reservation is live"
    (P.Live card.partition) ~self P.Scheduled ~on_host:card.host

(* A reservation made stale before it is confirmed must stay stale: Confirm
   carries the binding over, it does not make a new one. *)
let test_confirm_keeps_generation () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context ~generation:5L () in
  let self =
    Test_common.make_vgpu ~__context ~scheduled_to_be_resident_on:card.pgpu ()
  in
  P.apply ~__context ~self ~choose:(pick card.partition) Lifecycle.Reserve ;
  Db.PGPU.set_partition_layout_generation ~__context ~self:card.pgpu ~value:6L ;
  Db.VGPU.set_resident_on ~__context ~self ~value:card.pgpu ;
  Db.VGPU.set_scheduled_to_be_resident_on ~__context ~self ~value:Ref.null ;
  P.apply ~__context ~self ~choose:(pick card.partition) Lifecycle.Confirm ;
  Alcotest.(check int64)
    "Confirm keeps the generation recorded at Reserve" 5L
    (Db.VGPU.get_partition_layout_generation ~__context ~self) ;
  check_resolves ~__context "the promoted reservation is still stale"
    P.Stale_generation ~self P.Resident ~on_host:card.host

let test_confirm_of_a_new_partition_records_generation () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context ~generation:9L () in
  let self = Test_common.make_vgpu ~__context ~resident_on:card.pgpu () in
  P.apply ~__context ~self ~choose:(pick card.partition) Lifecycle.Confirm ;
  check_resolves ~__context
    "confirming a partition that was not reserved is a new binding"
    (P.Live card.partition) ~self P.Resident ~on_host:card.host

(* -- occupancy ---------------------------------------------------------- *)

let test_occupants () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context ~generation:3L () in
  let running = make_bound ~__context card P.Resident in
  let reserved = make_bound ~__context card P.Scheduled in
  let _stale = make_bound ~__context ~generation:2L card P.Resident in
  let both_refs =
    Test_common.make_vgpu ~__context ~resident_on_partition:card.partition
      ~scheduled_to_be_resident_on_partition:card.partition
      ~partition_layout_generation:3L ()
  in
  let sorted l = List.sort compare l in
  Alcotest.check (refs ())
    "live bindings occupy the partition, once each; a stale one does not"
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
  let (_ : API.gpu_partition_state) = P.mark_destroying ~__context ~self:row in
  ()

(* No VM runs on the card, unless a test says so *)
let nothing_runs ~__context:_ ~card:_ = false

let destroy ~__context ~self ~read ~write ~hold =
  P.destroy ~__context ~self ~read ~write ~hold ~card_occupied:nothing_runs

(* The coordinator's part: the mark, then the host's destroy *)
let destroy_marked ~__context row ~read ~write ~hold =
  P.destroy_marked ~__context ~self:row (fun () ->
      destroy ~__context ~self:row ~read ~write ~hold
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
      ~resident_on_partition:row ~partition_layout_generation:3L ()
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
        ~resident_on_partition:row ~partition_layout_generation:3L ()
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

let test_destroy_stale_vgpu () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let _vgpu =
    Test_common.make_vgpu ~__context ~resident_on:card.pgpu
      ~resident_on_partition:row ~partition_layout_generation:2L ()
  in
  destroy ~__context ~self:row ~read:(reads shows_another) ~write:writes_nothing
    ~hold:holds ;
  Alcotest.(check bool)
    "a VGPU bound before the last re-division does not block" false
    (row_exists ~__context row)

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

let test_destroy_marks_before_card_step () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let seen = ref None in
  let write ~held:_ ~__context ~card:_ ~profile_id:_ ~start:_ =
    seen := Some (state_of ~__context row) ;
    Gpu_partition_probe.Reported
  in
  destroy_marked ~__context row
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
        destroy_marked ~__context row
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

let test_destroy_marked_partly_done_stays_destroying () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  check_state ~__context "the row starts present" `present row ;
  let raised =
    try
      destroy_marked ~__context row
        ~read:(reads_in_turn [Ok (shows_the_row ())])
        ~write:(writes (Incomplete "its GPU instance stayed") (ref []))
        ~hold:holds ;
      false
    with Api_errors.Server_error _ -> true
  in
  Alcotest.(check bool) "the destroy is refused" true raised ;
  check_state ~__context "the mark is kept" `destroying row

let test_destroy_marked_unknown_outcome_stays_destroying () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  check_state ~__context "the row starts present" `present row ;
  Alcotest.check_raises "the destroy cannot say what happened"
    (unavailable_unknown ~__context card "no answer") (fun () ->
      destroy_marked ~__context row
        ~read:(reads_in_turn [Ok (shows_the_row ()); Error "not read"])
        ~write:(writes (Unknown_outcome "no answer") (ref []))
        ~hold:holds
  ) ;
  check_state ~__context "the mark is kept" `destroying row

(* A VM books the partition after the mark and before the host's check: the
   refusal gives the mark back *)
let test_destroy_marked_booked_after_the_mark () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let vm = Test_common.make_vm ~__context () in
  let read ~held ~__context ~card:c =
    let _vgpu =
      Test_common.make_vgpu ~__context ~vM:vm ~resident_on:card.pgpu
        ~resident_on_partition:row ~partition_layout_generation:3L ()
    in
    reads shows_the_row ~held ~__context ~card:c
  in
  check_refused ~__context "a partition booked after the mark"
    Api_errors.gpu_partition_in_use_by_vm
    [Ref.string_of row; Ref.string_of vm]
    row
    (fun () ->
      destroy_marked ~__context row ~read ~write:writes_nothing ~hold:holds
    ) ;
  check_state ~__context "the mark is given back" `present row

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

let test_destroy_bound_vgpu_before_mark () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let vm = Test_common.make_vm ~__context () in
  let _vgpu =
    Test_common.make_vgpu ~__context ~vM:vm ~resident_on:card.pgpu
      ~resident_on_partition:row ~partition_layout_generation:3L ()
  in
  Alcotest.check_raises "a partition a VM uses is not marked"
    Api_errors.(
      Server_error
        (gpu_partition_in_use_by_vm, [Ref.string_of row; Ref.string_of vm])
    )
    (fun () -> mark ~__context row) ;
  check_state ~__context "the row is still present" `present row

let test_destroy_hold_busy_restores_present () =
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
      destroy_marked ~__context row ~read:reads_nothing ~write:writes_nothing
        ~hold:(fun _ -> `Busy
      )
    ) ;
  check_state ~__context "the mark is given back" `present row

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
      Xapi_gpu_partition.destroy ~__context ~self:row
        ~read:(reads shows_another) ~write:writes_nothing ~hold:holds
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
          Xapi_gpu_partition.destroy ~__context ~self:row ~read:reads_nothing
            ~write:writes_nothing ~hold:hold_never_taken
            ~card_occupied:nothing_runs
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
          Xapi_gpu_partition.destroy ~__context ~self:row ~read:reads_nothing
            ~write:writes_nothing ~hold:hold_never_taken
            ~card_occupied:nothing_runs
      )
  ) ;
  check_state ~__context "a pending row stays pending" `pending row

let test_destroy_marked_lock_not_engaged_restores_present () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  check_not_active ~__context card (fun () ->
      with_lock_engaged false (fun () ->
          P.destroy_marked ~__context ~self:row (fun () ->
              Xapi_gpu_partition.destroy ~__context ~self:row
                ~read:reads_nothing ~write:writes_nothing ~hold:hold_never_taken
                ~card_occupied:nothing_runs
          )
      )
  ) ;
  check_state ~__context "the mark is given back: the row is present again"
    `present row

let test_destroy_marked_lock_not_engaged_keeps_pending_mark () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Db.GPU_partition.set_state ~__context ~self:row ~value:`pending ;
  check_not_active ~__context card (fun () ->
      with_lock_engaged false (fun () ->
          P.destroy_marked ~__context ~self:row (fun () ->
              Xapi_gpu_partition.destroy ~__context ~self:row
                ~read:reads_nothing ~write:writes_nothing ~hold:hold_never_taken
                ~card_occupied:nothing_runs
          )
      )
  ) ;
  check_state ~__context
    "a pending row stays destroying, as for any refusal: a call again finishes \
     the work"
    `destroying row

let test_destroy_entry_read_failure_restores_present () =
  let __context = Test_common.make_test_database () in
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  Alcotest.check_raises "the card is not read"
    (helper_unavailable ~__context card "card_not_read" "not read") (fun () ->
      destroy_marked ~__context row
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
      destroy_marked ~__context row ~read:reads_nothing ~write:writes_nothing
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
      destroy_marked ~__context row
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
      P.destroy ~__context ~self:row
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
          P.destroy ~__context ~self:row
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
      ~resident_on_partition:row ~partition_layout_generation:3L ()
  in
  Test_gpu_partition_helper.with_write_scope Xapi_globs.Whole_card (fun () ->
      check_refused ~__context "the partition's own VM"
        Api_errors.gpu_partition_in_use_by_vm
        [Ref.string_of row; Ref.string_of vm]
        row
        (fun () ->
          P.destroy ~__context ~self:row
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
      P.destroy ~__context ~self:row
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

(* -- destroy: the audit span ---------------------------------------------- *)

module Audit = Xapi_gpu_audit

let audited ~__context =
  ignore (Test_common.make_observer ~__context ~enabled:true ~purpose:[] ())

let audit_records f =
  let _, records = Audit.For_test.capture f in
  records

let one_record = function
  | [(record : Audit.For_test.record)] ->
      record
  | records ->
      Alcotest.failf "%d audit spans, expected one" (List.length records)

let audit_value key (record : Audit.For_test.record) =
  List.assoc_opt key record.attributes

let check_audit_error code (record : Audit.For_test.record) =
  match record.outcome with
  | Api_error (got, _) ->
      Alcotest.(check string) "the error recorded" code got
  | Succeeded _ | Failed _ ->
      Alcotest.fail "the refusal was not recorded"

(* The release event: the row is gone when the call ends. Fault: the subject
   is read after the body, or the hook is removed *)
let test_destroy_audit_names_the_released_row () =
  let __context = Test_common.make_test_database () in
  audited ~__context ;
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let uuid = Db.GPU_partition.get_uuid ~__context ~self:row in
  let calls = ref [] in
  let record =
    one_record
    @@ audit_records (fun () ->
        destroy ~__context ~self:row
          ~read:(reads_in_turn [Ok (shows_the_row ()); Ok (none_carved ())])
          ~write:(writes Reported calls) ~hold:holds
    )
  in
  Alcotest.(check bool) "the row is deleted" false (row_exists ~__context row) ;
  Alcotest.(check string)
    "the span" "gpu_partition.destroy"
    (Audit.span_name record.event) ;
  Alcotest.(check (option string))
    "the row's uuid" (Some uuid)
    (audit_value "xs.gpu_partition.uuid" record) ;
  Alcotest.(check (option string))
    "the card"
    (Some (Db.PGPU.get_uuid ~__context ~self:card.pgpu))
    (audit_value "xs.pgpu.uuid" record) ;
  Alcotest.(check (option string))
    "the state before" (Some "present")
    (audit_value "xs.gpu_partition.state" record) ;
  match record.outcome with
  | Succeeded _ ->
      ()
  | Api_error _ | Failed _ ->
      Alcotest.fail "a destroy that succeeded was recorded as failed"

(* Fault: a refusal before the card is read leaves no record *)
let test_destroy_audit_refused_not_active () =
  let __context = Test_common.make_test_database () in
  audited ~__context ;
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let record =
    one_record
    @@ audit_records (fun () ->
        with_lock_engaged false (fun () ->
            Xapi_gpu_partition.destroy ~__context ~self:row ~read:reads_nothing
              ~write:writes_nothing ~hold:hold_never_taken
              ~card_occupied:nothing_runs
        )
    )
  in
  check_audit_error Api_errors.gpu_partition_helper_unavailable record ;
  match record.outcome with
  | Api_error (_, [_; reason; _]) ->
      Alcotest.(check string) "the reason" "partitioning_not_active" reason
  | _ ->
      Alcotest.fail "the reason was not recorded"

(* Fault: a call refused as busy leaves no record *)
let test_destroy_audit_refused_busy () =
  let __context = Test_common.make_test_database () in
  audited ~__context ;
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let record =
    one_record
    @@ audit_records (fun () ->
        destroy ~__context ~self:row ~read:reads_nothing ~write:writes_nothing
          ~hold:(fun _ -> `Busy
        )
    )
  in
  check_audit_error Api_errors.other_operation_in_progress record ;
  Alcotest.(check bool) "the row is kept" true (row_exists ~__context row)

(* Fault: a destroy that the card left half done is recorded as a success *)
let test_destroy_audit_partly_done () =
  let __context = Test_common.make_test_database () in
  audited ~__context ;
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  mark ~__context row ;
  let calls = ref [] in
  let record =
    one_record
    @@ audit_records (fun () ->
        destroy ~__context ~self:row
          ~read:(reads_in_turn [Ok (shows_the_row ())])
          ~write:(writes (Incomplete "kept") calls)
          ~hold:holds
    )
  in
  check_audit_error Api_errors.gpu_partition_operation_incomplete record

(* The coordinator marks the row before it forwards the destroy, so the
   host's span finds it destroying. Fault: the mark is moved after the call, or
   the subject is read on the coordinator, and this documented value changes *)
let test_destroy_audit_forwarded_state () =
  let __context = Test_common.make_test_database () in
  audited ~__context ;
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let record =
    one_record
    @@ audit_records (fun () ->
        destroy_marked ~__context row
          ~read:(reads_in_turn [Ok (shows_the_row ()); Ok (none_carved ())])
          ~write:(writes Reported (ref []))
          ~hold:holds
    )
  in
  Alcotest.(check bool) "the row is deleted" false (row_exists ~__context row) ;
  Alcotest.(check (option string))
    "the state when the host's span opens" (Some "destroying")
    (audit_value "xs.gpu_partition.state" record)

(* Fault: the span is recorded with no observer labelled for audit *)
let test_destroy_audit_off () =
  let __context = Test_common.make_test_database () in
  Test_common.make_observer ~__context ~enabled:true ~purpose:["performance"] ()
  |> ignore ;
  let card = make_card ~__context () in
  let row = make_row ~__context card in
  let records =
    audit_records (fun () ->
        destroy ~__context ~self:row ~read:(reads shows_another)
          ~write:writes_nothing ~hold:holds
    )
  in
  Alcotest.(check int) "no span" 0 (List.length records) ;
  Alcotest.(check bool)
    "the row is still deleted" false
    (row_exists ~__context row)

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
  ; ("resolve_ref: stale generation", `Quick, test_stale_generation)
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
  ; ("Reserve: records the generation", `Quick, test_reserve_records_generation)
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
  ; ("Confirm: keeps the generation", `Quick, test_confirm_keeps_generation)
  ; ( "Confirm: a new partition records the generation"
    , `Quick
    , test_confirm_of_a_new_partition_records_generation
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
  ; ("stale_bound_vgpu_does_not_block_delete", `Quick, test_destroy_stale_vgpu)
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
    , test_destroy_marked_partly_done_stays_destroying
    )
  ; ( "marked_row_stays_destroying_when_the_outcome_is_unknown"
    , `Quick
    , test_destroy_marked_unknown_outcome_stays_destroying
    )
  ; ( "marked_row_is_given_back_when_booked_after_the_mark"
    , `Quick
    , test_destroy_marked_booked_after_the_mark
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
  ; ( "bound_vgpu_is_refused_before_the_mark"
    , `Quick
    , test_destroy_bound_vgpu_before_mark
    )
  ; ( "hold_busy_restores_present"
    , `Quick
    , test_destroy_hold_busy_restores_present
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
  ; ( "lock_not_engaged_marked_present_row_gets_the_mark_back"
    , `Quick
    , test_destroy_marked_lock_not_engaged_restores_present
    )
  ; ( "lock_not_engaged_marked_pending_row_stays_destroying"
    , `Quick
    , test_destroy_marked_lock_not_engaged_keeps_pending_mark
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
  ; ( "audit: the span names the released row"
    , `Quick
    , test_destroy_audit_names_the_released_row
    )
  ; ( "audit: a refusal before the card is read"
    , `Quick
    , test_destroy_audit_refused_not_active
    )
  ; ("audit: a busy refusal", `Quick, test_destroy_audit_refused_busy)
  ; ("audit: a partly done destroy", `Quick, test_destroy_audit_partly_done)
  ; ("audit: label off, no span", `Quick, test_destroy_audit_off)
  ; ( "audit: a forwarded destroy finds its row destroying"
    , `Quick
    , test_destroy_audit_forwarded_state
    )
  ]
