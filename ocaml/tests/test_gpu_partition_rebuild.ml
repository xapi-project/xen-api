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

(* A GPU's kept partitions across a reboot and a restart, through the
   evaluation that xapi's start asks for: the start's read of the GPU, the
   converge with the database's own restore, record and occupancy, and the
   admission of a partition-backed vGPU type. Only the card stands in: it
   answers the reads and carries out the steps, and notes each step.

   The comment above a case names a fault that compiles and turns the case
   red. *)

module C = Xapi_gpu_converge
module H = Test_gpu_partition_helper
module Wire = Gpumon_interface.Partition_helper.V1_0

(* The card that the helper reads, after the steps that ran on it *)
type card = {
    mutable vfs: int
  ; mutable mig: bool
  ; mutable instances: Wire.Geometry.gpu_instance list
  ; mutable next_gi_id: int
  ; mutable steps: string list  (** the steps that ran, in order *)
  ; mutable create: (int * int) list -> Gpu_partition_probe.create_outcome
}

let instance ?(profile_id = 47) ?(profile_name = "MIG 1g.24gb") ?(size = 1)
    gi_id start : Wire.Geometry.gpu_instance =
  {
    H.gpu_instance with
    gi_id
  ; profile_id
  ; profile_name
  ; placement= {start; size}
  }

(* A divided card with its VFs up and two partitions of profile 47, the GPU
   instances 1 and 2, at the placement starts 0 and 1 *)
let divided_card () =
  {
    vfs= 16
  ; mig= true
  ; instances= [instance 1 0; instance 2 1]
  ; next_gi_id= 5
  ; steps= []
  ; create= (fun _ -> Gpu_partition_probe.Create_done)
  }

(* A reboot turns MIG off, leaves no VF and no partition *)
let reboot_card card =
  card.vfs <- 0 ;
  card.mig <- false ;
  card.instances <- []

let wire_reply card =
  match (card.mig, card.instances) with
  | false, _ ->
      H.none_carved
  | true, [] ->
      H.mig_on_none_carved
  | true, instances ->
      H.with_instances instances

let observe card = H.observed ~vfs:(Some card.vfs) [wire_reply card]

let reply card = (observe card).Gpu_partition_helper.reply

let note card step = card.steps <- card.steps @ [step]

(* Each new partition gets a GPU instance id that the card had not used: the
   card's own identifiers differ after a rebuild *)
let create_on card pairs =
  note card
    ("create "
    ^ String.concat ","
        (List.map (fun (id, start) -> Printf.sprintf "%d:%d" id start) pairs)
    ) ;
  let outcome = card.create pairs in
  ( match outcome with
  | Gpu_partition_probe.Create_done ->
      List.iter
        (fun (profile_id, start) ->
          card.instances <-
            card.instances @ [instance ~profile_id card.next_gi_id start] ;
          card.next_gi_id <- card.next_gi_id + 1
        )
        pairs
  | Create_refused _ | Create_partly _ | Create_unknown _ ->
      ()
  ) ;
  outcome

let open_gate () =
  C.Gate.make ~wanted:(Ok ()) ~status:`active ~bound_to_nvidia:true

(* The host's converge of one GPU, with the card standing in for the helper
   and the VF set-up; [before] runs first, when the start's read is done, and
   [during] before each read of the card and each step *)
let converge ~__context ?(before = ignore) ?(during = ignore) card ~held:_ ~pgpu
    =
  before pgpu ;
  C.converge_card ~gate:open_gate
    ~occupied:(fun () ->
      Xapi_gpu_drain.card_occupied_by_shown_rows ~__context ~card:pgpu
    )
    ~restore:(Xapi_gpu_partition_reconcile.restore ~__context ~self:pgpu)
    ~observe:(fun () ->
      during () ;
      Ok (observe card)
    )
    ~create_offered:(fun () -> Ok ())
    ~mode_on:(fun () ->
      during () ;
      note card "mode on" ;
      card.mig <- true ;
      Gpu_partition_probe.Mode_set None
    )
    ~create_instances:(fun pairs -> during () ; create_on card pairs)
    ~vf_enable:(fun () ->
      during () ;
      note card "vf enable" ;
      card.vfs <- 16 ;
      Ok ()
    )
    ~record:(Xapi_gpu_drain.record ~__context ~card:pgpu)

(* The start's read of the host's GPUs, from the card *)
let read card ~__context ~host ~read_card:_ =
  Gpu_partition_helper.read_cards_at_start ~__context ~host ~read_card:(fun _ ->
      reply card
  )

(* The evaluation that xapi's start asks for, with the request for every card
   that [Xapi_host.sync_gpu_partitioning] makes, which Test_host checks *)
let start ~__context ?(retry = ignore) ?before ?during card =
  Atomic.set Xapi_host.every_card_requested true ;
  Test_host.evaluate_owed ~__context ~retry ~read:(read card)
    ~converge:(converge ~__context ?before ?during card)
    ~turn_off:(Test_host.not_called "turn_off")
    ()

type fixture = {
    context: Context.t
  ; pgpu: API.ref_PGPU
  ; vgpu_type: API.ref_VGPU_type
  ; first_row: API.ref_GPU_partition  (** at placement start 0 *)
  ; second_row: API.ref_GPU_partition  (** at placement start 1 *)
  ; card: card
}

(* A host whose GPU is asked to be divided, is divided, and has recorded its
   two partitions as present rows; a partition-backed type of profile 47 takes
   one partition *)
let setup () =
  let __context = Test_host.owed_setup () in
  let host = Helpers.get_localhost ~__context in
  let pCI =
    Test_common.make_pci ~__context ~host ~vendor_id:"10de"
      ~driver_name:"nvidia" ~pci_id:H.card ()
  in
  let vgpu_type =
    Test_common.make_vgpu_type ~__context ~implementation:`nvidia
      ~partition_slices:1L ~partition_max_vgpus:1L ~partition_profile_id:47L ()
  in
  Db.VGPU_type.set_compatible_types_on_pgpu ~__context ~self:vgpu_type
    ~value:[vgpu_type] ;
  let pgpu =
    Test_common.make_pgpu ~__context ~pCI ~host ~partition_mode:`enabled
      ~supported_VGPU_types:[vgpu_type] ~enabled_VGPU_types:[vgpu_type] ()
  in
  Db.PGPU.set_partition_mode_intent ~__context ~self:pgpu ~value:`enabled ;
  Db.PGPU.set_partition_requested ~__context ~self:pgpu ~value:1L ;
  Db.PGPU.set_partition_applied ~__context ~self:pgpu ~value:1L ;
  let row gi_id start =
    Test_common.make_gpu_partition ~__context ~pGPU:pgpu ~profile:"MIG 1g.24gb"
      ~vendor_slot_id:gi_id ~placement_start:start ~placement_size:1L
      ~profile_id:47L ()
  in
  let first_row = row 1L 0L in
  let second_row = row 2L 1L in
  {
    context= __context
  ; pgpu
  ; vgpu_type
  ; first_row
  ; second_row
  ; card= divided_card ()
  }

let reboot f =
  reboot_card f.card ;
  Xapi_host.write_gpu_partitioning_at_start ~__context:f.context
    ~after_boot:true

let restart f =
  Xapi_host.write_gpu_partitioning_at_start ~__context:f.context
    ~after_boot:false

let admission f =
  match
    Xapi_pgpu_helpers.get_remaining_capacity_internal ~__context:f.context
      ~self:f.pgpu ~vgpu_type:f.vgpu_type ~pre_allocate_list:[]
  with
  | Ok n ->
      Printf.sprintf "room for %Ld" n
  | Error _ ->
      "refused"

let mode f =
  API.partition_mode_to_string
    (Db.PGPU.get_partition_mode ~__context:f.context ~self:f.pgpu)

(* The GPU's rows by placement start: uuid, state, profile id, placement and
   the card's GPU instance id *)
let rows f =
  Db.GPU_partition.get_refs_where ~__context:f.context
    ~expr:
      Xapi_database.Db_filter_types.(
        Eq (Field "PGPU", Literal (Ref.string_of f.pgpu))
      )
  |> List.map (fun self ->
      Db.GPU_partition.get_record_internal ~__context:f.context ~self
  )
  |> List.sort (fun a b ->
      Int64.compare a.Db_actions.gPU_partition_placement_start
        b.Db_actions.gPU_partition_placement_start
  )

let states f =
  List.map
    (fun r ->
      match r.Db_actions.gPU_partition_state with
      | `present ->
          "present"
      | `pending ->
          "pending"
      | `destroying ->
          "destroying"
    )
    (rows f)

let uuids f = List.map (fun r -> r.Db_actions.gPU_partition_uuid) (rows f)

let vendor_ids f =
  List.map (fun r -> r.Db_actions.gPU_partition_vendor_slot_id) (rows f)

let kept f =
  List.map
    (fun r ->
      Printf.sprintf "%s %Ld@%Ld+%Ld" r.Db_actions.gPU_partition_profile
        r.Db_actions.gPU_partition_profile_id
        r.Db_actions.gPU_partition_placement_start
        r.Db_actions.gPU_partition_placement_size
    )
    (rows f)

let applied f = Db.PGPU.get_partition_applied ~__context:f.context ~self:f.pgpu

let requested f =
  Db.PGPU.get_partition_requested ~__context:f.context ~self:f.pgpu

let strings = Alcotest.(list string)

let both_kept = ["MIG 1g.24gb 47@0+1"; "MIG 1g.24gb 47@1+1"]

(* What the database shows once the start's read is done, before the GPU's
   converge: its mode, its rows' states and the admission of the type *)
let seen_before_the_converge f =
  let seen = ref None in
  let before (_ : API.ref_PGPU) =
    seen := Some (mode f, states f, admission f)
  in
  (seen, before)

let check_seen msg expected seen =
  Alcotest.(check (option (triple string strings string))) msg expected !seen

(* Faults: the start's read deletes the rows a reboot left without partitions,
   or the converge does not make them again, or makes them in the order
   "divide, then enable the VFs", or the read after the create does not bring
   the rows back to present, or the mode is left other than enabled, or the
   type's profile id is lost: the admission then refuses after a reboot *)
let a_reboot_rebuilds_the_kept_partitions_and_admission_admits_again () =
  let f = setup () in
  Alcotest.(check string)
    "admission before the reboot" "room for 2" (admission f) ;
  let uuids_before = uuids f in
  reboot f ;
  let seen, before = seen_before_the_converge f in
  start ~__context:f.context ~before f.card ;
  check_seen "after the start's read: undivided, rows pending, no room"
    (Some ("disabled", ["pending"; "pending"], "refused"))
    seen ;
  Alcotest.check strings "the steps, in order"
    ["vf enable"; "mode on"; "create 47:0,47:1"]
    f.card.steps ;
  Alcotest.check strings "rows present" ["present"; "present"] (states f) ;
  Alcotest.check strings "the same rows" uuids_before (uuids f) ;
  Alcotest.check strings "the same profiles, ids and placements" both_kept
    (kept f) ;
  Alcotest.(check (list int64))
    "the card's own ids may differ: the rows take the new ones" [5L; 6L]
    (vendor_ids f) ;
  Alcotest.(check string) "the mode" "enabled" (mode f) ;
  Alcotest.(check int64) "the request is applied" (requested f) (applied f) ;
  Alcotest.(check int64)
    "the type's profile id" 47L
    (Db.VGPU_type.get_partition_profile_id ~__context:f.context
       ~self:f.vgpu_type
    ) ;
  Alcotest.(check string)
    "admission after the rebuild" "room for 2" (admission f)

(* Fault: a converge of a card that is divided as its rows say runs a step,
   such as a create or a mode step: a restart would change a card that VMs
   use *)
let a_second_start_after_the_rebuild_runs_no_step () =
  let f = setup () in
  reboot f ;
  start ~__context:f.context f.card ;
  let after_rebuild = (states f, vendor_ids f, kept f) in
  f.card.steps <- [] ;
  restart f ;
  start ~__context:f.context f.card ;
  Alcotest.check strings "no step" [] f.card.steps ;
  Alcotest.(check (triple strings (list int64) strings))
    "the rows as the rebuild left them" after_rebuild
    (states f, vendor_ids f, kept f) ;
  Alcotest.(check int64) "the request is applied" (requested f) (applied f) ;
  Alcotest.(check string) "admission" "room for 2" (admission f)

(* A VM runs on the first partition, through a vGPU resident on the GPU and
   bound to the partition's row *)
let vm_on_first_row f =
  Test_common.make_vgpu ~__context:f.context ~_type:f.vgpu_type
    ~resident_on:f.pgpu ~resident_on_partition:f.first_row ()

(* Fault: the restart arm tears down or remakes a partition, or changes the
   mode or the VFs, of a card that a VM uses *)
let a_restart_with_a_vm_running_tears_nothing_down () =
  let f = setup () in
  let vgpu = vm_on_first_row f in
  let ids_before = vendor_ids f in
  restart f ;
  start ~__context:f.context f.card ;
  Alcotest.check strings "no step" [] f.card.steps ;
  Alcotest.(check int)
    "both partitions on the card" 2
    (List.length f.card.instances) ;
  Alcotest.check strings "rows present" ["present"; "present"] (states f) ;
  Alcotest.(check (list int64))
    "the card's ids as before" ids_before (vendor_ids f) ;
  Alcotest.(check bool)
    "the vGPU still on its partition" true
    (Db.VGPU.get_resident_on_partition ~__context:f.context ~self:vgpu
    = f.first_row
    ) ;
  Alcotest.(check string) "the mode" "enabled" (mode f)

(* Fault: the resident guard is left out of the restore of a divided card, so
   the converge makes a lost partition while a VM runs on the card *)
let a_card_with_a_vm_running_is_not_restored_but_owed () =
  let f = setup () in
  let (_ : API.ref_VGPU) = vm_on_first_row f in
  (* the second partition was lost, as a destroy by hand would lose it *)
  f.card.instances <- [instance 1 0] ;
  restart f ;
  start ~__context:f.context f.card ;
  Alcotest.check strings "no step" [] f.card.steps ;
  Alcotest.check strings "the lost row is pending" ["present"; "pending"]
    (states f) ;
  Alcotest.(check bool)
    "the request is still owed" true
    (Int64.compare (applied f) (requested f) < 0)

let set_pool_partitioning f value =
  Db.Pool.set_gpu_partitioning ~__context:f.context
    ~self:(Helpers.get_pool ~__context:f.context)
    ~value

(* Faults: the start's rebuild runs while GPU partitioning is off for the pool,
   or the start's request is lost then, so that the rows are not made again
   once it is switched on *)
let the_rebuild_follows_the_pools_gpu_partitioning () =
  let f = setup () in
  reboot f ;
  set_pool_partitioning f `disabled ;
  start ~__context:f.context f.card ;
  Alcotest.check strings "off: no step" [] f.card.steps ;
  Alcotest.check strings "off: the rows kept" both_kept (kept f) ;
  Alcotest.(check string) "off: admission" "refused" (admission f) ;
  Alcotest.(check bool)
    "off: the start's request is kept" true
    (Atomic.get Xapi_host.every_card_requested) ;
  set_pool_partitioning f `enabled ;
  (* the evaluation that the switch-on asks for, with the kept request *)
  start ~__context:f.context f.card ;
  Alcotest.check strings "on: the steps"
    ["vf enable"; "mode on"; "create 47:0,47:1"]
    f.card.steps ;
  Alcotest.check strings "on: rows present" ["present"; "present"] (states f) ;
  Alcotest.(check string) "on: admission" "room for 2" (admission f)

(* Faults: a failed rebuild writes the request as applied, or the read after
   it shows the rows present, or the admission counts the GPU's partitions by
   its rows whatever their state: the host would claim room that it does not
   have, and a VM restarted onto it would fail there. A create that the helper
   refused changed nothing and asks no retry; one whose outcome is unknown
   asks for the GPUs to be read again *)
let a_failed_rebuild_leaves_the_gpu_without_room outcome ~retried () =
  let f = setup () in
  reboot f ;
  f.card.create <- (fun _ -> outcome) ;
  let retries = ref 0 in
  start ~__context:f.context ~retry:(fun () -> incr retries) f.card ;
  Alcotest.check strings "the steps, up to the failed create"
    ["vf enable"; "mode on"; "create 47:0,47:1"]
    f.card.steps ;
  Alcotest.check strings "rows pending" ["pending"; "pending"] (states f) ;
  Alcotest.check strings "the rows kept" both_kept (kept f) ;
  Alcotest.(check bool)
    "the request is still owed" true
    (Int64.compare (applied f) (requested f) < 0) ;
  Alcotest.(check int) "retries asked" retried !retries ;
  Alcotest.(check string) "admission" "refused" (admission f)

(* Fault: kept rows that the card cannot hold are made in part, or the card is
   divided before the rows are judged *)
let a_rebuild_that_cannot_be_satisfied_runs_no_step () =
  let f = setup () in
  reboot f ;
  (* a partition made by hand after the reboot covers both kept places *)
  f.card.vfs <- 16 ;
  f.card.mig <- true ;
  f.card.instances <-
    [instance ~profile_id:35 ~profile_name:"MIG 2g.48gb" ~size:2 9 0] ;
  let retries = ref 0 in
  start ~__context:f.context ~retry:(fun () -> incr retries) f.card ;
  Alcotest.check strings "no step" [] f.card.steps ;
  Alcotest.check strings "rows pending" ["pending"; "pending"] (states f) ;
  Alcotest.check strings "the rows kept" both_kept (kept f) ;
  Alcotest.(check bool)
    "the request is still owed" true
    (Int64.compare (applied f) (requested f) < 0) ;
  Alcotest.(check int) "no retry: a person must act" 0 !retries ;
  Alcotest.(check string) "admission" "refused" (admission f)

(* Fault: the rebuild plans from the rows as they stood before the reboot, so
   a row that an administrator destroyed is made again *)
let a_row_destroyed_after_the_reboot_is_not_made_again () =
  let f = setup () in
  reboot f ;
  Db.GPU_partition.destroy ~__context:f.context ~self:f.second_row ;
  start ~__context:f.context f.card ;
  Alcotest.check strings "the steps"
    ["vf enable"; "mode on"; "create 47:0"]
    f.card.steps ;
  Alcotest.check strings "the one row present" ["present"] (states f) ;
  Alcotest.(check string) "admission" "room for 1" (admission f)

(* HA plans a protected VM with a vGPU, which is never agile (agility.ml),
   onto a host only where [Xapi_vm_helpers.assert_can_boot_here] passes
   ([Xapi_ha_vm_failover.host_of_non_agile_vm]), and the vGPU part of that is
   this dry run; a restart that HA or a person asks for is a VM.start through
   the same check *)
let vm_placement f =
  let __context = f.context in
  let group = Test_common.make_gpu_group ~__context () in
  Db.PGPU.set_GPU_group ~__context ~self:f.pgpu ~value:group ;
  let vm = Test_common.make_vm ~__context () in
  let (_ : API.ref_VGPU) =
    Test_common.make_vgpu ~__context ~vM:vm ~gPU_group:group ~_type:f.vgpu_type
      ()
  in
  fun () ->
    match
      Xapi_vm_helpers.assert_gpus_available ~__context ~self:vm
        ~host:(Helpers.get_localhost ~__context)
    with
    | () ->
        "placed"
    | exception Api_errors.Server_error (code, _) ->
        code

(* Fault: the dry run counts the GPU's rows whatever their state: HA would pin
   a VM to a host whose partitions a reboot lost, and its restart there would
   fail *)
let a_vgpu_vm_is_placed_on_the_host_only_once_its_partitions_are_rebuilt () =
  let f = setup () in
  let placed = vm_placement f in
  Alcotest.(check string) "before the reboot" "placed" (placed ()) ;
  reboot f ;
  let seen = ref "" in
  start ~__context:f.context ~before:(fun _ -> seen := placed ()) f.card ;
  Alcotest.(check string)
    "after the start's read" Api_errors.vm_requires_vgpu !seen ;
  Alcotest.(check string) "after the rebuild" "placed" (placed ())

(* The coordinator's being-divided mark, as the host sets and clears it *)
let marked f = Db.PGPU.get_being_divided ~__context:f.context ~self:f.pgpu

let mark f value =
  Xapi_pgpu.mark_being_divided ~__context:f.context ~self:f.pgpu ~value

(* The call that the host makes to the coordinator, replaced for one test *)
let with_mark_call call f =
  let configured = !Xapi_host.mark_being_divided in
  Xapi_host.mark_being_divided := call ;
  Fun.protect ~finally:(fun () -> Xapi_host.mark_being_divided := configured) f

(* Faults: the converge runs without the mark, or takes it after its first
   read, or clears it before its last step: a VM could be placed on the GPU
   while it is being divided. Or the mark is kept after the rebuild, and the
   GPU never takes a VM again *)
let the_rebuild_holds_the_mark_from_its_first_read_to_its_last_step () =
  let f = setup () in
  reboot f ;
  let seen = ref [] in
  let during () = seen := (marked f, admission f) :: !seen in
  start ~__context:f.context ~during f.card ;
  Alcotest.check strings "the steps"
    ["vf enable"; "mode on"; "create 47:0,47:1"]
    f.card.steps ;
  Alcotest.(check (list (pair bool string)))
    "marked, and no room, at each read and step"
    (List.map (fun _ -> (true, "refused")) !seen)
    !seen ;
  Alcotest.(check bool)
    "the card was read and changed" true
    (List.length !seen >= 4) ;
  Alcotest.(check bool) "not marked after the rebuild" false (marked f) ;
  Alcotest.(check string)
    "admission after the rebuild" "room for 2" (admission f)

(* Fault: placement does not look at the mark, so a VM is placed on a GPU
   whose host is dividing it, by a start or by HA's dry run *)
let a_marked_gpu_takes_no_vm () =
  let f = setup () in
  let placed = vm_placement f in
  mark f true ;
  Alcotest.(check string) "admission while marked" "refused" (admission f) ;
  Alcotest.(check string)
    "dry run while marked" Api_errors.vm_requires_vgpu (placed ()) ;
  mark f false ;
  Alcotest.(check string) "admission once cleared" "room for 2" (admission f) ;
  Alcotest.(check string) "dry run once cleared" "placed" (placed ())

(* Fault: the coordinator sets the mark without the lock that placement holds,
   so a placement that has chosen the GPU but not yet written its choice is
   missed by the host's check for a VM on the GPU *)
let the_coordinators_mark_waits_for_a_placement_in_progress () =
  let f = setup () in
  let set_while_placing = ref true in
  let marker = ref None in
  let asking = Atomic.make false in
  Helpers.with_global_lock (fun () ->
      marker :=
        Some (Thread.create (fun () -> Atomic.set asking true ; mark f true) ()) ;
      (* the marker has started and asks for the lock *)
      while not (Atomic.get asking) do
        Thread.yield ()
      done ;
      Thread.delay 0.2 ;
      set_while_placing := marked f
  ) ;
  Option.iter Thread.join !marker ;
  Alcotest.(check bool)
    "not set while the placement holds the lock" false !set_while_placing ;
  Alcotest.(check bool) "set once it is released" true (marked f)

(* Fault: the converge runs when the mark could not be set, or the failed pass
   is not retried *)
let a_mark_that_cannot_be_set_runs_no_step () =
  let f = setup () in
  reboot f ;
  let retries = ref 0 in
  with_mark_call
    (fun ~__context:_ ~pgpu:_ ~value:_ -> failwith "the coordinator is away")
    (fun () -> start ~__context:f.context ~retry:(fun () -> incr retries) f.card) ;
  Alcotest.check strings "no step" [] f.card.steps ;
  Alcotest.check strings "rows pending" ["pending"; "pending"] (states f) ;
  Alcotest.(check bool)
    "the request is still owed" true
    (Int64.compare (applied f) (requested f) < 0) ;
  Alcotest.(check int) "a retry is asked" 1 !retries

(* Fault: the host does not look for a VM placed before the mark: a VM that
   the coordinator placed just before is started on a GPU that is then
   divided under it *)
let a_vm_placed_before_the_mark_keeps_the_gpu_from_being_divided () =
  let f = setup () in
  reboot f ;
  let (_ : API.ref_VGPU) =
    Test_common.make_vgpu ~__context:f.context ~_type:f.vgpu_type
      ~scheduled_to_be_resident_on:f.pgpu ()
  in
  start ~__context:f.context f.card ;
  Alcotest.(check bool)
    "no mode step and no create" false
    (List.exists
       (fun step -> step = "mode on" || String.starts_with ~prefix:"create" step)
       f.card.steps
    ) ;
  Alcotest.check strings "rows pending" ["pending"; "pending"] (states f) ;
  Alcotest.(check bool) "not marked afterwards" false (marked f)

let with_retry_after_a_mark_failure retry f =
  let configured = !Xapi_host.retry_after_a_mark_failure in
  Xapi_host.retry_after_a_mark_failure := retry ;
  Fun.protect
    ~finally:(fun () -> Xapi_host.retry_after_a_mark_failure := configured)
    f

(* Faults: a mark that cannot be cleared fails the converge that ran, or asks
   no retry, or is not cleared by the next evaluation: the GPU would take no
   VM until a restart *)
let a_mark_left_behind_is_cleared_by_the_next_evaluation () =
  let f = setup () in
  reboot f ;
  let retries = ref 0 in
  with_retry_after_a_mark_failure
    (fun () -> incr retries)
    (fun () ->
      with_mark_call
        (fun ~__context ~pgpu ~value ->
          if value then
            Xapi_pgpu.mark_being_divided ~__context ~self:pgpu ~value
          else
            failwith "the coordinator is away"
        )
        (fun () -> start ~__context:f.context f.card)
    ) ;
  Alcotest.check strings "rows present" ["present"; "present"] (states f) ;
  Alcotest.(check int64) "the request is applied" (requested f) (applied f) ;
  Alcotest.(check bool) "still marked" true (marked f) ;
  Alcotest.(check int) "a retry is asked" 1 !retries ;
  Alcotest.(check string) "admission while marked" "refused" (admission f) ;
  (* the retried evaluation, with nothing owed *)
  Atomic.set Xapi_host.every_card_requested false ;
  Test_host.evaluate_owed ~__context:f.context ~read:(read f.card)
    ~converge:(Test_host.not_called "converge")
    ~turn_off:(Test_host.not_called "turn_off")
    () ;
  Alcotest.(check bool) "cleared by the next evaluation" false (marked f) ;
  Alcotest.(check string) "admission" "room for 2" (admission f)

(* Fault: a mark left before xapi's end is kept by its next start *)
let a_mark_left_behind_is_cleared_at_the_hosts_next_start () =
  let f = setup () in
  mark f true ;
  restart f ;
  Alcotest.(check bool) "cleared at the next start" false (marked f) ;
  Alcotest.(check string) "admission" "room for 2" (admission f)

(* Fault: a host newer than its coordinator, which does not know the call,
   never rebuilds: it cannot set the mark, and every pass fails *)
let a_coordinator_without_the_mark_does_not_stop_the_rebuild () =
  let f = setup () in
  reboot f ;
  with_mark_call
    (fun ~__context:_ ~pgpu:_ ~value:_ ->
      raise
        Api_errors.(
          Server_error (message_method_unknown, ["PGPU.mark_being_divided"])
        )
    )
    (fun () -> start ~__context:f.context f.card) ;
  Alcotest.check strings "the steps"
    ["vf enable"; "mode on"; "create 47:0,47:1"]
    f.card.steps ;
  Alcotest.check strings "rows present" ["present"; "present"] (states f) ;
  Alcotest.(check string) "admission" "room for 2" (admission f)

(* The marks that the host asks the coordinator for while [f] runs, in order,
   each also set or cleared on the coordinator *)
let marks_asked f =
  let asked = ref [] in
  with_mark_call
    (fun ~__context ~pgpu ~value ->
      asked := value :: !asked ;
      Xapi_pgpu.mark_being_divided ~__context ~self:pgpu ~value
    )
    f ;
  List.rev !asked

(* A GPU bound to the nvidia driver on this host, asked to be divided *)
let nvidia_gpu ~__context =
  let host = Helpers.get_localhost ~__context in
  let pCI =
    Test_common.make_pci ~__context ~host ~vendor_id:"10de"
      ~driver_name:"nvidia" ~pci_id:H.card ()
  in
  let pgpu =
    Test_common.make_pgpu ~__context ~pCI ~host ~partition_mode:`disabled ()
  in
  (host, pgpu)

let set_and_cleared = Alcotest.(list bool)

(* Fault: the setter's own converge, which can divide the GPU, takes no
   mark *)
let the_setters_converge_holds_the_mark () =
  let __context = Test_common.make_test_database () in
  let host, pgpu = nvidia_gpu ~__context in
  Db.PGPU.set_partition_last_write ~__context ~self:pgpu ~value:"this" ;
  let asked =
    marks_asked (fun () ->
        Xapi_host.apply_partition_mode_intent ~__context ~host ~pgpu
          ~value:`enabled ~fence:"this"
    )
  in
  Alcotest.check set_and_cleared "set, then cleared" [true; false] asked ;
  Alcotest.(check bool)
    "not marked afterwards" false
    (Db.PGPU.get_being_divided ~__context ~self:pgpu)

(* Fault: the run for a new partition row, which can divide the GPU and make
   partitions, takes no mark *)
let the_run_for_a_new_row_holds_the_mark () =
  let __context = Test_common.make_test_database () in
  let host, pgpu = nvidia_gpu ~__context in
  Db.PGPU.set_partition_mode_intent ~__context ~self:pgpu ~value:`enabled ;
  let asked =
    marks_asked (fun () ->
        Xapi_host.with_gpu_partitioning_hold (fun held ->
            ignore (Xapi_host.run_for_new_row ~held ~__context ~host ~pgpu)
        )
        |> function
        | `Ran ->
            ()
        | `Busy ->
            Alcotest.fail "the hold was not taken"
    )
  in
  Alcotest.check set_and_cleared "set, then cleared" [true; false] asked ;
  Alcotest.(check bool)
    "not marked afterwards" false
    (Db.PGPU.get_being_divided ~__context ~self:pgpu)

(* Fault: the drain toward undivided takes no mark, so a VM can be placed on
   a GPU whose partitions are being destroyed *)
let the_drain_holds_the_mark () =
  let __context = Test_host.owed_setup () in
  let pgpu =
    Test_host.owed_card ~__context ~pci_id:H.card ~intent:`disabled ()
  in
  Db.PGPU.set_partition_mode ~__context ~self:pgpu ~value:`enabled ;
  let asked =
    marks_asked (fun () ->
        Atomic.set Xapi_host.every_card_requested false ;
        (* the host's own turn-off, which drains the GPU *)
        Test_host.evaluate_owed ~__context
          ~converge:(Test_host.not_called "converge")
          ()
    )
  in
  Alcotest.check set_and_cleared "set, then cleared" [true; false] asked ;
  Alcotest.(check bool)
    "not marked afterwards" false
    (Db.PGPU.get_being_divided ~__context ~self:pgpu)

let mark_not_set ~__context:_ ~pgpu:_ ~value =
  if value then failwith "the coordinator is away"

(* Fault: a mark that cannot be set raises out of the run for a new row, so
   the row that GPU_partition.create inserted stays pending although nothing
   ran *)
let a_new_row_whose_mark_cannot_be_set_is_declined () =
  let __context = Test_common.make_test_database () in
  let host, pgpu = nvidia_gpu ~__context in
  Db.PGPU.set_partition_mode_intent ~__context ~self:pgpu ~value:`enabled ;
  let ended = ref "not run" in
  with_mark_call mark_not_set (fun () ->
      Xapi_host.with_gpu_partitioning_hold (fun held ->
          ended :=
            match Xapi_host.run_for_new_row ~held ~__context ~host ~pgpu with
            | Xapi_gpu_partition.Declined _ ->
                "declined"
            | Made ->
                "made"
            | Waiting _ ->
                "waiting"
            | Unfinished _ ->
                "unfinished"
      )
      |> ignore
  ) ;
  Alcotest.(check string) "the run's end" "declined" !ended

(* Fault: a mark that cannot be set makes the setter fail with no retry, so
   its stored request waits for an unrelated evaluation *)
let a_setter_whose_mark_cannot_be_set_is_retried () =
  let __context = Test_common.make_test_database () in
  let host, pgpu = nvidia_gpu ~__context in
  Db.PGPU.set_partition_last_write ~__context ~self:pgpu ~value:"this" ;
  let retries = ref 0 in
  let code =
    with_retry_after_a_mark_failure
      (fun () -> incr retries)
      (fun () ->
        with_mark_call mark_not_set (fun () ->
            match
              Xapi_host.apply_partition_mode_intent ~__context ~host ~pgpu
                ~value:`enabled ~fence:"this"
            with
            | () ->
                "stored and run"
            | exception Api_errors.Server_error (code, _) ->
                code
        )
      )
  in
  Alcotest.(check string)
    "the setter's error" Api_errors.other_operation_in_progress code ;
  Alcotest.(check int) "a retry is asked" 1 !retries ;
  Alcotest.(check bool)
    "the request is stored and owed" true
    (Int64.compare
       (Db.PGPU.get_partition_applied ~__context ~self:pgpu)
       (Db.PGPU.get_partition_requested ~__context ~self:pgpu)
    < 0
    )

(* Fault: a mark that cannot be set raises out of the host's leave, past the
   drain's attempt count, so the leave never ends with the GPUs held *)
let a_drain_whose_mark_cannot_be_set_is_a_drain_to_finish () =
  let __context = Test_host.owed_setup () in
  let pgpu =
    Test_host.owed_card ~__context ~pci_id:H.card ~intent:`disabled ()
  in
  Db.PGPU.set_partition_mode ~__context ~self:pgpu ~value:`enabled ;
  (* the pool's switch is off: the host leaves, draining its GPUs *)
  Db.Pool.set_gpu_partitioning ~__context
    ~self:(Helpers.get_pool ~__context)
    ~value:`disabled ;
  let outcome = ref None in
  with_mark_call mark_not_set (fun () ->
      Test_host.evaluate_owed ~__context ~outcome
        ~converge:(Test_host.not_called "converge")
        ~turn_off:(Test_host.not_called "turn_off")
        ()
  ) ;
  let ended =
    match !outcome with
    | Some (Xapi_host.Retried why) ->
        why
    | Some Xapi_host.Done ->
        "done"
    | Some (Xapi_host.Held _) ->
        "held"
    | None ->
        "not run"
  in
  Alcotest.(check bool)
    ("a drain to finish, not an unexpected error: " ^ ended)
    true
    (String.starts_with ~prefix:"GPUs not drained yet" ended)

(* Fault: a retry that cannot be asked, after a mark that could not be
   cleared, replaces the converge's answer with its own error *)
let a_retry_that_cannot_be_asked_keeps_the_converges_answer () =
  let f = setup () in
  reboot f ;
  with_retry_after_a_mark_failure
    (fun () -> failwith "no thread")
    (fun () ->
      with_mark_call
        (fun ~__context ~pgpu ~value ->
          if value then
            Xapi_pgpu.mark_being_divided ~__context ~self:pgpu ~value
          else
            failwith "the coordinator is away"
        )
        (fun () -> start ~__context:f.context f.card)
    ) ;
  Alcotest.check strings "rows present" ["present"; "present"] (states f) ;
  Alcotest.(check int64) "the request is applied" (requested f) (applied f)

let test =
  [
    ( "a reboot rebuilds the kept partitions and admission admits again"
    , `Quick
    , a_reboot_rebuilds_the_kept_partitions_and_admission_admits_again
    )
  ; ( "a second start after the rebuild runs no step"
    , `Quick
    , a_second_start_after_the_rebuild_runs_no_step
    )
  ; ( "a restart with a VM running tears nothing down"
    , `Quick
    , a_restart_with_a_vm_running_tears_nothing_down
    )
  ; ( "a card with a VM running is not restored, but owed"
    , `Quick
    , a_card_with_a_vm_running_is_not_restored_but_owed
    )
  ; ( "the rebuild follows the pool's GPU partitioning"
    , `Quick
    , the_rebuild_follows_the_pools_gpu_partitioning
    )
  ; ( "a refused rebuild leaves the GPU without room"
    , `Quick
    , a_failed_rebuild_leaves_the_gpu_without_room ~retried:0
        (Gpu_partition_probe.Create_refused (Helper_refused "refused"))
    )
  ; ( "a rebuild of unknown outcome leaves the GPU without room"
    , `Quick
    , a_failed_rebuild_leaves_the_gpu_without_room ~retried:1
        (Gpu_partition_probe.Create_unknown "the helper was killed")
    )
  ; ( "a rebuild that cannot be satisfied runs no step"
    , `Quick
    , a_rebuild_that_cannot_be_satisfied_runs_no_step
    )
  ; ( "a row destroyed after the reboot is not made again"
    , `Quick
    , a_row_destroyed_after_the_reboot_is_not_made_again
    )
  ; ( "a vGPU VM is placed on the host only once its partitions are rebuilt"
    , `Quick
    , a_vgpu_vm_is_placed_on_the_host_only_once_its_partitions_are_rebuilt
    )
  ; ( "the rebuild holds the mark from its first read to its last step"
    , `Quick
    , the_rebuild_holds_the_mark_from_its_first_read_to_its_last_step
    )
  ; ("a marked GPU takes no VM", `Quick, a_marked_gpu_takes_no_vm)
  ; ( "the coordinator's mark waits for a placement in progress"
    , `Quick
    , the_coordinators_mark_waits_for_a_placement_in_progress
    )
  ; ( "a mark that cannot be set runs no step"
    , `Quick
    , a_mark_that_cannot_be_set_runs_no_step
    )
  ; ( "a VM placed before the mark keeps the GPU from being divided"
    , `Quick
    , a_vm_placed_before_the_mark_keeps_the_gpu_from_being_divided
    )
  ; ( "a mark left behind is cleared by the next evaluation"
    , `Quick
    , a_mark_left_behind_is_cleared_by_the_next_evaluation
    )
  ; ( "a mark left behind is cleared at the host's next start"
    , `Quick
    , a_mark_left_behind_is_cleared_at_the_hosts_next_start
    )
  ; ( "a coordinator without the mark does not stop the rebuild"
    , `Quick
    , a_coordinator_without_the_mark_does_not_stop_the_rebuild
    )
  ; ( "the setter's converge holds the mark"
    , `Quick
    , the_setters_converge_holds_the_mark
    )
  ; ( "the run for a new row holds the mark"
    , `Quick
    , the_run_for_a_new_row_holds_the_mark
    )
  ; ("the drain holds the mark", `Quick, the_drain_holds_the_mark)
  ; ( "a new row whose mark cannot be set is declined"
    , `Quick
    , a_new_row_whose_mark_cannot_be_set_is_declined
    )
  ; ( "a setter whose mark cannot be set is retried"
    , `Quick
    , a_setter_whose_mark_cannot_be_set_is_retried
    )
  ; ( "a drain whose mark cannot be set is a drain to finish"
    , `Quick
    , a_drain_whose_mark_cannot_be_set_is_a_drain_to_finish
    )
  ; ( "a retry that cannot be asked keeps the converge's answer"
    , `Quick
    , a_retry_that_cannot_be_asked_keeps_the_converges_answer
    )
  ]
