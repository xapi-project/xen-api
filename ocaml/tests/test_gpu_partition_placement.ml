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
 *
 *)

(* The placement policy: which partition of its GPU a vGPU is booked on.

   The comment above a case names a fault that compiles and turns the case
   red. *)

module Placement = Xapi_gpu_partition_placement
module O = Xapi_gpu_partition_occupancy
module C = Gpu.Gpu_capacity
module P = Xapi_gpu_partition
module T = Test_common

let ref_t () = Alcotest.testable (Fmt.of_to_string Ref.string_of) ( = )

(* The first partition a fixture made *)
let first_row = function
  | partition :: _ ->
      partition
  | [] ->
      Alcotest.fail "the fixture made no partition"

let p1 = 47L

let p2 = 35L

let partition_type ~__context ?(profile_id = p1) ?(max_vgpus = 1L) () =
  T.make_vgpu_type ~__context ~implementation:`nvidia ~partition_slices:1L
    ~partition_max_vgpus:max_vgpus ~partition_profile_id:profile_id ()

let card ~__context ?(mode = `enabled) () =
  let host = T.make_host ~__context () in
  T.make_pgpu ~__context ~host ~partition_mode:mode ()

let row ~__context ~pgpu ?(state = `present) ?(profile_id = p1) slot =
  T.make_gpu_partition ~__context ~pGPU:pgpu ~profile:"1g" ~state
    ~vendor_slot_id:slot ~profile_id ()

(* A vGPU being started: scheduled to [pgpu] at the card level, as admission
   left it, with no partition yet *)
let starting ~__context ~pgpu vgpu_type =
  T.make_vgpu ~__context ~_type:vgpu_type ~scheduled_to_be_resident_on:pgpu ()

let slot_of ~__context partition =
  Db.GPU_partition.get_vendor_slot_id ~__context ~self:partition

(* The vendor slot of the partition chosen, or "none" *)
let chosen ~__context self =
  match Placement.choice ~__context ~self with
  | Ok partition ->
      Int64.to_string (slot_of ~__context partition)
  | Error _ ->
      "none"

let check_chosen ~__context msg expected self =
  Alcotest.(check string) msg expected (chosen ~__context self)

(* Fault: the vGPU being booked counts as a holder of its own GPU, so the
   GPU's only free partition is never offered to it *)
let test_a_start_takes_the_only_free_partition () =
  let __context = T.make_test_database () in
  let t = partition_type ~__context () in
  let pgpu = card ~__context () in
  let _ = row ~__context ~pgpu 3L in
  check_chosen ~__context "the only free partition" "3"
    (starting ~__context ~pgpu t)

(* Fault: first fit or worst fit instead of best fit, or ties not broken by
   the GPU's order *)
let test_best_fit () =
  let __context = T.make_test_database () in
  let t = partition_type ~__context ~max_vgpus:2L () in
  let pgpu = card ~__context () in
  let _ = row ~__context ~pgpu 0L in
  let half = row ~__context ~pgpu 1L in
  let _ = row ~__context ~pgpu 2L in
  let _ =
    T.make_vgpu ~__context ~_type:t ~resident_on:pgpu
      ~resident_on_partition:half ()
  in
  check_chosen ~__context "the partition already bound to the type" "1"
    (starting ~__context ~pgpu t) ;
  let pgpu = card ~__context () in
  let _ = row ~__context ~pgpu 5L in
  let _ = row ~__context ~pgpu 4L in
  check_chosen ~__context "of two empty ones, the first in the GPU's order" "4"
    (starting ~__context ~pgpu t)

(* Fault: a row of another profile, or of an unknown one, is a candidate *)
let test_only_partitions_of_the_profile () =
  let __context = T.make_test_database () in
  let t = partition_type ~__context () in
  let pgpu = card ~__context () in
  let _ = row ~__context ~pgpu ~profile_id:p2 0L in
  let _ = row ~__context ~pgpu ~profile_id:(-1L) 1L in
  let self = starting ~__context ~pgpu t in
  check_chosen ~__context "no partition of the type's profile" "none" self ;
  let _ = row ~__context ~pgpu 2L in
  check_chosen ~__context "the one partition of the profile" "2" self

(* Fault: a type whose profile id is not known falls back to any row, as the
   lab's prototype chooser did *)
let test_unknown_profile_chooses_nothing () =
  let __context = T.make_test_database () in
  let t = partition_type ~__context ~profile_id:(-1L) () in
  let pgpu = card ~__context () in
  let _ = row ~__context ~pgpu 0L in
  let _ = row ~__context ~pgpu ~profile_id:(-1L) 1L in
  check_chosen ~__context "never a guess" "none" (starting ~__context ~pgpu t)

(* Fault: rows are offered on a GPU whose stored mode says it is not divided,
   or cannot be judged *)
let test_only_a_divided_gpu () =
  let __context = T.make_test_database () in
  let t = partition_type ~__context () in
  List.iter
    (fun (mode, name) ->
      let pgpu = card ~__context ~mode () in
      let _ = row ~__context ~pgpu 0L in
      check_chosen ~__context name "none" (starting ~__context ~pgpu t)
    )
    [
      (`unknown, "unknown")
    ; (`possibly_enabled, "possibly_enabled")
    ; (`disabled, "disabled")
    ; (`disable_on_reboot, "disable_on_reboot")
    ; (`not_in_use, "not_in_use")
    ] ;
  let pgpu = card ~__context () in
  let _ = row ~__context ~pgpu 0L in
  check_chosen ~__context "CONTROL: enabled" "0" (starting ~__context ~pgpu t)

(* Fault: a pending or destroying row, which names no GPU instance, is
   chosen *)
let test_only_present_partitions () =
  let __context = T.make_test_database () in
  let t = partition_type ~__context () in
  let pgpu = card ~__context () in
  let _ = row ~__context ~pgpu ~state:`pending 0L in
  let _ = row ~__context ~pgpu ~state:`destroying 1L in
  check_chosen ~__context "no present row" "none" (starting ~__context ~pgpu t)

(* Fault: a vGPU not scheduled to a GPU is placed on some GPU anyway *)
let test_not_scheduled_chooses_nothing () =
  let __context = T.make_test_database () in
  let t = partition_type ~__context () in
  let pgpu = card ~__context () in
  let _ = row ~__context ~pgpu 0L in
  check_chosen ~__context "no card-level reservation" "none"
    (T.make_vgpu ~__context ~_type:t ())

(* Fault: the moving vGPU is left out of the partition it still runs on
   (the lab's "max vgpu count is 1" failure), or counted twice so that a free
   second partition is not offered *)
let test_a_move_within_one_gpu_needs_a_second_partition () =
  let __context = T.make_test_database () in
  let t = partition_type ~__context () in
  let pgpu = card ~__context () in
  let a = row ~__context ~pgpu 0L in
  let self =
    T.make_vgpu ~__context ~_type:t ~resident_on:pgpu ~resident_on_partition:a
      ~scheduled_to_be_resident_on:pgpu ()
  in
  check_chosen ~__context "with one partition: none" "none" self ;
  let _ = row ~__context ~pgpu 1L in
  check_chosen ~__context "with two: the other one" "1" self

(* Fault: a full partition bound to the type, or one bound to another type, is
   chosen *)
let test_full_and_locked_partitions_are_skipped () =
  let __context = T.make_test_database () in
  let t = partition_type ~__context ~max_vgpus:2L () in
  let other = partition_type ~__context ~max_vgpus:2L () in
  let pgpu = card ~__context () in
  let full = row ~__context ~pgpu 0L in
  let locked = row ~__context ~pgpu 1L in
  List.iter
    (fun (vgpu_type, partition) ->
      ignore
        ( T.make_vgpu ~__context ~_type:vgpu_type ~resident_on:pgpu
            ~resident_on_partition:partition ()
          : API.ref_VGPU
          )
    )
    [(t, full); (t, full); (other, locked)] ;
  let self = starting ~__context ~pgpu t in
  check_chosen ~__context "a full one and one bound to another type" "none" self ;
  let _ = row ~__context ~pgpu 2L in
  check_chosen ~__context "an empty one is taken" "2" self

(* Fault: admission and the policy disagree, so a GPU admitted for a vGPU has
   no partition for it (or the other way round). Admission counts before the
   card-level reservation is written, the policy after it *)
let test_admission_and_the_policy_agree () =
  let __context = T.make_test_database () in
  let t = partition_type ~__context () in
  let other = partition_type ~__context () in
  List.iter
    (fun self ->
      Db.VGPU_type.set_compatible_types_on_pgpu ~__context ~self ~value:[self]
    )
    [t; other] ;
  let agree msg pgpu =
    let admitted =
      match
        Xapi_pgpu_helpers.get_remaining_capacity_internal ~__context ~self:pgpu
          ~vgpu_type:t ~pre_allocate_list:[]
      with
      | Ok n ->
          n > 0L
      | Error _ ->
          false
    in
    let self = starting ~__context ~pgpu t in
    Alcotest.(check bool)
      msg admitted
      (Result.is_ok (Placement.choice ~__context ~self)) ;
    Db.VGPU.destroy ~__context ~self
  in
  let pgpu =
    T.make_pgpu ~__context
      ~host:(T.make_host ~__context ())
      ~partition_mode:`enabled ~supported_VGPU_types:[t; other]
      ~enabled_VGPU_types:[t; other] ()
  in
  agree "no rows" pgpu ;
  let a = row ~__context ~pgpu 0L in
  agree "one free row" pgpu ;
  let _ =
    T.make_vgpu ~__context ~_type:other ~resident_on:pgpu
      ~resident_on_partition:a ()
  in
  agree "the only row bound to another type" pgpu ;
  let _ = row ~__context ~pgpu 1L in
  agree "a second, free row" pgpu

(* Fault: a dry run's placements differ from what the commits book, so a VM
   passes the dry run and is refused at the start, or the other way round *)
let test_the_dry_run_places_as_the_policy_books () =
  let __context = T.make_test_database () in
  let t = partition_type ~__context ~max_vgpus:2L () in
  let pgpu = card ~__context () in
  let _ = row ~__context ~pgpu 0L in
  let _ = row ~__context ~pgpu 1L in
  let first = T.make_vgpu ~__context ~_type:t () in
  let second = T.make_vgpu ~__context ~_type:t () in
  let request =
    match O.request_of ~__context ~vgpu_type:t with
    | Ok r ->
        r
    | Error why ->
        Alcotest.fail why
  in
  let occupancy instances =
    List.map
      (fun ((i : O.instance), partition) ->
        match i.occupancy with
        | C.Empty ->
            Printf.sprintf "%Ld:0" (slot_of ~__context partition)
        | C.Bound {occupants; _} ->
            Printf.sprintf "%Ld:%d" (slot_of ~__context partition) occupants
      )
      instances
  in
  let dry =
    O.instances ~__context ~pgpu ~pre_allocated:[first; second] request
    |> occupancy
  in
  List.iter
    (fun self ->
      Db.VGPU.set_scheduled_to_be_resident_on ~__context ~self ~value:pgpu ;
      match P.reserve_nolock ~__context ~self Placement.placement with
      | P.Reserved _ ->
          ()
      | r ->
          Alcotest.failf "not booked: %s" (P.string_of_reservation r)
    )
    [first; second] ;
  let booked = O.instances ~__context ~pgpu request |> occupancy in
  Alcotest.(check (list string)) "the same partitions" dry booked ;
  Alcotest.(check (list string)) "both on the first" ["0:2"; "1:0"] booked

(* Fault: the policy answers None where it has a pick, or a pick where it has
   none *)
let test_choose_by_policy_is_the_choice () =
  let __context = T.make_test_database () in
  let t = partition_type ~__context () in
  let pgpu = card ~__context () in
  let self = starting ~__context ~pgpu t in
  Alcotest.(check bool)
    "no partition: None" true
    (Option.is_none (Placement.choose_by_policy ~__context ~self)) ;
  let partition = row ~__context ~pgpu 0L in
  Alcotest.(check bool)
    "a partition: that one" true
    (Placement.choose_by_policy ~__context ~self = Some partition)

(* -- the policy where VMs are placed ----------------------------------------

   Through Vgpuops and the forwarder, as VM.start, the migrations and the
   receive of a VM from another pool book. The GPUs are mxgpu, which reserves
   an SR-IOV function without an RPC; the partition-backed type is counted as
   for any vendor. *)

module Placed = struct
  module F = Api_server_common.Forwarder

  (* A divided GPU with [rows] free partitions of profile [p1] and as many
     free functions *)
  let gpu ~__context ~host ~group ~vgpu_type ?(bus = 0x0b) rows =
    let pf =
      T.make_pci ~__context ~host
        ~pci_id:(Printf.sprintf "0000:%02x:00.0" bus)
        ()
    in
    for f = 1 to max 1 (List.length rows) do
      ignore
        ( T.make_pci ~__context ~host ~physical_function:pf
            ~pci_id:(Printf.sprintf "0000:%02x:00.%d" bus f)
            ()
          : API.ref_PCI
          )
    done ;
    let pgpu =
      T.make_pgpu ~__context ~host ~pCI:pf ~gPU_group:group ~size:8L
        ~supported_VGPU_types:[vgpu_type] ~enabled_VGPU_types:[vgpu_type]
        ~supported_VGPU_max_capacities:[(vgpu_type, 8L)]
        ~partition_mode:`enabled ()
    in
    (pgpu, List.map (fun slot -> row ~__context ~pgpu slot) rows)

  let setup () =
    let __context = T.make_test_database () in
    let group = T.make_gpu_group ~__context () in
    let vgpu_type =
      T.make_vgpu_type ~__context ~implementation:`mxgpu ~size:1L
        ~partition_slices:1L ~partition_max_vgpus:1L ~partition_profile_id:p1 ()
    in
    let host = T.make_host ~__context ~name_label:"dest" () in
    (__context, group, vgpu_type, host)

  (* A VM whose vGPU is resident somewhere runs, as a VM being migrated
     does *)
  let vm_with_vgpu ~__context ~group ~vgpu_type ?resident_on
      ?resident_on_partition () =
    let vm = T.make_vm ~__context () in
    if Option.is_some resident_on || Option.is_some resident_on_partition then
      Db.VM.set_power_state ~__context ~self:vm ~value:`Running ;
    let vgpu =
      T.make_vgpu ~__context ~vM:vm ~gPU_group:group ~_type:vgpu_type
        ?resident_on ?resident_on_partition ()
    in
    (vm, vgpu)

  let booked ~__context vgpu =
    Db.VGPU.get_scheduled_to_be_resident_on_partition ~__context ~self:vgpu

  let refused_code f =
    try f () ; None with Api_errors.Server_error (code, _) -> Some code

  (* Fault: Host.allocate_resources_for_vm, the receive of a VM from another
     pool, books with no policy, so the sender has no instance to pin the
     vGPU to, and the driver chooses one that nothing booked; or the arrival
     does not take up the booking *)
  let test_a_vm_from_another_pool_is_booked_and_confirmed_on_arrival () =
    let __context, group, vgpu_type, host = setup () in
    let pgpu, rows = gpu ~__context ~host ~group ~vgpu_type [0L] in
    let vm, vgpu = vm_with_vgpu ~__context ~group ~vgpu_type () in
    F.Host.allocate_resources_for_vm ~__context ~self:host ~vm ~live:true ;
    let partition = first_row rows in
    Alcotest.(check (pair (ref_t ()) (ref_t ())))
      "the PGPU is reserved and its partition booked" (pgpu, partition)
      ( Db.VGPU.get_scheduled_to_be_resident_on ~__context ~self:vgpu
      , booked ~__context vgpu
      ) ;
    (* The arriving vGPU's plugged event *)
    Helpers.with_global_lock (fun () ->
        P.confirm_nolock ~__context ~self:vgpu ~pgpu
    ) ;
    Alcotest.(check (pair (ref_t ()) (ref_t ())))
      "the arrival runs on the booked partition" (partition, Ref.null)
      ( Db.VGPU.get_resident_on_partition ~__context ~self:vgpu
      , booked ~__context vgpu
      )

  (* Fault: a VM that does not run (a halted or suspended one, moved with its
     storage) is booked a partition at the destination, which then needs a
     free one to move at all, and holds it while it does not run *)
  let test_a_vm_not_live_from_another_pool_is_not_booked () =
    let __context, group, vgpu_type, host = setup () in
    let pgpu, _ = gpu ~__context ~host ~group ~vgpu_type [0L] in
    let vm, vgpu = vm_with_vgpu ~__context ~group ~vgpu_type () in
    F.Host.allocate_resources_for_vm ~__context ~self:host ~vm ~live:false ;
    Alcotest.(check (pair (ref_t ()) (ref_t ())))
      "the PGPU is reserved, no partition is booked" (pgpu, Ref.null)
      ( Db.VGPU.get_scheduled_to_be_resident_on ~__context ~self:vgpu
      , booked ~__context vgpu
      )

  (* Fault: a destination with no free partition admits the VM, which then
     moves and runs on no instance, or on one another VM holds *)
  let test_a_full_destination_refuses_a_vm_from_another_pool () =
    let __context, group, vgpu_type, host = setup () in
    let pgpu, rows = gpu ~__context ~host ~group ~vgpu_type [0L] in
    let _ =
      vm_with_vgpu ~__context ~group ~vgpu_type ~resident_on:pgpu
        ~resident_on_partition:(first_row rows) ()
    in
    let vm, _ = vm_with_vgpu ~__context ~group ~vgpu_type () in
    Alcotest.(check (option string))
      "refused before the move" (Some Api_errors.vm_requires_vgpu)
      (refused_code (fun () ->
           F.Host.allocate_resources_for_vm ~__context ~self:host ~vm ~live:true
       )
      )

  (* Fault: a move that fails after the booking leaves it held. The sender's
     cleanup destroys the VM's record at the destination; the booking must
     go with it, or the partition is lost to every other VM *)
  let test_a_failed_move_from_another_pool_releases_its_booking () =
    let __context, group, vgpu_type, host = setup () in
    let pgpu, rows = gpu ~__context ~host ~group ~vgpu_type [0L] in
    (* A second function: the destroyed record's function stays reserved,
       which this case does not test *)
    let _ =
      T.make_pci ~__context ~host
        ~physical_function:(Db.PGPU.get_PCI ~__context ~self:pgpu)
        ~pci_id:"0000:0b:00.2" ()
    in
    let vm, vgpu = vm_with_vgpu ~__context ~group ~vgpu_type () in
    F.Host.allocate_resources_for_vm ~__context ~self:host ~vm ~live:true ;
    Alcotest.(check (ref_t ()))
      "fixture: booked" (first_row rows) (booked ~__context vgpu) ;
    Xapi_vm_helpers.destroy ~__context ~self:vm ;
    let other, other_vgpu = vm_with_vgpu ~__context ~group ~vgpu_type () in
    F.Host.allocate_resources_for_vm ~__context ~self:host ~vm:other ~live:true ;
    Alcotest.(check (ref_t ()))
      "the next VM books the partition" (first_row rows)
      (booked ~__context other_vgpu)

  (* Fault: the migration sites book with no policy, so the source's booking
     is never moved and the destination's instance is booked by nothing *)
  let test_a_migration_books_the_destination () =
    let __context, group, vgpu_type, host = setup () in
    let _, rows = gpu ~__context ~host ~group ~vgpu_type [0L] in
    let source = T.make_gpu_partition ~__context ~profile_id:p1 () in
    let vm, vgpu =
      vm_with_vgpu ~__context ~group ~vgpu_type ~resident_on_partition:source ()
    in
    F.VM.allocate_vm_to_host_locked ~placement:F.VM.migration_placement
      ~__context ~vm ~host
      ~snapshot:(Db.VM.get_record ~__context ~self:vm)
      () ;
    Alcotest.(check (pair (ref_t ()) (ref_t ())))
      "the source is still held and the destination booked"
      (source, first_row rows)
      ( Db.VGPU.get_resident_on_partition ~__context ~self:vgpu
      , booked ~__context vgpu
      )

  (* Fault: a move within one GPU is offered the partition it runs on (the
     driver then refuses the second vGPU on it), or is refused although a
     second partition is free *)
  let test_a_move_within_one_gpu () =
    let __context, group, vgpu_type, host = setup () in
    let pgpu, rows = gpu ~__context ~host ~group ~vgpu_type [0L] in
    let vm, vgpu =
      vm_with_vgpu ~__context ~group ~vgpu_type ~resident_on:pgpu
        ~resident_on_partition:(first_row rows) ()
    in
    let move () =
      F.VM.allocate_vm_to_host_locked ~placement:F.VM.migration_placement
        ~__context ~vm ~host
        ~snapshot:(Db.VM.get_record ~__context ~self:vm)
        ()
    in
    Alcotest.(check (option string))
      "one partition: refused" (Some Api_errors.vm_requires_vgpu)
      (refused_code move) ;
    Alcotest.(check (ref_t ()))
      "nothing is booked" Ref.null (booked ~__context vgpu) ;
    Alcotest.(check (ref_t ()))
      "the VM still runs on its partition" (first_row rows)
      (Db.VGPU.get_resident_on_partition ~__context ~self:vgpu) ;
    let second = row ~__context ~pgpu 1L in
    ignore
      ( T.make_pci ~__context ~host
          ~physical_function:(Db.PGPU.get_PCI ~__context ~self:pgpu)
          ~pci_id:"0000:0b:00.2" ()
        : API.ref_PCI
        ) ;
    move () ;
    Alcotest.(check (ref_t ()))
      "two partitions: the other one is booked" second (booked ~__context vgpu)

  (* Fault: a start on a GPU with no free partition goes ahead unpinned (the
     lab's five-minute FAILED_TO_START_EMULATOR) instead of being refused
     before the VM runs *)
  let test_a_start_with_no_free_partition_is_refused () =
    let __context, group, vgpu_type, host = setup () in
    let _, rows = gpu ~__context ~host ~group ~vgpu_type [0L] in
    let first, _ = vm_with_vgpu ~__context ~group ~vgpu_type () in
    let start vm () =
      F.VM.allocate_vm_to_host ~placement:F.VM.start_placement ~__context ~vm
        ~host
        ~snapshot:(Db.VM.get_record ~__context ~self:vm)
        ()
    in
    start first () ;
    let second, vgpu = vm_with_vgpu ~__context ~group ~vgpu_type () in
    Alcotest.(check (option string))
      "the second start is refused" (Some Api_errors.vm_requires_vgpu)
      (refused_code (start second)) ;
    Alcotest.(check (ref_t ()))
      "nothing is booked for it" Ref.null (booked ~__context vgpu) ;
    Alcotest.(check (ref_t ()))
      "nor is it scheduled to the GPU" Ref.null
      (Db.VGPU.get_scheduled_to_be_resident_on ~__context ~self:vgpu) ;
    Alcotest.(check (list (ref_t ())))
      "the first VM keeps its booking"
      (Db.VM.get_VGPUs ~__context ~self:first)
      (Db.GPU_partition.get_scheduled_VGPUs ~__context ~self:(first_row rows))

  (* Fault: the PGPU is chosen before the policy and a policy that finds
     nothing on it refuses the VM although a later PGPU has a partition *)
  let test_the_next_gpu_when_the_policy_finds_none () =
    let __context, group, vgpu_type, host = setup () in
    (* depth first: the fuller GPU, [a], is tried first *)
    let a, _ = gpu ~__context ~host ~group ~vgpu_type ~bus:0x0a [0L] in
    let b, b_rows = gpu ~__context ~host ~group ~vgpu_type ~bus:0x0b [0L; 1L] in
    let asked = ref [] in
    let policy =
      P.Placed_by
        (fun ~__context ~self ->
          let pgpu = Db.VGPU.get_scheduled_to_be_resident_on ~__context ~self in
          asked := pgpu :: !asked ;
          if pgpu = b then
            Some (first_row b_rows)
          else
            None
        )
    in
    let vm, vgpu = vm_with_vgpu ~__context ~group ~vgpu_type () in
    Vgpuops.create_vgpus ~placement:policy ~__context host
      (vm, Db.VM.get_record ~__context ~self:vm)
      true ;
    Alcotest.(check (list (ref_t ())))
      "the policy is asked on each GPU in turn" [a; b] (List.rev !asked) ;
    Alcotest.(check (pair (ref_t ()) (ref_t ())))
      "booked on the second GPU"
      (b, first_row b_rows)
      ( Db.VGPU.get_scheduled_to_be_resident_on ~__context ~self:vgpu
      , booked ~__context vgpu
      ) ;
    (* and with no GPU left, the VM is refused *)
    let vm, _ = vm_with_vgpu ~__context ~group ~vgpu_type () in
    Alcotest.(check (option string))
      "no GPU with a partition: refused" (Some Api_errors.vm_requires_vgpu)
      (refused_code (fun () ->
           Vgpuops.create_vgpus ~placement:(P.Placed_by P.choose_none)
             ~__context host
             (vm, Db.VM.get_record ~__context ~self:vm)
             true
       )
      )
end

(* -- the sender of a VM to another pool --------------------------------------

   The test database plays the destination pool, which the sender reads
   through the XenAPI client. *)

module Sender = struct
  module F = Api_server_common.Forwarder
  module Md = Xapi_xenops.Xenopsd_metadata

  (* The destination pool's answers to the sender's reads, from the test
     database, as its XenAPI server gives them *)
  let client ~__context =
    let ok contents = Rpc.{success= true; contents; is_notification= false} in
    let rpc (call : Rpc.call) =
      match (call.Rpc.name, call.Rpc.params) with
      | "VM.get_VGPUs", [_; self] ->
          ok
            (API.rpc_of_ref_VGPU_set
               (Db.VM.get_VGPUs ~__context ~self:(API.ref_VM_of_rpc self))
            )
      | "VGPU.get_scheduled_to_be_resident_on_partition", [_; self] ->
          ok
            (API.rpc_of_ref_GPU_partition
               (Db.VGPU.get_scheduled_to_be_resident_on_partition ~__context
                  ~self:(API.ref_VGPU_of_rpc self)
               )
            )
      | "VGPU.get_device", [_; self] ->
          ok
            (API.rpc_of_string
               (Db.VGPU.get_device ~__context ~self:(API.ref_VGPU_of_rpc self))
            )
      | "GPU_partition.get_state", [_; self] ->
          ok
            (API.rpc_of_gpu_partition_state
               (Db.GPU_partition.get_state ~__context
                  ~self:(API.ref_GPU_partition_of_rpc self)
               )
            )
      | "GPU_partition.get_vendor_slot_id", [_; self] ->
          ok
            (API.rpc_of_int64
               (Db.GPU_partition.get_vendor_slot_id ~__context
                  ~self:(API.ref_GPU_partition_of_rpc self)
               )
            )
      | name, _ ->
          Alcotest.failf "the sender made an unexpected call: %s" name
    in
    (rpc, Ref.make_secret ())

  (* The destination, with the VM's record booked on instance 4 *)
  let booked_destination () =
    let __context, group, vgpu_type, host = Placed.setup () in
    let _, rows = Placed.gpu ~__context ~host ~group ~vgpu_type [4L] in
    let vm, vgpu = Placed.vm_with_vgpu ~__context ~group ~vgpu_type () in
    F.Host.allocate_resources_for_vm ~__context ~self:host ~vm ~live:true ;
    (__context, vm, Db.VGPU.get_device ~__context ~self:vgpu, first_row rows)

  let ids = function
    | Md.Other_pool ids ->
        ids
    | Md.Within_pool ->
        Alcotest.fail "the destination was read as within the pool"

  let instance_ids = Alcotest.(list (pair string int64))

  (* A destination where [call] fails with [code] *)
  let failing ~call ~code rpc (c : Rpc.call) =
    if String.equal c.Rpc.name call then
      API.response_of_failure code [call]
    else
      rpc c

  (* Fault: the sender reads its own pool's booking, or the destination's
     partition and not its instance id, or keys the id by another field than
     the device the metadata is keyed by *)
  let test_reads_the_instance_booked_at_the_destination () =
    let __context, vm, device, _ = booked_destination () in
    let rpc, session_id = client ~__context in
    Alcotest.check instance_ids "the booked instance, by device"
      [(device, 4L)]
      (ids (Xapi_vm_migrate.destination_instance_ids ~rpc ~session_id vm))

  (* Fault: a destination of a version that does not know partitions fails
     every migration of a VM with a vGPU, or leaves the source's instance
     id in *)
  let test_a_destination_that_cannot_book_sends_the_vm_unpinned () =
    let __context, vm, _, _ = booked_destination () in
    let rpc, session_id = client ~__context in
    let rpc =
      failing ~call:"VGPU.get_scheduled_to_be_resident_on_partition"
        ~code:Api_errors.message_method_unknown rpc
    in
    Alcotest.check instance_ids "no instance" []
      (ids (Xapi_vm_migrate.destination_instance_ids ~rpc ~session_id vm))

  (* Fault: a read that fails is taken for a destination that cannot book,
     so the VM is sent unpinned to a destination that booked an instance,
     and the driver may run it on another one *)
  let test_a_failed_read_refuses_the_move () =
    let __context, vm, _, _ = booked_destination () in
    let rpc, session_id = client ~__context in
    let rpc =
      failing ~call:"GPU_partition.get_vendor_slot_id"
        ~code:Api_errors.internal_error rpc
    in
    match Xapi_vm_migrate.destination_instance_ids ~rpc ~session_id vm with
    | _ ->
        Alcotest.fail "the move was not refused"
    | exception Xapi_vm_migrate.Destination_instances_unread _ ->
        ()

  (* Fault: the id of a booked partition that the destination's GPU no
     longer shows is sent, so the vGPU daemon there is given an instance
     that is gone, or a placeholder id *)
  let test_a_booked_partition_no_longer_shown_refuses_the_move () =
    let __context, vm, _, partition = booked_destination () in
    let rpc, session_id = client ~__context in
    List.iter
      (fun state ->
        Db.GPU_partition.set_state ~__context ~self:partition ~value:state ;
        match Xapi_vm_migrate.destination_instance_ids ~rpc ~session_id vm with
        | _ ->
            Alcotest.failf "a %s partition was sent"
              (Rpc.to_string (API.rpc_of_gpu_partition_state state))
        | exception Xapi_vm_migrate.Destination_instances_unread _ ->
            ()
      )
      [`pending; `destroying]
end

(* -- a start that fails after its booking ----------------------------------

   VM.start reserves under the global lock, runs the start on the host, and
   then always clears the reservations: forward_to_suitable_host and
   reserve_memory_for_vm do so in a [finally]. Each case books with the
   policy, fails the start at one point, clears as the [finally] does, and
   then destroys the booked partition with no toolstack restart. *)

module Failed_start = struct
  module F = Api_server_common.Forwarder

  let setup () =
    let __context, group, vgpu_type, host = Placed.setup () in
    let pgpu, rows = Placed.gpu ~__context ~host ~group ~vgpu_type [0L] in
    let vm, vgpu = Placed.vm_with_vgpu ~__context ~group ~vgpu_type () in
    F.VM.allocate_vm_to_host ~placement:F.VM.start_placement ~__context ~vm
      ~host
      ~snapshot:(Db.VM.get_record ~__context ~self:vm)
      () ;
    let partition = first_row rows in
    Alcotest.(check (ref_t ()))
      "the start booked the partition" partition
      (Placed.booked ~__context vgpu) ;
    (__context, pgpu, partition, vm, vgpu)

  (* As the [finally] of a start that failed *)
  let clear ~__context ~vm =
    Helpers.with_global_lock (fun () ->
        F.VM.clear_reservations ~failed:true ~__context ~vm
    )

  let check_released ~__context ~partition ~vgpu =
    Alcotest.(check (pair (ref_t ()) (ref_t ())))
      "the vGPU holds no partition" (Ref.null, Ref.null)
      ( Db.VGPU.get_resident_on_partition ~__context ~self:vgpu
      , Db.VGPU.get_scheduled_to_be_resident_on_partition ~__context ~self:vgpu
      ) ;
    Alcotest.(check (pair (ref_t ()) (ref_t ())))
      "nor a PGPU" (Ref.null, Ref.null)
      ( Db.VGPU.get_resident_on ~__context ~self:vgpu
      , Db.VGPU.get_scheduled_to_be_resident_on ~__context ~self:vgpu
      ) ;
    match P.mark_destroying ~__context ~self:partition with
    | `present ->
        ()
    | _ ->
        Alcotest.fail "the partition was not present"
    | exception Api_errors.Server_error (code, _) ->
        Alcotest.failf "the booked partition cannot be destroyed: %s" code

  (* Fault: the reservation is not aborted when the start fails before the
     vGPU runs (in xenopsd, or in the vGPU daemon before its function is
     plugged) *)
  let test_before_the_vgpu_is_confirmed () =
    let __context, _, partition, vm, vgpu = setup () in
    clear ~__context ~vm ;
    check_released ~__context ~partition ~vgpu

  (* Fault: only the reservation is cleared. The function's plugged event
     confirms the vGPU on its PGPU and partition while the domain starts; the
     vGPU daemon then fails and the domain is destroyed, but the VM's power
     state never left Halted, so nothing resets it, and the confirmed
     partition stayed held: a destroy was refused naming the halted VM *)
  let test_after_the_vgpu_is_confirmed () =
    let __context, pgpu, partition, vm, vgpu = setup () in
    Helpers.with_global_lock (fun () ->
        P.confirm_nolock ~__context ~self:vgpu ~pgpu
    ) ;
    Alcotest.(check (ref_t ()))
      "confirmed on the partition" partition
      (Db.VGPU.get_resident_on_partition ~__context ~self:vgpu) ;
    clear ~__context ~vm ;
    check_released ~__context ~partition ~vgpu

  (* Fault: as above, when a read marked the booked partition pending before
     the confirmation (the start's enabling of the GPU's functions removes
     its instances) *)
  let test_after_a_confirmation_of_a_pending_partition () =
    let __context, pgpu, partition, vm, vgpu = setup () in
    Db.GPU_partition.set_state ~__context ~self:partition ~value:`pending ;
    Helpers.with_global_lock (fun () ->
        P.confirm_nolock ~__context ~self:vgpu ~pgpu
    ) ;
    clear ~__context ~vm ;
    Db.GPU_partition.set_state ~__context ~self:partition ~value:`present ;
    check_released ~__context ~partition ~vgpu

  (* Fault: confirm writes whatever it is given. The function's plugged event
     reads the scheduled PGPU, the start fails and its clearing runs, and
     then the event's confirm arrives: it recorded the halted VM's vGPU as
     resident on the card and on the partition, which then held a partition
     until the VM next started *)
  let test_a_confirm_after_the_clearing_writes_nothing () =
    let __context, pgpu, partition, vm, vgpu = setup () in
    clear ~__context ~vm ;
    Helpers.with_global_lock (fun () ->
        P.confirm_nolock ~__context ~self:vgpu ~pgpu
    ) ;
    check_released ~__context ~partition ~vgpu

  (* Fault: only a vGPU on a partition is guarded, so the late confirm still
     records a whole-GPU vGPU of a halted VM as resident on its PGPU *)
  let test_a_late_confirm_of_a_whole_gpu_vgpu_writes_nothing () =
    let __context = Test_common.make_test_database () in
    let pgpu = Test_common.make_pgpu ~__context () in
    let vgpu =
      Test_common.make_vgpu ~__context ~scheduled_to_be_resident_on:pgpu ()
    in
    Db.VGPU.set_scheduled_to_be_resident_on ~__context ~self:vgpu
      ~value:Ref.null ;
    Helpers.with_global_lock (fun () ->
        P.confirm_nolock ~__context ~self:vgpu ~pgpu
    ) ;
    Alcotest.(check (ref_t ()))
      "not resident on the PGPU" Ref.null
      (Db.VGPU.get_resident_on ~__context ~self:vgpu)

  (* Fault: the guard compares with nothing, or refuses a confirm that is
     still due, so a vGPU whose reservation stands is never confirmed *)
  let test_a_confirm_still_due_is_recorded () =
    let __context, pgpu, partition, _, vgpu = setup () in
    Helpers.with_global_lock (fun () ->
        P.confirm_nolock ~__context ~self:vgpu ~pgpu
    ) ;
    Alcotest.(check (pair (ref_t ()) (ref_t ())))
      "resident on its PGPU and partition" (pgpu, partition)
      ( Db.VGPU.get_resident_on ~__context ~self:vgpu
      , Db.VGPU.get_resident_on_partition ~__context ~self:vgpu
      )

  (* Fault: the clearing releases a running VM's partition too, so every
     migration, whose clearing runs while the VM runs, gives up the partition
     the VM runs on *)
  let test_a_running_vm_keeps_its_partition () =
    let __context, pgpu, partition, vm, vgpu = setup () in
    Helpers.with_global_lock (fun () ->
        P.confirm_nolock ~__context ~self:vgpu ~pgpu
    ) ;
    Db.VM.set_power_state ~__context ~self:vm ~value:`Running ;
    clear ~__context ~vm ;
    Alcotest.(check (pair (ref_t ()) (ref_t ())))
      "still resident on its PGPU and partition" (pgpu, partition)
      ( Db.VGPU.get_resident_on ~__context ~self:vgpu
      , Db.VGPU.get_resident_on_partition ~__context ~self:vgpu
      )

  (* Fault: the release follows the power state alone, which may not read
     running yet when a start that succeeded clears its reservations, so a
     VM that runs loses its partition *)
  let test_a_successful_start_keeps_its_partition () =
    let __context, pgpu, partition, vm, vgpu = setup () in
    Helpers.with_global_lock (fun () ->
        P.confirm_nolock ~__context ~self:vgpu ~pgpu ;
        F.VM.clear_reservations ~failed:false ~__context ~vm
    ) ;
    Alcotest.(check (pair (ref_t ()) (ref_t ())))
      "still halted in the database, but resident on its PGPU and partition"
      (pgpu, partition)
      ( Db.VGPU.get_resident_on ~__context ~self:vgpu
      , Db.VGPU.get_resident_on_partition ~__context ~self:vgpu
      )
end

(* -- a reserved partition and the GPU's layout ------------------------------

   Between the booking and the VM's arrival only the reservation holds the
   partition. Nothing that changes the GPU's layout may take it away then, or
   the VM arrives on an instance that is gone. *)

module Reserved = struct
  let in_use ~__context ~partition ~vm =
    match P.mark_destroying ~__context ~self:partition with
    | _ ->
        Alcotest.fail "the reserved partition was marked for destroying"
    | exception Api_errors.Server_error (code, args) ->
        Alcotest.(check (pair string (list string)))
          "refused as in use by the VM"
          ( Api_errors.gpu_partition_in_use_by_vm
          , [Ref.string_of partition; Ref.string_of vm]
          )
          (code, args) ;
        Alcotest.(check bool)
          "the partition is still present" true
          (Db.GPU_partition.get_state ~__context ~self:partition = `present)

  (* Fault: a destroy counts only the VMs that run on the partition, and
     takes one booked by a VM that is starting *)
  let test_a_starting_vms_partition_is_not_destroyed () =
    let __context, pgpu, partition, vm, _ = Failed_start.setup () in
    in_use ~__context ~partition ~vm ;
    Alcotest.(check bool)
      "and the drain waits for it" true
      (Xapi_gpu_drain.card_occupied ~__context ~card:pgpu)

  (* Fault: as above, for a partition booked as the destination of a move,
     whose VM still runs on its source *)
  let test_a_destination_partition_is_not_destroyed () =
    let __context, group, vgpu_type, host = Placed.setup () in
    let pgpu, rows = Placed.gpu ~__context ~host ~group ~vgpu_type [0L] in
    let source = T.make_gpu_partition ~__context ~profile_id:p1 () in
    let vm, _ =
      Placed.vm_with_vgpu ~__context ~group ~vgpu_type
        ~resident_on_partition:source ()
    in
    Api_server_common.Forwarder.VM.allocate_vm_to_host_locked
      ~placement:Api_server_common.Forwarder.VM.migration_placement ~__context
      ~vm ~host
      ~snapshot:(Db.VM.get_record ~__context ~self:vm)
      () ;
    in_use ~__context ~partition:(first_row rows) ~vm ;
    Alcotest.(check bool)
      "and the drain waits for it" true
      (Xapi_gpu_drain.card_occupied ~__context ~card:pgpu)

  (* Positive control: once the reservation is cleared, the partition can be
     destroyed and the GPU drained *)
  let test_a_cleared_reservation_frees_the_partition () =
    let __context, pgpu, partition, vm, _ = Failed_start.setup () in
    Failed_start.clear ~__context ~vm ;
    Alcotest.(check bool)
      "the drain does not wait" false
      (Xapi_gpu_drain.card_occupied ~__context ~card:pgpu) ;
    Alcotest.(check bool)
      "the partition is marked" true
      (P.mark_destroying ~__context ~self:partition = `present)
end

let test =
  [
    ( "a start takes the only free partition"
    , `Quick
    , test_a_start_takes_the_only_free_partition
    )
  ; ("best fit", `Quick, test_best_fit)
  ; ( "only partitions of the type's profile"
    , `Quick
    , test_only_partitions_of_the_profile
    )
  ; ( "a type whose profile is not known chooses nothing"
    , `Quick
    , test_unknown_profile_chooses_nothing
    )
  ; ("only a divided GPU", `Quick, test_only_a_divided_gpu)
  ; ("only present partitions", `Quick, test_only_present_partitions)
  ; ( "a vGPU not scheduled to a GPU chooses nothing"
    , `Quick
    , test_not_scheduled_chooses_nothing
    )
  ; ( "a move within one GPU needs a second partition"
    , `Quick
    , test_a_move_within_one_gpu_needs_a_second_partition
    )
  ; ( "full and locked partitions are skipped"
    , `Quick
    , test_full_and_locked_partitions_are_skipped
    )
  ; ( "admission and the policy agree"
    , `Quick
    , test_admission_and_the_policy_agree
    )
  ; ( "the dry run places as the policy books"
    , `Quick
    , test_the_dry_run_places_as_the_policy_books
    )
  ; ( "choose_by_policy is the choice"
    , `Quick
    , test_choose_by_policy_is_the_choice
    )
  ; ( "placed: a VM from another pool is booked and confirmed on arrival"
    , `Quick
    , Placed.test_a_vm_from_another_pool_is_booked_and_confirmed_on_arrival
    )
  ; ( "placed: a VM not live from another pool is not booked"
    , `Quick
    , Placed.test_a_vm_not_live_from_another_pool_is_not_booked
    )
  ; ( "placed: a full destination refuses a VM from another pool"
    , `Quick
    , Placed.test_a_full_destination_refuses_a_vm_from_another_pool
    )
  ; ( "placed: a failed move from another pool releases its booking"
    , `Quick
    , Placed.test_a_failed_move_from_another_pool_releases_its_booking
    )
  ; ( "sender: reads the instance booked at the destination"
    , `Quick
    , Sender.test_reads_the_instance_booked_at_the_destination
    )
  ; ( "sender: a destination that cannot book sends the VM unpinned"
    , `Quick
    , Sender.test_a_destination_that_cannot_book_sends_the_vm_unpinned
    )
  ; ( "sender: a failed read refuses the move"
    , `Quick
    , Sender.test_a_failed_read_refuses_the_move
    )
  ; ( "sender: a booked partition no longer shown refuses the move"
    , `Quick
    , Sender.test_a_booked_partition_no_longer_shown_refuses_the_move
    )
  ; ( "placed: a migration books the destination"
    , `Quick
    , Placed.test_a_migration_books_the_destination
    )
  ; ("placed: a move within one GPU", `Quick, Placed.test_a_move_within_one_gpu)
  ; ( "placed: a start with no free partition is refused"
    , `Quick
    , Placed.test_a_start_with_no_free_partition_is_refused
    )
  ; ( "placed: the next GPU when the policy finds none"
    , `Quick
    , Placed.test_the_next_gpu_when_the_policy_finds_none
    )
  ; ( "failed start: released before the vGPU is confirmed"
    , `Quick
    , Failed_start.test_before_the_vgpu_is_confirmed
    )
  ; ( "failed start: released after the vGPU is confirmed"
    , `Quick
    , Failed_start.test_after_the_vgpu_is_confirmed
    )
  ; ( "failed start: released after a pending partition is confirmed"
    , `Quick
    , Failed_start.test_after_a_confirmation_of_a_pending_partition
    )
  ; ( "CONTROL failed start: a running VM keeps its partition"
    , `Quick
    , Failed_start.test_a_running_vm_keeps_its_partition
    )
  ; ( "failed start: a confirm after the clearing writes nothing"
    , `Quick
    , Failed_start.test_a_confirm_after_the_clearing_writes_nothing
    )
  ; ( "failed start: a late confirm of a whole-GPU vGPU writes nothing"
    , `Quick
    , Failed_start.test_a_late_confirm_of_a_whole_gpu_vgpu_writes_nothing
    )
  ; ( "CONTROL failed start: a confirm still due is recorded"
    , `Quick
    , Failed_start.test_a_confirm_still_due_is_recorded
    )
  ; ( "reserved: a starting VM's partition is not destroyed"
    , `Quick
    , Reserved.test_a_starting_vms_partition_is_not_destroyed
    )
  ; ( "reserved: a destination partition is not destroyed"
    , `Quick
    , Reserved.test_a_destination_partition_is_not_destroyed
    )
  ; ( "CONTROL reserved: a cleared reservation frees the partition"
    , `Quick
    , Reserved.test_a_cleared_reservation_frees_the_partition
    )
  ; ( "CONTROL failed start: a successful start keeps its partition"
    , `Quick
    , Failed_start.test_a_successful_start_keeps_its_partition
    )
  ]
