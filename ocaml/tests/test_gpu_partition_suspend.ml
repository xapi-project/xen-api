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

(* A suspended VM keeps its GPU partition, and resumes on it or not at all.

   The comment above a case names a fault that compiles and turns the case
   red. *)

module Placement = Xapi_gpu_partition_placement
module P = Xapi_gpu_partition
module T = Test_common
module F = Api_server_common.Forwarder
module Placed = Test_gpu_partition_placement.Placed

let ref_t () = Alcotest.testable (Fmt.of_to_string Ref.string_of) ( = )

let p1 = Test_gpu_partition_placement.p1

let p2 = Test_gpu_partition_placement.p2

let row = Test_gpu_partition_placement.row

let first_row = Test_gpu_partition_placement.first_row

let slot_of ~__context partition =
  Db.GPU_partition.get_vendor_slot_id ~__context ~self:partition

let refs ~__context vgpu =
  ( Db.VGPU.get_resident_on_partition ~__context ~self:vgpu
  , Db.VGPU.get_scheduled_to_be_resident_on_partition ~__context ~self:vgpu
  )

let check_refs ~__context msg expected vgpu =
  Alcotest.(check (pair (ref_t ()) (ref_t ())))
    msg expected (refs ~__context vgpu)

(* The vendor slot of the partition the policy books, or why there is none *)
let chosen ~__context self =
  match Placement.choice ~__context ~self with
  | Ok partition ->
      Int64.to_string (slot_of ~__context partition)
  | Error _ ->
      "none"

(* A GPU of a test host with one function per row, and a VM whose vGPU runs
   on the first row: the fixture of the placement tests, on a GPU with
   [rows] *)
let running ?(rows = [0L]) () =
  let __context, group, vgpu_type, host = Placed.setup () in
  let pgpu, rows = Placed.gpu ~__context ~host ~group ~vgpu_type rows in
  let partition = first_row rows in
  let vm, vgpu =
    Placed.vm_with_vgpu ~__context ~group ~vgpu_type ~resident_on:pgpu
      ~resident_on_partition:partition ()
  in
  (__context, (group, vgpu_type, host), pgpu, rows, vm, vgpu)

let suspend ~__context vm =
  Xapi_vm_lifecycle.force_state_reset ~__context ~self:vm ~value:`Suspended

(* A VM suspended on the first row of a GPU with [rows] *)
let suspended ?rows () =
  let ((__context, _, _, rows, vm, vgpu) as fixture) = running ?rows () in
  suspend ~__context vm ;
  check_refs ~__context "the suspended vGPU kept its partition"
    (first_row rows, Ref.null)
    vgpu ;
  fixture

(* As VM.resume and VM.resume_on reserve *)
let resume ~__context ~host vm () =
  F.VM.allocate_vm_to_host ~placement:F.VM.start_placement ~__context ~vm ~host
    ~snapshot:(Db.VM.get_record ~__context ~self:vm)
    ()

let refused_code = Placed.refused_code

(* -- suspend keeps the partition, halt releases it -------------------------- *)

module Lifecycle = struct
  (* The card-level fields of a vGPU, which a suspend clears as a halt does *)
  let card_level ~__context vgpu =
    ( Db.VGPU.get_resident_on ~__context ~self:vgpu
    , Db.VGPU.get_scheduled_to_be_resident_on ~__context ~self:vgpu
    , Db.VGPU.get_PCI ~__context ~self:vgpu
    )

  let check_card_level_cleared ~__context msg vgpu =
    Alcotest.(check (triple (ref_t ()) (ref_t ()) (ref_t ())))
      msg
      (Ref.null, Ref.null, Ref.null)
      (card_level ~__context vgpu)

  (* Fault: the suspend still applies Release_halted, as before this
     change *)
  let test_a_suspend_keeps_the_partition () =
    let __context, _, pgpu, rows, vm, vgpu = running () in
    let pci = T.make_pci ~__context () in
    Db.VGPU.set_PCI ~__context ~self:vgpu ~value:pci ;
    Db.VGPU.set_scheduled_to_be_resident_on ~__context ~self:vgpu ~value:pgpu ;
    suspend ~__context vm ;
    check_refs ~__context "resident kept, nothing scheduled"
      (first_row rows, Ref.null)
      vgpu ;
    check_card_level_cleared ~__context
      "the card-level fields are cleared as before" vgpu ;
    Alcotest.(check (option (ref_t ())))
      "the vGPU kept its partition"
      (Some (first_row rows))
      (P.kept_partition ~__context ~self:vgpu)

  (* Fault: the split lets a halt keep the partition too *)
  let test_a_halt_releases_the_partition () =
    let __context, _, _, _, vm, vgpu = running () in
    Xapi_vm_lifecycle.force_state_reset ~__context ~self:vm ~value:`Halted ;
    check_refs ~__context "both cleared" (Ref.null, Ref.null) vgpu ;
    check_card_level_cleared ~__context "the card-level fields are cleared" vgpu ;
    Alcotest.(check (option (ref_t ())))
      "nothing kept" None
      (P.kept_partition ~__context ~self:vgpu)

  (* Fault: a halt of a suspended VM (hard_shutdown) leaves the partition
     held, so it is never given back *)
  let test_a_suspended_vm_halted_releases_it () =
    let __context, _, _, rows, vm, vgpu = suspended () in
    Xapi_vm_lifecycle.force_state_reset ~__context ~self:vm ~value:`Halted ;
    check_refs ~__context "both cleared" (Ref.null, Ref.null) vgpu ;
    Alcotest.(check bool)
      "the partition can be destroyed" true
      (P.mark_destroying ~__context ~self:(first_row rows) = `present)

  (* Fault: a checkpoint, which passes through Suspended, takes the release
     branch: the running VM would lose its PGPU and partition *)
  let test_a_checkpoint_clears_nothing () =
    let __context, _, pgpu, rows, vm, vgpu = running () in
    Db.VM.add_to_current_operations ~__context ~self:vm ~key:"task"
      ~value:`checkpoint ;
    (* as xenopsd's events reset the VM during the checkpoint *)
    Xapi_vm_lifecycle.force_state_reset_keep_current_operations ~__context
      ~self:vm ~value:`Suspended ;
    Alcotest.(check (ref_t ()))
      "still resident on its PGPU" pgpu
      (Db.VGPU.get_resident_on ~__context ~self:vgpu) ;
    check_refs ~__context "still resident on its partition"
      (first_row rows, Ref.null)
      vgpu

  (* Fault: the restart sweep clears the resident reference with the
     scheduled one, so a suspended VM loses its partition at every master
     start *)
  let test_the_restart_sweep_keeps_it () =
    let __context, _, _, rows, _, vgpu = suspended () in
    Db.VGPU.set_scheduled_to_be_resident_on_partition ~__context ~self:vgpu
      ~value:(first_row rows) ;
    P.apply ~__context ~self:vgpu Gpu.Gpu_partition_lifecycle.Restart_sweep ;
    check_refs ~__context "resident kept, the scheduled one swept"
      (first_row rows, Ref.null)
      vgpu

  (* Fault: a time-sliced vGPU's card-level fields are not cleared as before
     on suspend (the card-level accounting changes) *)
  let test_card_level_is_unchanged_for_a_time_sliced_vgpu () =
    let __context = T.make_test_database () in
    let host = T.make_host ~__context () in
    let pgpu = T.make_pgpu ~__context ~host () in
    let vm = T.make_vm ~__context () in
    Db.VM.set_power_state ~__context ~self:vm ~value:`Running ;
    let vgpu_type = T.make_vgpu_type ~__context ~implementation:`nvidia () in
    let vgpu =
      T.make_vgpu ~__context ~vM:vm ~_type:vgpu_type ~resident_on:pgpu
        ~scheduled_to_be_resident_on:pgpu ~pCI:(T.make_pci ~__context ()) ()
    in
    suspend ~__context vm ;
    check_card_level_cleared ~__context "cleared as before" vgpu ;
    check_refs ~__context "no partition" (Ref.null, Ref.null) vgpu ;
    Alcotest.(check (list (ref_t ())))
      "the PGPU holds nothing" []
      (Db.PGPU.get_resident_VGPUs ~__context ~self:pgpu)
end

(* -- the partition a suspended VM keeps is taken ---------------------------- *)

module Held = struct
  (* Fault: the reader leaves the suspended vGPU's binding out for everyone,
     so a second VM takes the partition while the first is away *)
  let test_a_second_vm_is_refused_the_partition () =
    let __context, (group, vgpu_type, host), _, rows, _, _ = suspended () in
    let other, other_vgpu =
      Placed.vm_with_vgpu ~__context ~group ~vgpu_type ()
    in
    Alcotest.(check (option string))
      "refused" (Some Api_errors.vm_requires_vgpu)
      (refused_code (resume ~__context ~host other)) ;
    Alcotest.(check (ref_t ()))
      "nothing is booked for it" Ref.null
      (Db.VGPU.get_scheduled_to_be_resident_on_partition ~__context
         ~self:other_vgpu
      ) ;
    Alcotest.(check int)
      "the suspended VM's partition has one occupant" 1
      (List.length
         (Db.GPU_partition.get_resident_VGPUs ~__context ~self:(first_row rows))
      )

  (* Fault: as above, when another partition is free: the second VM must get
     that one *)
  let test_a_second_vm_takes_another_partition () =
    let __context, (group, vgpu_type, host), _, rows, _, _ =
      suspended ~rows:[0L; 1L] ()
    in
    let other, other_vgpu =
      Placed.vm_with_vgpu ~__context ~group ~vgpu_type ()
    in
    resume ~__context ~host other () ;
    Alcotest.(check int64)
      "booked on the other partition" 1L
      (slot_of ~__context
         (Db.VGPU.get_scheduled_to_be_resident_on_partition ~__context
            ~self:other_vgpu
         )
      ) ;
    Alcotest.(check bool)
      "not on the kept one" true
      (Db.GPU_partition.get_scheduled_VGPUs ~__context ~self:(first_row rows)
      = []
      )

  (* Fault: a destroy counts only the VMs that run on or are scheduled to the
     partition, and removes a suspended VM's partition *)
  let test_a_destroy_is_refused () =
    let __context, _, _, rows, vm, _ = suspended () in
    Test_gpu_partition_placement.Reserved.in_use ~__context
      ~partition:(first_row rows) ~vm

  (* Fault: the drain undivides a GPU whose partition a suspended VM keeps *)
  let test_the_drain_waits () =
    let __context, _, pgpu, _, _, _ = suspended () in
    Alcotest.(check bool)
      "the card is occupied" true
      (Xapi_gpu_drain.card_occupied ~__context ~card:pgpu) ;
    Alcotest.(check bool)
      "by a row the last read showed" true
      (Xapi_gpu_drain.card_occupied_by_shown_rows ~__context ~card:pgpu)
end

(* -- the reader, for a vGPU returning to the partition it kept ------------- *)

module Reader = struct
  module O = Xapi_gpu_partition_occupancy

  let request ~__context vgpu_type =
    match O.request_of ~__context ~vgpu_type with
    | Ok r ->
        r
    | Error why ->
        Alcotest.fail why

  (* The vendor slot and occupants of each partition offered *)
  let offered ~__context ?pre_allocated ?placing ?kept ~pgpu vgpu_type =
    O.instances ~__context ~pgpu ?pre_allocated ?placing ?kept
      (request ~__context vgpu_type)
    |> List.map (fun ((i : O.instance), partition) ->
        let occupants =
          match i.occupancy with
          | Gpu.Gpu_capacity.Empty ->
              0
          | Gpu.Gpu_capacity.Bound {occupants; _} ->
              occupants
        in
        Printf.sprintf "%Ld:%d" (slot_of ~__context partition) occupants
    )

  (* Fault: [kept] leaves the binding out for another vGPU than [placing], or
     offers every partition of the GPU *)
  let test_only_the_kept_partition_without_its_binding () =
    let __context, (_, vgpu_type, _), pgpu, rows, _, vgpu =
      suspended ~rows:[0L; 1L] ()
    in
    let kept = first_row rows in
    let offered ?placing ?kept () =
      offered ~__context ~pgpu ?placing ?kept vgpu_type
    in
    Alcotest.(check (list string))
      "for any other vGPU it is taken" ["0:1"; "1:0"] (offered ()) ;
    Alcotest.(check (list string))
      "for the vGPU that kept it, it alone, free" ["0:0"]
      (offered ~placing:vgpu ~kept ()) ;
    let other = T.make_vgpu ~__context ~_type:vgpu_type () in
    Alcotest.(check (list string))
      "for another vGPU naming it, it alone, taken" ["0:1"]
      (offered ~placing:other ~kept ())

  (* Fault: a partition that is not a present one of the GPU is offered to
     the vGPU that kept it *)
  let test_a_kept_partition_not_present_is_not_offered () =
    let __context, (_, vgpu_type, _), pgpu, rows, _, vgpu =
      suspended ~rows:[0L; 1L] ()
    in
    let kept = first_row rows in
    Db.GPU_partition.set_state ~__context ~self:kept ~value:`pending ;
    Alcotest.(check (list string))
      "nothing" []
      (offered ~__context ~pgpu ~placing:vgpu ~kept vgpu_type)

  (* Fault: a dry run's vGPU that kept a partition of the GPU takes a second
     slot, on top of the binding that counts already *)
  let test_a_dry_runs_kept_vgpu_takes_no_slot () =
    let __context, (_, vgpu_type, _), pgpu, rows, _, vgpu =
      suspended ~rows:[0L; 1L] ()
    in
    ignore rows ;
    Alcotest.(check (list string))
      "only its own binding" ["0:1"; "1:0"]
      (offered ~__context ~pgpu ~pre_allocated:[vgpu] vgpu_type) ;
    let starting = T.make_vgpu ~__context ~_type:vgpu_type () in
    Alcotest.(check (list string))
      "CONTROL: a vGPU that kept nothing takes the free one" ["0:1"; "1:1"]
      (offered ~__context ~pgpu ~pre_allocated:[starting] vgpu_type)
end

let test =
  [
    ( "lifecycle: a suspend keeps the partition"
    , `Quick
    , Lifecycle.test_a_suspend_keeps_the_partition
    )
  ; ( "CONTROL lifecycle: a halt releases the partition"
    , `Quick
    , Lifecycle.test_a_halt_releases_the_partition
    )
  ; ( "lifecycle: a suspended VM that is halted releases it"
    , `Quick
    , Lifecycle.test_a_suspended_vm_halted_releases_it
    )
  ; ( "lifecycle: a checkpoint clears nothing"
    , `Quick
    , Lifecycle.test_a_checkpoint_clears_nothing
    )
  ; ( "lifecycle: the restart sweep keeps it"
    , `Quick
    , Lifecycle.test_the_restart_sweep_keeps_it
    )
  ; ( "CONTROL lifecycle: card level unchanged for a time-sliced vGPU"
    , `Quick
    , Lifecycle.test_card_level_is_unchanged_for_a_time_sliced_vgpu
    )
  ; ( "held: a second VM is refused the partition"
    , `Quick
    , Held.test_a_second_vm_is_refused_the_partition
    )
  ; ( "held: a second VM takes another partition"
    , `Quick
    , Held.test_a_second_vm_takes_another_partition
    )
  ; ("held: a destroy is refused", `Quick, Held.test_a_destroy_is_refused)
  ; ("held: the drain waits", `Quick, Held.test_the_drain_waits)
  ; ( "reader: only the kept partition, without its binding"
    , `Quick
    , Reader.test_only_the_kept_partition_without_its_binding
    )
  ; ( "reader: a kept partition not present is not offered"
    , `Quick
    , Reader.test_a_kept_partition_not_present_is_not_offered
    )
  ; ( "reader: a dry run's kept vGPU takes no slot"
    , `Quick
    , Reader.test_a_dry_runs_kept_vgpu_takes_no_slot
    )
  ]
