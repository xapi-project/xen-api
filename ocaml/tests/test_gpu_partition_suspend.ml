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

  (* Fault: a whole GPU is passed through to another VM while a suspended
     VM's partition is on it: the card-level lists, which the passthrough
     count reads, do not show a vGPU that runs nowhere *)
  let test_the_gpu_is_not_passed_through () =
    let __context, _, pgpu, _, vm, _ = suspended () in
    let whole = T.make_vgpu_type ~__context ~implementation:`passthrough () in
    Db.PGPU.add_supported_VGPU_types ~__context ~self:pgpu ~value:whole ;
    Db.PGPU.add_enabled_VGPU_types ~__context ~self:pgpu ~value:whole ;
    let capacity () =
      match
        Xapi_pgpu_helpers.get_remaining_capacity_internal ~__context ~self:pgpu
          ~vgpu_type:whole ~pre_allocate_list:[]
      with
      | Ok n ->
          Int64.to_string n
      | Error r ->
          Vgpu_refusal.to_string r
    in
    Alcotest.(check bool)
      "refused while the partition is kept" true
      (capacity () <> "1") ;
    Xapi_vm_lifecycle.force_state_reset ~__context ~self:vm ~value:`Halted ;
    Alcotest.(check string)
      "CONTROL: free once the VM is halted" "1" (capacity ())

  (* Fault: the GPU of a suspended VM's partition moves to another group,
     which its vGPU does not ask for *)
  let test_the_gpu_keeps_its_group () =
    let __context, _, pgpu, _, vm, _ = suspended () in
    let group = T.make_gpu_group ~__context () in
    Alcotest.(check (option (pair string (list string))))
      "refused, naming the VM"
      (Some (Api_errors.pgpu_in_use_by_vm, [Ref.string_of vm]))
      ( try
          Xapi_pgpu.set_GPU_group ~__context ~self:pgpu ~value:group ;
          None
        with Api_errors.Server_error (code, args) -> Some (code, args)
      ) ;
    Xapi_vm_lifecycle.force_state_reset ~__context ~self:vm ~value:`Halted ;
    Xapi_pgpu.set_GPU_group ~__context ~self:pgpu ~value:group ;
    Alcotest.(check (ref_t ()))
      "CONTROL: moved once the VM is halted" group
      (Db.PGPU.get_GPU_group ~__context ~self:pgpu)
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

(* -- resume books the partition it kept, or is refused ---------------------- *)

module Resume = struct
  (* The vGPU at the chooser, as allocate_vgpu_to_gpu leaves it *)
  let at_the_chooser ~__context ~pgpu vgpu =
    Db.VGPU.set_scheduled_to_be_resident_on ~__context ~self:vgpu ~value:pgpu

  (* Fault: the resuming vGPU's own binding counts, so a VM cannot resume on a
     full GPU *)
  let test_on_a_full_gpu () =
    let __context, _, pgpu, _, _, vgpu = suspended () in
    at_the_chooser ~__context ~pgpu vgpu ;
    Alcotest.(check string) "the partition it kept" "0" (chosen ~__context vgpu)

  (* Fault: the kept partition is not preferred: best fit takes the first
     free one in the GPU's order *)
  let test_the_kept_partition_and_no_other () =
    let __context, (group, vgpu_type, _), pgpu, rows, vm, vgpu =
      running ~rows:[1L; 0L] ()
    in
    ignore (group, vgpu_type) ;
    Alcotest.(check int64)
      "the VM ran on slot 1" 1L
      (slot_of ~__context (first_row rows)) ;
    suspend ~__context vm ;
    at_the_chooser ~__context ~pgpu vgpu ;
    Alcotest.(check string)
      "slot 1, though slot 0 is free" "1" (chosen ~__context vgpu)

  (* Fault: a kept partition that cannot be used is replaced by another free
     one, so the VM resumes on other hardware *)
  let test_a_kept_partition_that_cannot_be_used () =
    List.iter
      (fun (name, spoil) ->
        let __context, (_, vgpu_type, _), pgpu, rows, _, vgpu =
          suspended ~rows:[0L; 1L] ()
        in
        spoil ~__context ~vgpu_type ~vgpu (first_row rows) ;
        at_the_chooser ~__context ~pgpu vgpu ;
        Alcotest.(check string) name "none" (chosen ~__context vgpu)
      )
      [
        ( "pending"
        , fun ~__context ~vgpu_type:_ ~vgpu:_ self ->
            Db.GPU_partition.set_state ~__context ~self ~value:`pending
        )
      ; ( "destroying"
        , fun ~__context ~vgpu_type:_ ~vgpu:_ self ->
            Db.GPU_partition.set_state ~__context ~self ~value:`destroying
        )
      ; ( "of another profile"
        , fun ~__context ~vgpu_type:_ ~vgpu:_ self ->
            Db.GPU_partition.set_profile_id ~__context ~self ~value:p2
        )
      ; ( "of an unknown profile"
        , fun ~__context ~vgpu_type:_ ~vgpu:_ self ->
            Db.GPU_partition.set_profile_id ~__context ~self ~value:(-1L)
        )
      ; ( "on another GPU of the host"
        , fun ~__context ~vgpu_type:_ ~vgpu:_ self ->
            let host =
              Db.PGPU.get_host ~__context
                ~self:(Db.GPU_partition.get_PGPU ~__context ~self)
            in
            Db.GPU_partition.set_PGPU ~__context ~self
              ~value:(T.make_pgpu ~__context ~host ~partition_mode:`enabled ())
        )
      ; ( "taken by another vGPU"
        , fun ~__context ~vgpu_type ~vgpu:_ self ->
            ignore
              ( T.make_vgpu ~__context ~_type:vgpu_type
                  ~scheduled_to_be_resident_on_partition:self ()
                : API.ref_VGPU
                )
        )
      ]

  (* Fault: admission counts the kept partition as taken by the resuming
     vGPU, or offers it the whole GPU; either way admission and the chooser
     disagree *)
  let test_admission_and_the_chooser_agree () =
    let agree name spoil =
      let __context, (_, vgpu_type, _), pgpu, rows, _, vgpu =
        suspended ~rows:[0L; 1L] ()
      in
      spoil ~__context (first_row rows) ;
      let admitted =
        match
          Xapi_pgpu_helpers.get_remaining_capacity_returning ~__context
            ~self:pgpu ~vgpu_type ~vgpu ~kept:(first_row rows)
            ~pre_allocate_list:[]
        with
        | Ok n ->
            n > 0L
        | Error _ ->
            false
      in
      at_the_chooser ~__context ~pgpu vgpu ;
      Alcotest.(check bool)
        name admitted
        (Result.is_ok (Placement.choice ~__context ~self:vgpu))
    in
    agree "usable" (fun ~__context:_ _ -> ()) ;
    agree "pending" (fun ~__context self ->
        Db.GPU_partition.set_state ~__context ~self ~value:`pending
    ) ;
    agree "of another profile" (fun ~__context self ->
        Db.GPU_partition.set_profile_id ~__context ~self ~value:p2
    )

  (* Fault: a dry run gives a second kept vGPU of the same VM a slot of its
     own on top of its kept binding, so a VM with two vGPUs cannot resume on
     a full GPU *)
  let test_a_vm_with_two_kept_partitions () =
    let __context, (group, vgpu_type, host), pgpu, rows, vm, first =
      running ~rows:[0L; 1L] ()
    in
    let second =
      T.make_vgpu ~__context ~vM:vm ~gPU_group:group ~_type:vgpu_type
        ~resident_on:pgpu ~resident_on_partition:(List.nth rows 1) ()
    in
    suspend ~__context vm ;
    Xapi_vm_helpers.assert_gpus_available ~__context ~self:vm ~host ;
    resume ~__context ~host vm () ;
    check_refs ~__context "the first on its own"
      (first_row rows, first_row rows)
      first ;
    check_refs ~__context "the second on its own"
      (List.nth rows 1, List.nth rows 1)
      second

  (* Fault: the first vGPU booked again counts twice on the partition it
     kept, once resident and once scheduled, so the second vGPU of the VM,
     which kept the same partition, finds it full: the dry run admits the
     host and the booking refuses *)
  let test_two_vgpus_that_kept_one_partition () =
    let __context, group, _, host = Placed.setup () in
    let vgpu_type =
      T.make_vgpu_type ~__context ~implementation:`mxgpu ~size:1L
        ~partition_slices:1L ~partition_max_vgpus:2L ~partition_profile_id:p1 ()
    in
    let pgpu, rows = Placed.gpu ~__context ~host ~group ~vgpu_type [0L] in
    ignore
      ( T.make_pci ~__context ~host
          ~physical_function:(Db.PGPU.get_PCI ~__context ~self:pgpu)
          ~pci_id:"0000:0b:00.2" ()
        : API.ref_PCI
        ) ;
    let kept = first_row rows in
    let vm = T.make_vm ~__context () in
    Db.VM.set_power_state ~__context ~self:vm ~value:`Running ;
    let vgpu () =
      T.make_vgpu ~__context ~vM:vm ~gPU_group:group ~_type:vgpu_type
        ~resident_on:pgpu ~resident_on_partition:kept ()
    in
    let first = vgpu () in
    let second = vgpu () in
    suspend ~__context vm ;
    Xapi_vm_helpers.assert_gpus_available ~__context ~self:vm ~host ;
    resume ~__context ~host vm () ;
    List.iter
      (fun (name, self) -> check_refs ~__context name (kept, kept) self)
      [("the first", first); ("the second", second)] ;
    let other, _ = Placed.vm_with_vgpu ~__context ~group ~vgpu_type () in
    Alcotest.(check (option string))
      "the partition is full for another VM" (Some Api_errors.vm_requires_vgpu)
      (refused_code (resume ~__context ~host other))

  (* Fault: the resume is not booked (no pin) or booked on another
     partition *)
  let test_a_resume_books_and_pins_it () =
    let __context, (_, _, host), _, rows, vm, vgpu = suspended () in
    resume ~__context ~host vm () ;
    check_refs ~__context "kept and booked"
      (first_row rows, first_row rows)
      vgpu ;
    Alcotest.(check string)
      "the device model is pinned to its instance" "mig-gpu-instance-id=0"
      (P.start_extra_args ~__context ~scheduled:(first_row rows)
         ~resident:(first_row rows) ~extra_args:""
      )

  (* Fault: a resume whose kept partition is gone or not present goes ahead
     on another partition, or unpinned *)
  let test_a_resume_is_refused_before_anything_runs () =
    List.iter
      (fun (name, spoil) ->
        let __context, (_, _, host), _, rows, vm, vgpu =
          suspended ~rows:[0L; 1L] ()
        in
        spoil ~__context (first_row rows) ;
        Alcotest.(check (option string))
          name (Some Api_errors.vm_requires_vgpu)
          (refused_code (resume ~__context ~host vm)) ;
        Alcotest.(check (ref_t ()))
          (name ^ ": not scheduled to a GPU")
          Ref.null
          (Db.VGPU.get_scheduled_to_be_resident_on ~__context ~self:vgpu) ;
        Alcotest.(check (ref_t ()))
          (name ^ ": nothing booked")
          Ref.null
          (Db.VGPU.get_scheduled_to_be_resident_on_partition ~__context
             ~self:vgpu
          ) ;
        Alcotest.(check (ref_t ()))
          (name ^ ": the VM is not scheduled to the host")
          Ref.null
          (Db.VM.get_scheduled_to_be_resident_on ~__context ~self:vm)
      )
      [
        ( "pending"
        , fun ~__context self ->
            Db.GPU_partition.set_state ~__context ~self ~value:`pending
        )
      ; ( "destroying"
        , fun ~__context self ->
            Db.GPU_partition.set_state ~__context ~self ~value:`destroying
        )
      ]

  (* Fault: a resume that fails after the vGPU was confirmed leaves it
     resident on its PGPU, so the vGPU no longer counts as kept and the next
     resume needs a second partition *)
  let test_a_failed_resume_keeps_the_partition () =
    List.iter
      (fun (name, confirmed) ->
        let __context, (_, _, host), pgpu, rows, vm, vgpu = suspended () in
        resume ~__context ~host vm () ;
        if confirmed then
          Helpers.with_global_lock (fun () ->
              P.confirm_nolock ~__context ~self:vgpu ~pgpu
          ) ;
        Test_gpu_partition_placement.Failed_start.clear ~__context ~vm ;
        check_refs ~__context (name ^ ": kept") (first_row rows, Ref.null) vgpu ;
        Alcotest.(check (ref_t ()))
          (name ^ ": on no PGPU") Ref.null
          (Db.VGPU.get_resident_on ~__context ~self:vgpu) ;
        resume ~__context ~host vm () ;
        check_refs ~__context
          (name ^ ": the next resume books it again")
          (first_row rows, first_row rows)
          vgpu
      )
      [("before the confirmation", false); ("after the confirmation", true)]

  (* Positive control: a resume that succeeded leaves the VM on its PGPU and
     partition *)
  let test_a_resumed_vm_runs_on_it () =
    let __context, (_, _, host), pgpu, rows, vm, vgpu = suspended () in
    resume ~__context ~host vm () ;
    Helpers.with_global_lock (fun () ->
        P.confirm_nolock ~__context ~self:vgpu ~pgpu ;
        Db.VM.set_power_state ~__context ~self:vm ~value:`Running ;
        F.VM.clear_reservations ~failed:false ~__context ~vm
    ) ;
    check_refs ~__context "resident on it" (first_row rows, Ref.null) vgpu ;
    Alcotest.(check (ref_t ()))
      "on its PGPU" pgpu
      (Db.VGPU.get_resident_on ~__context ~self:vgpu) ;
    Alcotest.(check (option (ref_t ())))
      "a running vGPU kept nothing" None
      (P.kept_partition ~__context ~self:vgpu)
end

(* -- a suspended VM moved to another host ------------------------------- *)

module Move = struct
  (* A VM suspended on the first row of a GPU of its host, and another host
     with a GPU of [rows] free partitions of the same profile *)
  let setup ?(rows = [0L]) () =
    let ((__context, (group, vgpu_type, _), _, _, _, _) as fixture) =
      suspended ()
    in
    let elsewhere = T.make_host ~__context ~name_label:"elsewhere" () in
    let target, target_rows =
      Placed.gpu ~__context ~host:elsewhere ~group ~vgpu_type ~bus:0x0c rows
    in
    (fixture, elsewhere, target, target_rows)

  let check_free ~__context msg partition =
    Alcotest.(check bool)
      msg true
      (P.mark_destroying ~__context ~self:partition = `present)

  (* As the [finally] of a resume that failed, with what the VM held when
     the call began *)
  let fail ~__context ~vm ~before =
    Helpers.with_global_lock (fun () ->
        F.VM.clear_reservations_from ~before ~failed:true ~__context ~vm
    )

  (* Fault: a resume on another host is refused, as if the VM were tied to
     the host of its partition, or is booked without the source being given
     up once it runs there *)
  let test_another_host_books_anew () =
    let (__context, _, _, rows, vm, vgpu), elsewhere, target, target_rows =
      setup ()
    in
    Xapi_vm_helpers.assert_gpus_available ~__context ~self:vm ~host:elsewhere ;
    resume ~__context ~host:elsewhere vm () ;
    check_refs ~__context "the source held, the target booked"
      (first_row rows, first_row target_rows)
      vgpu ;
    Alcotest.(check string)
      "the device model is pinned to the target's instance"
      "mig-gpu-instance-id=0"
      (P.start_extra_args ~__context ~scheduled:(first_row target_rows)
         ~resident:(first_row rows) ~extra_args:""
      ) ;
    Helpers.with_global_lock (fun () ->
        P.confirm_nolock ~__context ~self:vgpu ~pgpu:target
    ) ;
    check_refs ~__context "once it runs there, resident on the target"
      (first_row target_rows, Ref.null)
      vgpu ;
    check_free ~__context "the source is given up" (first_row rows)

  (* Fault: a full target is admitted, or its refusal gives up the source *)
  let test_a_full_target_refuses_and_keeps_the_source () =
    let ( (__context, (group, vgpu_type, _), _, rows, vm, vgpu)
        , elsewhere
        , target
        , target_rows ) =
      setup ()
    in
    let _, _ =
      Placed.vm_with_vgpu ~__context ~group ~vgpu_type ~resident_on:target
        ~resident_on_partition:(first_row target_rows) ()
    in
    Alcotest.(check (option string))
      "the dry run refuses" (Some Api_errors.vm_requires_vgpu)
      (refused_code (fun () ->
           Xapi_vm_helpers.assert_gpus_available ~__context ~self:vm
             ~host:elsewhere
       )
      ) ;
    Alcotest.(check (option string))
      "and so does the booking" (Some Api_errors.vm_requires_vgpu)
      (refused_code (resume ~__context ~host:elsewhere vm)) ;
    check_refs ~__context "the VM keeps its partition"
      (first_row rows, Ref.null)
      vgpu ;
    Alcotest.(check (ref_t ()))
      "and is scheduled to no GPU" Ref.null
      (Db.VGPU.get_scheduled_to_be_resident_on ~__context ~self:vgpu)

  (* Fault: a resume elsewhere that fails before the vGPU runs there gives up
     the source, or keeps the target booked *)
  let test_a_failure_before_it_runs_keeps_the_source () =
    let (__context, _, _, rows, vm, vgpu), elsewhere, _, target_rows =
      setup ()
    in
    let before = P.resident_partitions ~__context ~vm in
    resume ~__context ~host:elsewhere vm () ;
    fail ~__context ~vm ~before ;
    check_refs ~__context "the source kept, the target dropped"
      (first_row rows, Ref.null)
      vgpu ;
    check_free ~__context "the target is free" (first_row target_rows)

  (* Fault: a resume elsewhere confirmed on the target, then failed, leaves
     the suspended VM on the target's partition, or on none although its
     source is free *)
  let test_a_failure_after_it_ran_books_the_source_again () =
    let ( (__context, (_, _, host), pgpu, rows, vm, vgpu)
        , elsewhere
        , target
        , target_rows ) =
      setup ()
    in
    let before = P.resident_partitions ~__context ~vm in
    resume ~__context ~host:elsewhere vm () ;
    Helpers.with_global_lock (fun () ->
        P.confirm_nolock ~__context ~self:vgpu ~pgpu:target
    ) ;
    fail ~__context ~vm ~before ;
    check_refs ~__context "back on the source" (first_row rows, Ref.null) vgpu ;
    Alcotest.(check (pair (ref_t ()) (ref_t ())))
      "on no PGPU" (Ref.null, Ref.null)
      ( Db.VGPU.get_resident_on ~__context ~self:vgpu
      , Db.VGPU.get_scheduled_to_be_resident_on ~__context ~self:vgpu
      ) ;
    check_free ~__context "the target is free" (first_row target_rows) ;
    Db.GPU_partition.set_state ~__context ~self:(first_row target_rows)
      ~value:`present ;
    ignore pgpu ;
    resume ~__context ~host vm () ;
    check_refs ~__context "and the next resume on its host books it"
      (first_row rows, first_row rows)
      vgpu

  (* Fault: as above, when another VM took the source meanwhile: the
     suspended VM keeps the target's partition, or is put on the source too *)
  let test_a_failure_after_it_ran_with_the_source_taken () =
    let ( (__context, (group, vgpu_type, _), pgpu, rows, vm, vgpu)
        , elsewhere
        , target
        , target_rows ) =
      setup ()
    in
    let before = P.resident_partitions ~__context ~vm in
    resume ~__context ~host:elsewhere vm () ;
    Helpers.with_global_lock (fun () ->
        P.confirm_nolock ~__context ~self:vgpu ~pgpu:target
    ) ;
    let _, other =
      Placed.vm_with_vgpu ~__context ~group ~vgpu_type ~resident_on:pgpu
        ~resident_on_partition:(first_row rows) ()
    in
    fail ~__context ~vm ~before ;
    check_refs ~__context "no partition" (Ref.null, Ref.null) vgpu ;
    Alcotest.(check (list (ref_t ())))
      "the source is the other VM's alone" [other]
      (Db.GPU_partition.get_resident_VGPUs ~__context ~self:(first_row rows)) ;
    check_free ~__context "the target is free" (first_row target_rows) ;
    Db.GPU_partition.set_state ~__context ~self:(first_row target_rows)
      ~value:`present ;
    resume ~__context ~host:elsewhere vm () ;
    check_refs ~__context "the next resume books one anew"
      (Ref.null, first_row target_rows)
      vgpu

  (* Fault: a source that can no longer be booked (its type cannot be read)
     stops the clean-up of the failed call, or leaves the VM on the target's
     partition *)
  let test_a_source_that_cannot_be_booked_leaves_none () =
    let (__context, (_, vgpu_type, _), _, _, vm, vgpu), elsewhere, target, _ =
      setup ()
    in
    let before = P.resident_partitions ~__context ~vm in
    resume ~__context ~host:elsewhere vm () ;
    Helpers.with_global_lock (fun () ->
        P.confirm_nolock ~__context ~self:vgpu ~pgpu:target
    ) ;
    (* the source cannot be read for its type any more *)
    Db.VGPU_type.destroy ~__context ~self:vgpu_type ;
    fail ~__context ~vm ~before ;
    check_refs ~__context "released" (Ref.null, Ref.null) vgpu ;
    Alcotest.(check (ref_t ()))
      "the VM is not scheduled to the host" Ref.null
      (Db.VM.get_scheduled_to_be_resident_on ~__context ~self:vm)

  (* Fault: a kept partition that is gone still ties the VM to no partition
     at all, so it can never resume *)
  let test_a_gone_partition_books_anew () =
    let __context, (_, _, host), _, rows, vm, vgpu =
      suspended ~rows:[0L; 1L] ()
    in
    Db.GPU_partition.destroy ~__context ~self:(first_row rows) ;
    resume ~__context ~host vm () ;
    Alcotest.(check int64)
      "booked on the free one" 1L
      (slot_of ~__context
         (Db.VGPU.get_scheduled_to_be_resident_on_partition ~__context
            ~self:vgpu
         )
      )

  (* Fault: the pool's choice of a host for a resume ignores the host of the
     kept partition, so a VM moves although its partition is free *)
  let test_a_resume_prefers_the_host_of_its_partition () =
    let (__context, (_, _, host), _, _, vm, _), elsewhere, _, _ = setup () in
    let third = T.make_host ~__context ~name_label:"third" () in
    let prefer = Xapi_vm_helpers.prefer_kept_host ~__context ~vm in
    Alcotest.(check (list (list (ref_t ()))))
      "its host first"
      [[host]; [elsewhere]; [third]]
      (prefer [[elsewhere]; [host; third]]) ;
    Alcotest.(check (list (list (ref_t ()))))
      "unchanged when its host cannot take it"
      [[elsewhere; third]]
      (prefer [[elsewhere; third]])

  (* Fault: a suspended VM moved without being started keeps the partition
     it kept on its old host, or one on its new host gives it up *)
  let test_a_move_gives_up_a_partition_kept_elsewhere () =
    let (__context, (_, _, host), _, rows, vm, vgpu), elsewhere, _, _ =
      setup ()
    in
    P.release_kept_unless_on ~__context ~vm ~host ;
    check_refs ~__context "kept on its own host" (first_row rows, Ref.null) vgpu ;
    P.release_kept_unless_on ~__context ~vm ~host:elsewhere ;
    check_refs ~__context "given up when moved elsewhere" (Ref.null, Ref.null)
      vgpu ;
    check_free ~__context "the partition is free" (first_row rows)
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
  ; ( "held: the GPU is not passed through"
    , `Quick
    , Held.test_the_gpu_is_not_passed_through
    )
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
  ; ("resume: on a full GPU", `Quick, Resume.test_on_a_full_gpu)
  ; ( "resume: the kept partition and no other"
    , `Quick
    , Resume.test_the_kept_partition_and_no_other
    )
  ; ( "resume: a kept partition that cannot be used"
    , `Quick
    , Resume.test_a_kept_partition_that_cannot_be_used
    )
  ; ( "resume: admission and the chooser agree"
    , `Quick
    , Resume.test_admission_and_the_chooser_agree
    )
  ; ( "resume: a VM with two kept partitions"
    , `Quick
    , Resume.test_a_vm_with_two_kept_partitions
    )
  ; ( "resume: two vGPUs that kept one partition"
    , `Quick
    , Resume.test_two_vgpus_that_kept_one_partition
    )
  ; ("resume: books and pins it", `Quick, Resume.test_a_resume_books_and_pins_it)
  ; ( "resume: refused before anything runs"
    , `Quick
    , Resume.test_a_resume_is_refused_before_anything_runs
    )
  ; ( "resume: a failed resume keeps the partition"
    , `Quick
    , Resume.test_a_failed_resume_keeps_the_partition
    )
  ; ( "CONTROL resume: a resumed VM runs on it"
    , `Quick
    , Resume.test_a_resumed_vm_runs_on_it
    )
  ; ("move: another host books anew", `Quick, Move.test_another_host_books_anew)
  ; ( "move: a full target refuses and keeps the source"
    , `Quick
    , Move.test_a_full_target_refuses_and_keeps_the_source
    )
  ; ( "move: a failure before it runs keeps the source"
    , `Quick
    , Move.test_a_failure_before_it_runs_keeps_the_source
    )
  ; ( "move: a failure after it ran books the source again"
    , `Quick
    , Move.test_a_failure_after_it_ran_books_the_source_again
    )
  ; ( "move: a failure after it ran, the source taken"
    , `Quick
    , Move.test_a_failure_after_it_ran_with_the_source_taken
    )
  ; ( "move: a gone partition books anew"
    , `Quick
    , Move.test_a_gone_partition_books_anew
    )
  ; ( "move: a resume prefers the host of its partition"
    , `Quick
    , Move.test_a_resume_prefers_the_host_of_its_partition
    )
  ; ( "move: a move gives up a partition kept elsewhere"
    , `Quick
    , Move.test_a_move_gives_up_a_partition_kept_elsewhere
    )
  ; ("held: the GPU keeps its group", `Quick, Held.test_the_gpu_keeps_its_group)
  ; ( "move: a source that cannot be booked leaves none"
    , `Quick
    , Move.test_a_source_that_cannot_be_booked_leaves_none
    )
  ]
