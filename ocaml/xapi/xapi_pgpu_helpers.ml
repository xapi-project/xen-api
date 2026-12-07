(*
 * Copyright (C) Citrix Systems Inc.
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
module D = Debug.Make (struct let name = "xapi_pgpu_helpers" end)

open D
open Xapi_stdext_std

(* Each check_ returns the reason it refuses; the assert_ of the same name
   raises it as an API error. *)

let ( let* ) = Result.bind

let raise_refusal r = raise (Vgpu_refusal.to_api_error r)

let check_VGPU_type_supported ~__context ~self ~vgpu_type =
  let supported_VGPU_types =
    Db.PGPU.get_supported_VGPU_types ~__context ~self
  in
  if List.mem vgpu_type supported_VGPU_types then
    Ok ()
  else
    Error
      (Vgpu_refusal.Type_not_supported
         {
           vgpu_type= Ref.string_of vgpu_type
         ; supported= List.map Ref.string_of supported_VGPU_types
         }
      )

let assert_VGPU_type_supported ~__context ~self ~vgpu_type =
  check_VGPU_type_supported ~__context ~self ~vgpu_type
  |> Result.iter_error raise_refusal

let check_VGPU_type_enabled ~__context ~self ~vgpu_type =
  let* () = check_VGPU_type_supported ~__context ~self ~vgpu_type in
  let enabled_VGPU_types = Db.PGPU.get_enabled_VGPU_types ~__context ~self in
  if List.mem vgpu_type enabled_VGPU_types then
    Ok ()
  else
    Error
      (Vgpu_refusal.Type_not_enabled
         {
           vgpu_type= Ref.string_of vgpu_type
         ; enabled= List.map Ref.string_of enabled_VGPU_types
         }
      )

let assert_VGPU_type_enabled ~__context ~self ~vgpu_type =
  check_VGPU_type_enabled ~__context ~self ~vgpu_type
  |> Result.iter_error raise_refusal

let get_scheduled_VGPUs ~__context ~self =
  let open Xapi_database.Db_filter_types in
  Db.VGPU.get_refs_where ~__context
    ~expr:
      (Eq (Field "scheduled_to_be_resident_on", Literal (Ref.string_of self)))

(* Get this list of VGPUs which are either resident on, or scheduled to be
 * resident on, this PGPU. *)
let get_allocated_VGPUs ~__context ~self =
  let resident_VGPUs = Db.PGPU.get_resident_VGPUs ~__context ~self in
  let scheduled_VGPUs = get_scheduled_VGPUs ~__context ~self in
  resident_VGPUs @ scheduled_VGPUs

let check_VGPU_type_allowed ~__context ~self ~vgpu_type =
  let* () = check_VGPU_type_enabled ~__context ~self ~vgpu_type in
  (* A partition-backed type shares the card with the other partition-backed
     types: each partition takes one type, which the count of free slots
     checks. Its type still has to suit every whole-card VGPU on the card. *)
  let partition_backed vgpu =
    Db.VGPU.get_type ~__context ~self:vgpu |> fun self ->
    Xapi_vgpu_type.is_mig_backed ~__context ~self
  in
  let allocated_vgpu_list =
    let allocated = get_allocated_VGPUs ~__context ~self in
    if Xapi_vgpu_type.is_mig_backed ~__context ~self:vgpu_type then
      List.filter (fun vgpu -> not (partition_backed vgpu)) allocated
    else
      allocated
  in
  (* Theh new vGPU must compatible with all the allocated vGPUs on the pGPU,
   * Namely, the new vGPU type must in the compatible_types_on_pgpu of all the allocated vGPUs *)
  let compatible_with_new_vGPU_type vgpu =
    vgpu
    |> (fun self -> Db.VGPU.get_type ~__context ~self)
    |> (fun self -> Db.VGPU_type.get_compatible_types_on_pgpu ~__context ~self)
    |> List.mem vgpu_type
  in
  let compatible_on_pgpu =
    List.for_all compatible_with_new_vGPU_type allocated_vgpu_list
  in
  if compatible_on_pgpu then
    Ok ()
  else
    let sep = ";" in
    Error
      (Vgpu_refusal.Type_incompatible_with_running
         {
           pgpu= Ref.string_of self
         ; vgpu_type= Ref.string_of vgpu_type
         ; running=
             List.map
               (fun self -> Db.VGPU.get_type ~__context ~self)
               allocated_vgpu_list
             |> List.sort_uniq Stdlib.compare
             |> List.map (fun vgpu_type_ref -> Ref.string_of vgpu_type_ref)
             |> String.concat sep
         }
      )

let assert_VGPU_type_allowed ~__context ~self ~vgpu_type =
  check_VGPU_type_allowed ~__context ~self ~vgpu_type
  |> Result.iter_error raise_refusal

let assert_no_resident_VGPUs_of_type ~__context ~self ~vgpu_type =
  let open Xapi_database.Db_filter_types in
  match
    Db.VGPU.get_records_where ~__context
      ~expr:
        (And
           ( Eq (Field "resident_on", Literal (Ref.string_of self))
           , Eq (Field "type", Literal (Ref.string_of vgpu_type))
           )
        )
  with
  | [] ->
      ()
  | vgpus_and_records ->
      let vms =
        List.map
          (fun (vgpu, _) -> Db.VGPU.get_VM ~__context ~self:vgpu)
          vgpus_and_records
      in
      raise
        (Api_errors.Server_error
           (Api_errors.pgpu_in_use_by_vm, List.map Ref.string_of vms)
        )

let no_room ~self ~vgpu_type =
  Vgpu_refusal.Insufficient_capacity
    {pgpu= Ref.string_of self; vgpu_type= Ref.string_of vgpu_type}

(* A GPU that cannot take a VGPU of this type for a reason that the refusal
   does not carry: the reason is logged, and the refusal is the one for a
   full GPU, which is what VM.start reports when no GPU can take it *)
let skip ~self ~vgpu_type fmt =
  Printf.ksprintf
    (fun why ->
      debug "PGPU %s cannot take a VGPU of type %s: %s" (Ref.string_of self)
        (Ref.string_of vgpu_type) why ;
      Error (no_room ~self ~vgpu_type)
    )
    fmt

(* Why a divided GPU has no free slot for the type: it has no partition of
   the type's profile, or every one of them is taken, by vGPUs of another type
   or by as many vGPUs of the type as a partition holds. The words "no free
   partition" are the same as where a reservation finds none. *)
let no_free_partition (request : Xapi_gpu_partition_occupancy.request)
    (instances : Xapi_gpu_partition_occupancy.instance list) =
  let open Gpu.Gpu_capacity in
  let ours =
    List.filter
      (fun (i : Xapi_gpu_partition_occupancy.instance) ->
        i.profile = request.profile
      )
      instances
  in
  let count p = List.length (List.filter p ours) in
  let held_by_another_type =
    count (fun i ->
        match i.occupancy with
        | Bound {vgpu_type; _} ->
            vgpu_type <> request.vgpu_type
        | Empty ->
            false
    )
  in
  let full =
    count (fun i ->
        match i.occupancy with
        | Bound {vgpu_type; occupants} ->
            vgpu_type = request.vgpu_type && occupants >= request.weight
        | Empty ->
            false
    )
  in
  match ours with
  | [] ->
      Printf.sprintf
        "no free partition: the GPU has no partition of profile %Ld"
        request.profile
  | _ ->
      Printf.sprintf
        "no free partition: the GPU's %d partitions of profile %Ld are all \
         taken (held by another type: %d, full: %d)"
        (List.length ours) request.profile held_by_another_type full

(* The free slots of a divided GPU, counted from its partitions, or why there
   are none. The VGPUs a dry run has placed on this GPU are given slots
   first. *)
let partition_room ~__context ~self ~vgpu_type ~pre_allocated =
  match Xapi_gpu_partition_occupancy.request_of ~__context ~vgpu_type with
  | Error why ->
      Error why
  | Ok request -> (
      let geometry =
        Xapi_gpu_partition_occupancy.geometry ~__context ~pgpu:self
          ~pre_allocated request
      in
      match (Gpu.Gpu_capacity.free_slots geometry request, geometry) with
      | None, Gpu.Gpu_capacity.Unreadable why ->
          Error ("its free partitions cannot be counted: " ^ why)
      | None, _ ->
          Error "its free partitions cannot be counted"
      | Some 0, Gpu.Gpu_capacity.(None_carved | Not_applicable) ->
          Error
            (Printf.sprintf "the GPU is not divided (partition mode %s)"
               (Db.PGPU.get_partition_mode ~__context ~self
               |> API.partition_mode_to_string
               )
            )
      | Some 0, Gpu.Gpu_capacity.Partitions instances ->
          Error (no_free_partition request instances)
      | Some 0, Gpu.Gpu_capacity.Unreadable _ ->
          Error "its free partitions cannot be counted"
      | Some free, _ ->
          Ok (Int64.of_int free)
    )

let partition_capacity ~__context ~self ~vgpu_type ~pre_allocated =
  match partition_room ~__context ~self ~vgpu_type ~pre_allocated with
  | Ok free ->
      Ok free
  | Error why ->
      skip ~self ~vgpu_type "%s" why

(* A GPU whose partition request rules out the type's kind is not a
   candidate for it, on every host where GPU partitioning is engaged: a request
   that resolves [`enabled] rules out time-sliced types, one that resolves
   [`disabled] partition-backed ones. A host whose partitioning is not wanted
   (switched off for the pool, forced off on the host, no helper) asks
   [`disabled] of every GPU. This lets a GPU that is to change finish once its
   last vGPU of the other kind has left. A host whose partitioning is not
   engaged places as before. *)
let kind_ruled_out ~__context ~self ~vgpu_type =
  let host = Db.PGPU.get_host ~__context ~self in
  let engaged () =
    match Db.Host.get_gpu_partitioning_status ~__context ~self:host with
    | `entering | `active | `leaving ->
        true
    | `not_reported | `inactive ->
        false
  in
  if not (Db.is_valid_ref __context host && engaged ()) then
    None
  else
    let request =
      match Db.Host.get_gpu_partitioning_reason ~__context ~self:host with
      | "" ->
          Xapi_partition_mode_intent.resolve
            ~has_rows:(fun () ->
              Xapi_partition_mode_intent.holds_rows ~__context ~pgpu:self
            )
            ~group:(fun () ->
              Xapi_partition_mode_intent.group_request ~__context ~self
            )
            (Db.PGPU.get_partition_mode_intent ~__context ~self)
      | _not_wanted ->
          `disabled
    in
    let partition_backed =
      Xapi_vgpu_type.is_mig_backed ~__context ~self:vgpu_type
    in
    match request with
    | `enabled when not partition_backed ->
        Some "the GPU is to be divided, which rules out time-sliced types"
    | `disabled when partition_backed ->
        Some
          "the GPU is to be undivided, which rules out partition-backed types"
    | `enabled | `disabled | `adopted | `not_checked | `delegated ->
        None

let check_kind_requested ~__context ~self ~vgpu_type =
  match kind_ruled_out ~__context ~self ~vgpu_type with
  | Some why ->
      skip ~self ~vgpu_type "%s" why
  | None ->
      Ok ()

(* A whole-card type cannot run on a GPU that is divided, that is to be
   undivided only at the next reboot, or that was divided and has not been read
   as undivided since. A GPU whose read failed with no sign of a division
   ([`unknown]) is counted as before. *)
let whole_card_excluded ~__context ~self =
  match Db.PGPU.get_partition_mode ~__context ~self with
  | (`enabled | `disable_on_reboot | `possibly_enabled) as mode ->
      Some (API.partition_mode_to_string mode)
  | `not_supported
  | `disabled
  | `enable_on_reboot
  | `unknown
  | `not_checked
  | `not_in_use ->
      None

(* The try covers the database reads and the division too. A failure that is
   not a refusal comes back as Unexpected, and each caller decides what to do
   with it: Import raises it only when no other PGPU fits, and never for
   Division_by_zero.

   Three arms, chosen by the type, then by the GPU's stored partition mode:
   a whole GPU passed through, a partition-backed type counted from the GPU's
   partitions, and a time-sliced type counted as before. The first and the last
   are unchanged, but a time-sliced type is refused by a divided GPU. Before
   either of the last two, a GPU whose partition request rules out the type's
   kind is skipped. *)
let get_remaining_capacity_internal ~__context ~self ~vgpu_type
    ~pre_allocate_list =
  try
    let* () = check_VGPU_type_allowed ~__context ~self ~vgpu_type in
    let convert_capacity capacity =
      if capacity > 0L then
        Ok capacity
      else
        Error (no_room ~self ~vgpu_type)
    in
    if Xapi_vgpu_type.requires_passthrough ~__context ~self:vgpu_type = Some `PF
    then
      (* For passthrough VGPUs, which means passing through an entire PGPU to a
       * VM, the remaining capacity is binary. We simply return 0 if the PCI
       * device is currently passed-through to a VM, or is scheduled to be,
       * and 1 otherwise. *)
      let pre_allocated =
        List.exists (fun (_, pgpu) -> pgpu = self) pre_allocate_list
      in
      let pci = Db.PGPU.get_PCI ~__context ~self in
      let scheduled = get_scheduled_VGPUs ~__context ~self <> [] in
      let attached = Db.PCI.get_attached_VMs ~__context ~self:pci <> [] in
      convert_capacity
        ( if scheduled || attached || pre_allocated then
            0L
          else
            1L
        )
    else if Xapi_vgpu_type.is_mig_backed ~__context ~self:vgpu_type then
      let* () = check_kind_requested ~__context ~self ~vgpu_type in
      (* pre_allocate_list is built by prepending: replay it in order *)
      let pre_allocated =
        List.rev pre_allocate_list
        |> List.filter_map (fun (vgpu, pgpu) ->
            if pgpu = self then
              Some vgpu
            else
              None
        )
      in
      partition_capacity ~__context ~self ~vgpu_type ~pre_allocated
    else
      let* () = check_kind_requested ~__context ~self ~vgpu_type in
      match whole_card_excluded ~__context ~self with
      | Some mode ->
          skip ~self ~vgpu_type
            "a time-sliced type cannot run on a GPU whose partition mode is %s"
            mode
      | None ->
          (* For virtual VGPUs, we calculate the number of times the VGPU_type's
           * size fits into the PGPU's (size - utilisation). *)
          let pgpu_size = Db.PGPU.get_size ~__context ~self in
          let pgpu_pre_allocated_vGPUs =
            List.filter (fun (_, pgpu) -> pgpu = self) pre_allocate_list
            |> List.map (fun (vgpu, _) -> vgpu)
          in
          let utilisation =
            List.fold_left
              (fun acc vgpu ->
                let _type = Db.VGPU.get_type ~__context ~self:vgpu in
                let vgpu_size = Db.VGPU_type.get_size ~__context ~self:_type in
                Int64.add acc vgpu_size
              )
              0L
              (get_allocated_VGPUs ~__context ~self @ pgpu_pre_allocated_vGPUs)
          in
          let new_vgpu_size =
            Db.VGPU_type.get_size ~__context ~self:vgpu_type
          in
          convert_capacity
            (Int64.div (Int64.sub pgpu_size utilisation) new_vgpu_size)
  with e -> Error (Vgpu_refusal.Unexpected e)

(* A refusal counts as no capacity, but is logged: the reason is otherwise
   lost, and the log is where support looks for it. *)
let get_remaining_capacity_logged ~log ~__context ~self ~vgpu_type
    ~pre_allocate_list =
  match
    get_remaining_capacity_internal ~__context ~self ~vgpu_type
      ~pre_allocate_list
  with
  | Error r ->
      log
        (Printf.sprintf "PGPU %s has no capacity for VGPU type %s: %s"
           (Ref.string_of self) (Ref.string_of vgpu_type)
           (Vgpu_refusal.to_string r)
        ) ;
      0L
  | Ok capacity ->
      capacity

let get_remaining_capacity =
  get_remaining_capacity_logged ~log:(fun line -> debug "%s" line)

let assert_capacity_exists_for_VGPU_type ~__context ~self ~vgpu_type =
  get_remaining_capacity_internal ~__context ~self ~vgpu_type
    ~pre_allocate_list:[]
  |> Result.iter_error raise_refusal

(* extract vgpu implementation *)
let vgpu_impl ~__context vgpu =
  (vgpu |> fun self -> Db.VGPU.get_type ~__context ~self) |> fun self ->
  Db.VGPU_type.get_implementation ~__context ~self

let assert_destination_pgpu_is_compatible_with_vm ~__context ~vm ~vgpu ~pgpu
    ~host ?remote () =
  let module XenAPI = Client.Client in
  let get_compatibility_metadata pgpu =
    match remote with
    | None ->
        Db.PGPU.get_compatibility_metadata ~__context ~self:pgpu
    | Some (rpc, session_id) ->
        XenAPI.PGPU.get_compatibility_metadata ~rpc ~session_id ~self:pgpu
  in
  let test_nvidia_compatibility vgpu pgpu =
    let pgpu_metadata =
      try get_compatibility_metadata pgpu |> List.assoc Xapi_gpumon.Nvidia.key
      with Not_found ->
        debug
          "Key %s is missing from the compatibility_metadata for pgpu %s on \
           the host %s."
          Xapi_gpumon.Nvidia.key (Ref.string_of pgpu) (Ref.string_of host) ;
        raise
          Api_errors.(Server_error (nvidia_tools_error, [Ref.string_of host]))
    in
    Xapi_gpumon.Nvidia.assert_pgpu_is_compatible_with_vm ~__context ~vm ~vgpu
      ~dest_host:host ~encoded_pgpu_metadata:pgpu_metadata
  in
  match vgpu_impl ~__context vgpu with
  | `passthrough | `gvt_g | `mxgpu ->
      ()
  | `nvidia | `nvidia_sriov ->
      test_nvidia_compatibility vgpu pgpu

let assert_destination_has_pgpu_compatible_with_vm ~__context ~vm ~vgpu_map
    ~host ?remote () =
  let module XenAPI = Client.Client in
  let get_pgpus_of_host host =
    match remote with
    | None ->
        Db.Host.get_PGPUs ~__context ~self:host
    | Some (rpc, session_id) ->
        XenAPI.Host.get_PGPUs ~rpc ~session_id ~self:host
  in
  let get_gpu_group_of_pgpu pgpu =
    match remote with
    | None ->
        Db.PGPU.get_GPU_group ~__context ~self:pgpu
    | Some (rpc, session_id) ->
        XenAPI.PGPU.get_GPU_group ~rpc ~session_id ~self:pgpu
  in
  let get_gpu_types_of_gpu_group gpu_group =
    match remote with
    | None ->
        Db.GPU_group.get_GPU_types ~__context ~self:gpu_group
    | Some (rpc, session_id) ->
        XenAPI.GPU_group.get_GPU_types ~rpc ~session_id ~self:gpu_group
  in
  let get_pgpus_of_gpu_group gpu_group =
    match remote with
    | None ->
        Db.GPU_group.get_PGPUs ~__context ~self:gpu_group
    | Some (rpc, session_id) ->
        XenAPI.GPU_group.get_PGPUs ~rpc ~session_id ~self:gpu_group
  in
  (* get first pgpu with the correct implementation, the vgpu is needed for the error metadata *)
  let rec get_first_suitable_pgpu pgpu_types vgpu = function
    | [] ->
        debug "No compatible pGPU found on host %s, needed by VM %s"
          (Ref.string_of host) (Ref.string_of vm) ;
        let pgpu_group = Db.VGPU.get_GPU_group ~__context ~self:vgpu in
        raise
          Api_errors.(
            Server_error
              (vm_requires_gpu, [Ref.string_of vm; Ref.string_of pgpu_group])
          )
    | pgpu :: rest ->
        let types = get_gpu_group_of_pgpu pgpu |> get_gpu_types_of_gpu_group in
        if Listext.List.set_equiv pgpu_types types then
          pgpu
        else
          get_first_suitable_pgpu pgpu_types vgpu rest
  in
  let test_compatibility vgpu pgpus =
    match vgpu_impl ~__context vgpu with
    | `passthrough | `gvt_g | `mxgpu ->
        ()
    | `nvidia | `nvidia_sriov ->
        Db.VGPU.get_GPU_group ~__context ~self:vgpu |> fun self ->
        Db.GPU_group.get_GPU_types ~__context ~self |> fun pgpu_types ->
        get_first_suitable_pgpu pgpu_types vgpu pgpus |> fun pgpu ->
        assert_destination_pgpu_is_compatible_with_vm ~__context ~vm ~vgpu ~pgpu
          ~host ?remote ()
  in
  let vgpus = Db.VM.get_VGPUs ~__context ~self:vm in
  let _mapped, unmapped =
    List.partition (fun vgpu -> List.mem_assoc vgpu vgpu_map) vgpus
  in
  (* Check that vgpus in the vgpu_map are correctly associable *)
  List.iter
    (fun (vgpu, gpu_group) ->
      match vgpu_impl ~__context vgpu with
      | `passthrough | `gvt_g | `mxgpu ->
          ()
      | `nvidia | `nvidia_sriov -> (
          let pgpus = get_pgpus_of_gpu_group gpu_group in
          match pgpus with
          | [] ->
              debug
                "No compatible pGPU found using the provided vgpu_map, needed \
                 by VM %s"
                (Ref.string_of vm) ;
              raise
                Api_errors.(
                  Server_error
                    ( vm_requires_gpu
                    , [Ref.string_of vm; Ref.string_of gpu_group]
                    )
                )
          | pgpu :: _ ->
              (* We can run the compatibility test with any of the PGPUs *)
              assert_destination_pgpu_is_compatible_with_vm ~__context ~vm ~vgpu
                ~pgpu ~host ?remote ()
        )
    )
    vgpu_map ;
  (* Check that there is a potential pgpu candidate for each of the other vgpus *)
  let pgpus = get_pgpus_of_host host in
  List.iter (fun vgpu -> test_compatibility vgpu pgpus) unmapped
