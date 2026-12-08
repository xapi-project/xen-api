(*
 * Copyright (C) 2006-2011 Citrix Systems Inc.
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

module D = Debug.Make (struct let name = __MODULE__ end)

let create_with ~__context ~is_default_for_model ~name_label ~name_description
    ~other_config =
  let group = Ref.make () in
  let uuid = Uuidx.to_string (Uuidx.make ()) in
  Db.GPU_group.create ~__context ~ref:group ~uuid ~name_label ~name_description
    ~gPU_types:[] ~other_config ~allocation_algorithm:`depth_first
    ~partition_mode_intent:`inherited ~is_default_for_model ;
  group

(* The API's create never marks a group: only the group that xapi makes for a
   model is the one that new GPUs of the model join *)
let create ~__context ~name_label ~name_description ~other_config =
  create_with ~__context ~is_default_for_model:false ~name_label
    ~name_description ~other_config

let destroy ~__context ~self =
  let vgpus = Db.GPU_group.get_VGPUs ~__context ~self in
  let connected =
    List.filter
      (fun self -> Db.VGPU.get_currently_attached ~__context ~self)
      vgpus
  in
  if connected <> [] then
    raise
      (Api_errors.Server_error
         (Api_errors.gpu_group_contains_vgpu, List.map Ref.string_of connected)
      ) ;
  let pgpus = Db.GPU_group.get_PGPUs ~__context ~self in
  if pgpus <> [] then
    raise
      (Api_errors.Server_error
         (Api_errors.gpu_group_contains_pgpu, List.map Ref.string_of pgpus)
      ) ;
  (* Destroy all vGPUs *)
  List.iter
    (fun vgpu ->
      Helpers.log_exn_continue
        (Printf.sprintf "destroying VGPU: %s" (Ref.string_of vgpu))
        (fun vgpu -> Db.VGPU.destroy ~__context ~self:vgpu)
        vgpu
    )
    vgpus ;
  Db.GPU_group.destroy ~__context ~self

let default_name_label pci_rec =
  "Group of "
  ^ pci_rec.Db_actions.pCI_vendor_name
  ^ " "
  ^ pci_rec.Db_actions.pCI_device_name
  ^ " GPUs"

let by_uuid (_, a) (_, b) =
  String.compare a.Db_actions.gPU_group_uuid b.Db_actions.gPU_group_uuid

let groups_of_model ~__context gpu_type =
  Db.GPU_group.get_all ~__context
  |> List.map (fun self ->
      (self, Db.GPU_group.get_record_internal ~__context ~self)
  )
  |> List.filter (fun (_, rc) ->
      List.equal String.equal rc.Db_actions.gPU_group_GPU_types [gpu_type]
  )

(* A new GPU joins the group that xapi made for its model, whichever name the
   administrator has given it, so that a new GPU is not divided in a group
   that the administrator set up for other use. While the pool's GPU
   partitioning is not enabled, it joins the first group of its model, as it
   always has. Where two marked groups of a model exist, as when two hosts
   created one at the same time, the lowest uuid is kept and the other mark is
   cleared. With a rolling upgrade, an older member host can create an unmarked
   group after the upgrade rule has run, so once the switch is on, the next
   card of that model may get a second group. *)
let find_or_create ~__context ~partitioning_enabled pgpu =
  let pci = Db.PGPU.get_PCI ~__context ~self:pgpu in
  let pci_rec = Db.PCI.get_record_internal ~__context ~self:pci in
  let gpu_type = Xapi_pci.string_of_pci ~__context ~self:pci in
  let create_marked () =
    create_with ~__context ~is_default_for_model:true
      ~name_label:(default_name_label pci_rec)
      ~name_description:"" ~other_config:[]
  in
  let groups = groups_of_model ~__context gpu_type in
  match partitioning_enabled with
  | false -> (
    match groups with (first, _) :: _ -> first | [] -> create_marked ()
  )
  | true -> (
      let marked =
        List.filter
          (fun (_, rc) -> rc.Db_actions.gPU_group_is_default_for_model)
          groups
        |> List.sort by_uuid
      in
      match marked with
      | [] ->
          create_marked ()
      | (kept, _) :: others ->
          List.iter
            (fun (self, rc) ->
              D.info
                "%s: clearing the mark of group %s, as group %s of the same \
                 model is kept"
                __FUNCTION__ rc.Db_actions.gPU_group_uuid
                (Db.GPU_group.get_uuid ~__context ~self:kept) ;
              Db.GPU_group.set_is_default_for_model ~__context ~self
                ~value:false
            )
            others ;
          kept
    )

(* For groups made before xapi marked a model's group: mark, for each model
   that has groups and none marked, the group that has the name xapi gives a
   model's group, else the lowest uuid. The name is derived from the PCI
   devices of the model, so a group that has lost its cards is recognised too *)
let mark_model_groups ~__context =
  let models =
    Db.GPU_group.get_all ~__context
    |> List.concat_map (fun self -> Db.GPU_group.get_GPU_types ~__context ~self)
    |> List.sort_uniq String.compare
  in
  let default_names model =
    Db.PCI.get_all ~__context
    |> List.filter (fun self ->
        String.equal (Xapi_pci.string_of_pci ~__context ~self) model
    )
    |> List.map (fun self ->
        default_name_label (Db.PCI.get_record_internal ~__context ~self)
    )
  in
  List.iter
    (fun model ->
      let groups = groups_of_model ~__context model |> List.sort by_uuid in
      let names = default_names model in
      let has_default_name (_, rc) =
        List.mem rc.Db_actions.gPU_group_name_label names
      in
      let is_marked (_, rc) = rc.Db_actions.gPU_group_is_default_for_model in
      if not (List.exists is_marked groups) then
        let chosen =
          match List.find_opt has_default_name groups with
          | Some g ->
              Some g
          | None ->
              List.nth_opt groups 0
        in
        Option.iter
          (fun (self, rc) ->
            D.info "%s: marking group %s for model %s, not groups [%s]"
              __FUNCTION__ rc.Db_actions.gPU_group_uuid model
              (groups
              |> List.filter (fun (other, _) -> Ref.compare other self <> 0)
              |> List.map (fun (_, other) -> other.Db_actions.gPU_group_uuid)
              |> String.concat "; "
              ) ;
            Db.GPU_group.set_is_default_for_model ~__context ~self ~value:true
          )
          chosen
    )
    models

module VGPU_type_set = Set.Make (struct
  type t = API.ref_VGPU_type

  let compare = compare
end)

let union_type_lists ~type_lists =
  (* Fold each item of each list into a set,
     	 * then return the elements of the set as a list. *)
  let union_set =
    List.fold_left
      (fun acc type_list ->
        List.fold_left
          (fun acc vgpu_type -> VGPU_type_set.add vgpu_type acc)
          acc type_list
      )
      VGPU_type_set.empty type_lists
  in
  VGPU_type_set.elements union_set

(* Each recompute holds the database lock from its first read to its write, so
   that no PGPU list written meanwhile, by a host's GPU sync or by the database
   GC, is lost from the group's list. The GC holds this lock for its whole pass
   and recomputes groups in it, and the lock is re-entrant; a mutex of its own
   would be taken in the opposite order to the GC's, and could deadlock. Runs
   on the pool coordinator, as all its callers do; nothing in it may call
   another host or wait for another thread, whose writes would wait for it *)
let update_enabled_VGPU_types ~__context ~self =
  Xapi_database.Db_lock.with_lock @@ fun () ->
  let pgpus = Db.GPU_group.get_PGPUs ~__context ~self in
  let enabled_VGPU_types =
    (fun type_lists -> union_type_lists ~type_lists)
      (List.map
         (fun pgpu -> Db.PGPU.get_enabled_VGPU_types ~__context ~self:pgpu)
         pgpus
      )
  in
  Db.GPU_group.set_enabled_VGPU_types ~__context ~self ~value:enabled_VGPU_types

let update_supported_VGPU_types ~__context ~self =
  Xapi_database.Db_lock.with_lock @@ fun () ->
  let pgpus = Db.GPU_group.get_PGPUs ~__context ~self in
  let supported_VGPU_types =
    (fun type_lists -> union_type_lists ~type_lists)
      (List.map
         (fun pgpu -> Db.PGPU.get_supported_VGPU_types ~__context ~self:pgpu)
         pgpus
      )
  in
  Db.GPU_group.set_supported_VGPU_types ~__context ~self
    ~value:supported_VGPU_types

let get_remaining_capacity_internal ~__context ~self ~vgpu_type =
  (* If there is capacity in the group for this VGPU type, we return the
     	 * capacity. If there is not then we will have an exception for each PGPU,
     	 * explaining why it cannot run a VGPU of this type. We need to look through
     	 * this list of exceptions and pick one to raise as the "overall" error. *)
  let choose_refusal = function
    | [] ->
        (* Should only ever get here if there are no PGPUs in the GPU group. *)
        Vgpu_refusal.Group_contains_no_pgpus {gpu_group= Ref.string_of self}
    | refusals ->
        let error_code_scores =
          [
            (Api_errors.pgpu_insufficient_capacity_for_vgpu, 10)
          ; (Api_errors.vgpu_type_not_compatible_with_running_type, 8)
          ; (Api_errors.vgpu_type_not_enabled, 6)
          ; (Api_errors.vgpu_type_not_supported, 4)
          ]
        in
        let score_exception = function
          | Api_errors.Server_error (code, _) ->
              if List.mem_assoc code error_code_scores then
                List.assoc code error_code_scores
              else
                0
          | _ ->
              0
        in
        let score_refusal r = score_exception (Vgpu_refusal.to_api_error r) in
        List.hd
          (Helpers.sort_by_schwarzian ~descending:true score_refusal refusals)
  in
  (* For each PGPU in the group, if it is unable to run the specified VGPU type,
     	 * save the refusal returned. Otherwise just add its capacity
     	 * to the total. *)
  let pgpus = Db.GPU_group.get_PGPUs ~__context ~self in
  let capacity, refusals =
    List.fold_left
      (fun (capacity, refusals) pgpu ->
        match
          Xapi_pgpu_helpers.get_remaining_capacity_internal
            ~pre_allocate_list:[] ~__context ~self:pgpu ~vgpu_type
        with
        | Error r ->
            (capacity, r :: refusals)
        | Ok n ->
            (Int64.add n capacity, refusals)
      )
      (0L, []) pgpus
  in
  if capacity > 0L then
    Ok capacity
  else
    Error (choose_refusal refusals)

let get_remaining_capacity ~__context ~self ~vgpu_type =
  match get_remaining_capacity_internal ~__context ~self ~vgpu_type with
  | Error _ ->
      0L
  | Ok capacity ->
      capacity

(* The cards of the group that follow its request, which is to say those with
   none of their own that can be divided, by the host that each is on *)
let following_cards_by_host ~__context ~self =
  let follows pgpu =
    match Db.PGPU.get_partition_mode_intent ~__context ~self:pgpu with
    | `inherited ->
        Xapi_partition_mode_intent.card_can_be_divided ~__context ~self:pgpu
    | `enabled | `disabled | `adopted | `not_checked | `delegated ->
        false
  in
  let add by_host pgpu =
    let host = Db.PGPU.get_host ~__context ~self:pgpu in
    let same (h, _) = Int.equal (Ref.compare h host) 0 in
    let cards =
      match List.find_opt same by_host with Some (_, c) -> c | None -> []
    in
    (host, pgpu :: cards) :: List.filter (fun e -> not (same e)) by_host
  in
  List.filter follows (Db.GPU_group.get_PGPUs ~__context ~self)
  |> List.fold_left add []
  |> List.map (fun (host, cards) -> (host, List.rev cards))

(* The cards of one host that failed, with what each failed with, in the
   order that they ran *)
exception Cards_failed of (API.ref_PGPU * exn * Printexc.raw_backtrace) list

(* Each card in turn on its host: the stored request is run again, which reads
   the card's own request and its group's under the host's hold. Every card
   runs whatever another raises, except when a card is busy: the host's
   others are then not called, and nothing marks them owed. They run when the
   call is repeated, or at the host's next start, and the answer names the busy
   card *)
let reapply_cards_of_host ~__context (host, cards) =
  let reapply pgpu =
    Helpers.call_api_functions ~__context (fun rpc session_id ->
        Client.Client.Host.reapply_partition_mode_intent ~rpc ~session_id ~host
          ~pgpu
    )
  in
  let rec go failures = function
    | [] ->
        failures
    | pgpu :: rest -> (
      match reapply pgpu with
      | () ->
          go failures rest
      | exception (Api_errors.Server_error (code, _) as busy)
        when String.equal code Api_errors.other_operation_in_progress ->
          (pgpu, busy, Printexc.get_raw_backtrace ()) :: failures
      | exception ((Out_of_memory | Stack_overflow | Sys.Break) as fatal) ->
          raise fatal
      | exception e ->
          (* Not narrowed: every card must run whatever one raises *)
          let failure = (pgpu, e, Printexc.get_raw_backtrace ()) in
          go (failure :: failures) rest
    )
  in
  match List.rev (go [] cards) with
  | [] ->
      ()
  | failures ->
      raise (Cards_failed failures)

(* After the group's request is stored, each host that holds a card following
   it runs that card again, the hosts in parallel. A host that is not live
   runs its cards at its start. The first failure, in the order of the hosts,
   is raised after every host has finished; the request stays stored, and
   asking again runs the cards again *)
let reapply_following_cards ~__context ~self =
  let live, not_live =
    List.partition
      (fun (host, _) -> Xapi_partition_mode_intent.host_is_live ~__context host)
      (following_cards_by_host ~__context ~self)
  in
  List.iter
    (fun (host, _) ->
      D.info "%s: host %s is not live: its start runs its GPUs' requests"
        __FUNCTION__
        (Db.Host.get_uuid ~__context ~self:host)
    )
    not_live ;
  let exns =
    Xapi_stdext_threads.Threadext.thread_iter_all_exns
      (reapply_cards_of_host ~__context)
      live
  in
  let failures_of entry =
    let host = fst entry in
    let of_host ((h, _), _) = Int.equal (Ref.compare h host) 0 in
    match List.find_opt of_host exns with
    | None ->
        []
    | Some (_, Cards_failed failures) ->
        failures
    | Some (_, other) ->
        raise other
  in
  match List.concat_map failures_of live with
  | [] ->
      ()
  | (first_card, first, backtrace) :: others ->
      Printexc.raise_with_backtrace
        (Xapi_partition_mode_intent.name_other_failed_cards ~__context
           ~first_card ~others first
        )
        backtrace

(* The update check is first, for every value. A request that makes the cards
   that follow the group divided turns partitioning on, as one on a card
   does; an [`inherited] one asks nothing of them. The value is stored last,
   and the cards that follow it run it *)
let set_partition_mode_intent ~__context ~self ~value =
  Xapi_partition_mode_intent.assert_gpu_partitioning_can_be_enabled ~__context ;
  Xapi_partition_mode_intent.assert_partition_mode_intent_accepted ~value ;
  if
    Xapi_partition_mode_intent.turns_on ~value
      ~has_rows:(fun () -> false)
      ~group:(fun () -> `inherited)
  then
    Xapi_partition_mode_intent.assert_gpu_partitioning_can_be_turned_on
      ~__context ;
  Db.GPU_group.set_partition_mode_intent ~__context ~self ~value ;
  reapply_following_cards ~__context ~self
