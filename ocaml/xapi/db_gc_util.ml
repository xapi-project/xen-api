(*
 * Copyright (C) 2006-2017 Citrix Systems Inc.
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
(**
 * @group Database Operations
*)

open API
module Listext = Xapi_stdext_std.Listext

module D = Debug.Make (struct let name = "db_gc_util" end)

open D

let valid_ref x = Db.is_valid_ref x

(* [valid_ref1]/[valid_ref2] each check one field of the connector object.
   They take the object's own reference and fetch only the field they need,
   rather than materialising the whole record via [get_record]: every caller
   here only looks at two ref fields, and this runs every 30s under the global
   DB lock once per connector object. *)
let gc_connector ~__context get_all valid_ref1 valid_ref2 delete_record =
  let db = Context.database_of __context in
  let module DB =
    (val Xapi_database.Db_cache.get db : Xapi_database.Db_interface.DB_ACCESS2)
  in
  let all_refs = get_all ~__context in
  let do_gc ref =
    let print_valid b =
      if b then
        "valid"
      else
        "INVALID"
    in
    let ref_1_valid = valid_ref1 ~__context ~self:ref in
    let ref_2_valid = valid_ref2 ~__context ~self:ref in
    if not (ref_1_valid && ref_2_valid) then (
      let table, reference, valid1, valid2 =
        ( ( match DB.get_table_from_ref db (Ref.string_of ref) with
          | None ->
              "UNKNOWN CLASS"
          | Some c ->
              c
          )
        , Ref.string_of ref
        , print_valid ref_1_valid
        , print_valid ref_2_valid
        )
      in
      debug
        "Connector %s (%s) has invalid refs [ref_1: %s; ref_2: %s]. Attempting \
         to GC..."
        table reference valid1 valid2 ;
      delete_record ~__context ~self:ref
    )
  in
  List.iter do_gc all_refs

(* If the SR record is missing, delete the VDI record *)
let gc_VDIs ~__context =
  List.iter
    (fun vdi ->
      let sr = Db.VDI.get_SR ~__context ~self:vdi in
      if not (valid_ref __context sr) then (
        debug "GCed VDI %s" (Ref.string_of vdi) ;
        Db.VDI.destroy ~__context ~self:vdi
      )
    )
    (Db.VDI.get_all ~__context)

let gc_Host_drivers ~__context =
  let all_host_drivers = Db.Host_driver.get_all ~__context in
  List.iter
    (fun self ->
      if not (valid_ref __context (Db.Host_driver.get_host ~__context ~self))
      then
        Db.Host_driver.destroy ~__context ~self
    )
    all_host_drivers

let gc_Host_driver_variants ~__context =
  let variants = Db.Driver_variant.get_all ~__context in
  List.iter
    (fun self ->
      if
        not (valid_ref __context (Db.Driver_variant.get_driver ~__context ~self))
      then
        Db.Driver_variant.destroy ~__context ~self
    )
    variants

let gc_PIFs ~__context =
  gc_connector ~__context Db.PIF.get_all
    (fun ~__context ~self ->
      valid_ref __context (Db.PIF.get_host ~__context ~self)
    )
    (fun ~__context ~self ->
      valid_ref __context (Db.PIF.get_network ~__context ~self)
    )
    (fun ~__context ~self ->
      (* We need to destroy the PIF, it's metrics and any VLAN/bond records that this PIF was a master of. *)
      (* bonds/tunnels/sriovs_to_gc is actually a list which is either empty (not part of a bond/tunnel/sriov)
       * or containing exactly one reference.. *)
      let bonds_to_gc = Db.PIF.get_bond_master_of ~__context ~self in
      let vlan_to_gc = Db.PIF.get_VLAN_master_of ~__context ~self in
      let tunnels_to_gc = Db.PIF.get_tunnel_access_PIF_of ~__context ~self in
      let sriovs_to_gc = Db.PIF.get_sriov_logical_PIF_of ~__context ~self in
      (* Only destroy PIF_metrics of physical or bond PIFs *)
      ( if vlan_to_gc = Ref.null && tunnels_to_gc = [] then
          let metrics = Db.PIF.get_metrics ~__context ~self in
          try Db.PIF_metrics.destroy ~__context ~self:metrics with _ -> ()
      ) ;
      (try Db.VLAN.destroy ~__context ~self:vlan_to_gc with _ -> ()) ;
      List.iter
        (fun tunnel ->
          try Db.Tunnel.destroy ~__context ~self:tunnel with _ -> ()
        )
        tunnels_to_gc ;
      List.iter
        (fun sriov ->
          try Db.Network_sriov.destroy ~__context ~self:sriov with _ -> ()
        )
        sriovs_to_gc ;
      List.iter
        (fun bond -> try Db.Bond.destroy ~__context ~self:bond with _ -> ())
        bonds_to_gc ;
      Db.PIF.destroy ~__context ~self
    )

let gc_VBDs ~__context =
  gc_connector ~__context Db.VBD.get_all
    (fun ~__context ~self ->
      valid_ref __context (Db.VBD.get_VM ~__context ~self)
    )
    (fun ~__context ~self ->
      valid_ref __context (Db.VBD.get_VDI ~__context ~self)
      || Db.VBD.get_empty ~__context ~self
    )
    (fun ~__context ~self ->
      (* When GCing VBDs that are CDs, set them to empty rather than destroy them entirely *)
      if
        valid_ref __context (Db.VBD.get_VM ~__context ~self)
        && Db.VBD.get_type ~__context ~self = `CD
      then (
        Db.VBD.set_VDI ~__context ~self ~value:Ref.null ;
        Db.VBD.set_empty ~__context ~self ~value:true ;
        debug "VBD corresponds to CD. Record preserved but set to empty"
      ) else
        let metrics = Db.VBD.get_metrics ~__context ~self in
        (try Db.VBD_metrics.destroy ~__context ~self:metrics with _ -> ()) ;
        Db.VBD.destroy ~__context ~self
    )

let gc_crashdumps ~__context =
  gc_connector ~__context Db.Crashdump.get_all
    (fun ~__context ~self ->
      valid_ref __context (Db.Crashdump.get_VM ~__context ~self)
    )
    (fun ~__context ~self ->
      valid_ref __context (Db.Crashdump.get_VDI ~__context ~self)
    )
    Db.Crashdump.destroy

let gc_VIFs ~__context =
  gc_connector ~__context Db.VIF.get_all
    (fun ~__context ~self ->
      valid_ref __context (Db.VIF.get_VM ~__context ~self)
    )
    (fun ~__context ~self ->
      valid_ref __context (Db.VIF.get_network ~__context ~self)
    )
    (fun ~__context ~self ->
      let metrics = Db.VIF.get_metrics ~__context ~self in
      (try Db.VIF_metrics.destroy ~__context ~self:metrics with _ -> ()) ;
      Db.VIF.destroy ~__context ~self
    )

let gc_PBDs ~__context =
  gc_connector ~__context Db.PBD.get_all
    (fun ~__context ~self ->
      valid_ref __context (Db.PBD.get_host ~__context ~self)
    )
    (fun ~__context ~self ->
      valid_ref __context (Db.PBD.get_SR ~__context ~self)
    )
    Db.PBD.destroy

let gc_PUSBs ~__context =
  gc_connector ~__context Db.PUSB.get_all
    (fun ~__context ~self ->
      valid_ref __context (Db.PUSB.get_host ~__context ~self)
    )
    (fun ~__context ~self ->
      valid_ref __context (Db.PUSB.get_USB_group ~__context ~self)
    )
    Db.PUSB.destroy

let gc_Cluster_hosts ~__context =
  gc_connector ~__context Db.Cluster_host.get_all
    (fun ~__context ~self ->
      valid_ref __context (Db.Cluster_host.get_host ~__context ~self)
    )
    (fun ~__context ~self ->
      valid_ref __context (Db.Cluster_host.get_PIF ~__context ~self)
    )
    Db.Cluster_host.destroy

let gc_VGPUs ~__context =
  gc_connector ~__context Db.VGPU.get_all
    (fun ~__context ~self ->
      valid_ref __context (Db.VGPU.get_VM ~__context ~self)
    )
    (fun ~__context ~self ->
      valid_ref __context (Db.VGPU.get_GPU_group ~__context ~self)
    )
    (fun ~__context ~self -> Db.VGPU.destroy ~__context ~self)

let gc_PGPUs ~__context =
  let pgpus = Db.PGPU.get_all ~__context in
  (* Go through the list of PGPUs, destroying any with an invalid host ref.
     	 * Keep a list of groups which contained PGPUs which were destroyed. *)
  let affected_groups =
    List.fold_left
      (fun acc pgpu ->
        if not (valid_ref __context (Db.PGPU.get_host ~__context ~self:pgpu))
        then (
          let group = Db.PGPU.get_GPU_group ~__context ~self:pgpu in
          Db.PGPU.destroy ~__context ~self:pgpu ;
          debug "GCed PGPU %s" (Ref.string_of pgpu) ;
          group :: acc
        ) else
          acc
      )
      [] pgpus
    |> List.filter (valid_ref __context)
    |> Listext.List.setify
  in
  (* Update enabled/supported VGPU types on the groups which contained the
     	 * destroyed PGPUs. *)
  List.iter
    (fun group ->
      Xapi_gpu_group.update_enabled_VGPU_types ~__context ~self:group ;
      Xapi_gpu_group.update_supported_VGPU_types ~__context ~self:group
    )
    affected_groups

(* Unlike gc_VGPUs, this destroys nothing: a VGPU whose partition is gone still
   belongs to its VM, so only the reference is cleared. *)
let gc_VGPU_partition_refs ~__context =
  Xapi_gpu_partition.clear_destroyed_refs ~__context

(* Destroys the partitions whose card is gone. It runs after
   gc_VGPU_partition_refs has cleared the VGPU references to them, so that no
   row is destroyed while a VGPU still references it. *)
let gc_GPU_partitions ~__context =
  Db.GPU_partition.get_all ~__context
  |> List.iter (fun self ->
      if not (valid_ref __context (Db.GPU_partition.get_PGPU ~__context ~self))
      then (
        info "%s: GPU_partition %s: its PGPU is gone; destroying the row"
          __FUNCTION__
          (Db.GPU_partition.get_uuid ~__context ~self) ;
        Db.GPU_partition.destroy ~__context ~self
      )
  )

let gc_VGPU_types ~__context =
  (* We delete a VGPU_type iff no PGPU supports or enables it _and_ no VGPU
     has it. Only references are read, so that a row holding a value of a
     later version, which this version cannot read, is deleted too. A GPU sync
     can enable a copy of a type just after the copies' users were moved
     (gc_VGPU_type_copies): the next pass moves that entry too, and the pass
     after it deletes the copy *)
  let open Xapi_database.Db_filter_types in
  let garbage =
    Db.VGPU_type.get_refs_where ~__context
      ~expr:
        (And
           ( Eq (Field "VGPUs", Literal "()")
           , And
               ( Eq (Field "supported_on_PGPUs", Literal "()")
               , Eq (Field "enabled_on_PGPUs", Literal "()")
               )
           )
        )
  in
  match garbage with
  | [] ->
      ()
  | _ ->
      debug "GC-ing the following unused and unsupported VGPU_types: [ %s ]"
        (String.concat "; " (List.map Ref.string_of garbage)) ;
      List.iter (fun self -> Db.VGPU_type.destroy ~__context ~self) garbage

(* Moves the users of [copy], a VGPU_type with the identifier of [kept], to
   [kept]: its VGPUs, and its entries in PGPUs' and GPU groups' lists. A field
   that refers to a VGPU_type must be moved here too *)
let move_VGPU_type_users ~__context ~kept (copy, r) =
  let swap t =
    if Ref.compare t copy = 0 then
      kept
    else
      t
  in
  let swap_all ts = Listext.List.setify (List.map swap ts) in
  let pgpus =
    Listext.List.setify
      (r.vGPU_type_supported_on_PGPUs @ r.vGPU_type_enabled_on_PGPUs)
  in
  info
    "%s: VGPU_type %s (%s) is a copy of VGPU_type %s (identifier %s): moving \
     its %d VGPUs and its entries in %d PGPU(s) to it"
    __FUNCTION__ r.vGPU_type_uuid (Ref.string_of copy)
    (Db.VGPU_type.get_uuid ~__context ~self:kept)
    r.vGPU_type_identifier
    (List.length r.vGPU_type_VGPUs)
    (List.length pgpus) ;
  List.iter
    (fun self -> Db.VGPU.set_type ~__context ~self ~value:kept)
    r.vGPU_type_VGPUs ;
  List.iter
    (fun self ->
      let supported = Db.PGPU.get_supported_VGPU_types ~__context ~self in
      let enabled = Db.PGPU.get_enabled_VGPU_types ~__context ~self in
      let capacities =
        Db.PGPU.get_supported_VGPU_max_capacities ~__context ~self
      in
      Db.PGPU.set_supported_VGPU_types ~__context ~self
        ~value:(swap_all supported) ;
      Db.PGPU.set_enabled_VGPU_types ~__context ~self ~value:(swap_all enabled) ;
      Db.PGPU.set_supported_VGPU_max_capacities ~__context ~self
        ~value:
          (Listext.List.setify (List.map (fun (t, n) -> (swap t, n)) capacities))
    )
    pgpus ;
  Listext.List.setify
    (r.vGPU_type_supported_on_GPU_groups @ r.vGPU_type_enabled_on_GPU_groups)
  |> List.iter (fun self ->
      Xapi_gpu_group.update_enabled_VGPU_types ~__context ~self ;
      Xapi_gpu_group.update_supported_VGPU_types ~__context ~self
  )

(* Keeps the first row of each identifier in Xapi_vgpu_type.kept_first's order,
   the row that the GPU syncs' lookup uses, and moves the other rows' users to
   it. gc_VGPU_types, run before, deletes an emptied copy at the next pass, so
   that a sync still listing it meanwhile lists a row that exists. Rows without
   an identifier are found by vendor and model, not by identifier, and are left
   alone. A failure is logged, not raised: a raise ends the GC's pass, and the
   first pass is part of the pool coordinator's start *)
let gc_VGPU_type_copies ~__context =
  Helpers.log_exn_continue
    (Printf.sprintf "%s: merging copies of VGPU types" __FUNCTION__)
    (fun () ->
      let kept_by_identifier = Hashtbl.create 16 in
      Db.VGPU_type.get_all_records ~__context
      |> Xapi_vgpu_type.kept_first ~supported_on:(fun r ->
          r.vGPU_type_supported_on_PGPUs
      )
      |> List.iter (fun ((self, r) as row) ->
          match r.vGPU_type_identifier with
          | "" ->
              ()
          | identifier -> (
            match Hashtbl.find_opt kept_by_identifier identifier with
            | None ->
                Hashtbl.replace kept_by_identifier identifier self
            | Some kept ->
                move_VGPU_type_users ~__context ~kept row
          )
      )
    )
    ()

let gc_PCIs ~__context =
  Db.PCI.get_all ~__context
  |> List.iter (fun self ->
      if not (valid_ref __context (Db.PCI.get_host ~__context ~self)) then
        Db.PCI.destroy ~__context ~self
  )

let gc_Features ~__context =
  Db.Feature.get_all ~__context
  |> List.iter (fun self ->
      if not (valid_ref __context (Db.Feature.get_host ~__context ~self)) then
        Db.Feature.destroy ~__context ~self
  )

let gc_Host_patches ~__context =
  gc_connector ~__context Db.Host_patch.get_all
    (fun ~__context ~self ->
      valid_ref __context (Db.Host_patch.get_host ~__context ~self)
    )
    (fun ~__context ~self ->
      valid_ref __context (Db.Host_patch.get_pool_patch ~__context ~self)
    )
    Db.Host_patch.destroy

let gc_host_cpus ~__context =
  let host_cpus = Db.Host_cpu.get_all ~__context in
  List.iter
    (fun hcpu ->
      if not (valid_ref __context (Db.Host_cpu.get_host ~__context ~self:hcpu))
      then
        Db.Host_cpu.destroy ~__context ~self:hcpu
    )
    host_cpus

let gc_host_metrics ~__context =
  let all_host_metrics = Db.Host_metrics.get_all ~__context in
  let metrics =
    List.map (fun host -> Db.Host.get_metrics ~__context ~self:host)
  in
  let host_metrics = metrics (Db.Host.get_all ~__context) in
  List.iter
    (fun hmetric ->
      if not (List.mem hmetric host_metrics) then
        Db.Host_metrics.destroy ~__context ~self:hmetric
    )
    all_host_metrics

let gc_certificates ~__context =
  let all_certificates = Db.Certificate.get_all_records ~__context in
  let host_certificates =
    List.concat_map
      (fun host -> Db.Host.get_certificates ~__context ~self:host)
      (Db.Host.get_all ~__context)
  in
  (* Remove all the certificates that are related to host that no longer exist
     in the database. CA certificates are treated differently as they are not
     related to any single host *)
  all_certificates
  |> List.filter (fun (cert, record) ->
      (record.API.certificate_type = `host
      || record.API.certificate_type = `host_internal
      )
      && not (List.mem cert host_certificates)
  )
  |> List.iter (fun (cert, _) -> Db.Certificate.destroy ~__context ~self:cert)

let gc_vtpms ~__context =
  Db.VTPM.get_all ~__context
  |> List.iter (fun vtpm ->
      let is_valid =
        valid_ref __context vtpm
        && valid_ref __context (Db.VTPM.get_VM ~__context ~self:vtpm)
      in

      if not is_valid then (
        let contents = Db.VTPM.get_contents ~__context ~self:vtpm in
        if contents <> Ref.null then Db.Secret.destroy ~__context ~self:contents ;
        Db.VTPM.destroy ~__context ~self:vtpm
      )
  )

let probation_pending_tasks = Hashtbl.create 53

let sort_and_split compare n tasks =
  if List.length tasks <= n then
    (tasks, [])
  else
    Listext.List.split_at n (List.sort compare tasks)

let timeout_tasks ~__context =
  let all_tasks =
    Db.Task.get_internal_records_where ~__context
      ~expr:Xapi_database.Db_filter_types.True
  in
  let oldest_completed_time =
    Unix.time () -. !Xapi_globs.completed_task_timeout
    (* time out completed tasks after 65 minutes *)
  in
  let oldest_pending_time =
    Unix.time () -. !Xapi_globs.pending_task_timeout
    (* time out pending tasks after 24 hours *)
  in
  let completed, pending =
    List.partition
      (fun (_, t) -> TaskHelper.status_is_completed t.Db_actions.task_status)
      all_tasks
  in
  (* Any task that was incomplete at the point someone called Task.destroy
     	   will have `destroy in its current_operations. If they're now complete,
     	   we can Kill these immediately *)
  let completed_destroyable, completed_gcable =
    List.partition
      (fun (_, t) ->
        List.exists
          (fun (_, op) -> op = `destroy)
          t.Db_actions.task_current_operations
      )
      completed
  in
  List.iter
    (fun (t, _) -> Db.Task.destroy ~__context ~self:t)
    completed_destroyable ;
  let completed_old, completed_young =
    List.partition
      (fun (_, t) ->
        Date.to_unix_time t.Db_actions.task_finished < oldest_completed_time
      )
      completed_gcable
  in
  let pending_old, pending_young =
    List.partition
      (fun (_, t) ->
        Date.to_unix_time t.Db_actions.task_created < oldest_pending_time
      )
      pending
  in
  let pending_old_run, pending_old_hung =
    List.partition
      (fun (_, t) ->
        match
          Hashtbl.find_opt probation_pending_tasks t.Db_actions.task_uuid
        with
        | Some pre_progress ->
            t.Db_actions.task_progress -. pre_progress > min_float
        | None ->
            true
      )
      pending_old
  in
  let () =
    Hashtbl.clear probation_pending_tasks ;
    List.iter
      (fun (_, t) ->
        Hashtbl.add probation_pending_tasks t.Db_actions.task_uuid
          t.Db_actions.task_progress
      )
      pending_old
  in
  let old = pending_old_hung @ completed_old in
  let young = pending_old_run @ pending_young @ completed_young in
  (* If there are still too many young tasks then we'll try to delete some completed ones *)
  let lucky, unlucky =
    if List.length young <= Xapi_globs.max_tasks then
      (young, [])
    (* keep them all *)
    else (* We only consider deleting completed tasks *)
      let completed, pending =
        List.partition
          (fun (_, t) -> TaskHelper.status_is_completed t.Db_actions.task_status)
          young
      in
      (* pending tasks limit the amount of completed tasks to keep, negatives
         values are equivalent to 0 *)
      let limit = Xapi_globs.max_tasks - List.length completed in
      (* Reverse compare order so oldest dates (earliest) are sorted last *)
      let compare (_, t1) (_, t2) =
        Date.compare t2.Db_actions.task_finished t1.Db_actions.task_finished
      in
      let lucky, unlucky = sort_and_split compare limit completed in
      (* Keep all pending and any which were not chosen from the completed set *)
      (pending @ lucky, unlucky)
  in
  (* Cancel the 'old' and 'unlucky' *)
  List.iter
    (fun (x, y) ->
      if not (TaskHelper.status_is_completed y.Db_actions.task_status) then
        warn "GCed old task that was still in pending state: %s"
          y.Db_actions.task_uuid ;
      TaskHelper.destroy ~__context x
    )
    (old @ unlucky) ;
  if List.length lucky > Xapi_globs.max_tasks then
    warn "There are more pending tasks than the maximum allowed: %d > %d"
      (List.length lucky) Xapi_globs.max_tasks

let timeout_sessions_common ~__context sessions limit session_group =
  let unused_sessions =
    List.filter
      (fun (x, _) ->
        let rec is_session_unused s =
          if s = Ref.null then
            true
          (* top of session tree *)
          else
            try
              (* if no session s, assume default value true=unused *)
              let tasks = Db.Session.get_tasks ~__context ~self:s in
              let parent = Db.Session.get_parent ~__context ~self:s in
              List.for_all
                (fun t ->
                  TaskHelper.status_is_completed
                    (* task might not exist anymore, assume completed in this case *)
                    ( try Db.Task.get_status ~__context ~self:t
                      with _ -> `success
                    )
                )
                tasks
              && is_session_unused parent
            with _ -> true
        in
        is_session_unused x
      )
      sessions
  in
  (* Only keep a list of (ref, last_active, uuid) *)
  let disposable_sessions =
    List.map
      (fun (x, y) ->
        ( x
        , Date.to_unix_time y.Db_actions.session_last_active
        , y.Db_actions.session_uuid
        )
      )
      unused_sessions
  in
  (* Definitely invalidate sessions last used long ago *)
  let threshold_time = Unix.time () -. !Xapi_globs.inactive_session_timeout in
  let young, old =
    List.partition (fun (_, y, _) -> y > threshold_time) disposable_sessions
  in
  (* If there are too many young sessions then we need to delete the oldest *)
  let _, unlucky =
    let compare (_, a, _) (_, b, _) = compare b a in
    sort_and_split compare limit young
  in
  let cancel doc sessions =
    List.iter
      (fun (s, active, uuid) ->
        debug "Session.destroy _ref=%s uuid=%s %s (last active %s): %s"
          (Ref.string_of s) uuid
          (Context.trackid_of_session (Some s))
          (Date.to_rfc3339 (Date.of_unix_time active))
          doc ;
        Xapi_session.destroy_db_session ~__context ~self:s
      )
      sessions
  in
  (* Only the 'lucky' survive: the 'old' and 'unlucky' are destroyed *)
  if unlucky <> [] then
    debug
      "Number of disposable sessions in group '%s' in database (%d/%d) exceeds \
       limit (%d): will delete the oldest"
      session_group
      (List.length disposable_sessions)
      (List.length sessions) limit ;
  cancel
    (Printf.sprintf "Timed out session in group '%s' because of its age"
       session_group
    )
    old ;
  cancel
    (Printf.sprintf
       "Timed out session in group '%s' because max number of sessions was \
        exceeded"
       session_group
    )
    unlucky

let last_session_log_time = ref None

let timeout_sessions ~__context =
  let all_sessions =
    Db.Session.get_internal_records_where ~__context
      ~expr:Xapi_database.Db_filter_types.True
  in
  let pool_sessions, nonpool_sessions =
    List.partition (fun (_, s) -> s.Db_actions.session_pool) all_sessions
  in
  let use_root_auth_name s =
    s.Db_actions.session_auth_user_name = ""
    || s.Db_actions.session_auth_user_name = "root"
  in
  let anon_sessions, named_sessions =
    List.partition
      (fun (_, s) ->
        s.Db_actions.session_originator = "" && use_root_auth_name s
      )
      nonpool_sessions
  in
  let session_groups = Hashtbl.create 37 in
  List.iter
    (function
      | (_, s) as rs ->
          let key =
            if use_root_auth_name s then
              `Orig s.Db_actions.session_originator
            else
              `Name s.Db_actions.session_auth_user_name
          in
          let current_sessions =
            Option.value (Hashtbl.find_opt session_groups key) ~default:[]
          in
          Hashtbl.replace session_groups key (rs :: current_sessions)
      )
    named_sessions ;
  let should_log =
    match !last_session_log_time with
    | None ->
        true
    | Some t ->
        Unix.time () -. t > 600.0
    (* Every 10 mins, dump session stats *)
  in
  if should_log then (
    last_session_log_time := Some (Unix.time ()) ;
    let nbindings = Hashtbl.fold (fun _ _ acc -> 1 + acc) session_groups 0 in
    debug
      "session_log: active_sessions=%d (%d pool, %d anon, %d named - %d groups)"
      (List.length all_sessions)
      (List.length pool_sessions)
      (List.length anon_sessions)
      (List.length named_sessions)
      nbindings
  ) ;
  Hashtbl.iter
    (fun key ss ->
      match key with
      | `Orig orig ->
          timeout_sessions_common ~__context ss
            Xapi_globs.max_sessions_per_originator ("originator:" ^ orig)
      | `Name name ->
          timeout_sessions_common ~__context ss
            Xapi_globs.max_sessions_per_user_name ("username:" ^ name)
    )
    session_groups ;
  timeout_sessions_common ~__context anon_sessions Xapi_globs.max_sessions
    "external" ;
  timeout_sessions_common ~__context pool_sessions Xapi_globs.max_sessions
    "internal"

let gc_messages ~__context = Xapi_message.gc ~__context

let gc_consoles ~__context =
  List.iter
    (fun console ->
      if not (valid_ref __context (Db.Console.get_VM ~__context ~self:console))
      then (
        Db.Console.destroy ~__context ~self:console ;
        debug "GCed console %s" (Ref.string_of console)
      )
    )
    (Db.Console.get_all ~__context)

let gc_PVS_proxies ~__context =
  gc_connector ~__context Db.PVS_proxy.get_all
    (fun ~__context ~self ->
      valid_ref __context (Db.PVS_proxy.get_VIF ~__context ~self)
    )
    (fun ~__context ~self ->
      valid_ref __context (Db.PVS_proxy.get_site ~__context ~self)
    )
    Db.PVS_proxy.destroy

(* A PVS server refers to a PVS site. We delete it, if the reference
 * becomes invalid. At creation, the server is connected to a site and
 * hence we never GC a server right after it was created. *)
let gc_PVS_servers ~__context =
  gc_connector ~__context Db.PVS_server.get_all
    (fun ~__context:_ ~self:_ -> true)
    (fun ~__context ~self ->
      valid_ref __context (Db.PVS_server.get_site ~__context ~self)
    )
    Db.PVS_server.destroy

let gc_PVS_cache_storage ~__context =
  gc_connector ~__context Db.PVS_cache_storage.get_all
    (fun ~__context ~self ->
      valid_ref __context (Db.PVS_cache_storage.get_site ~__context ~self)
    )
    (fun ~__context ~self ->
      valid_ref __context (Db.PVS_cache_storage.get_host ~__context ~self)
    )
    Db.PVS_cache_storage.destroy

let gc_updates_requiring_reboot ~__context =
  List.iter
    (fun host ->
      let updates =
        Db.Host.get_updates_requiring_reboot ~__context ~self:host
      in
      List.iter
        (fun update ->
          if not (valid_ref __context update) then
            Db.Host.remove_updates_requiring_reboot ~__context ~self:host
              ~value:update
        )
        updates
    )
    (Db.Host.get_all ~__context)

let gc_tunnels ~__context =
  gc_connector ~__context Db.Tunnel.get_all
    (fun ~__context ~self ->
      valid_ref __context (Db.Tunnel.get_access_PIF ~__context ~self)
    )
    (fun ~__context ~self ->
      valid_ref __context (Db.Tunnel.get_transport_PIF ~__context ~self)
    )
    (fun ~__context ~self ->
      let access = Db.Tunnel.get_access_PIF ~__context ~self in
      Db.Tunnel.destroy ~__context ~self ;
      if valid_ref __context access then
        try Db.PIF.destroy ~__context ~self:access with _ -> ()
    )

(* do VDIs first because this will cause some VBDs to be affected *)
let gc_subtask_list =
  [
    ("VDIs", gc_VDIs)
  ; ("PIFs", gc_PIFs)
  ; ("Cluster_host", gc_Cluster_hosts)
  ; ("VBDs", gc_VBDs)
  ; ("crashdumps", gc_crashdumps)
  ; ("VIFs", gc_VIFs)
  ; ("PBDs", gc_PBDs)
  ; ("PUSBs", gc_PUSBs)
  ; ("VGPUs", gc_VGPUs)
  ; ("PGPUs", gc_PGPUs)
  ; ("VGPU partition refs", gc_VGPU_partition_refs)
  ; ("GPU_partitions", gc_GPU_partitions)
  ; ("VGPU_types", gc_VGPU_types)
  ; ("VGPU_type copies", gc_VGPU_type_copies)
  ; ("PCIs", gc_PCIs)
  ; ("Features", gc_Features)
  ; ("Host patches", gc_Host_patches)
  ; ("Host CPUs", gc_host_cpus)
  ; ("Host metrics", gc_host_metrics)
  ; ("Tasks", timeout_tasks)
  ; ("Sessions", timeout_sessions)
  ; ("Messages", gc_messages)
  ; ("Consoles", gc_consoles)
  ; ("PVS proxies", gc_PVS_proxies)
  ; ("PVS servers", gc_PVS_servers)
  ; ("PVS cache storage", gc_PVS_cache_storage)
  ; ("Certificates", gc_certificates)
  ; ("VTPMs", gc_vtpms) (* CA-29253: wake up all blocked clients *)
  ; ("Heartbeat", Xapi_event.heartbeat)
  ; ("Updates requiring reboot", gc_updates_requiring_reboot)
  ; ("Host drivers", gc_Host_drivers)
  ; ("Host driver variants", gc_Host_driver_variants)
  ; ("Tunnels", gc_tunnels)
  ]
