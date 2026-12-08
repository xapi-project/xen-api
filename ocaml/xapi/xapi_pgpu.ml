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
module D = Debug.Make (struct let name = "xapi_pgpu" end)

open D
module Listext = Xapi_stdext_std.Listext

let with_lock = Xapi_stdext_threads.Threadext.Mutex.execute

module Unixext = Xapi_stdext_unix.Unixext

let calculate_max_capacities ~__context ~pCI:_ ~size ~supported_VGPU_types =
  List.map
    (fun vgpu_type ->
      let max_capacity =
        if
          Xapi_vgpu_type.requires_passthrough ~__context ~self:vgpu_type
          = Some `PF
        then
          1L
        else
          Int64.div size (Db.VGPU_type.get_size ~__context ~self:vgpu_type)
      in
      (vgpu_type, max_capacity)
    )
    supported_VGPU_types

let is_nvidia_vendor id =
  id = Xapi_pci.id_of_int Xapi_vgpu_type.Nvidia.vendor_id

(* The host's GPUs with their PCI records. A GPU's row can outlive its PCI
   record until the next GPU sync, which may be held back: such a GPU is left
   out. *)
let gpus_with_pci ~__context ~host =
  Db.Host.get_PGPUs ~__context ~self:host
  |> List.filter_map (fun self ->
      let pci = Db.PGPU.get_PCI ~__context ~self in
      if Db.is_valid_ref __context pci then
        Some (self, pci)
      else
        None
  )

(* By PCI vendor, not by the driver bound now: a pass-through start unbinds a
   card from its driver *)
let has_nvidia_gpu ~__context ~host =
  gpus_with_pci ~__context ~host
  |> List.exists (fun (_, pci) ->
      is_nvidia_vendor (Db.PCI.get_vendor_id ~__context ~self:pci)
  )

let nvidia_cards ~__context ~host =
  gpus_with_pci ~__context ~host
  |> List.map (fun (self, pci) -> (self, Db.PCI.get_record ~__context ~self:pci))
  |> List.filter (fun (_, pci) -> is_nvidia_vendor pci.API.pCI_vendor_id)

let fetch_compatibility_metadata ~__context ~pgpu_pci =
  if is_nvidia_vendor (Db.PCI.get_vendor_id ~__context ~self:pgpu_pci) then
    let dbg = Context.string_of_task __context in
    let pgpu_pci_address = Db.PCI.get_pci_id ~__context ~self:pgpu_pci in
    Xapi_gpumon.Nvidia.get_pgpu_compatibility_metadata ~dbg ~pgpu_pci_address
  else
    []

let maybe_fetch_compatibility_metadata ~__context ~pgpu_pci =
  try fetch_compatibility_metadata ~__context ~pgpu_pci with
  | Gpumon_interface.(Gpumon_error NvmlInterfaceNotAvailable) ->
      []
  | err ->
      debug "fetch_compatibility_metadata for pgpu_pci:%s failed with %s"
        (Ref.string_of pgpu_pci) (Printexc.to_string err) ;
      []

let populate_compatibility_metadata ~__context ~pgpu ~pgpu_pci =
  let this = "populate_compatibility_metadata" in
  try
    let value = fetch_compatibility_metadata ~__context ~pgpu_pci in
    Db.PGPU.set_compatibility_metadata ~__context ~self:pgpu ~value
  with
  | Gpumon_interface.(Gpumon_error NvmlInterfaceNotAvailable) ->
      info "%s: can't get compat data for pgpu_pci:%s, keeping existing data"
        this (Ref.string_of pgpu_pci)
  | err ->
      debug "%s: obtaining compat data for pgpu_pci:%s failed with %s" this
        (Ref.string_of pgpu_pci) (Printexc.to_string err)

let create ~__context ~pCI ~gPU_group ~host ~other_config ~supported_VGPU_types
    ~size ~dom0_access ~is_system_display_device =
  let pgpu = Ref.make () in
  let uuid = Uuidx.(to_string (make ())) in
  let supported_VGPU_max_capacities =
    calculate_max_capacities ~__context ~pCI ~size ~supported_VGPU_types
  in
  Db.PGPU.create ~__context ~ref:pgpu ~uuid ~pCI ~gPU_group ~host ~other_config
    ~size ~supported_VGPU_max_capacities ~dom0_access ~is_system_display_device
    ~partition_mode_intent:`inherited ~partition_requested:0L
    ~partition_applied:0L ~partition_last_write:""
    ~compatibility_metadata:
      (maybe_fetch_compatibility_metadata ~__context ~pgpu_pci:pCI)
    ~partition_mode:`not_in_use ~supported_partition_profiles:[]
    ~remaining_partition_profiles:[] ~partition_layout_generation:0L
    ~requires_reset:false ;
  Db.PGPU.set_supported_VGPU_types ~__context ~self:pgpu
    ~value:supported_VGPU_types ;
  Db.PGPU.set_enabled_VGPU_types ~__context ~self:pgpu
    ~value:supported_VGPU_types ;
  debug "PGPU ref='%s' created (host = '%s')" (Ref.string_of pgpu)
    (Ref.string_of host) ;
  pgpu

(* Reads from the boot configuration whether dom0 is denied a PCI device;
   the unit tests, which cannot run the program it runs, replace it *)
let read_pci_hidden = ref Pciops.is_pci_hidden

let sync_pci_hidden ~__context ~dom0_access_from ~pgpu ~pci =
  (* Whether dom0 can access the GPU: read from the boot configuration and
     stored, or read from the database *)
  match dom0_access_from with
  | `Boot_config ->
      let is_pci_hidden = !read_pci_hidden ~__context pci in
      let dom0_access =
        if is_pci_hidden then
          `disabled
        else
          `enabled
      in
      Db.PGPU.set_dom0_access ~__context ~self:pgpu ~value:dom0_access ;
      is_pci_hidden
  | `Database -> (
    match Db.PGPU.get_dom0_access ~__context ~self:pgpu with
    | `disabled | `enable_on_reboot ->
        true
    | `enabled | `disable_on_reboot ->
        false
  )

let is_local_pgpu ~__context (_, pci_rec) =
  let localhost = Helpers.get_localhost ~__context in
  pci_rec.Db_actions.pCI_host = localhost
  && Xapi_pci.(
       is_class_of_kind Display_controller
         (int_of_id pci_rec.Db_actions.pCI_class_id)
     )
  && pci_rec.Db_actions.pCI_physical_function = Ref.null
  (* a VF whose link to its PF is not set: a PCI re-read running now has not
     set it yet, or found no PF *)
  && not
       Xapi_pci_helpers.PCIcache.(
         is_virtual (make ()) pci_rec.Db_actions.pCI_pci_id
       )

(* Makes DB match reality for pgpus on local host *)
let update_gpus ~__context ~dom0_access_from =
  let host = Helpers.get_localhost ~__context in
  let system_display_device = Xapi_pci.get_system_display_device () in
  let existing_pgpus =
    List.filter
      (fun (_, rc) -> rc.API.pGPU_host = host)
      (Db.PGPU.get_all_records ~__context)
  in
  let pcis =
    Xapi_pci.get_local_pcis_and_records ~__context
    |> List.filter (is_local_pgpu ~__context)
    |> List.map (function pci_ref, _ -> pci_ref)
  in
  let is_host_display_enabled =
    match Db.Host.get_display ~__context ~self:host with
    | `enabled | `disable_on_reboot ->
        true
    | `disabled | `enable_on_reboot ->
        false
  in
  let find_or_create pci =
    let pci_addr = Some (Db.PCI.get_pci_id ~__context ~self:pci) in
    let is_system_display_device = system_display_device = pci_addr in
    try
      let rf, rc =
        List.find (fun (_, rc) -> rc.API.pGPU_PCI = pci) existing_pgpus
      in
      let is_pci_hidden =
        sync_pci_hidden ~__context ~dom0_access_from ~pgpu:rf ~pci
      in
      (* Now we've determined whether the PCI is hidden, we can work out the
         list of supported VGPU types. *)
      let supported_VGPU_types =
        Xapi_vgpu_type.find_or_create_supported_types ~__context ~pci
          ~is_system_display_device ~is_host_display_enabled ~is_pci_hidden
      in
      let old_supported_VGPU_types =
        Db.PGPU.get_supported_VGPU_types ~__context ~self:rf
      in
      let old_enabled_VGPU_types =
        Db.PGPU.get_enabled_VGPU_types ~__context ~self:rf
      in
      (* Pick up any new supported vGPU configs on the host *)
      Db.PGPU.set_supported_VGPU_types ~__context ~self:rf
        ~value:supported_VGPU_types ;
      (* Calculate the maximum capacities of the supported types. *)
      let max_capacities =
        calculate_max_capacities ~__context ~pCI:pci
          ~size:(Db.PGPU.get_size ~__context ~self:rf)
          ~supported_VGPU_types
      in
      Db.PGPU.set_supported_VGPU_max_capacities ~__context ~self:rf
        ~value:max_capacities ;
      (* Enable any new supported types. *)
      let new_types_to_enable =
        List.filter
          (fun t -> not (List.mem t old_supported_VGPU_types))
          supported_VGPU_types
      in
      (* Disable any types which are no longer supported. *)
      let pruned_enabled_types =
        List.filter
          (fun t -> List.mem t supported_VGPU_types)
          old_enabled_VGPU_types
      in
      Db.PGPU.set_enabled_VGPU_types ~__context ~self:rf
        ~value:(pruned_enabled_types @ new_types_to_enable) ;
      Db.PGPU.set_is_system_display_device ~__context ~self:rf
        ~value:is_system_display_device ;
      populate_compatibility_metadata ~__context ~pgpu:rf ~pgpu_pci:pci ;
      (rf, rc)
    with Not_found ->
      (* A GPU without a PGPU record has no stored dom0 access: read it from
         the boot configuration, whatever [dom0_access_from] says *)
      let is_pci_hidden = Pciops.is_pci_hidden ~__context pci in
      let supported_VGPU_types =
        Xapi_vgpu_type.find_or_create_supported_types ~__context ~pci
          ~is_system_display_device ~is_host_display_enabled ~is_pci_hidden
      in
      let dom0_access =
        if is_pci_hidden then
          `disabled
        else
          `enabled
      in
      let self =
        create ~__context ~pCI:pci ~gPU_group:Ref.null ~host ~other_config:[]
          ~supported_VGPU_types ~size:Constants.pgpu_default_size ~dom0_access
          ~is_system_display_device
      in
      let group = Xapi_gpu_group.find_or_create ~__context self in
      Helpers.call_api_functions ~__context (fun rpc session_id ->
          Client.Client.PGPU.set_GPU_group ~rpc ~session_id ~self ~value:group
      ) ;
      (self, Db.PGPU.get_record ~__context ~self)
  in
  let current_pgpus = List.map find_or_create pcis in
  let obsolete_pgpus =
    Listext.List.set_difference existing_pgpus current_pgpus
  in
  List.iter (fun (self, _) -> Db.PGPU.destroy ~__context ~self) obsolete_pgpus ;
  (* Update the supported/enabled VGPU types on any affected GPU groups. *)
  let groups_to_update =
    Listext.List.setify
      (List.map
         (fun (_, pgpu_rec) -> pgpu_rec.API.pGPU_GPU_group)
         (current_pgpus @ obsolete_pgpus)
      )
  in
  Xapi_vgpu_type.Nvidia_compat.create_compat_config_file __context ;
  Helpers.call_api_functions ~__context (fun rpc session_id ->
      List.iter
        (fun gpu_group ->
          let open Client in
          Client.GPU_group.update_enabled_VGPU_types ~rpc ~session_id
            ~self:gpu_group ;
          Client.GPU_group.update_supported_VGPU_types ~rpc ~session_id
            ~self:gpu_group
        )
        groups_to_update
  )

(* GPU partitioning while a pool is updated or upgraded. Each host derives the
   pool-wide GPU records (vGPU types, GPU groups) from its own driver, and a
   host behind the pool's newest version may run an older one. So:
   - enabling the pool's GPU partitioning setting is refused while a rolling
     pool upgrade is marked or the hosts' versions differ, so that it is only
     enabled while every host runs one version;
   - while it is enabled, a host behind the pool's newest version holds back
     its GPU sync, which would replace records that upgraded hosts wrote; the
     restart that ends its upgrade records its new version, then syncs.
   While it is not enabled, every host syncs as before. *)

(* The one place that says which values of the setting mean enabled *)
let gpu_partitioning_on = function
  | `enabled ->
      true
  | `disabled | `default_policy ->
      false

let gpu_partitioning_enabled ~__context =
  match Db.Pool.get_all ~__context with
  | [] ->
      (* a first start, before the pool record exists *)
      false
  | pool :: _ -> (
    match Db.Pool.get_gpu_partitioning ~__context ~self:pool with
    | value ->
        gpu_partitioning_on value
    | exception Db_exn.DBCache_NotFound ("missing field", _, _) ->
        info "%s: the pool coordinator's version has no GPU partitioning"
          __FUNCTION__ ;
        false
    | exception Db_actions.String_to_DM.StringEnumTypeError _ ->
        info
          "%s: the pool's GPU partitioning value is one this version does not \
           know"
          __FUNCTION__ ;
        false
  )

let sync_held_back ~__context ~host =
  gpu_partitioning_enabled ~__context
  && not
       (Helpers.Checks.RPU.host_has_highest_version_in_pool ~__context
          ~host:(Helpers.LocalObject host)
       )

let versions_of ~__context host =
  Helpers.Checks.RPU.get_software_versions ~__context (Helpers.LocalObject host)
  |> Helpers.Checks.versions_string_of

(* The pool is being updated or upgraded, or its hosts' versions differ *)
let pool_is_updating ~__context =
  Helpers.rolling_upgrade_in_progress ~__context
  || Helpers.Checks.RPU.pool_has_different_host_platform_versions ~__context

let assert_gpu_partitioning_can_be_enabled ~__context =
  if pool_is_updating ~__context then (
    info "%s: refused during a pool update or upgrade; host versions: [ %s ]"
      __FUNCTION__
      (Db.Host.get_all ~__context
      |> List.map (fun host ->
          Printf.sprintf "%s: %s"
            (Db.Host.get_uuid ~__context ~self:host)
            (versions_of ~__context host)
      )
      |> String.concat "; "
      ) ;
    raise Api_errors.(Server_error (not_supported_during_upgrade, []))
  )

let assert_every_host_reported_gpu_partitioning ~__context =
  let not_reported self =
    match Db.Host.get_gpu_partitioning_status ~__context ~self with
    | `not_reported ->
        Some (Ref.string_of self)
    | `inactive | `entering | `active | `leaving ->
        None
  in
  match List.filter_map not_reported (Db.Host.get_all ~__context) with
  | [] ->
      ()
  | hosts ->
      raise
        Api_errors.(Server_error (gpu_partitioning_status_not_reported, hosts))

(* What every call that turns GPU partitioning on checks first *)
let assert_gpu_partitioning_can_be_turned_on ~__context =
  if not (Pool_features.is_enabled ~__context Features.GPU) then
    raise Api_errors.(Server_error (feature_restricted, [])) ;
  assert_gpu_partitioning_can_be_enabled ~__context ;
  assert_every_host_reported_gpu_partitioning ~__context

(* The request that a GPU follows: its own, or, when it has none, [enabled]
   while it holds partition rows, else [disabled] *)
let resolve ~has_rows = function
  | `inherited ->
      if has_rows () then
        `enabled
      else
        `disabled
  | (`enabled | `disabled | `adopted | `not_checked | `delegated) as own ->
      own

(* Whether the database holds a partition row of the GPU *)
let holds_rows ~__context ~pgpu =
  match Db.PGPU.get_partitions ~__context ~self:pgpu with
  | [] ->
      false
  | _ :: _ ->
      true

(* Whether storing the request would make the GPU divided, or adopted, by its
   effect: the pool's checks for turning partitioning on apply then, whatever
   the value's name *)
let turns_on ~value ~has_rows =
  match resolve ~has_rows value with
  | `enabled | `adopted ->
      true
  | `disabled | `inherited | `not_checked | `delegated ->
      false

(* A call sets one request at a time, and only the ones that the convergence
   is built for are accepted *)
let assert_partition_mode_intent_accepted ~value =
  let refuse reason =
    raise
      Api_errors.(
        Server_error
          ( value_not_supported
          , [
              "partition_mode_intent"
            ; API.partition_mode_intent_to_string value
            ; reason
            ]
          )
      )
  in
  match value with
  | `enabled | `disabled | `inherited ->
      ()
  | `adopted ->
      refuse "this release does not adopt a GPU yet"
  | `not_checked | `delegated ->
      refuse "no call sets it"

(* Whether the GPU can be divided at all *)
let card_can_be_divided ~__context ~self =
  match Db.PGPU.get_partition_mode ~__context ~self with
  | `not_supported ->
      false
  | `disabled
  | `enable_on_reboot
  | `enabled
  | `disable_on_reboot
  | `unknown
  | `not_checked
  | `not_in_use
  | `possibly_enabled ->
      true

(* The request can never be reached on a GPU that cannot be divided, and the
   refusal says what the host's refusal of the same GPU says *)
let assert_card_can_be_divided ~__context ~self =
  if not (card_can_be_divided ~__context ~self) then
    let refusal = Gpu.Gpu_partition_order.Not_divisible in
    raise
      Api_errors.(
        Server_error
          ( gpu_partition_request_refused
          , [
              Ref.string_of self
            ; Gpu.Gpu_partition_order.reason_of_refusal refusal
            ; Gpu.Gpu_partition_order.message_of_refusal refusal
            ]
          )
      )

(* The VMs that have the whole GPU: those the GPU's PCI device is attached to,
   and those with a vGPU that is resident on the GPU or scheduled to it and
   whose type needs the whole function passed through. A vGPU of another kind
   shares the GPU and does not count *)
let passthrough_users ~__context ~self =
  let attached =
    Db.PCI.get_attached_VMs ~__context ~self:(Db.PGPU.get_PCI ~__context ~self)
  in
  let takes_whole_function vgpu =
    match
      Xapi_vgpu_type.requires_passthrough ~__context
        ~self:(Db.VGPU.get_type ~__context ~self:vgpu)
    with
    | Some `PF ->
        true
    | Some `VF | None ->
        false
  in
  let by_vgpu =
    Xapi_pgpu_helpers.get_allocated_VGPUs ~__context ~self
    |> List.filter takes_whole_function
    |> List.map (fun vgpu -> Db.VGPU.get_VM ~__context ~self:vgpu)
  in
  Listext.List.setify (attached @ by_vgpu)

(* A GPU that a VM has passed through whole cannot be divided under it *)
let assert_not_passed_through ~__context ~self =
  match passthrough_users ~__context ~self with
  | [] ->
      ()
  | vms ->
      raise
        Api_errors.(Server_error (pgpu_in_use_by_vm, List.map Ref.string_of vms))

(* The pool's checks follow the effect of the stored value: a request that
   leaves the GPU undivided needs no licence and no report of every host, only
   that no update is in progress. The answer is advisory: the card's host
   resolves the request again when it converges *)
let assert_request_may_be_stored ~__context ~self ~value =
  let has_rows () = holds_rows ~__context ~pgpu:self in
  if turns_on ~value ~has_rows then (
    assert_gpu_partitioning_can_be_turned_on ~__context ;
    assert_card_can_be_divided ~__context ~self
  ) else
    assert_gpu_partitioning_can_be_enabled ~__context

(* The request is stored on the GPU's host, which is told the fence: the
   newest call that names a GPU is the one that stores. Calls that arrive
   together are ordered by their writes of the fence *)
let set_partition_mode_intent ~__context ~self ~value =
  assert_partition_mode_intent_accepted ~value ;
  assert_request_may_be_stored ~__context ~self ~value ;
  let fence = Uuidx.(to_string (make ())) in
  debug "%s: GPU %s: request %s, fence %s" __FUNCTION__
    (Db.PGPU.get_uuid ~__context ~self)
    (API.partition_mode_intent_to_string value)
    fence ;
  Db.PGPU.set_partition_last_write ~__context ~self ~value:fence ;
  let host = Db.PGPU.get_host ~__context ~self in
  (* The caller's task is not linked to the host's: the host's step is bounded
     by the hold it waits for, and the retry that a failed step queues covers a
     call that is lost on the way *)
  Helpers.call_api_functions ~__context (fun rpc session_id ->
      Client.Client.Host.apply_partition_mode_intent ~rpc ~session_id ~host
        ~pgpu:self ~value ~fence
  )

(* One sync of this host's GPU records at a time. Taken before pgpu_m (the
   sync sets GPU groups) and, if both are ever held, before the host's GPU
   partitioning evaluation lock. Xapi_pci.update_pcis_m is a leaf: it comes
   after every mutex named here *)
let update_gpus_m = Mutex.create ()

type sync_result = [`Synced | `Held_back]

let start_sync : sync_result option Atomic.t = Atomic.make None

(* The sync, run with update_gpus_m held. [dom0_access_from] says where each
   known GPU's dom0 access is read from: the boot configuration at the first
   start after a boot, the database otherwise *)
let sync_gpus_nolock ~__context ~dom0_access_from : sync_result =
  let host = Helpers.get_localhost ~__context in
  if sync_held_back ~__context ~host then
    `Held_back
  else (
    update_gpus ~__context ~dom0_access_from ;
    (* Only a sync that refreshed the records lets the GPUs be read, and only
       the start's held-back sync stores [`Held_back] *)
    Atomic.set start_sync (Some `Synced) ;
    `Synced
  )

let sync_gpus ~__context () : sync_result =
  let host = Helpers.get_localhost ~__context in
  let fn = __FUNCTION__ in
  let dom0_access_from =
    if !Xapi_globs.on_system_boot then
      `Boot_config
    else
      `Database
  in
  with_lock update_gpus_m @@ fun () ->
  match sync_gpus_nolock ~__context ~dom0_access_from with
  | `Synced ->
      `Synced
  | `Held_back ->
      info
        "%s: held back: this host's versions (%s) are behind the pool's newest \
         (%s). Its shared GPU records are not refreshed, nor its GPUs read, \
         until a start at the newest version: finish this host's upgrade"
        fn
        (versions_of ~__context host)
        (Helpers.Checks.RPU.max_version_in_pool ~__context
        |> Helpers.Checks.versions_string_of
        ) ;
      (* At the first start after a boot, store each GPU's dom0 access from the
         boot configuration: it is this host's own, not a record that hosts
         share, and the boot may have applied a change that waited for it. A
         GPU whose PCI record is gone is left to a later sync *)
      ( match dom0_access_from with
      | `Boot_config ->
          gpus_with_pci ~__context ~host
          |> List.iter (fun (pgpu, pci) ->
              Helpers.log_exn_continue
                (Printf.sprintf
                   "%s: reading the dom0 access of GPU %s from the boot \
                    configuration"
                   fn
                   (Db.PGPU.get_uuid ~__context ~self:pgpu)
                )
                (fun pci ->
                  let (_ : bool) =
                    sync_pci_hidden ~__context ~dom0_access_from ~pgpu ~pci
                  in
                  ()
                )
                pci
          )
      | `Database ->
          ()
      ) ;
      (* stored under the lock, so that an older sync's result never replaces a
         newer one's *)
      Atomic.set start_sync (Some `Held_back) ;
      `Held_back

(* PGPU.scan. A run takes update_gpus_m, then covers every call made before
   it started, so calls that wait together share one sync. A run stores its
   result before it ends, so a call that its run covers reads that result or
   a later one *)
let scan_result : sync_result option Atomic.t = Atomic.make None

(* Set by tests: the RPC of each run's context *)
let scan_test_rpc = ref None

let scan_sync =
  let name = "PGPU.scan sync" in
  At_least_once_more.make_waitable ~lock:update_gpus_m name (fun () ->
      Server_helpers.exec_with_new_task name (fun __context ->
          Option.iter (Context.set_test_rpc __context) !scan_test_rpc ;
          (* Not yet: where the sync is not held back, re-read the host's PCI
             devices as the start does (Xapi_pci.update_pcis), under a lock
             shared with its other callers, so that a scan finds new GPUs *)
          let result =
            sync_gpus_nolock ~__context ~dom0_access_from:`Database
          in
          Atomic.set scan_result (Some result)
      )
  )

let scan_within ~__context ~timeout =
  let n = At_least_once_more.request scan_sync in
  match At_least_once_more.await ~timeout scan_sync n with
  | Finished (Ok ()) -> (
    match Atomic.get scan_result with
    | Some `Synced ->
        ()
    | Some `Held_back ->
        raise Api_errors.(Server_error (not_supported_during_upgrade, []))
    | None ->
        failwith "PGPU.scan: a finished sync stored no result"
  )
  | Finished (Error (e, bt)) ->
      Printexc.raise_with_backtrace e bt
  | Not_finished ->
      let host = Helpers.get_localhost ~__context in
      raise
        Api_errors.(
          Server_error
            (other_operation_in_progress, ["host"; Ref.string_of host])
        )

let scan ~apply ~__context ~host:_ ~with_gpu_partitioning =
  let limit =
    Clock.Timer.start ~duration:!Xapi_globs.gpu_partitioning_apply_timeout
  in
  let time_left () =
    match Clock.Timer.remaining limit with
    | Remaining span ->
        span
    | Expired (_ : Mtime.Span.t) ->
        Mtime.Span.zero
  in
  scan_within ~__context ~timeout:(Some (time_left ())) ;
  match with_gpu_partitioning with
  | `no ->
      ()
  | `yes ->
      apply ~__context ~timeout:(time_left ())

let update_group_enabled_VGPU_types ~__context ~self =
  let group = Db.PGPU.get_GPU_group ~__context ~self in
  if Db.is_valid_ref __context group then
    Xapi_gpu_group.update_enabled_VGPU_types ~__context ~self:group

let pgpu_m = Mutex.create ()

let add_enabled_VGPU_types ~__context ~self ~value =
  with_lock pgpu_m (fun () ->
      Xapi_pgpu_helpers.assert_VGPU_type_supported ~__context ~self
        ~vgpu_type:value ;
      Db.PGPU.add_enabled_VGPU_types ~__context ~self ~value ;
      update_group_enabled_VGPU_types ~__context ~self
  )

let remove_enabled_VGPU_types ~__context ~self ~value =
  with_lock pgpu_m (fun () ->
      Xapi_pgpu_helpers.assert_no_resident_VGPUs_of_type ~__context ~self
        ~vgpu_type:value ;
      Db.PGPU.remove_enabled_VGPU_types ~__context ~self ~value ;
      update_group_enabled_VGPU_types ~__context ~self
  )

let set_enabled_VGPU_types ~__context ~self ~value =
  with_lock pgpu_m (fun () ->
      let current_types = Db.PGPU.get_enabled_VGPU_types ~__context ~self in
      let to_enable = Listext.List.set_difference value current_types
      and to_disable = Listext.List.set_difference current_types value in
      List.iter
        (fun vgpu_type ->
          Xapi_pgpu_helpers.assert_VGPU_type_supported ~__context ~self
            ~vgpu_type
        )
        to_enable ;
      List.iter
        (fun vgpu_type ->
          Xapi_pgpu_helpers.assert_no_resident_VGPUs_of_type ~__context ~self
            ~vgpu_type
        )
        to_disable ;
      Db.PGPU.set_enabled_VGPU_types ~__context ~self ~value ;
      update_group_enabled_VGPU_types ~__context ~self
  )

(* Why a move of a GPU to a group runs nothing on the GPU's host *)
type move_skip =
  | Partitioning_off
  | New_card
  | Pool_updating
  | Restricted
  | Not_divisible
  | Host_not_live

type move_run = Run | Skip of move_skip

(* What the decision reads, each read taken only when the ones before it did
   not decide *)
type move_reads = {
    partitioning_enabled: unit -> bool
  ; had_a_group: unit -> bool
  ; pool_updating: unit -> bool
  ; gpu_feature: unit -> bool
  ; divisible: unit -> bool
  ; host_live: unit -> bool
}

(* A move moves the GPU in every case; it also runs the GPU's stored request on
   its host where that is wanted and possible. The first of these that applies
   decides *)
let decide_move_run reads =
  let ( let* ) = Result.bind in
  let require read skip =
    if read () then
      Ok ()
    else
      Error skip
  in
  match
    let* () = require reads.partitioning_enabled Partitioning_off in
    let* () = require reads.had_a_group New_card in
    let* () = require (fun () -> not (reads.pool_updating ())) Pool_updating in
    let* () = require reads.gpu_feature Restricted in
    let* () = require reads.divisible Not_divisible in
    require reads.host_live Host_not_live
  with
  | Ok () ->
      Run
  | Error skip ->
      Skip skip

let log_skipped_move ~__context ~self skip =
  let uuid = Db.PGPU.get_uuid ~__context ~self in
  match skip with
  | Partitioning_off ->
      ()
  | New_card ->
      debug "%s: GPU %s: a new card's first group runs nothing" __FUNCTION__
        uuid
  | Pool_updating ->
      info
        "%s: GPU %s: the pool is being updated: its request is not run until \
         the update has ended"
        __FUNCTION__ uuid
  | Restricted ->
      info "%s: GPU %s: the pool's licence has no GPU features: nothing is run"
        __FUNCTION__ uuid
  | Not_divisible ->
      debug "%s: GPU %s: the GPU cannot be divided: nothing is run" __FUNCTION__
        uuid
  | Host_not_live ->
      info "%s: GPU %s: its host is not live: its start's scan runs the request"
        __FUNCTION__ uuid

let host_is_live ~__context host =
  List.exists
    (fun live -> Int.equal (Ref.compare live host) 0)
    (Helpers.get_live_hosts ~__context)

(* The request already stored on the GPU is run again on its host, outside
   pgpu_m. The group has been moved already, and stays if the run fails *)
let run_after_move ~__context ~self ~old_group =
  let host = Db.PGPU.get_host ~__context ~self in
  let reads =
    {
      partitioning_enabled= (fun () -> gpu_partitioning_enabled ~__context)
    ; had_a_group= (fun () -> Db.is_valid_ref __context old_group)
    ; pool_updating= (fun () -> pool_is_updating ~__context)
    ; gpu_feature= (fun () -> Pool_features.is_enabled ~__context Features.GPU)
    ; divisible= (fun () -> card_can_be_divided ~__context ~self)
    ; host_live= (fun () -> host_is_live ~__context host)
    }
  in
  match decide_move_run reads with
  | Skip skip ->
      log_skipped_move ~__context ~self skip
  | Run ->
      Helpers.call_api_functions ~__context (fun rpc session_id ->
          Client.Client.Host.reapply_partition_mode_intent ~rpc ~session_id
            ~host ~pgpu:self
      )

(* Moves the GPU under pgpu_m, and answers the group that it left *)
let move_to_group ~__context ~self ~value =
  with_lock pgpu_m (fun () ->
      (* Precondition: PGPU has no resident VGPUs *)
      let resident_vgpus = Db.PGPU.get_resident_VGPUs ~__context ~self in
      ( if resident_vgpus <> [] then
          let resident_vms =
            List.map
              (fun self -> Db.VGPU.get_VM ~__context ~self)
              resident_vgpus
          in
          raise
            (Api_errors.Server_error
               ( Api_errors.pgpu_in_use_by_vm
               , List.map Ref.string_of resident_vms
               )
            )
      ) ;
      let check_compatibility gpu_type group_types =
        match group_types with
        | [] ->
            (true, [gpu_type])
        | _ ->
            (List.mem gpu_type group_types, group_types)
      in
      let pci = Db.PGPU.get_PCI ~__context ~self in
      let gpu_type = Xapi_pci.string_of_pci ~__context ~self:pci
      and group_types = Db.GPU_group.get_GPU_types ~__context ~self:value in
      match check_compatibility gpu_type group_types with
      | true, new_types ->
          let old_group = Db.PGPU.get_GPU_group ~__context ~self in
          Db.PGPU.set_GPU_group ~__context ~self ~value ;
          (* Group inherits the device type *)
          Db.GPU_group.set_GPU_types ~__context ~self:value ~value:new_types ;
          debug "PGPU %s moved to GPU group %s. Group GPU types = [ %s ]."
            (Db.PGPU.get_uuid ~__context ~self)
            (Db.GPU_group.get_uuid ~__context ~self:value)
            (String.concat "; " new_types) ;
          (* Update the old and new groups' cached lists of VGPU_types. *)
          if Db.is_valid_ref __context old_group then (
            Xapi_gpu_group.update_enabled_VGPU_types ~__context ~self:old_group ;
            Xapi_gpu_group.update_supported_VGPU_types ~__context
              ~self:old_group
          ) ;
          Xapi_gpu_group.update_enabled_VGPU_types ~__context ~self:value ;
          Xapi_gpu_group.update_supported_VGPU_types ~__context ~self:value ;
          old_group
      | false, _ ->
          raise
            (Api_errors.Server_error
               ( Api_errors.pgpu_not_compatible_with_gpu_group
               , [gpu_type; "[" ^ String.concat ", " group_types ^ "]"]
               )
            )
  )

let set_GPU_group ~__context ~self ~value =
  debug "Move PGPU %s -> GPU group %s"
    (Db.PGPU.get_uuid ~__context ~self)
    (Db.GPU_group.get_uuid ~__context ~self:value) ;
  let old_group = move_to_group ~__context ~self ~value in
  run_after_move ~__context ~self ~old_group

let get_remaining_capacity ~__context ~self ~vgpu_type =
  match
    Xapi_pgpu_helpers.get_remaining_capacity_internal ~__context ~self
      ~vgpu_type ~pre_allocate_list:[]
  with
  | Error _ ->
      0L
  | Ok capacity ->
      capacity

let assert_can_run_VGPU ~__context ~self ~vgpu =
  let vgpu_type = Db.VGPU.get_type ~__context ~self:vgpu in
  Xapi_pgpu_helpers.assert_capacity_exists_for_VGPU_type ~__context ~self
    ~vgpu_type

let update_dom0_access ~__context ~self ~action =
  let pci = Db.PGPU.get_PCI ~__context ~self in
  Xapi_pci_helpers.update_dom0_access ~__context ~self:pci ~action

let enable_dom0_access ~__context ~self =
  update_dom0_access ~__context ~self ~action:`enable

let disable_dom0_access ~__context ~self =
  if not (Pool_features.is_enabled ~__context Features.Integrated_GPU) then
    raise Api_errors.(Server_error (feature_restricted, [])) ;
  update_dom0_access ~__context ~self ~action:`disable

(* This must be run LOCALLY on the host that is about to start a VM that is
 * going to use a vgpu backed by an AMD MxGPU pgpu. *)
let mxgpu_vf_setup ~__context =
  (* From the modprobe(8) manpage:
   * --first-time
   *     Normally, modprobe will succeed (and do nothing) if told to insert a
   *     module which is already present or to remove a module which isn't
   *     present. This is ideal for simple scripts; however, more complicated
   *     scripts often want to know whether modprobe really did something: this
   *     option makes modprobe fail in the case that it actually didn't do
   *     anything. *)
  ignore
    (Forkhelpers.execute_command_get_output !Xapi_globs.modprobe_path ["gim"]) ;
  (* Update the gpus even if the module was present already, in case it was
   * already loaded before xapi was (re)started. *)
  Xapi_pci.update_pcis ~__context

(* Two VF set-ups of one card never overlap. While the host takes the GPU lock
   (the flag below), each card has its own mutex; else the host has one mutex
   for all its cards. The flag changes only under the host mutex, and only from
   true to false once every card's mutex is also held *)
let nvidia_vf_setup_mutex = Mutex.create ()

module Card_map = Map.Make (struct
  type t = Xcp_pci.address

  (* the order of PCI addresses *)
  let compare (a : t) (b : t) =
    let ( <?> ) c next =
      if Int.equal c 0 then
        next ()
      else
        c
    in
    Int.compare a.domain b.domain <?> fun () ->
    Int.compare a.bus b.bus <?> fun () ->
    Int.compare a.dev b.dev <?> fun () -> Int.compare a.fn b.fn
end)

(* A card's mutex is made when it is first asked for. The table's mutex is a
   leaf: nothing else is taken while it is held *)
let card_vf_setup_mutexes = ref Card_map.empty

let card_vf_setup_table_m = Mutex.create ()

let card_vf_setup_mutex card =
  with_lock card_vf_setup_table_m @@ fun () ->
  match Card_map.find_opt card !card_vf_setup_mutexes with
  | Some mutex ->
      mutex
  | None ->
      let mutex = Mutex.create () in
      card_vf_setup_mutexes := Card_map.add card mutex !card_vf_setup_mutexes ;
      mutex

(* written under nvidia_vf_setup_mutex, inside which VF setups read it *)
let gpu_lock_engaged_flag = Atomic.make false

let gpu_lock_engaged () = Atomic.get gpu_lock_engaged_flag

let gpu_lock = Gpu_lock.create ~engaged:gpu_lock_engaged ()

type 'a vf_setup_turn = Ran of 'a | Flag_changed

(* A [take] that cannot fail *)
type never = |

(* Runs [f] holding the mutex that serves [card]. The flag is read to choose
   the mutex and again once it is held: if it changed in between, the mutex is
   let go and the choice is made again, since the flag cannot change while the
   host mutex is held, nor, when true, while a card's mutex is held. [take]
   runs a function holding a mutex, or gives [Error] when it did not get it *)
let rec with_vf_setup_mutex_using ~take card f =
  let gated = gpu_lock_engaged () in
  let mutex =
    if gated then
      card_vf_setup_mutex card
    else
      nvidia_vf_setup_mutex
  in
  let run () =
    if Bool.equal gated (gpu_lock_engaged ()) then
      Ran (f ())
    else
      Flag_changed
  in
  match take mutex run with
  | Error missed ->
      Error missed
  | Ok (Ran result) ->
      Ok result
  | Ok Flag_changed ->
      with_vf_setup_mutex_using ~take card f

let with_vf_setup_mutex card f =
  match
    with_vf_setup_mutex_using
      ~take:(fun mutex run -> Ok (with_lock mutex run))
      card f
  with
  | Ok result ->
      result
  | Error (_ : never) ->
      .

(* Runs [run] holding [mutex], waiting for it no longer than what is left of
   the bound that [timer] counts: one bound for any number of mutexes *)
let take_within timer mutex run =
  let left =
    match Clock.Timer.remaining timer with
    | Clock.Timer.Remaining span ->
        span
    | Clock.Timer.Expired _ ->
        Mtime.Span.zero
  in
  Xapi_stdext_threads.Threadext.mutex_execute_within ~timeout:left mutex run
  |> Option.to_result ~none:()

let with_vf_setup_mutex_within ~timeout card f =
  let timer = Clock.Timer.start ~duration:timeout in
  with_vf_setup_mutex_using
    ~take:(fun mutex run -> take_within timer mutex run)
    card f
  |> Result.to_option

type 'a held_cards = Held of 'a | Missing of (Xcp_pci.address * Mutex.t) list

(* Runs [f] with the mutex of every card held, [take]n one by one in the order
   of the PCI addresses: those that a pass finds missing, then those that a
   card first asked for meanwhile. [f] runs under the table's mutex, so that no
   card gets a mutex between the last pass and [f]. *)
let with_every_card_vf_setup_mutex ~take f =
  let rec pass held =
    let found =
      with_lock card_vf_setup_table_m @@ fun () ->
      match
        Card_map.bindings
          (Card_map.filter
             (fun card _ -> not (Card_map.mem card held))
             !card_vf_setup_mutexes
          )
      with
      | [] ->
          Held (f (List.map fst (Card_map.bindings held)))
      | missing ->
          Missing missing
    in
    match found with
    | Held result ->
        Ok result
    | Missing missing ->
        hold held missing
  and hold held = function
    | [] ->
        pass held
    | (card, mutex) :: rest ->
        take mutex (fun () -> hold (Card_map.add card mutex held) rest)
        |> Result.join
  in
  pass Card_map.empty

let cards_text cards =
  String.concat ", " (List.map Xcp_pci.string_of_address cards)

let set_gpu_lock_engaged ~timeout engaged =
  let timer = Clock.Timer.start ~duration:timeout in
  let take mutex run = take_within timer mutex run in
  let flip () = Atomic.exchange gpu_lock_engaged_flag engaged in
  (* Engaging takes no card's mutex: none is held while the flag is false, as
     a holder of one sees the flag change and goes to the host mutex. Only
     disengaging waits for the cards, and releases them all together. A
     disengage that gets no card in time leaves the flag as it was and every
     mutex free; the host's GPU partitioning evaluation tries it again a
     minute later (retry_gpu_lock_switch in Xapi_host) *)
  let disengage () =
    info "disengaging the GPU lock: waiting for the VF set-ups of the cards" ;
    let flipped =
      with_every_card_vf_setup_mutex ~take (fun cards ->
          info "disengaging the GPU lock: the VF set-ups of cards [%s] ended"
            (cards_text cards) ;
          flip ()
      )
    in
    if Result.is_error flipped then
      info "disengaging the GPU lock: a card's VF set-up still ran after %s"
        (Fmt.str "%a" Mtime.Span.pp timeout) ;
    flipped
  in
  let change () =
    if gpu_lock_engaged () && not engaged then
      disengage ()
    else
      Ok (flip ())
  in
  take nvidia_vf_setup_mutex change
  |> Result.join
  |> Result.map_error (fun () ->
      Fmt.str "a VF setup still ran after %a" Mtime.Span.pp timeout
  )

let gpu_lock_vf_enable_timeout = Gpu_lock.wait_timeout

(* [with_mutex] runs the set-up holding the mutex of the card, or not at all *)
let nvidia_vf_setup_using ~with_mutex ~__context ~pf ~enable =
  let sprintf = Printf.sprintf in
  let script = !Xapi_globs.nvidia_sriov_manage_script in
  let enable' =
    if enable then
      "-e"
    else
      "-d"
  in
  let bind_path = "/sys/bus/pci/drivers/nvidia/bind" in
  let unbind_path pci = sprintf "/sys/bus/pci/devices/%s/driver/unbind" pci in
  let pci = Db.PCI.get_pci_id ~__context ~self:pf in
  let addr_of pci = Xenops_interface.Pci.address_of_string pci in
  let dequarantine pci = Xapi_pci.dequarantine ~__context (addr_of pci) in
  let num_vfs pci =
    let err path =
      Printf.sprintf "Can't read %s to activate Nvidia GPU %s" path pci
    in
    match Gpu_lock.num_vfs ~err pci with
    | Ok count ->
        count
    | Error msg ->
        Helpers.internal_error ~log_err:true "%s" msg
  in
  let write_to path pci =
    try
      let fn fd = Unixext.really_write fd pci 0 (String.length pci) in
      Unixext.with_file path [Unix.O_WRONLY] 0o640 fn
    with e ->
      error "failed to write to %s to re-bind PCI %s to Nvidia driver: %s" path
        pci (Printexc.to_string e) ;
      Helpers.internal_error "Can't rebind PCI %s driver" pci
  in
  let bind_to_nvidia pci =
    match Xapi_pci_helpers.get_driver_name pci with
    | Some "nvidia" ->
        debug "PCI %s already bound to NVidia driver" pci
    | Some driver ->
        debug "PCI %s bound to %s, rebinding to NVidia" pci driver ;
        write_to (unbind_path pci) pci ;
        write_to bind_path pci
    | None ->
        debug "PCI %s not bound, binding to NVidia" pci ;
        write_to bind_path pci
  in
  let activate_vfs pci =
    match num_vfs pci with
    | None ->
        let host = Db.PCI.get_host ~__context ~self:pf in
        let device = Db.PCI.get_device_name ~__context ~self:pf in
        error "Can't determine number of VFs for PCI %s" pci ;
        raise
          Api_errors.(
            Server_error
              (nvidia_sriov_misconfigured, [Ref.string_of host; device])
          )
    | Some 0 when Sys.file_exists script ->
        debug "PCI %s has 0 VFs - calling %s" pci script ;
        let card = addr_of pci in
        let intent : Gpu_lock.local =
          if enable then
            Vf_enable card
          else
            Vf_disable card
        in
        let out, _ =
          Gpu_lock.with_lock gpu_lock intent ~timeout:gpu_lock_vf_enable_timeout
          @@ fun ~keep_fds ~bounds ->
          Gpu_lock.sriov_manage bounds ~enable card @@ fun timeout ->
          Forkhelpers.execute_command_get_output ~keep_fds ?timeout script
            [enable'; pci]
        in
        debug "Activating NVidia vGPUs %s yielded: '%s'" pci (String.escaped out)
    | Some n when n > 0 ->
        debug "PCI %s already has %n VFs - not calling %s" pci n script
    | _ ->
        error "nvdia_vf_setup %s does not exist" script ;
        Helpers.internal_error "Can't locate %s" script
  in
  (* Update the gpus even if the VFs were present already, in case they were
   * already created before xapi was (re)started. *)
  with_mutex (addr_of pci) @@ fun () ->
  debug "nvidia_vf_setup_mutex - enter" ;
  dequarantine pci ;
  (* this is always safe to do *)
  bind_to_nvidia pci ;
  activate_vfs pci ;
  debug "nvidia_vf_setup_mutex - exit" ;
  Xapi_pci.update_pcis ~__context

(* This must be run LOCALLY on the host that is about to start a VM that is
 * going to use a vgpu backed by an nvidia pgpu. *)
let nvidia_vf_setup ~__context ~pf ~enable =
  nvidia_vf_setup_using ~with_mutex:with_vf_setup_mutex ~__context ~pf ~enable

let nvidia_vf_setup_within ~timeout ~__context ~pf ~enable =
  let with_mutex card f =
    match with_vf_setup_mutex_within ~timeout card f with
    | Some () ->
        `Ran
    | None ->
        `Busy
  in
  nvidia_vf_setup_using ~with_mutex ~__context ~pf ~enable

let set_possibly_enabled_or ~__context ~otherwise self =
  Db.PGPU.get_partition_mode ~__context ~self
  |> Gpu.Partition_mode.possibly_enabled_or ~otherwise
  |> fun value -> Db.PGPU.set_partition_mode ~__context ~self ~value

let update_partition_mode ~__context ~self axes =
  match Gpu.Partition_mode.of_observations axes with
  | None ->
      set_possibly_enabled_or ~__context ~otherwise:`unknown self
  | Some _ as mode ->
      Db.PGPU.set_partition_mode ~__context ~self
        ~value:(Gpu.Partition_mode.to_api mode)

let partitioning_ended ~__context ~host =
  Db.Host.get_PGPUs ~__context ~self:host
  |> List.iter (set_possibly_enabled_or ~__context ~otherwise:`not_in_use)

let set_not_checked ~__context ~self =
  (* by its own record: its PCI record may be gone (see has_nvidia_gpu) *)
  debug "%s: GPU %s: partition_mode not_checked" __FUNCTION__
    (Db.PGPU.get_uuid ~__context ~self) ;
  Db.PGPU.set_partition_mode ~__context ~self ~value:`not_checked
