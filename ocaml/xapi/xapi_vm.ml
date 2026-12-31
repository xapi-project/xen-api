(*
 * Copyright (C) 2006-2010 Citrix Systems Inc.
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
module Rrdd = Rrd_client.Client
open Xapi_vm_helpers
open Client
module Unixext = Xapi_stdext_unix.Unixext

(* Notes re: VM.{start,resume}{on,}:
 * Until we support pools properly VM.start and VM.start_on both try
   to boot/resume the VM on this host.
 * If VM.{start,resume}_on is supplied another host reference, they will fail.
 *)

module D = Debug.Make (struct let name = "xapi_vm" end)

open D

let with_lock = Xapi_stdext_threads.Threadext.Mutex.execute

exception InvalidOperation of string

let assert_operation_valid =
  Xapi_vm_lifecycle.assert_operation_valid ~strict:true

let update_allowed_operations ~__context ~self =
  Helpers.log_exn_continue
    "updating allowed operations of VBDs/VIFs/VDIs/VUSBs in \
     VM.update_allowed_operations"
    (fun () ->
      List.iter
        (fun vbd ->
          Xapi_vbd_helpers.update_allowed_operations ~__context ~self:vbd ;
          try
            if not (Db.VBD.get_empty ~__context ~self:vbd) then
              Xapi_vdi.update_allowed_operations ~__context
                ~self:(Db.VBD.get_VDI ~__context ~self:vbd)
          with _ -> ()
        )
        (Db.VM.get_VBDs ~__context ~self) ;
      List.iter
        (fun vif ->
          Xapi_vif_helpers.update_allowed_operations ~__context ~self:vif
        )
        (Db.VM.get_VIFs ~__context ~self) ;
      List.iter
        (fun vusb ->
          Xapi_vusb_helpers.update_allowed_operations ~__context ~self:vusb
        )
        (Db.VM.get_VUSBs ~__context ~self)
    )
    () ;
  Xapi_vm_lifecycle.update_allowed_operations ~__context ~self

let assert_can_boot_here ~__context ~self ~host =
  let snapshot = Db.VM.get_record ~__context ~self in
  if Helpers.rolling_upgrade_in_progress ~__context then
    Helpers.Checks.RPU.assert_host_versions_are_same_on_master ~__context ~host
      ~self ;
  assert_can_boot_here ~__context ~self ~host ~snapshot ~do_cpuid_check:true ()

let retrieve_wlb_recommendations ~__context ~vm =
  let compat_string_of_float f =
    let repr = string_of_float f in
    (* Original format has always at least one fractional decimal digit *)
    if Astring.String.is_suffix ~affix:"." repr then
      repr ^ "0"
    else
      repr
  in
  let transform_for_api = function
    | host, Workload_balancing.(Recommendation {source; id; score}) ->
        (host, [source; compat_string_of_float score; id])
    | host, Workload_balancing.(Impossible {source; id; reason}) ->
        (host, [source; "0.0"; id; reason])
  in
  let snapshot = Db.VM.get_record ~__context ~self:vm in
  List.map transform_for_api
    (retrieve_wlb_recommendations ~__context ~vm ~snapshot)

let assert_agile ~__context ~self = Agility.vm_assert_agile ~__context ~self

(* API *)
let set_actions_after_crash ~__context ~self ~value =
  set_actions_after_crash ~__context ~self ~value

let set_is_a_template ~__context ~self ~value =
  set_is_a_template ~__context ~self ~value

let set_is_default_template ~__context ~vm ~value =
  set_is_default_template ~__context ~self:vm ~value

let validate_restart_priority priority =
  if not (List.mem priority Constants.ha_valid_restart_priorities) then
    raise
      (Api_errors.Server_error
         (Api_errors.invalid_value, ["ha_restart_priority"; priority])
      )

let set_ha_restart_priority ~__context ~self ~value =
  validate_restart_priority value ;
  let current = Db.VM.get_ha_restart_priority ~__context ~self in
  if true && current <> Constants.ha_restart && value = Constants.ha_restart
  then (
    if Db.VM.get_power_state ~__context ~self <> `Halted then
      Xapi_ha_vm_failover.assert_new_vm_preserves_ha_plan ~__context self ;
    let pool = Helpers.get_pool ~__context in
    if Db.Pool.get_ha_enabled ~__context ~self:pool then
      let (_ : bool) = Xapi_ha_vm_failover.update_pool_status ~__context () in
      ()
  ) ;
  if current <> value then (
    Db.VM.set_ha_restart_priority ~__context ~self ~value ;
    let should_always_run = value = Constants.ha_restart in
    let is_running = Db.VM.get_power_state ~__context ~self = `Running in
    (* ha_always_run must only be set with the "restart" priority. Clearing it
       is always safe. Setting it on a VM that is not running would make HA
       start it immediately, so in that case it is left to the next start. *)
    let always_run = should_always_run && is_running in
    Db.VM.set_ha_always_run ~__context ~self ~value:always_run ;
    debug
      "Setting ha_always_run on vm=%s as %b during VM.set_ha_restart_priority"
      (Ref.string_of self) always_run
  )

(* Field deprecated since Boston - attempt to degrade gracefully if anything sets it. *)
let set_ha_always_run ~__context ~self ~value =
  if value then
    set_ha_restart_priority ~__context ~self ~value:Constants.ha_restart
  else
    set_ha_restart_priority ~__context ~self ~value:""

let compute_memory_overhead = compute_memory_overhead

open Xapi_vm_memory_constraints

(* Since dom0 is not started by the toolstack but by Xen at boot time,
   we have to modify the Xen command line in order to update dom0's
   memory allocation. *)
let set_dom0_memory ~__context ~self:_ ~bytes =
  let arg = Printf.sprintf "dom0_mem=%LdB,max:%LdB" bytes bytes in
  let args = ["--set-xen"; arg] in
  try
    let _ = Helpers.call_script !Xapi_globs.xen_cmdline_script args in
    Xapi_host_helpers.Host_requires_reboot.set ()
  with e ->
    error "Failed to update dom0 memory: %s" (Printexc.to_string e) ;
    Helpers.internal_error "Failed to update dom0 memory"

let set_memory_static_range ~__context ~self ~min ~max =
  (* For non-control domains, this function is only called on the master and
     	 * for halted VMs. *)
  let is_control_domain = Db.VM.get_is_control_domain ~__context ~self in
  let power_state = Db.VM.get_power_state ~__context ~self in
  if (not is_control_domain) && power_state <> `Halted then
    failwith
      "assertion_failed: set_memory_static_range should only be called when \
       the VM is Halted" ;
  (* Check the range constraints *)
  let constraints = Vm_memory_constraints.get ~__context ~vm_ref:self in
  let constraints =
    {constraints with Vm_memory_constraints.static_min= min; static_max= max}
  in
  Vm_memory_constraints.assert_valid_for_current_context ~__context ~vm:self
    ~constraints ;
  Db.VM.set_memory_static_min ~__context ~self ~value:min ;
  Db.VM.set_memory_static_max ~__context ~self ~value:max ;
  update_memory_overhead ~__context ~vm:self ;
  if Helpers.is_domain_zero ~__context self then
    set_dom0_memory ~__context ~self ~bytes:max ;
  (* It is allowed to update the memory settings of a running control domain,
     	 * but it needs to be rebooted for the changes to take effect. We signal
     	 * the client to do so. *)
  if is_control_domain && power_state = `Running then
    Db.VM.set_requires_reboot ~__context ~self ~value:true

(* These are always converted into set_memory_dynamic_range *)
(* by the message forwarding layer:                         *)
let set_memory_dynamic_min ~__context ~self:_ ~value:_ = assert false

let set_memory_dynamic_max ~__context ~self:_ ~value:_ = assert false

(* These are always converted into set_memory_static_range *)
(* by the message forwarding layer:                        *)
let set_memory_static_min ~__context ~self:_ ~value:_ = assert false

let set_memory_static_max ~__context ~self:_ ~value:_ = assert false

let set_memory_limits ~__context ~self ~static_min ~static_max ~dynamic_min
    ~dynamic_max =
  (* For non-control domains, this function is only called on the master and
     	 * for halted VMs. *)
  let is_control_domain = Db.VM.get_is_control_domain ~__context ~self in
  let power_state = Db.VM.get_power_state ~__context ~self in
  if (not is_control_domain) && power_state <> `Halted then
    failwith
      "assertion_failed: set_memory_limits should only be called when the VM \
       is Halted" ;
  (* Check that the new limits are in the correct order. *)
  let constraints =
    {
      Vm_memory_constraints.static_min
    ; dynamic_min
    ; target= dynamic_min
    ; dynamic_max
    ; static_max
    }
  in
  Vm_memory_constraints.assert_valid_for_current_context ~__context ~vm:self
    ~constraints ;
  Vm_memory_constraints.set ~__context ~vm_ref:self ~constraints ;
  update_memory_overhead ~__context ~vm:self ;
  if Helpers.is_domain_zero ~__context self then
    set_dom0_memory ~__context ~self ~bytes:static_max ;
  (* It is allowed to update the memory settings of a running control domain,
     	 * but it needs to be rebooted for the changes to take effect. We signal
     	 * the client to do so. *)
  if is_control_domain && power_state = `Running then
    Db.VM.set_requires_reboot ~__context ~self ~value:true

let set_memory ~__context ~self ~value =
  set_memory_limits ~__context ~self
    ~static_min:(Db.VM.get_memory_static_min ~__context ~self)
    ~static_max:value ~dynamic_min:value ~dynamic_max:value

(* If HA is enabled on the Pool and the VM is marked as always_run then block the action *)
let assert_not_ha_protected ~__context ~vm =
  let pool = Helpers.get_pool ~__context in
  let always_run = Db.VM.get_ha_always_run ~__context ~self:vm in
  let priority = Db.VM.get_ha_restart_priority ~__context ~self:vm in
  if
    Db.Pool.get_ha_enabled ~__context ~self:pool
    && Helpers.vm_should_always_run always_run priority
  then
    raise
      (Api_errors.Server_error (Api_errors.vm_is_protected, [Ref.string_of vm]))

let pause ~__context ~vm = Xapi_xenops.pause ~__context ~self:vm

let unpause ~__context ~vm = Xapi_xenops.unpause ~__context ~self:vm

let set_xenstore_data ~__context ~self ~value =
  Xapi_xenops.set_xenstore_data ~__context ~self value

let is_sriov_vgpu ~__context vgpu =
  let vgpu = Db.VGPU.get_record_internal ~__context ~self:vgpu in
  let ty = vgpu.Db_actions.vGPU_type in
  match Db.VGPU_type.get_implementation ~__context ~self:ty with
  | `nvidia_sriov ->
      true
  | _ ->
      false

let assert_memory_constraints ~__context ~vm platformdata =
  let module C = Xapi_vm_memory_constraints.Vm_memory_constraints in
  ( if Vm_platform.is_true ~key:"nested-virt" ~platformdata ~default:false then
      (* CP-18860: check memory limits if using nested_virt on start *)
      let c = C.get ~__context ~vm_ref:vm in
      C.assert_valid_and_pinned_at_static_max ~constraints:c
        ~reason:"nested virt"
  ) ;
  let vgpus = Db.VM.get_VGPUs ~__context ~self:vm in
  if List.exists (is_sriov_vgpu ~__context) vgpus then
    (* CP-32398: must not use POD when using SRIOV vGPU *)
    let c = C.get ~__context ~vm_ref:vm in
    C.assert_valid_and_pinned_at_static_max ~constraints:c ~reason:"SRIOV vGPU"

(* Note: it is important that we use the pool-internal API call, VM.atomic_set_resident_on, to set resident_on and clear
   scheduled_to_be_resident_on atomically. This prevents concurrent API calls on the master from accounting for the
   same VM twice during memory calculations to determine whether a given VM can start on a particular host..
*)

let update_platform_secureboot ~__context ~self platform =
  match List.assoc "secureboot" platform with
  | exception Not_found ->
      platform
  | "auto" ->
      let uefi_certs = Helpers.get_active_uefi_certificates ~__context ~self in
      ("secureboot", string_of_bool (uefi_certs <> ""))
      :: List.remove_assoc "secureboot" platform
  | _ ->
      platform

let start ~__context ~vm ~start_paused ~force =
  let vmr = Db.VM.get_record ~__context ~self:vm in
  if vmr.API.vM_ha_restart_priority = Constants.ha_restart then (
    Db.VM.set_ha_always_run ~__context ~self:vm ~value:true ;
    debug "Setting ha_always_run on vm=%s as true during VM.start"
      (Ref.string_of vm)
  ) ;
  let pool = Helpers.get_pool ~__context in
  let default_value =
    match Xapi_xenops.firmware_of_vm vmr with
    | Bios ->
        Vm_platform.fallback_device_model_default_value
    | Uefi _ ->
        Vm_platform.fallback_device_model_default_value_uefi
  in
  let platform =
    vmr.API.vM_platform
    |> Xapi_vm_helpers.ensure_device_model_profile_present ~__context
         ~domain_type:vmr.API.vM_domain_type ~default_value ~is_a_template:false
    |> update_platform_secureboot ~__context ~self:pool
  in
  let vmr =
    if platform <> vmr.API.vM_platform then (
      Db.VM.set_platform ~__context ~self:vm ~value:platform ;
      {vmr with API.vM_platform= platform}
    ) else
      vmr
  in
  (* Check to see if we're using correct device-model when vm has VUSBs*)
  let vusbs = Db.VM.get_VUSBs ~__context ~self:vm in
  if vusbs <> [] then
    Vm_platform.check_restricted_device_model ~__context vmr.API.vM_platform ;
  let sriov_networks =
    Xapi_network_sriov_helpers.get_sriov_networks_from_vm ~__context ~vm
  in
  if sriov_networks <> [] then
    Pool_features.assert_enabled ~__context ~f:Features.Network_sriov ;
  if not force then assert_memory_constraints ~__context ~vm vmr.API.vM_platform ;
  (* Check to see if we're using any restricted platform kvs. This raises
     	   an exception if so *)
  Vm_platform.check_restricted_flags ~__context vmr.API.vM_platform ;
  (* Clear out any VM guest metrics record. Guest metrics will be updated by
     	 * the running VM and for now they might be wrong, especially network
     	 * addresses inherited by a cloned VM. *)
  Xapi_vm_helpers.delete_guest_metrics ~__context ~self:vm ;
  (* This makes sense here while the available versions are 0, 1 and 2.
     	 * If/when we introduce another version, we must reassess this. *)
  update_vm_virtual_hardware_platform_version ~__context ~vm ;
  (* Reset CPU feature set, which will be passed to xenopsd *)
  (* If the VM has any vGPUs, gpumon must remain stopped until the
     * VM has started. *)
  ( match vmr.API.vM_VGPUs with
  | [] ->
      Xapi_xenops.start ~__context ~self:vm start_paused force
  | _ ->
      Xapi_gpumon.with_gpumon_stopped ~timeout:!Xapi_globs.gpumon_stop_timeout
        (fun () -> Xapi_xenops.start ~__context ~self:vm start_paused force
      )
  ) ;
  Xapi_vm_helpers.start_delay ~__context ~vm

(** For VM.start_on and VM.resume_on the message forwarding layer should only forward here
    if 'host' = localhost *)
let assert_host_is_localhost ~__context ~host =
  let localhost = Helpers.get_localhost ~__context in
  if host <> localhost then
    Helpers.internal_error
      "Error in message forwarding layer: host parameter was not localhost"

let start_on ~__context ~vm ~host ~start_paused ~force =
  (* If we modify this to support start_on other-than-localhost,
     	   insert a precheck to insure that we're starting on an
     	   appropriately versioned host during an upgrade, as per
     	   PR-1007. See the first lines of resume above *)
  assert_host_is_localhost ~__context ~host ;
  start ~__context ~vm ~start_paused ~force

let hard_shutdown ~__context ~vm =
  Db.VM.set_ha_always_run ~__context ~self:vm ~value:false ;
  debug "Setting ha_always_run on vm=%s as false during VM.hard_shutdown"
    (Ref.string_of vm) ;
  match Db.VM.get_power_state ~__context ~self:vm with
  | `Suspended ->
      debug "hard_shutdown: destroying any suspend VDI" ;
      let vdi = Db.VM.get_suspend_VDI ~__context ~self:vm in
      if vdi <> Ref.null (* avoid spurious but scary messages *) then
        Helpers.log_exn_continue
          (Printf.sprintf "destroying suspend VDI: %s" (Ref.string_of vdi))
          (Helpers.call_api_functions ~__context)
          (fun rpc session_id -> Client.VDI.destroy ~rpc ~session_id ~self:vdi) ;
      (* Whether or not that worked, forget about the VDI *)
      Db.VM.set_suspend_VDI ~__context ~self:vm ~value:Ref.null ;
      Xapi_vm_lifecycle.force_state_reset ~__context ~self:vm ~value:`Halted
  | `Running | `Paused ->
      Xapi_xenops.shutdown ~__context ~self:vm None ;
      Xapi_vm_helpers.shutdown_delay ~__context ~vm
  | `Halted ->
      ()

let hard_reboot ~__context ~vm =
  (* Cancelling operations can cause the VM to now be shutdown *)
  match Db.VM.get_power_state ~__context ~self:vm with
  | `Running | `Paused ->
      Xapi_xenops.reboot ~__context ~self:vm None
  | `Halted ->
      start ~__context ~vm ~start_paused:false ~force:false
  | `Suspended ->
      raise
        (Api_errors.Server_error
           ( Api_errors.vm_bad_power_state
           , [
               Ref.string_of vm
             ; Record_util.vm_power_state_to_lowercase_string `Running
             ; Record_util.vm_power_state_to_lowercase_string `Suspended
             ]
           )
        )

let clean_reboot ~__context ~vm =
  update_vm_virtual_hardware_platform_version ~__context ~vm ;
  Xapi_xenops.reboot ~__context ~self:vm
    (Some !Xapi_globs.domain_shutdown_total_timeout)

let clean_shutdown_with_timeout ~__context ~vm timeout =
  Db.VM.set_ha_always_run ~__context ~self:vm ~value:false ;
  debug "Setting ha_always_run on vm=%s as false during VM.clean_shutdown"
    (Ref.string_of vm) ;
  Xapi_xenops.shutdown ~__context ~self:vm (Some timeout) ;
  Xapi_vm_helpers.shutdown_delay ~__context ~vm

let clean_shutdown ~__context ~vm =
  clean_shutdown_with_timeout ~__context ~vm
    !Xapi_globs.domain_shutdown_total_timeout

let shutdown ~__context ~vm =
  try
    let db_timeout = Db.VM.get_shutdown_delay ~__context ~self:vm in
    clean_shutdown_with_timeout ~__context ~vm
      ( if db_timeout > 0L then
          Int64.to_float db_timeout
        else
          !Xapi_globs.domain_shutdown_total_timeout
      )
  with e ->
    warn
      "Failed to perform clean_shutdown on VM:%s due to exception %s. Now \
       attempting hard_shutdown."
      (Ref.string_of vm) (Printexc.to_string e) ;
    hard_shutdown ~__context ~vm

(***************************************************************************************)

(** @deprecated *)
let hard_reboot_internal ~__context ~vm:_ = assert false

(***************************************************************************************)

let power_state_reset ~__context ~vm =
  (* CA-31428: Block if the VM is a control domain *)
  if Db.VM.get_is_control_domain ~__context ~self:vm then (
    error "VM.power_state_reset vm=%s blocked because VM is a control domain"
      (Ref.string_of vm) ;
    raise
      (Api_errors.Server_error
         (Api_errors.cannot_reset_control_domain, [Ref.string_of vm])
      )
  ) ;
  (* Perform sanity checks if VM is Running or Paused since we don't want to
     lose track of running domains. *)
  if Xapi_vm_lifecycle_helpers.is_live ~__context ~self:vm then (
    debug
      "VM.power_state_reset vm=%s power state is either running or paused: \
       performing sanity checks"
      (Ref.string_of vm) ;
    let localhost = Helpers.get_localhost ~__context in
    let resident = Db.VM.get_resident_on ~__context ~self:vm in
    if resident = localhost then (
      let open Xenops_interface in
      let open Xapi_xenops_queue in
      let module Client =
        (val make_client (queue_of_vm ~__context ~self:vm) : XENOPS)
      in
      let running =
        try
          let dbg = Context.string_of_task __context in
          let id = Db.VM.get_uuid ~__context ~self:vm in
          let _, s = Client.VM.stat dbg id in
          if s.Vm.power_state = Running then (
            debug "VM.power_state_reset vm=%s xenopsd reports running;"
              (Ref.string_of vm) ;
            true
          ) else (
            (* Delete the metadata from xenopsd *)
            Xapi_xenops.Xenopsd_metadata.delete ~__context id ;
            false
          )
        with _ -> false
      in
      if running then
        raise
          (Api_errors.Server_error (Api_errors.domain_exists, [Ref.string_of vm])
          )
    ) else (
      (* If resident on another host, check if that host is alive: if so
         			then refuse to perform the reset, since we have delegated state management
         			to this host and we trust it -- this call is intended for coping with
         			host failures and backup restores, not for working around agent bugs.
         			If the host agent software is malfunctioning, then it should be restarted
         			(via Host.restart_agent or 'service xapi restart') *)
      debug
        "VM.power_state_reset vm=%s resident_on<>localhost; checking liveness \
         of remote host"
        (Ref.string_of vm) ;
      if Xapi_host.is_host_alive ~__context ~host:resident then (
        error
          "VM.power_state_reset vm=%s resident_on=%s; host is alive so \
           refusing to reset power-state"
          (Ref.string_of vm) (Ref.string_of resident) ;
        raise
          (Api_errors.Server_error
             (Api_errors.host_is_live, [Ref.string_of resident])
          )
      )
    )
  ) ;
  Xapi_vm_lifecycle.force_state_reset ~__context ~value:`Halted ~self:vm

let suspend ~__context ~vm =
  Db.VM.set_ha_always_run ~__context ~self:vm ~value:false ;
  debug "Setting ha_always_run on vm=%s as false during VM.suspend"
    (Ref.string_of vm) ;

  (* CP-35021 test support for NVidia suspend by checking that we could
     migrate to the local host *)
  let host = Helpers.get_localhost ~__context in
  Db.VM.get_VGPUs ~__context ~self:vm
  |> List.filter (fun vgpu -> Db.is_valid_ref __context vgpu)
  |> List.map (fun self -> (self, Db.VGPU.get_resident_on ~__context ~self))
  |> List.iter (fun (vgpu, pgpu) ->
      debug "VM.suspend checking vgpu/pgpu support for suspend: %s/%s"
        (Ref.string_of vgpu) (Ref.string_of pgpu) ;
      try
        Xapi_pgpu_helpers.assert_destination_pgpu_is_compatible_with_vm
          ~__context ~vm ~host ~vgpu ~pgpu ()
      with
      | Api_errors.Server_error (e, params)
      when e = Api_errors.vgpu_destination_incompatible
      ->
        raise Api_errors.(Server_error (vgpu_suspension_not_supported, params))
  ) ;

  Xapi_gpumon.update_vgpu_metadata ~__context ~vm ;
  Xapi_xenops.suspend ~__context ~self:vm ;
  let vm_uuid = Db.VM.get_uuid ~__context ~self:vm in
  let master_address = Pool_role.get_master_address_opt () in
  log_and_ignore_exn (fun () -> Rrdd.archive_rrd vm_uuid master_address)

let resume ~__context ~vm ~start_paused ~force =
  if Db.VM.get_ha_restart_priority ~__context ~self:vm = Constants.ha_restart
  then (
    Db.VM.set_ha_always_run ~__context ~self:vm ~value:true ;
    debug "Setting ha_always_run on vm=%s as true during VM.resume"
      (Ref.string_of vm)
  ) ;
  let host = Helpers.get_localhost ~__context in
  if not force then
    Cpuid_helpers.assert_vm_is_compatible ~__context ~vm:(`db vm) ~host ;
  (* Update CPU feature set, which will be passed to xenopsd *)
  Xapi_xenops.resume ~__context ~self:vm ~start_paused ~force

let resume_on ~__context ~vm ~host ~start_paused ~force =
  (* If we modify this to support resume_on other-than-localhost,
     	   insert a precheck to insure that we're starting on an
     	   appropriately versioned host during an upgrade, as per
     	   PR-1007. See the first lines of resume above *)
  assert_host_is_localhost ~__context ~host ;
  resume ~__context ~vm ~start_paused ~force

let create ~__context ~name_label ~name_description ~power_state ~user_version
    ~is_a_template ~suspend_VDI ~affinity ~memory_target ~memory_static_max
    ~memory_dynamic_max ~memory_dynamic_min ~memory_static_min ~vCPUs_params
    ~vCPUs_max ~vCPUs_at_startup ~actions_after_softreboot
    ~actions_after_shutdown ~actions_after_reboot ~actions_after_crash
    ~pV_bootloader ~pV_kernel ~pV_ramdisk ~pV_args ~pV_bootloader_args
    ~pV_legacy_args ~hVM_boot_policy ~hVM_boot_params ~hVM_shadow_multiplier
    ~platform ~pCI_bus ~other_config ~last_boot_CPU_flags ~last_booted_record
    ~recommendations ~xenstore_data ~ha_always_run ~ha_restart_priority ~tags
    ~blocked_operations:_ ~protection_policy:_ ~is_snapshot_from_vmpp:_
    ~snapshot_schedule:_ ~is_vmss_snapshot:_ ~appliance ~start_delay
    ~shutdown_delay ~order ~suspend_SR ~version ~generation_id
    ~hardware_platform_version ~has_vendor_device ~reference_label ~domain_type
    ~nVRAM ~pxe_dhcp_ipv4_allowed ~pxe_dhcp_ipv6_allowed : API.ref_VM =
  (* Add random mac_seed if there isn't one specified already *)
  let other_config =
    let gen_mac_seed () = Uuidx.to_string (Uuidx.make ()) in
    if not (List.mem_assoc Xapi_globs.mac_seed other_config) then
      (Xapi_globs.mac_seed, gen_mac_seed ()) :: other_config
    else
      other_config
  in
  Xapi_vm_helpers.assert_protected_map_keys_allowed ~__context
    ~field_name:"other_config" ~value:other_config ;
  Xapi_vm_helpers.assert_protected_map_keys_allowed ~__context
    ~field_name:"platform" ~value:platform ;
  Xapi_vm_helpers.assert_protected_field_allowed ~__context
    ~field_name:"ha_restart_priority" ~is_default:(ha_restart_priority = "") ;
  Xapi_vm_helpers.assert_protected_field_allowed ~__context
    ~field_name:"appliance" ~is_default:(appliance = Ref.null) ;
  (* NB apart from the above, parameter validation is delayed until VM.start *)
  let uuid = Uuidx.make () in
  let vm_ref = Ref.make () in
  let resident_on = Ref.null in
  let scheduled_to_be_resident_on = Ref.null in
  (* TODO: Raise bad power state error (once all API clients make sure to only call the needed params in the create method) when:
     - power_state = `Halted and suspend_VDI <> Ref.null
     - power_state = `Suspended and suspend_VDI = Ref.null || last_booted_record = "" || last_boot_CPU_flags = []
     - power_state not in [`Halted, `Suspended]
  *)
  let metrics = Ref.make ()
  and metrics_uuid = Uuidx.to_string (Uuidx.make ()) in
  let vCPUs_utilisation = [(0L, 0.)] in
  let suspended = power_state = `Suspended in
  let current_domain_type =
    if suspended then
      domain_type
    else
      `unspecified
  in
  Db.VM_metrics.create ~__context ~ref:metrics ~uuid:metrics_uuid
    ~memory_actual:0L ~vCPUs_number:0L ~vCPUs_utilisation ~vCPUs_CPU:[]
    ~vCPUs_params:[] ~vCPUs_flags:[] ~state:[] ~start_time:Date.epoch
    ~install_time:Date.epoch ~last_updated:Date.epoch ~other_config:[]
    ~hvm:false ~nested_virt:false ~nomigrate:false ~current_domain_type
    ~numa_optimised:false ~numa_nodes:0L ~numa_node_memory:[] ;
  let domain_type =
    if domain_type = `unspecified then
      derive_domain_type ~hVM_boot_policy
    else
      domain_type
  in
  let _last_booted_record =
    if suspended then
      last_booted_record
    else
      ""
  in
  let _last_boot_CPU_flags =
    if suspended then
      last_boot_CPU_flags
    else
      []
  in
  let _power_state =
    if suspended then
      `Suspended
    else
      `Halted
  in
  let _suspend_VDI =
    if suspended then
      suspend_VDI
    else
      Ref.null
  in
  if
    suspended
    && (_last_boot_CPU_flags = []
       || _last_booted_record = ""
       || _suspend_VDI = Ref.null
       )
  then
    raise
      Api_errors.(
        Server_error
          ( vm_bad_power_state
          , [
              Ref.string_of vm_ref
            ; Record_util.vm_power_state_to_lowercase_string `Halted
            ; Record_util.vm_power_state_to_lowercase_string power_state
            ]
          )
      ) ;
  Db.VM.create ~__context ~ref:vm_ref ~uuid:(Uuidx.to_string uuid)
    ~power_state:_power_state ~allowed_operations:[] ~current_operations:[]
    ~blocked_operations:[] ~name_label ~name_description ~user_version
    ~is_a_template ~is_default_template:false ~transportable_snapshot_id:""
    ~is_a_snapshot:false ~snapshot_time:Date.epoch ~snapshot_of:Ref.null
    ~parent:Ref.null ~snapshot_info:[] ~snapshot_metadata:"" ~resident_on
    ~scheduled_to_be_resident_on ~affinity ~memory_overhead:0L
    ~memory_static_max ~memory_dynamic_max ~memory_target ~memory_dynamic_min
    ~memory_static_min ~vCPUs_params ~vCPUs_at_startup ~vCPUs_max
    ~actions_after_softreboot ~actions_after_shutdown ~actions_after_reboot
    ~actions_after_crash ~hVM_boot_policy ~hVM_boot_params
    ~hVM_shadow_multiplier ~suspend_VDI:_suspend_VDI ~platform ~nVRAM ~pV_kernel
    ~pV_ramdisk ~pV_args ~pV_bootloader ~pV_bootloader_args ~pV_legacy_args
    ~pCI_bus ~other_config ~domid:(-1L) ~domarch:""
    ~last_boot_CPU_flags:_last_boot_CPU_flags ~is_control_domain:false ~metrics
    ~guest_metrics:Ref.null ~last_booted_record:_last_booted_record
    ~xenstore_data ~recommendations ~blobs:[] ~ha_restart_priority
    ~ha_always_run ~tags ~bios_strings:[] ~protection_policy:Ref.null
    ~is_snapshot_from_vmpp:false ~snapshot_schedule:Ref.null
    ~is_vmss_snapshot:false ~appliance ~start_delay ~shutdown_delay ~order
    ~suspend_SR ~version ~generation_id ~hardware_platform_version
    ~has_vendor_device ~requires_reboot:false ~reference_label ~domain_type
    ~pending_guidances:[] ~recommended_guidances:[]
    ~pending_guidances_recommended:[] ~pending_guidances_full:[]
    ~secureboot_certificates_state:`ok ~pxe_dhcp_ipv4_allowed
    ~pxe_dhcp_ipv6_allowed ;
  (* Inspect the NVRAM supplied at creation time and record whether its Secure
     Boot certificates are due to expire. If the pool has opted in to automatic
     Secure Boot certificate updates and an update is available, schedule it on
     the VM's next boot; otherwise simply record the current state so it is
     visible to the user.
     check_secureboot_certificates_state returns `ok cheaply when the NVRAM
     contains no EFI variables (e.g. BIOS VMs), so no external check is run in
     that case. There may be no pool in unit-test mock databases, in which case
     there is no opt-in setting to honour and the check is skipped. *)
  ( match Db.Pool.get_all ~__context with
  | [] ->
      ()
  | pool :: _ ->
      let auto_update =
        Db.Pool.get_auto_update_vm_secureboot_certificates ~__context ~self:pool
      in
      let value : API.vm_secureboot_certificates_state =
        match
          Xapi_vm_helpers.check_secureboot_certificates_state ~__context
            ~self:vm_ref
        with
        | `update_available when auto_update ->
            `update_on_boot
        | (`ok | `update_available) as state ->
            (state :> API.vm_secureboot_certificates_state)
      in
      Db.VM.set_secureboot_certificates_state ~__context ~self:vm_ref ~value
  ) ;
  Xapi_vm_lifecycle.update_allowed_operations ~__context ~self:vm_ref ;
  update_memory_overhead ~__context ~vm:vm_ref ;
  update_vm_virtual_hardware_platform_version ~__context ~vm:vm_ref ;
  vm_ref

let destroy ~__context ~self =
  let parent = Db.VM.get_parent ~__context ~self in
  (* rebase the children *)
  List.iter
    (fun child ->
      try Db.VM.set_parent ~__context ~self:child ~value:parent with _ -> ()
    )
    (Db.VM.get_children ~__context ~self) ;
  let uuid = Db.VM.get_uuid ~__context ~self in
  log_and_ignore_exn (fun () -> Rrdd.remove_rrd uuid) ;
  List.iter
    (fun self -> Xapi_vtpm.destroy ~__context ~self)
    (Db.VM.get_VTPMs ~__context ~self) ;
  destroy ~__context ~self

(* Note: we don't need to call lock_vm around clone or copy. The lock_vm just takes the local
   lock on a specific pool host and is used to manage contention between API threads and the
   event monitoring thread on live VMs. Since clone does not deal with live VMs we omit lock_vm. *)

let clone ~__context ~vm ~new_name =
  TaskHelper.set_cancellable ~__context ;
  (* !!! Note - please do not be tempted to put this on the "long_running_queue", even though it may be long
     	   running.. XenRT relies on fast clones being parallelizable wrt other long-running ops such as
     	   suspend/resume/migrate etc. *)
  (* Now that clones are "fast", there's no need to put this operation in the "normal_vm_queue". Indeed,
     	   putting it in there would mean that clones are serialized on a host-basis whereas they may be able
     	   to proceed in parallel. *)
  let new_vm =
    Xapi_vm_clone.clone Xapi_vm_clone.Disk_op_clone ~__context ~vm ~new_name
  in
  if
    Db.VM.get_is_a_snapshot ~__context ~self:vm
    && Db.VM.get_power_state ~__context ~self:new_vm <> `Halted
  then
    hard_shutdown ~__context ~vm:new_vm ;
  new_vm

(* We do call wait_in_line for snapshot and snapshot_with_quiesce because the locks are taken at *)
(* the VBD level (with pause/unpause mechanism                                                   *)
let snapshot ~__context ~vm ~new_name ~ignore_vdis =
  TaskHelper.set_cancellable ~__context ;
  Xapi_vm_snapshot.snapshot ~__context ~vm ~new_name ~ignore_vdis

(* As we will destroy the domain ourself, we grab the vm_lock here in order to tell the event thread to *)
(* do not look at this domain. The message forwarding layer already checked that the VM reference we    *)
(* revert too is still valid. *)
let revert ~__context ~snapshot =
  let vm = Db.VM.get_snapshot_of ~__context ~self:snapshot in
  let vm =
    if Db.is_valid_ref __context vm then
      vm
    else
      Xapi_vm_snapshot.create_vm_from_snapshot ~__context ~snapshot
  in
  ignore (Xapi_vm_helpers.vm_fresh_genid ~__context ~self:vm) ;
  Xapi_vm_snapshot.revert ~__context ~snapshot ~vm

(* As the checkpoint operation modify the domain state, we take the vm_lock to do not let the event *)
(* thread mess around with that. *)
let checkpoint ~__context ~vm ~new_name =
  Pool_features.assert_enabled ~__context ~f:Features.Checkpoint ;
  Local_work_queue.wait_in_line Local_work_queue.long_running_queue
    (Printf.sprintf "VM.checkpoint %s" (Context.string_of_task __context))
    (fun () ->
      TaskHelper.set_cancellable ~__context ;
      Xapi_vm_snapshot.checkpoint ~__context ~vm ~new_name
    )

let copy ~__context ~vm ~new_name ~sr =
  (* See if the supplied SR is suitable: it must exist and be a non-ISO SR *)
  (* First the existence check. It's not an error to not exist at all. *)
  let sr =
    try
      ignore (Db.SR.get_uuid ~__context ~self:sr) ;
      Some sr
    with _ -> None
  in
  Option.iter
    (fun sr ->
      debug "Copying disks to SR: %s" (Db.SR.get_uuid ~__context ~self:sr)
    )
    sr ;
  (* Second the non-iso check. It is an error to be an iso SR *)
  Option.iter
    (fun sr ->
      if Db.SR.get_content_type ~__context ~self:sr = "iso" then
        raise
          (Api_errors.Server_error
             ( Api_errors.operation_not_allowed
             , ["Cannot copy a VM's disks to an ISO SR"]
             )
          )
    )
    sr ;
  let new_vm =
    Xapi_vm_clone.clone (Xapi_vm_clone.Disk_op_copy sr) ~__context ~vm ~new_name
  in
  if
    Db.VM.get_is_a_snapshot ~__context ~self:vm
    && Db.VM.get_power_state ~__context ~self:new_vm <> `Halted
  then
    Helpers.call_api_functions ~__context (fun rpc session_id ->
        Client.VM.hard_shutdown ~rpc ~session_id ~vm:new_vm
    ) ;
  new_vm

let provision ~__context ~vm =
  (* This bit could be done in the guest: *)
  debug "start: checking to see whether VM needs 'installing'" ;
  Helpers.call_api_functions ~__context (fun rpc session_id ->
      set_is_a_template ~__context ~self:vm ~value:false ;
      if Xapi_templates.needs_to_be_installed rpc session_id vm then (
        TaskHelper.set_progress ~__context 0.1 ;
        debug "install: phase 1/3: creating VBDs and VDIs" ;
        let script, vbds = Xapi_templates.pre_install rpc session_id vm in
        (* If an error occurs after this then delete the created VDIs, VBDs... *)
        try
          debug "install: phase 2/3: running optional script (in domain 0)" ;
          let dom0 = Helpers.get_domain_zero ~__context in
          Xapi_templates_install.post_install_script rpc session_id __context
            dom0 vm (script, vbds) ;
          debug "install: phase 3/3: removing install information from VM" ;
          Xapi_templates.post_install rpc session_id vm ;
          debug "finished install"
        with e ->
          (* On error delete the VBDs and their associated VDIs *)
          let vdis =
            List.map
              (fun self -> Client.VBD.get_VDI ~rpc ~session_id ~self)
              vbds
          in
          List.iter
            (Helpers.log_exn_continue "deleting auto-provisioned VBD"
               (fun self -> Client.VBD.destroy ~rpc ~session_id ~self
             )
            )
            vbds ;
          List.iter
            (Helpers.log_exn_continue "deleting auto-provisioned VDI"
               (fun self -> Client.VDI.destroy ~rpc ~session_id ~self
             )
            )
            vdis ;
          raise e
      )
  )

(** Sets the maximum number of VCPUs for a {b Halted} guest
    	or a running guest that is a control domain other than dom0 *)
let set_VCPUs_max ~__context ~self ~value =
  if Helpers.is_domain_zero ~__context self then
    failwith "set_VCPUs_max is not allowed on dom0" ;
  let is_control_domain = Db.VM.get_is_control_domain ~__context ~self in
  let power_state = Db.VM.get_power_state ~__context ~self in
  (* allowed power states for this operation have already been checked,
     	but let's be defensive *)
  if (not is_control_domain) && power_state <> `Halted then
    failwith
      "assertion_failed: set_VCPUs_max should only be called when the VM is \
       Halted" ;
  let vcpus_at_startup = Db.VM.get_VCPUs_at_startup ~__context ~self in
  if value < 1L || value < vcpus_at_startup then
    invalid_value "VCPU values must satisfy: 0 < VCPUs_at_startup ≤ VCPUs_max"
      (Int64.to_string value) ;
  Db.VM.set_VCPUs_max ~__context ~self ~value ;
  update_memory_overhead ~__context ~vm:self ;
  if is_control_domain && power_state = `Running then
    Db.VM.set_requires_reboot ~__context ~self ~value:true

(** Sets the number of startup VCPUs for a {b Halted} guest
    	including control domains other than dom0. *)
let set_VCPUs_at_startup ~__context ~self ~value =
  if Helpers.is_domain_zero ~__context self then
    raise
      (Api_errors.Server_error
         ( Api_errors.operation_not_allowed
         , ["set_VCPUs_at_startup is not allowed on dom0"]
         )
      ) ;
  let vcpus_max = Db.VM.get_VCPUs_max ~__context ~self in
  if value < 1L || value > vcpus_max then
    invalid_value "VCPU values must satisfy: 0 < VCPUs_at_startup ≤ VCPUs_max"
      (Int64.to_string value) ;
  Db.VM.set_VCPUs_at_startup ~__context ~self ~value ;
  update_memory_overhead ~__context ~vm:self

(** Sets the number of VCPUs for a {b Running} PV guest.
    @raise Api_errors.operation_not_allowed if [self] is an HVM guest.
    @raise Api_errors.license_restriction if the feature for this function is not permitted. *)
let set_VCPUs_number_live ~__context ~self ~nvcpu =
  Pool_features.assert_enabled ~__context ~f:Features.Live_set_vcpus ;
  Xapi_xenops.set_vcpus ~__context ~self nvcpu ;
  (* Strictly speaking, PV guest memory overhead depends on the number of  *)
  (* vCPUs. Although our current overhead calculation uses a conservative  *)
  (* overestimate that ignores the real number of VCPUs, we still update   *)
  (* the overhead in case our level of conservativeness changes in future. *)
  update_memory_overhead ~__context ~vm:self

let add_to_VCPUs_params_live ~__context ~self:_ ~key:_ ~value:_ =
  raise
    (Api_errors.Server_error
       (Api_errors.not_implemented, ["add_to_VCPUs_params_live"])
    )

let set_NVRAM ~__context ~self ~value = Db.VM.set_NVRAM ~__context ~self ~value

let remove_from_NVRAM ~__context ~self ~key =
  Db.VM.remove_from_NVRAM ~__context ~self ~key

let add_to_NVRAM ~__context ~self ~key ~value =
  Db.VM.add_to_NVRAM ~__context ~self ~key ~value

(* Use set_memory_dynamic_range instead *)
let set_memory_target_live ~__context ~self:_ ~target:_ = ()

(** The default upper bound on the acceptable difference between
    actual memory usage and target memory usage when waiting for
    a running VM to reach its current memory target.             *)
let wait_memory_target_tolerance_bytes = Int64.(mul 1L (mul 1024L 1024L))

(** Returns true if (and only if) the
    specified argument is a power of 2. *)
let is_power_of_2 n = n > 1 && n land (0 - n) = n

(** Waits for a running VM to reach its current memory target.
    This function waits until the following condition is true:

        abs (memory_actual - memory_target) <= tolerance

    If the task associated with this function is cancelled or
    if the time-out counter exceeds its limit, this function
    raises a server error and terminates.                      *)
let wait_memory_target_live ~__context ~self =
  let timeout_seconds = int_of_float !Xapi_globs.wait_memory_target_timeout in
  let tolerance_bytes = wait_memory_target_tolerance_bytes in
  let raise_error error =
    raise
      (Api_errors.Server_error
         (error, [Ref.string_of (Context.get_task_id __context)])
      )
  in
  let open Xapi_xenops_queue in
  let module Client = (val make_client (queue_of_vm ~__context ~self) : XENOPS)
  in
  let id = Xapi_xenops.id_of_vm ~__context ~self in
  let dbg = Context.string_of_task __context in
  let rec wait accumulated_wait_time_seconds =
    if accumulated_wait_time_seconds > timeout_seconds then
      raise_error Api_errors.vm_memory_target_wait_timeout ;
    if TaskHelper.is_cancelling ~__context then
      raise_error Api_errors.task_cancelled ;
    (* Fetch up-to-date value of memory_actual and memory_target *)
    let _, s = Client.VM.stat dbg id in
    let memory_target_bytes = s.Xenops_interface.Vm.memory_target in
    let memory_actual_bytes = s.Xenops_interface.Vm.memory_actual in
    let difference_bytes =
      Int64.abs (Int64.sub memory_actual_bytes memory_target_bytes)
    in
    debug
      "memory_actual = %Ld; memory_target = %Ld; difference = %Ld %s tolerance \
       (%Ld)"
      memory_actual_bytes memory_target_bytes difference_bytes
      ( if difference_bytes <= tolerance_bytes then
          "<="
        else
          ">"
      )
      tolerance_bytes ;
    if difference_bytes <= tolerance_bytes then
      (* The memory target has been reached: use the most *)
      (* recent value of memory_actual to update the same *)
      (* field within the VM's metrics record, presenting *)
      (* a consistent view to the world.                  *)
      let vm_metrics_ref = Db.VM.get_metrics ~__context ~self in
      Db.VM_metrics.set_memory_actual ~__context ~self:vm_metrics_ref
        ~value:memory_actual_bytes
    else (
      (* At exponentially increasing intervals, write  *)
      (* a debug message saying how long we've waited: *)
      if is_power_of_2 accumulated_wait_time_seconds then
        debug
          "Waited %i second(s) for VM %s to reach its target = %Ld bytes; \
           actual = %Ld bytes."
          accumulated_wait_time_seconds id memory_target_bytes
          memory_actual_bytes ;
      (* The memory target has not yet been reached: *)
      (* wait for a while before repeating the test. *)
      Thread.delay 1.0 ;
      wait (accumulated_wait_time_seconds + 1)
    )
  in
  wait 0

(* Dummy implementation for a deprecated API method. *)
let get_cooperative ~__context ~self:_ = true

let set_HVM_shadow_multiplier ~__context ~self ~value =
  set_HVM_shadow_multiplier ~__context ~self ~value

(** Sets the HVM shadow multiplier for a {b Running} VM. Runs on the slave. *)
let set_shadow_multiplier_live ~__context ~self ~multiplier =
  Xapi_vm_lifecycle.assert_initial_power_state_is ~__context ~self
    ~expected:`Running ;
  validate_HVM_shadow_multiplier multiplier ;
  Xapi_xenops.set_shadow_multiplier ~__context ~self multiplier ;
  update_memory_overhead ~__context ~vm:self

let set_memory_dynamic_range ~__context ~self ~min ~max =
  (* NB called in either `Halted or `Running states *)
  let power_state = Db.VM.get_power_state ~__context ~self in
  (* Check the range constraints *)
  let constraints =
    if power_state = `Running then
      Vm_memory_constraints.get_live ~__context ~vm_ref:self
    else
      Vm_memory_constraints.get ~__context ~vm_ref:self
  in
  let constraints =
    {
      constraints with
      Vm_memory_constraints.dynamic_min= min
    ; target= min
    ; dynamic_max= max
    }
  in
  Vm_memory_constraints.assert_valid_for_current_context ~__context ~vm:self
    ~constraints ;
  (* memory_target is now unused but setting it equal *)
  (* to dynamic_min avoids tripping validation code.  *)
  Db.VM.set_memory_target ~__context ~self ~value:min ;
  Db.VM.set_memory_dynamic_min ~__context ~self ~value:min ;
  Db.VM.set_memory_dynamic_max ~__context ~self ~value:max ;
  if power_state = `Running then
    Xapi_xenops.set_memory_dynamic_range ~__context ~self min max

let request_rdp ~__context ~vm ~enabled =
  let vm_gm = Db.VM.get_guest_metrics ~__context ~self:vm in
  let vm_gmr =
    try Some (Db.VM_guest_metrics.get_record_internal ~__context ~self:vm_gm)
    with _ -> None
  in
  let is_feature_ts2_on =
    match vm_gmr with
    | None ->
        false
    | Some vm_gmr -> (
        let other = vm_gmr.Db_actions.vM_guest_metrics_other in
        try
          match List.assoc "feature-ts2" other with
          | "" | "0" ->
              false
          | _ ->
              true
        with Not_found -> false
      )
  in
  if is_feature_ts2_on then
    Xapi_xenops.request_rdp ~__context ~self:vm enabled
  else
    raise Not_found

let request_rdp_on ~__context ~vm = request_rdp ~__context ~vm ~enabled:true

let request_rdp_off ~__context ~vm = request_rdp ~__context ~vm ~enabled:false

let run_script ~__context ~vm ~args =
  (* Args can be any key value pair, which include "username", "password", "script", "interpreter" (optional), and "arguments" (optional). *)
  if not (Helpers.guest_agent_run_script_enabled ~__context) then
    raise (Api_errors.Server_error (Api_errors.feature_restricted, [])) ;
  let required = ["username"; "password"; "script"] in
  (* let optional = [ "interpreter"; "arguments" ] in *)
  List.iter
    (fun a ->
      if not (List.mem_assoc a args) then
        raise
          (Api_errors.Server_error
             ( Api_errors.xenapi_plugin_failure
             , [
                 "missing argument"
               ; ""
               ; Printf.sprintf "Argument %s is required." a
               ]
             )
          )
    )
    required ;
  (* Ensure the caller has the VM memory-access level permission i.e. vm-power-admin or higher.
     	   As all the plugin calls share the same role/perms setting, we must do ad-hoc checking here by ourselves. *)
  let session_id =
    Xapi_session.get_top ~__context ~self:(Context.get_session_id __context)
  in
  if
    not
      (Rbac.is_access_allowed ~__context ~session_id
         ~permission:
           Rbac_static.permission_VM_checkpoint.Db_actions.role_name_label
      )
  then
    raise
      (Api_errors.Server_error
         ( Api_errors.rbac_permission_denied
         , [
             "vm.call_plugin"
           ; "No permission to run script, must have VM power admin role or \
              higher."
           ]
         )
      ) ;
  (* For the moment, we only make use of "script". *)
  let script = List.assoc "script" args in
  if String.length script > 1024 then
    raise
      (Api_errors.Server_error
         ( Api_errors.xenapi_plugin_failure
         , [
             "length restriction"
           ; ""
           ; "The script length must not exceed 1024 bytes"
           ]
         )
      ) ;
  Xapi_xenops.run_script ~__context ~self:vm script

(* A temporal database holding the latest calling log for each VM. It's fine for it to be host local as a VM won't be resident on two hosts at the same time, nor does it migrate that frequently *)

let call_plugin_latest = Hashtbl.create 37

let call_plugin_latest_m = Mutex.create ()

let record_call_plugin_latest vm =
  let interval = Int64.of_float (!Xapi_globs.vm_call_plugin_interval *. 1e9) in
  with_lock call_plugin_latest_m (fun () ->
      let now = Mtime.to_uint64_ns (Mtime_clock.now ()) in
      (* First do a round of GC *)
      let to_gc = ref [] in
      Hashtbl.iter
        (fun v t -> if Int64.sub now t > interval then to_gc := v :: !to_gc)
        call_plugin_latest ;
      List.iter (Hashtbl.remove call_plugin_latest) !to_gc ;
      (* Then calculate the schedule *)
      let to_wait =
        match Hashtbl.find_opt call_plugin_latest vm with
        | Some t ->
            Int64.sub (Int64.add t interval) now
        | None ->
            0L
      in
      if to_wait > 0L then
        raise
          (Api_errors.Server_error
             ( Api_errors.vm_call_plugin_rate_limit
             , [
                 Ref.string_of vm
               ; string_of_float !Xapi_globs.vm_call_plugin_interval
               ; string_of_float (Int64.to_float to_wait /. 1e9)
               ]
             )
          )
      else
        Hashtbl.replace call_plugin_latest vm now
  )

(* this is the generic plugin call available to xapi users *)
let call_plugin ~__context ~vm ~plugin ~fn ~args =
  if plugin <> "guest-agent-operation" then
    raise (Api_errors.Server_error (Api_errors.xenapi_missing_plugin, [plugin])) ;
  (* throttle plugin calls, hold a call if there are frequent attempts *)
  record_call_plugin_latest vm ;
  try
    match fn with
    | "request-rdp-on" ->
        request_rdp_on ~__context ~vm ;
        ""
    | "request-rdp-off" ->
        request_rdp_off ~__context ~vm ;
        ""
    | "run-script" ->
        run_script ~__context ~vm ~args
    | _ ->
        let msg =
          Printf.sprintf
            "The requested fn \"%s\" could not be found in plugin \"%s\"." fn
            plugin
        in
        raise
          (Api_errors.Server_error
             (Api_errors.xenapi_plugin_failure, ["failed to find fn"; msg; msg])
          )
  with Not_found ->
    let msg =
      Printf.sprintf
        "The requested fn \"%s\" of plugin \"%s\" could not be executed for \
         lack of guest agent control feature."
        fn plugin
    in
    raise
      (Api_errors.Server_error
         (Api_errors.xenapi_plugin_failure, ["failed to execute fn"; msg; msg])
      )

let call_host_plugin ~__context ~vm ~plugin ~fn ~args =
  (* vm is unused; was used to find the host *)
  let _ = vm in
  Xapi_plugins.call_plugin (Context.get_session_id __context) plugin fn args

let send_sysrq ~__context ~vm:_ ~key:_ =
  raise (Api_errors.Server_error (Api_errors.not_implemented, ["send_sysrq"]))

let send_trigger ~__context ~vm:_ ~trigger:_ =
  raise (Api_errors.Server_error (Api_errors.not_implemented, ["send_trigger"]))

let get_boot_record ~__context ~self = Db.VM.get_record ~__context ~self

let get_data_sources ~__context ~self =
  let vm_uuid = Db.VM.get_uuid ~__context ~self in
  List.map Rrdd_helper.to_API_data_source (Rrdd.query_possible_vm_dss vm_uuid)

let record_data_source ~__context ~self ~data_source =
  Rrdd.add_vm_ds
    (* vm_uuid *) (Db.VM.get_uuid ~__context ~self)
    (* domid *) (Int64.to_int (Db.VM.get_domid ~__context ~self))
    (* ds_name *) data_source

let query_data_source ~__context ~self ~data_source =
  Rrdd.query_vm_ds (Db.VM.get_uuid ~__context ~self) data_source

let forget_data_source_archives ~__context ~self ~data_source =
  Rrdd.forget_vm_ds (Db.VM.get_uuid ~__context ~self) data_source

let get_possible_hosts ~__context ~vm =
  let snapshot = Db.VM.get_record ~__context ~self:vm in
  get_possible_hosts_for_vm ~__context ~vm ~snapshot

let get_allowed_VBD_devices ~__context ~vm =
  List.map
    (fun d -> string_of_int (Device_number.disk d))
    (snd @@ allowed_VBD_devices ~__context ~vm ~_type:`Disk)

let get_allowed_VIF_devices = allowed_VIF_devices

(* Undocumented Rio message, deprecated in favour of standard VM.clone *)
let csvm ~__context ~vm =
  Xapi_vm_clone.clone ~__context Xapi_vm_clone.Disk_op_clone ~vm
    ~new_name:(Db.VM.get_name_label ~__context ~self:vm ^ "-cloned-suspended")

(* XXX: NOT IN RIO *)

(** Return the largest possible static-max setting which will fit in a given amount of
    free physical memory. If 'approximate' is true then we return a more conservative value
    which allows for the number of vCPUs to be changed (for example).
    NB function is related to Vmops.check_enough_memory.
*)
let maximise_memory ~__context ~self ~total ~approximate =
  let r = Db.VM.get_record ~__context ~self in
  let r =
    {
      r with
      API.vM_VCPUs_max=
        ( if approximate then
            64L
          else
            r.API.vM_VCPUs_max
        )
    }
  in
  (* Need to find the maximum input value to this function so that it still evaluates
     	   to true *)
  let will_fit static_max =
    let r = {r with API.vM_memory_static_max= static_max} in
    let normal, shadow =
      Memory_check.vm_compute_start_memory ~__context
        ~policy:Memory_check.Static_max r
    in
    Int64.add normal shadow <= total
  in
  let the_max = Helpers.bisect will_fit 0L total in
  (* Round down to the nearest MiB boundary... there's a slight mismatch between the
     boot_free_mem - sum(static_max) value and the results of querying the free pages in Xen.*)
  Int64.(mul (mul (div (div the_max 1024L) 1024L) 1024L) 1024L)

(* In the master's forwarding layer with the global forwarding lock *)
let atomic_set_resident_on ~__context ~vm:_ ~host:_ = assert false

let update_snapshot_metadata ~__context ~vm:_ ~snapshot_of:_ ~snapshot_time:_ =
  assert false

let create_new_blob ~__context ~vm ~name ~mime_type ~public =
  let blob = Xapi_blob.create ~__context ~mime_type ~public in
  Db.VM.add_to_blobs ~__context ~self:vm ~key:name ~value:blob ;
  blob

let s3_suspend ~__context ~vm = Xapi_xenops.s3suspend ~__context ~self:vm

let s3_resume ~__context ~vm = Xapi_xenops.s3resume ~__context ~self:vm

let set_bios_strings ~__context ~self ~value =
  (* Allowed only if the VM has no BIOS strings *)
  if Db.VM.get_bios_strings ~__context ~self <> [] then
    raise (Api_errors.Server_error (Api_errors.vm_bios_strings_already_set, [])) ;
  Xapi_vm_helpers.assert_valid_bios_strings ~__context ~value ;
  let bios_strings =
    List.map
      (fun (k, v) ->
        if List.mem_assoc k value then
          (k, List.assoc k value)
        else
          (k, v)
      )
      Constants.generic_bios_strings
  in
  Db.VM.set_bios_strings ~__context ~self ~value:bios_strings

let copy_bios_strings = Xapi_vm_helpers.copy_bios_strings

let set_protection_policy ~__context ~self:_ ~value:_ =
  raise (Api_errors.Server_error (Api_errors.message_removed, []))

let set_snapshot_schedule ~__context ~self ~value =
  Pool_features.assert_enabled ~__context ~f:Features.VMSS ;
  (* Validate the VMSS Ref *)
  let is_vmss_valid_ref = Db.is_valid_ref __context value in
  if not (is_vmss_valid_ref || value = Ref.null || Ref.string_of value = "")
  then
    raise
      (Api_errors.Server_error (Api_errors.invalid_value, [Ref.string_of value])) ;
  if value <> Ref.null && is_vmss_valid_ref then (
    if Db.VM.get_is_control_domain ~__context ~self then
      (* do not assign vmss to the dom0 vm of any host in the pool *)
      raise
        (Api_errors.Server_error
           (Api_errors.invalid_value, [Ref.string_of value])
        ) ;
    if Db.VM.get_is_a_template ~__context ~self then
      (* Do not assign templates to a VMSS. *)
      raise
        (Api_errors.Server_error
           (Api_errors.vm_is_template, [Ref.string_of self])
        ) ;
    (* For snapshot_type=snapshot_with_quiesce, Check VM supports the snapshot_with_quiesce *)
    let snapshot_type = Db.VMSS.get_type ~__context ~self:value in
    if snapshot_type = `snapshot_with_quiesce then (
      Pool_features.assert_enabled ~__context ~f:Features.VSS ;
      Xapi_vm_helpers.assert_vm_supports_quiesce_snapshot ~__context ~self
    )
  ) ;
  Db.VM.set_snapshot_schedule ~__context ~self ~value ;
  update_allowed_operations ~__context ~self

let set_start_delay ~__context ~self ~value =
  if value < 0L then
    invalid_value "start_delay must be non-negative" (Int64.to_string value) ;
  Db.VM.set_start_delay ~__context ~self ~value

let set_shutdown_delay ~__context ~self ~value =
  if value < 0L then
    invalid_value "shutdown_delay must be non-negative" (Int64.to_string value) ;
  Db.VM.set_shutdown_delay ~__context ~self ~value

let set_order ~__context ~self ~value =
  if value < 0L then
    invalid_value "order must be non-negative" (Int64.to_string value) ;
  Db.VM.set_order ~__context ~self ~value

let assert_can_be_recovered ~__context ~self ~session_to =
  Xapi_vm_helpers.assert_can_be_recovered ~__context ~self ~session_to

let get_SRs_required_for_recovery ~__context ~self ~session_to =
  Xapi_vm_helpers.get_SRs_required_for_recovery ~__context ~self ~session_to

let recover ~__context ~self ~session_to ~force =
  Xapi_dr.assert_session_allows_dr ~session_id:session_to ~action:"VM.recover" ;
  (* Check the VM SRs are available. *)
  assert_can_be_recovered ~__context ~self ~session_to ;
  (* Attempt to recover the VM. *)
  ignore (Xapi_dr.recover_vms ~__context ~vms:[self] ~session_to ~force)

let set_suspend_VDI ~__context ~self ~value =
  Xapi_vm_lifecycle.assert_initial_power_state_is ~__context ~self
    ~expected:`Suspended ;
  if Db.VDI.get_type ~__context ~self:value = `cbt_metadata then (
    error "VM.set_suspend_VDI: the given VDI has type cbt_metadata (at %s)"
      __LOC__ ;
    raise
      Api_errors.(
        Server_error
          ( vdi_incompatible_type
          , [Ref.string_of self; Record_util.vdi_type_to_string `cbt_metadata]
          )
      )
  ) ;
  let src_vdi = Db.VM.get_suspend_VDI ~__context ~self in
  let dst_vdi = value in
  if src_vdi <> dst_vdi then (
    (*
     * We don't care if the future host can see current suspend VDI or not, but
     * we want to make sure there's at least a host can see all the VDIs of the
     * VM + the new suspend VDI. We raise an exception if there's no suitable
     * host.
     *)
    let vbds = Db.VM.get_VBDs ~__context ~self in
    let vbds =
      List.filter (fun self -> not (Db.VBD.get_empty ~__context ~self)) vbds
    in
    let vdis = List.map (fun self -> Db.VBD.get_VDI ~__context ~self) vbds in
    let vdis = value :: vdis in
    let reqd_srs = List.map (fun self -> Db.VDI.get_SR ~__context ~self) vdis in
    let choose_fn =
      Xapi_vm_helpers.assert_can_see_specified_SRs ~__context ~reqd_srs
    in
    let _ = Xapi_vm_helpers.choose_host ~__context ~choose_fn () in
    let do_checksum vdi result =
      try
        let r =
          Helpers.call_api_functions ~__context (fun rpc session_id ->
              Client.VDI.checksum ~rpc ~session_id ~self:vdi
          )
        in
        result := `Succ r
      with e -> result := `Fail e
    in
    let src_result = ref `Pending in
    let src_thread = Thread.create (do_checksum src_vdi) src_result in
    let dst_result = ref `Pending in
    let dst_thread = Thread.create (do_checksum dst_vdi) dst_result in
    let get_result t r =
      Thread.join t ;
      match !r with
      | `Succ cs ->
          cs
      | `Fail e ->
          raise e
      | `Pending ->
          Helpers.internal_error
            "set_suspend_VDI: The operation is still `Pending"
    in
    let src_checksum = get_result src_thread src_result in
    let dst_checksum = get_result dst_thread dst_result in
    debug "source suspend_VDI checksum: %s" src_checksum ;
    debug "destination suspend VDI checksum: %s" dst_checksum ;
    if src_checksum = dst_checksum then
      Db.VM.set_suspend_VDI ~__context ~self ~value
    else
      raise
        (Api_errors.Server_error
           ( Api_errors.suspend_vdi_replacement_is_not_identical
           , [
               Db.VDI.get_uuid ~__context ~self:src_vdi ^ " : " ^ src_checksum
             ; Db.VDI.get_uuid ~__context ~self:dst_vdi ^ " : " ^ dst_checksum
             ]
           )
        )
  )

let set_appliance ~__context ~self ~value =
  if
    Db.VM.get_is_control_domain ~__context ~self
    || Db.VM.get_is_a_template ~__context ~self
    || Db.VM.get_is_a_snapshot ~__context ~self
  then
    raise
      (Api_errors.Server_error
         ( Api_errors.operation_not_allowed
         , [
             "Control domains, templates and snapshots cannot be assigned to \
              appliances."
           ]
         )
      ) ;
  let previous_value = Db.VM.get_appliance ~__context ~self in
  Db.VM.set_appliance ~__context ~self ~value ;
  (* Update allowed operations of the old appliance, if valid. *)
  if Db.is_valid_ref __context previous_value then
    Xapi_vm_appliance.update_allowed_operations ~__context ~self:previous_value ;
  (* Update the VM's allowed operations - this will update the new appliance's operations, if valid. *)
  update_allowed_operations ~__context ~self

let set_groups ~__context ~self ~value =
  Pool_features.assert_enabled ~__context ~f:Features.VM_groups ;
  if
    Db.VM.get_is_control_domain ~__context ~self
    || Db.VM.get_is_a_template ~__context ~self
    || Db.VM.get_is_a_snapshot ~__context ~self
  then
    raise
      (Api_errors.Server_error
         ( Api_errors.operation_not_allowed
         , [
             "Control domains, templates, and snapshots cannot be added to VM \
              groups."
           ]
         )
      ) ;
  if List.length value > 1 then
    raise Api_errors.(Server_error (Api_errors.too_many_groups, [])) ;
  Db.VM.set_groups ~__context ~self ~value

let import_convert ~__context ~_type ~username ~password ~sr ~remote_config =
  let open Vpx in
  let print_jobInstance (j : Vpx.jobInstance) =
    debug "import_convert %Ld%% %s -> %s!\n" j.percentComplete
      (string_of_jobState j.state)
      j.stateDesc
  in
  let rec loop call vpx_ip =
    let response = vpxrpc vpx_ip call in
    let jobInstance = Vpx.jobInstance_of_rpc response.Rpc.contents in
    print_jobInstance jobInstance ;
    match jobInstance.state with
    | Created | Queued | Running ->
        Thread.delay 1. ; loop call vpx_ip
    | Completed | Aborted | UserAborted ->
        ()
  in
  debug "import_convert %s"
    (String.concat "; " (List.map (fun (k, v) -> k ^ "," ^ v) remote_config)) ;
  let vpx_ip =
    Xapi_plugins.call_plugin
      (Context.get_session_id __context)
      "conversion" "main" []
  in
  debug "import_convert %s" vpx_ip ;
  let xen_servicecred = {username; password} in
  let r_cred = rpc_of_serviceCred xen_servicecred in
  let sr_uuid = Db.SR.get_uuid ~__context ~self:sr in
  debug "import_convert sr-uuid:%s" sr_uuid ;
  let importInfo = {Vpx.sRuuid= sr_uuid} in
  let vmware_serverinfo =
    {
      serverType= Vpx_types.of_string _type
    ; hostname= List.assoc "hostname" remote_config
    ; cred=
        {
          username= List.assoc "username" remote_config
        ; password= List.assoc "password" remote_config
        }
    }
  in
  let jobInfo =
    {
      source= vmware_serverinfo
    ; sourceVmUUID= ""
    ; sourceVmName= List.assoc "vm-name" remote_config
    ; importInfo
    }
  in
  let r_jobInfo = rpc_of_jobInfo jobInfo in
  let call = Rpc.call "job.create" [r_cred; r_jobInfo] in
  let response = vpxrpc vpx_ip call in
  let jobInstance = jobInstance_of_rpc response.Rpc.contents in
  let r_jobId = Rpc.rpc_of_string jobInstance.id in
  let call = Rpc.call "job.get" [r_cred; r_jobId] in
  loop call vpx_ip

exception Retry of string (* Redirect *)

let max_redirects = 5

let rec import_inner n ~__context ~url ~sr ~full_restore ~force =
  if n > max_redirects then
    let redirect_limit = "Maximum redirect limit reached" in
    raise Api_errors.(Server_error (import_error_generic, [redirect_limit]))
  else
    let uri = Uri.of_string url in
    try
      let verify_cert = Stunnel_client.world () in
      Open_uri.with_open_uri ~verify_cert uri (fun fd ->
          let module Request =
            Cohttp.Request.Make (Cohttp_posix_io.Unbuffered_IO) in
          let module Response =
            Cohttp.Response.Make (Cohttp_posix_io.Unbuffered_IO) in
          let request = Cohttp.Request.make ~meth:`GET uri in
          let ic =
            {
              Cohttp_posix_io.Unbuffered_IO.header_buffer= None
            ; header_buffer_idx= 0
            ; fd
            }
          in
          Request.write (fun _ -> ()) request fd ;
          match Response.read ic with
          | `Eof ->
              raise Api_errors.(Server_error (import_error_premature_eof, []))
          | `Invalid x ->
              raise Api_errors.(Server_error (import_error_generic, [x]))
          | `Ok r -> (
            match r.Cohttp.Response.status with
            | `OK ->
                let rpc = Helpers.make_rpc ~__context in
                let session_id = Context.get_session_id __context in
                Import.stream_import __context rpc session_id fd None
                  (fun () -> ())
                  Import.{import_type= Full_import sr; full_restore; force}
            | e when Cohttp.Code.is_redirection (Cohttp.Code.code_of_status e)
              -> (
              match
                Cohttp.Header.get (Cohttp.Response.headers r) "Location"
              with
              | Some l ->
                  raise (Retry l)
              | None ->
                  let cant_redirect = "Redirect with no new location" in
                  raise
                    Api_errors.(
                      Server_error (import_error_generic, [cant_redirect])
                    )
            )
            | e ->
                let msg_cohttp = Cohttp.Code.string_of_status e in
                raise
                  Api_errors.(Server_error (import_error_generic, [msg_cohttp]))
          )
      )
    with
    | Retry redirect ->
        import_inner (n + 1) ~__context ~url:redirect ~sr ~full_restore ~force
    | e ->
        raise e

let import ~__context ~url ~sr ~full_restore ~force =
  import_inner 0 ~__context ~url ~sr ~full_restore ~force

let query_services ~__context ~self:_ =
  raise Api_errors.(Server_error (not_implemented, ["query_services"]))

let set_has_vendor_device ~__context ~self ~value =
  Xapi_vm_lifecycle.assert_initial_power_state_is ~__context ~self
    ~expected:`Halted ;
  Db.VM.set_has_vendor_device ~__context ~self ~value ;
  update_vm_virtual_hardware_platform_version ~__context ~vm:self

let set_domain_type ~__context ~self ~value =
  if value = `unspecified then
    invalid_value "domain_type" (Record_util.domain_type_to_string value) ;
  Db.VM.set_domain_type ~__context ~self ~value ;
  Db.VM.set_HVM_boot_policy ~__context ~self
    ~value:(derive_hvm_boot_policy ~domain_type:value)

let set_blocked_operations ~__context ~self ~value =
  debug "%s" __FUNCTION__ ;
  Db.VM.set_blocked_operations ~__context ~self ~value

let add_to_blocked_operations ~__context ~self ~key ~value =
  debug "%s" __FUNCTION__ ;
  Db.VM.add_to_blocked_operations ~__context ~self ~key ~value

let remove_from_blocked_operations ~__context ~self ~key =
  debug "%s" __FUNCTION__ ;
  Db.VM.remove_from_blocked_operations ~__context ~self ~key

let set_HVM_boot_policy ~__context ~self ~value =
  Db.VM.set_domain_type ~__context ~self
    ~value:(derive_domain_type ~hVM_boot_policy:value) ;
  Db.VM.set_HVM_boot_policy ~__context ~self ~value

let nvram = Mutex.create ()

let set_NVRAM_EFI_variables ~__context ~self ~value ~update =
  with_lock nvram (fun () ->
      (* do not use remove_from_NVRAM: we do not want to
       * temporarily end up with an empty NVRAM in HA *)
      let key = "EFI-variables" in
      let nvram = Db.VM.get_NVRAM ~__context ~self in
      let value = (key, value) :: List.remove_assoc key nvram in
      Db.VM.set_NVRAM ~__context ~self ~value
  ) ;
  (* Update secureboot_certificates_state after NVRAM is written *)
  match update with
  | `yes ->
      Db.VM.set_secureboot_certificates_state ~__context ~self ~value:`ok
  | `no ->
      () (* keep current state unchanged *)
  | `unspecified ->
      let new_state =
        ( Xapi_vm_helpers.check_secureboot_certificates_state ~__context ~self
          :> API.vm_secureboot_certificates_state
          )
      in
      Db.VM.set_secureboot_certificates_state ~__context ~self ~value:new_state

let restart_device_models ~__context ~self =
  let power_state = Db.VM.get_power_state ~__context ~self in
  if power_state <> `Running then
    raise
      Api_errors.(
        Server_error
          ( vm_bad_power_state
          , [
              Ref.string_of self
            ; Record_util.vm_power_state_to_string `Running
            ; Record_util.vm_power_state_to_string power_state
            ]
          )
      ) ;
  let host = Db.VM.get_resident_on ~__context ~self in
  (* As it is implemented as a localhost migration, just reuse message
   * forwarding of "pool_migrate" to handle "allowed operation" and "message
   * routing" *)
  Helpers.call_api_functions ~__context (fun rpc session_id ->
      Client.VM.pool_migrate ~rpc ~session_id ~vm:self ~host
        ~options:[("live", "true")]
  )

let set_uefi_mode ~__context ~self ~mode =
  let id = Db.VM.get_uuid ~__context ~self in
  let args = [id; Helpers.uefi_mode_to_string mode] in
  Helpers.call_script !Xapi_globs.varstore_sb_state args

let get_secureboot_readiness ~__context ~self =
  let vmr = Db.VM.get_record ~__context ~self in
  match Xapi_xenops.firmware_of_vm vmr with
  | Bios ->
      (* VM is not UEFI *)
      `not_supported
  | Uefi _ -> (
      let platformdata = Db.VM.get_platform ~__context ~self in
      match
        Vm_platform.is_true ~key:"secureboot" ~platformdata ~default:false
      with
      | false ->
          `disabled (* Secure boot is disabled *)
      | true -> (
        (* Secureboot is enabled *)
        match
          List.assoc_opt "EFI-variables" (Db.VM.get_NVRAM ~__context ~self)
        with
        | None ->
            `first_boot
        | Some _ -> (
            let varstore_ls =
              Helpers.call_script !Xapi_globs.varstore_ls
                [Db.VM.get_uuid ~__context ~self]
            in
            let ls_lines = String.split_on_char '\n' varstore_ls in
            let ls_keys =
              List.filter_map
                (fun elem ->
                  (* Lines follow this pattern: <GUID> <KEY>*)
                  let splitted = String.split_on_char ' ' elem in
                  List.nth_opt splitted 1
                )
                ls_lines
            in
            let pk_present = List.mem "PK" ls_keys in
            let kek_present = List.mem "KEK" ls_keys in
            let db_present = List.mem "db" ls_keys in
            let dbx_present = List.mem "dbx" ls_keys in
            match (pk_present, kek_present, db_present, dbx_present) with
            | true, true, true, true ->
                `ready
            | true, true, true, false ->
                `ready_no_dbx
            | false, _, _, _ ->
                `setup_mode
            | _, _, _, _ ->
                `certs_incomplete
          )
      )
    )

let update_secureboot_certificates_on_boot ~__context ~self ~mark =
  let current = Db.VM.get_secureboot_certificates_state ~__context ~self in
  match (mark, current) with
  | true, `update_available ->
      Db.VM.set_secureboot_certificates_state ~__context ~self
        ~value:`update_on_boot
  | false, `update_on_boot ->
      Db.VM.set_secureboot_certificates_state ~__context ~self
        ~value:`update_available
  | true, `update_on_boot ->
      () (* already marked for update on boot — idempotent *)
  | false, `update_available ->
      () (* already cleared — idempotent *)
  | _, _ ->
      raise
        (Api_errors.Server_error
           ( Api_errors.operation_not_allowed
           , [
               Printf.sprintf
                 "Cannot %s update_on_boot: VM.secureboot_certificates_state \
                  is not in a valid state"
                 ( if mark then
                     "set"
                   else
                     "clear"
                 )
             ]
           )
        )

let sysprep ~__context ~self ~unattend ~timeout =
  let uuid = Db.VM.get_uuid ~__context ~self in
  debug "%s %S (timeout %f)" __FUNCTION__ uuid timeout ;
  if timeout < 0.0 then
    raise
      Api_errors.(
        Server_error (invalid_value, ["timeout"; string_of_float timeout])
      ) ;
  match Vm_sysprep.sysprep ~__context ~vm:self ~unattend ~timeout with
  | () ->
      debug "%s %S success" __FUNCTION__ uuid ;
      ()
  | exception Vm_sysprep.Sysprep API_not_enabled ->
      raise Api_errors.(Server_error (sysprep, [uuid; "API call is disabled"]))
  | exception Vm_sysprep.Sysprep VM_CDR_not_found ->
      raise Api_errors.(Server_error (sysprep, [uuid; "CD-ROM drive not found"]))
  | exception Vm_sysprep.Sysprep VM_misses_feature ->
      raise
        Api_errors.(
          Server_error (sysprep, [uuid; "VM driver does not support sysprep"])
        )
  | exception Vm_sysprep.Sysprep VM_not_running ->
      raise Api_errors.(Server_error (sysprep, [uuid; "VM is not running"]))
  | exception Vm_sysprep.Sysprep VM_CDR_eject ->
      raise Api_errors.(Server_error (sysprep, [uuid; "VM failed to eject CD"]))
  | exception Vm_sysprep.Sysprep VM_CDR_insert ->
      raise Api_errors.(Server_error (sysprep, [uuid; "VM failed to insert CD"]))
  | exception Vm_sysprep.Sysprep VM_sysprep_timeout ->
      raise
        Api_errors.(
          Server_error
            (sysprep, [uuid; "No response from sysprep within allocated time"])
        )
  | exception Vm_sysprep.Sysprep XML_too_large ->
      raise
        Api_errors.(
          Server_error (sysprep, [uuid; "unattend.xml file too large"])
        )
  | exception Vm_sysprep.Sysprep (Other msg) ->
      raise Api_errors.(Server_error (sysprep, [uuid; msg]))
  | exception e ->
      raise e

let add_to_other_config ~__context ~self ~key ~value =
  Db.VM.add_to_other_config ~__context ~self ~key ~value

let remove_from_other_config ~__context ~self ~key =
  Db.VM.remove_from_other_config ~__context ~self ~key

let set_other_config ~__context ~self ~value =
  let match_protected = Helpers.match_protected_key "VM" in
  Helpers.set_map_with_rbac ~__context ~self ~value
    ~get_fn:Db.VM.get_other_config ~set_fn:Db.VM.set_other_config
    ~match_protected ~object_name:"vm" ~field_name:"other_config"

let add_to_platform ~__context ~self ~key ~value =
  Db.VM.add_to_platform ~__context ~self ~key ~value

let remove_from_platform ~__context ~self ~key =
  Db.VM.remove_from_platform ~__context ~self ~key

let set_platform ~__context ~self ~value =
  let match_protected = Helpers.match_protected_key "VM" in
  Helpers.set_map_with_rbac ~__context ~self ~value ~get_fn:Db.VM.get_platform
    ~set_fn:Db.VM.set_platform ~match_protected ~object_name:"vm"
    ~field_name:"platform"
