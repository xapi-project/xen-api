(*
 * Copyright (C) 2006-2009 Citrix Systems Inc.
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
(** Module that defines API functions for Host objects
 * @group XenAPI functions
*)

(** {2 (Fill in Title!)} *)

val set_emergency_mode_error : string -> string list -> unit
(** When starting xapi we begin in 'emergency mode' and hope to transition out of it by contacting
    the master etc. As we make progress we set the 'emergency_mode_error' which is the error returned
    by the CLI, indicating stuff like: failure to get a management IP address, the master doesn't
    recognise us etc. *)

val local_assert_healthy : __context:'a -> unit

val set_power_on_mode :
     __context:Context.t
  -> self:[`host] Ref.t
  -> power_on_mode:string
  -> power_on_config:(string * string) list
  -> unit

val bugreport_upload :
     __context:'a
  -> host:'b
  -> url:string
  -> options:(string * string) list
  -> unit

val pool_size_is_restricted : __context:Context.t -> bool

val signal_networking_change : __context:Context.t -> unit

val signal_cdrom_event : __context:Context.t -> string -> unit

val notify : __context:Context.t -> ty:string -> params:string -> unit

(** {2 (Fill in title!)} *)

val assert_can_evacuate : __context:Context.t -> host:API.ref_host -> unit

val get_vms_which_prevent_evacuation :
  __context:Context.t -> self:API.ref_host -> (API.ref_VM * string list) list

(* Similar to the (API) call `host.get_vms_which_prevent_evacuation`, but with an
   additional `ignore_ha` argument. The makes the evacuation planner behave the
   same no matter whether HA is enabled or not. *)
val get_vms_which_prevent_evacuation_internal :
     __context:Context.t
  -> self:API.ref_host
  -> ignore_ha:bool
  -> (API.ref_VM * string list) list

val evacuate :
     __context:Context.t
  -> host:API.ref_host
  -> network:API.ref_network
  -> evacuate_batch_size:int64
  -> unit

val retrieve_wlb_evacuate_recommendations :
  __context:Context.t -> self:API.ref_host -> (API.ref_VM * string list) list

(** {2 (Fill in title!)} *)

val restart_agent : __context:'a -> host:'b -> unit

val shutdown_agent : __context:Context.t -> unit

val disable :
  __context:Context.t -> host:[`host] Ref.t -> auto_enable:bool -> unit

val enable : __context:Context.t -> host:[`host] Ref.t -> unit

val prepare_for_poweroff : __context:Context.t -> host:[`host] Ref.t -> unit

val shutdown : __context:Context.t -> host:[`host] Ref.t -> unit

val reboot : __context:Context.t -> host:[`host] Ref.t -> unit

val power_on : __context:Context.t -> host:[`host] Ref.t -> unit

val dmesg : __context:Context.t -> host:'b -> string

val dmesg_clear : __context:'a -> host:'b -> 'c

val get_log : __context:'a -> host:'b -> 'c

val send_debug_keys : __context:Context.t -> host:'b -> keys:string -> unit

val list_methods : __context:'a -> 'b

val is_slave : __context:'a -> host:'b -> bool

val ask_host_if_it_is_a_slave : __context:Context.t -> host:API.ref_host -> bool
(** Contact the host and return whether it is a slave or not.
    If the host is dead then one of the xmlrpcclient exceptions will be thrown *)

val is_host_alive : __context:Context.t -> host:API.ref_host -> bool
(** Returns true if a host is alive, false otherwise. Note that if a host has already been marked
    as dead by the GC thread then this is treated as definitive. Otherwise attempt to contact the host
    to make sure. *)

val create :
     __context:Context.t
  -> uuid:string
  -> name_label:string
  -> name_description:string
  -> hostname:string
  -> address:string
  -> external_auth_type:string
  -> external_auth_service_name:string
  -> external_auth_configuration:(string * string) list
  -> license_params:(string * string) list
  -> edition:string
  -> license_server:(string * string) list
  -> local_cache_sr:[`SR] Ref.t
  -> chipset_info:(string * string) list
  -> ssl_legacy:bool
  -> last_software_update:API.datetime
  -> last_update_hash:string
  -> ssh_enabled:bool
  -> ssh_enabled_timeout:int64
  -> ssh_expiry:API.datetime
  -> console_idle_timeout:int64
  -> ssh_auto_mode:bool
  -> secure_boot:bool
  -> software_version:(string * string) list
  -> https_only:bool
  -> max_cstate:string
  -> ntp_mode:API.host_ntp_mode
  -> ntp_custom_servers:string list
  -> timezone:string
  -> numa_affinity_policy:API.host_numa_affinity_policy
  -> latest_synced_updates_applied:API.latest_synced_updates_applied_state
  -> pending_guidances_full:API.update_guidances_set
  -> pending_guidances_recommended:API.update_guidances_set
  -> gpu_partitioning_status:API.host_gpu_partitioning_status
  -> gpu_partitioning_reason:string
  -> [`host] Ref.t

val destroy : __context:Context.t -> self:API.ref_host -> unit

val declare_dead : __context:Context.t -> host:API.ref_host -> unit

val ha_disable_failover_decisions : __context:'a -> host:'b -> unit

val ha_disarm_fencing : __context:'a -> host:'b -> unit

val ha_stop_daemon : __context:'a -> host:'b -> unit

val ha_release_resources : __context:Context.t -> host:'a -> unit

val ha_wait_for_shutdown_via_statefile : __context:'a -> host:'b -> unit

val ha_xapi_healthcheck : __context:'a -> bool

val preconfigure_ha :
     __context:Context.t
  -> host:[`host] Ref.t
  -> statefiles:API.ref_VDI list
  -> metadata_vdi:[`VDI] Ref.t
  -> generation:string
  -> unit

val ha_join_liveset : __context:'a -> host:'b Ref.t -> unit

val propose_new_master : __context:'a -> address:string -> manual:'b -> unit

val commit_new_master : __context:Context.t -> address:string -> unit

val abort_new_master : __context:'a -> address:string -> unit

val update_master : __context:'a -> host:'b -> master_address:'c -> 'd

val emergency_ha_disable : __context:'a -> soft:bool -> unit

val request_backup :
     __context:Context.t
  -> host:API.ref_host
  -> generation:int64
  -> force:bool
  -> unit

val request_config_file_sync : __context:'a -> host:'b -> hash:string -> unit

val syslog_reconfigure : __context:Context.t -> host:'a -> unit

(** {2 Management Interface} *)

val get_management_interface :
  __context:Context.t -> host:API.ref_host -> API.ref_PIF

val change_management_interface :
  __context:Context.t -> string -> [`IPv4 | `IPv6] -> unit

val local_management_reconfigure :
  __context:Context.t -> interface:string -> unit

val management_reconfigure : __context:Context.t -> pif:[`PIF] Ref.t -> unit

val management_disable : __context:Context.t -> unit

(** {2 (Fill in title!)} *)

val get_system_status_capabilities :
  __context:Context.t -> host:API.ref_host -> string

val get_diagnostic_timing_stats :
  __context:Context.t -> host:'b -> counts:bool -> (string * string) list

val set_hostname_live :
  __context:Context.t -> host:[`host] Ref.t -> hostname:string -> unit

val is_in_emergency_mode : __context:'a -> bool

val set_ssl_legacy :
  __context:Context.t -> self:[`host] API.Ref.t -> value:bool -> unit

val compute_free_memory : __context:Context.t -> host:[`host] Ref.t -> int64

val compute_memory_overhead : __context:Context.t -> host:API.ref_host -> int64

val get_data_sources : __context:'a -> host:'b -> API.data_source_t list

val record_data_source : __context:'a -> host:'b -> data_source:string -> unit

val query_data_source : __context:'a -> host:'b -> data_source:string -> float

val forget_data_source_archives :
  __context:'a -> host:'b -> data_source:string -> unit

val tickle_heartbeat :
     __context:Context.t
  -> host:API.ref_host
  -> stuff:(string * string) list
  -> 'a list

val create_new_blob :
     __context:Context.t
  -> host:[`host] Ref.t
  -> name:string
  -> mime_type:string
  -> public:bool
  -> [`blob] Ref.t

val serialize_host_enable_disable_extauth : Mutex.t

val extauth_hook_script_name : string

val call_extauth_plugin_nomutex :
     __context:Context.t
  -> host:[`host] Ref.t
  -> fn:string
  -> args:(string * string) list
  -> string

val call_extauth_plugin :
     __context:Context.t
  -> host:[`host] Ref.t
  -> fn:string
  -> args:(string * string) list
  -> string

val call_plugin :
     __context:Context.t
  -> host:[`host] Ref.t
  -> plugin:string
  -> fn:string
  -> args:(string * string) list
  -> string

val call_extension :
  __context:Context.t -> host:[`host] Ref.t -> call:string -> Rpc.t

val has_extension :
  __context:Context.t -> host:[`host] Ref.t -> name:string -> bool

val sync_data : __context:Context.t -> host:API.ref_host -> unit

val backup_rrds : __context:Context.t -> host:'b -> delay:float -> unit

val get_servertime : __context:'a -> host:'b -> Clock.Date.t

val get_server_localtime : __context:'a -> host:'b -> Clock.Date.t

val enable_binary_storage : __context:Context.t -> host:[`host] Ref.t -> unit

val disable_binary_storage : __context:Context.t -> host:[`host] Ref.t -> unit

val get_uncooperative_resident_VMs :
  __context:Context.t -> self:[`host] Ref.t -> API.ref_VM_set

val get_uncooperative_domains :
  __context:Context.t -> self:[`host] Ref.t -> string list

val install_ca_certificate :
  __context:Context.t -> host:API.ref_host -> name:string -> cert:string -> unit

val uninstall_ca_certificate :
  __context:Context.t -> host:API.ref_host -> name:string -> force:bool -> unit

val certificate_list : __context:'a -> host:'b -> string list

val crl_install : __context:'a -> host:'b -> name:string -> crl:string -> unit

val crl_uninstall : __context:'a -> host:'b -> name:string -> unit

val crl_list : __context:'a -> host:'b -> string list

val certificate_sync : __context:'a -> host:'b -> unit

val get_server_certificate : __context:'a -> host:'b -> string

val refresh_server_certificate :
  __context:Context.t -> host:[`host] Ref.t -> unit

val install_server_certificate :
     __context:Context.t
  -> host:[`host] Ref.t
  -> certificate:string
  -> private_key:string
  -> certificate_chain:string
  -> unit
(** Installs a server certificate to a host.
    Some sanity checks are run before the installation to prevent some cases
    of broken pools. e.g. the certificate's public key must match the private
    key.
    After the installation is successful all stunnel instances are restarted,
    expect to the connection used to make this call to be dropped if it's
    remote. This is done to refresh the server certificate used in the
    connections. *)

val emergency_reset_server_certificate : __context:Context.t -> unit

val reset_server_certificate : __context:Context.t -> host:API.ref_host -> unit

val detect_nonhomogeneous_external_auth_in_host :
  __context:Context.t -> host:API.ref_host -> unit

val enable_external_auth :
     __context:Context.t
  -> host:API.ref_host
  -> config:(string * string) list
  -> service_name:string
  -> auth_type:string
  -> unit

val disable_external_auth_common :
     ?during_pool_eject:bool
  -> __context:Context.t
  -> host:API.ref_host
  -> config:(string * string) list
  -> force:bool
  -> unit
  -> unit

val disable_external_auth :
     __context:Context.t
  -> host:API.ref_host
  -> config:(string * string) list
  -> force:bool
  -> unit

val external_auth_set_ldaps :
  __context:Context.t -> host:API.ref_host -> ldaps:bool -> force:bool -> unit

(** {2 Static VDIs} *)

val attach_static_vdis :
     __context:Context.t
  -> host:API.ref_host
  -> vdi_reason_map:([`VDI] Ref.t * string) list
  -> unit
(** Make the given VDIs static on the host, such that they will automatically be attached
 * when xapi is restarted on this host. Supply a [reason] string for each VDI to be
 * included. *)

val detach_static_vdis :
  __context:Context.t -> host:API.ref_host -> vdis:API.ref_VDI list -> unit
(** Remove the given VDIs from the list of static VDIs on the host. *)

(** {2 Local Database} *)

val set_localdb_key :
  __context:Context.t -> host:API.ref_host -> key:string -> value:string -> unit
(** Set a key in the Local DB of the host. *)

(** {2 Secrets} *)

val update_pool_secret :
  __context:'a -> host:'b -> pool_secret:SecretString.t -> unit

(** {2 Supplemental Packs} *)

val refresh_pack_info : __context:Context.t -> host:API.ref_host -> unit
(** Refresh the list of Supplemental Packs in the host.software_version field. *)

(** {2 Licensing} *)

val set_license_params :
     __context:Context.t
  -> self:[`host] Ref.t
  -> value:(string * string) list
  -> unit
(** Called by post-floodgate slaves to update the database AND recompute the pool_sku on the master *)

val copy_license_to_db :
     __context:Context.t
  -> host:[`host] Ref.t
  -> features:Features.feature list
  -> additional:(string * string) list
  -> unit

val license_add :
  __context:Context.t -> host:API.ref_host -> contents:string -> unit

val license_remove : __context:Context.t -> host:API.ref_host -> unit

val apply_edition :
     __context:Context.t
  -> host:API.ref_host
  -> edition:string
  -> force:bool
  -> unit
(** Attempt to activate the given edition.
 *  In needed, the function automatically checks v6 licenses in and out
 *  from the license server (via the v6 daemon). If the requested edition is not
 *  available, the call will fail with an exception, leaving the edition as it is.
 *  Also call this function to change to a different license server, after the
 *  connection details in host.license_server have been amended. *)

val apply_edition_internal :
     __context:Context.t
  -> host:API.ref_host
  -> edition:string
  -> additional:(string * string) list
  -> unit

(** {2 CPU Feature Masking} *)

val enable_local_storage_caching :
  __context:Context.t -> host:API.ref_host -> sr:API.ref_SR -> unit
(** Control the local caching behaviour of the host *)

val disable_local_storage_caching :
  __context:Context.t -> host:API.ref_host -> unit

val reset_networking : __context:Context.t -> host:API.ref_host -> unit
(** Purge all network-related metadata associated with the given host. *)

val get_sm_diagnostics : __context:Context.t -> host:API.ref_host -> string
(** Query diagnostics from the SM layer *)

val get_thread_diagnostics : __context:Context.t -> host:API.ref_host -> string
(** Query diagnostics about running threads *)

val sm_dp_destroy :
     __context:Context.t
  -> host:API.ref_host
  -> dp:string
  -> allow_leak:bool
  -> unit
(** Attempt to cleanup and destroy an SM datapath *)

val sync_vlans : __context:Context.t -> host:API.ref_host -> unit
(** Synchronise slave VLANs with master *)

val sync_tunnels : __context:Context.t -> host:API.ref_host -> unit
(** Synchronise slave tunnels with master *)

val sync_pif_currently_attached :
  __context:Context.t -> host:API.ref_host -> bridges:string list -> unit
(** Synchronise PIF.currently_attached fields on given host.
 *  The parameter [bridges] contains a list of bridge names reflecting all bridges that are up. *)

val migrate_receive :
     __context:Context.t
  -> host:API.ref_host
  -> network:API.ref_network
  -> options:API.string_to_string_map
  -> API.string_to_string_map

val enable_display :
  __context:Context.t -> host:API.ref_host -> API.host_display

val disable_display :
  __context:Context.t -> host:API.ref_host -> API.host_display

val sync_display : __context:Context.t -> host:API.ref_host -> unit

val set_gpu_lock_engaged_at_start : unit -> unit
(** At xapi's start: VF enables take the host GPU lock if xenopsd's engaged
    file exists, as xenopsd's PCI unbinds then do. *)

(** What a host where GPU partitioning is not wanted undoes, in this order *)
type gpu_lock_release_step =
  | Turn_key_off  (** first: GPU tools run under the lock only while it is on *)
  | Disengage  (** xapi and then xenopsd stop taking the lock *)
  | Warn_key_on
      (** a key on while xapi finds neither daemon engaged, which only a
          change by hand causes: logged; the key stays on *)

val gpu_lock_release_steps :
  key:Gpu_lock.key option -> engaged:bool -> gpu_lock_release_step list
(** For a host that holds no MIG state, from the key ([None]: no lock object,
    and none is made) and whether xapi or xenopsd takes the lock *)

val write_gpu_partitioning_at_start :
  __context:Context.t -> after_boot:bool -> unit
(** Xapi's start step, before the host can be enabled: after a boot
    ([after_boot]) the partition modes read before it no longer hold, so every
    GPU is marked. It takes no lock and never waits, and when it ends, raise or
    not, evaluations begin: until then they do nothing *)

val sync_gpu_partitioning : __context:Context.t -> unit
(** Computes this host's GPU partitioning status and reason and writes both;
    on a host where partitioning is not wanted it first releases the GPU lock,
    which can wait tens of seconds for the lock's holders and for xenopsd *)

val apply_gpu_partitioning : __context:Context.t -> host:API.ref_host -> unit
(** The coordinator's call to each host after the pool's setting is stored *)

val apply_partition_mode_intent :
     __context:Context.t
  -> host:API.ref_host
  -> pgpu:API.ref_PGPU
  -> value:API.partition_mode_intent
  -> fence:string
  -> unit
(** Stores a request on one of the host's GPUs and carries it out, if [fence]
    still names the newest call; otherwise raises GPU_PARTITION_REQUEST_REFUSED
    with the reason [superseded]. The request is stored: [enabled] turns the
    GPU's MIG mode on, and [disabled] takes the GPU back to undivided, keeping
    its partition rows. If the GPU cannot be changed now (a VM uses it, its VFs
    are down, or the host cannot change it), the change is made at a later
    call that names the GPU, or at the next scan *)

val emergency_disable_gpu_partitioning : __context:Context.t -> unit
(** Writes the host's own setting that forces GPU partitioning off, then
    applies it, except in emergency mode or before xapi's start step has
    run *)

val emergency_reenable_gpu_partitioning : __context:Context.t -> unit
(** Writes the host's own setting that ends the force-off, then applies it,
    except in emergency mode or before xapi's start step has run. Every card is
    owed its stored request again, as at xapi's start, so a card drained while
    partitioning was forced off is built again *)

val apply_guest_agent_config : __context:Context.t -> host:API.ref_host -> unit

(* See Xapi_pgpu.mxgpu_vf_setup *)
val mxgpu_vf_setup : __context:Context.t -> host:API.ref_host -> unit

val with_busy_vf_setup_answer :
  __context:Context.t -> pf:API.ref_PCI -> (unit -> 'a) -> 'a
(** [f ()], with the host GPU lock's busy refusal of a card's VF set-up
    answered as OTHER_OPERATION_IN_PROGRESS on the card's GPU *)

(* See Xapi_host.nvidia_vf_setup *)
val nvidia_vf_setup :
     __context:Context.t
  -> host:API.ref_host
  -> pf:API.ref_PCI
  -> enable:bool
  -> unit

val allocate_resources_for_vm :
  __context:Context.t -> self:API.ref_host -> vm:API.ref_VM -> live:bool -> unit

val write_uefi_certificates_to_disk :
  __context:Context.t -> host:API.ref_host -> unit

val set_uefi_certificates :
  __context:Context.t -> host:API.ref_host -> value:string -> unit

val set_iscsi_iqn :
  __context:Context.t -> host:API.ref_host -> value:string -> unit

val set_multipathing :
  __context:Context.t -> host:API.ref_host -> value:bool -> unit

val notify_accept_new_pool_secret :
     __context:Context.t
  -> host:API.ref_host
  -> old_ps:SecretString.t
  -> new_ps:SecretString.t
  -> unit

val notify_send_new_pool_secret :
     __context:Context.t
  -> host:API.ref_host
  -> old_ps:SecretString.t
  -> new_ps:SecretString.t
  -> unit

val cleanup_pool_secret :
     __context:Context.t
  -> host:API.ref_host
  -> old_ps:SecretString.t
  -> new_ps:SecretString.t
  -> unit

val set_sched_gran :
  __context:Context.t -> self:API.ref_host -> value:API.host_sched_gran -> unit

val get_sched_gran :
  __context:Context.t -> self:API.ref_host -> API.host_sched_gran

val set_numa_affinity_policy :
     __context:Context.t
  -> self:API.ref_host
  -> value:API.host_numa_affinity_policy
  -> unit

val emergency_disable_tls_verification : __context:Context.t -> unit

val alert_if_kernel_broken : __context:Context.t -> unit

val alert_if_tls_verification_was_emergency_disabled :
  __context:Context.t -> unit

val emergency_reenable_tls_verification : __context:Context.t -> unit

val cert_distrib_atom :
  __context:Context.t -> host:API.ref_host -> command:string -> string

val get_host_updates_handler : Http.Request.t -> Unix.file_descr -> 'a -> unit

val apply_updates :
  __context:Context.t -> self:API.ref_host -> hash:string -> string list list

val rescan_drivers : __context:Context.t -> self:API.ref_host -> unit

val copy_primary_host_certs : __context:Context.t -> host:API.ref_host -> unit

val set_https_only :
  __context:Context.t -> self:API.ref_host -> value:bool -> unit

val emergency_clear_mandatory_guidance : __context:Context.t -> unit

val enable_ssh : __context:Context.t -> self:API.ref_host -> unit

val disable_ssh : __context:Context.t -> self:API.ref_host -> unit

val set_ssh_enabled_timeout :
  __context:Context.t -> self:API.ref_host -> value:int64 -> unit

val set_console_idle_timeout :
  __context:Context.t -> self:API.ref_host -> value:int64 -> unit

val schedule_disable_ssh_job :
     __context:Context.t
  -> self:API.ref_host
  -> timeout:int64
  -> auto_mode:bool
  -> unit

val get_tracked_user_agents :
  __context:Context.t -> self:API.ref_host -> (string * string) list

val get_nbd_interfaces : __context:Context.t -> self:API.ref_host -> string list

val update_firewalld_service_status : __context:Context.t -> unit
(* Update the status of all the firewalld services to match the state of the
   corresponding services.
   This function is used in 2 scenarios:
   1. When xapi starts, to ensure that all the firewalld services are in the
      correct state.
   2. When the firewalld restarts, all firewalld services are reset to the
      default status. This function should be called to update these firewalld
      services to the correct status. Xapi will expose an xe command line for
      this scenario. *)

val set_ssh_auto_mode :
  __context:Context.t -> self:API.ref_host -> value:bool -> unit

val set_max_cstate :
  __context:Context.t -> self:API.ref_host -> value:string -> unit

val sync_max_cstate : __context:Context.t -> host:API.ref_host -> unit

val set_ntp_mode :
  __context:Context.t -> self:API.ref_host -> value:API.host_ntp_mode -> unit

val set_ntp_custom_servers :
  __context:Context.t -> self:API.ref_host -> value:string list -> unit

val sync_ntp_config : __context:Context.t -> host:API.ref_host -> unit

val get_ntp_servers_status :
  __context:Context.t -> self:API.ref_host -> (string * string) list

val set_timezone :
  __context:Context.t -> self:API.ref_host -> value:string -> unit

val list_timezones : __context:Context.t -> self:API.ref_host -> string list

val get_ntp_synchronized : __context:Context.t -> self:API.ref_host -> bool

val set_servertime :
  __context:Context.t -> self:API.ref_host -> value:Clock.Date.t -> unit

(** How an evaluation of the host ended *)
type gpu_partitioning_outcome =
  | Done  (** the host is as wanted, or its GPUs are not read now *)
  | Held of API.ref_PGPU list
      (** a leave waits for these GPUs, which may still be divided; empty when
          no GPU was read *)
  | Retried of string
      (** the evaluation failed and is retried in a minute; the cause is made
          of fixed texts and GPU uuids, never of an exception's text *)

val request_gpu_partitioning_evaluation : unit -> unit
(** Asks for one more evaluation of the host's GPU partitioning and returns
    at once, without waiting for it, and never raises: if the request cannot
    be made, the failure is logged and the next retry serves it. The
    evaluation runs in its own thread, so a caller may hold any lock except
    one the evaluation needs and waits for. *)

val apply_gpu_partitioning_within :
  __context:Context.t -> timeout:Mtime.Span.t option -> gpu_partitioning_outcome
(** Asks for an evaluation, and returns how the latest one that covers the
    request ended, waiting with no limit if [timeout] is [None]. If none has
    ended within [timeout], it fails with OTHER_OPERATION_IN_PROGRESS, and that
    evaluation still applies the setting. [Held] and [Retried] are not raised:
    each caller words its own answer *)

val apply_gpu_partitioning_by :
  __context:Context.t -> timeout:Mtime.Span.t -> pgpu:API.ref_PGPU -> unit
(** {!apply_gpu_partitioning_within} with a limit, answering as PGPU.scan does:
    succeeds when the evaluation ended well and every card run succeeded. It
    raises, in this order: the host step's answer (OPERATION_NOT_ALLOWED with a
    fixed reason on [Held]; OTHER_OPERATION_IN_PROGRESS, as
    {!apply_gpu_partitioning} raises it, on [Retried]); then, when the
    evaluation ended well, it runs the cards for the time that is left of
    [timeout], as {!apply_gpu_partitioning_to_cards} does for [pgpu], and
    raises OTHER_OPERATION_IN_PROGRESS for a busy lock, then the first card
    failure. A GPU that no request was made on still runs when it has
    partition rows and its request is left at the default, as the setter
    resolves it, so the scan can fail for it; a pool that has not turned GPU
    partitioning on sees no change. *)

(** A proof that the lock of every evaluation of this host's GPU partitioning
    is held. Only the code that takes the lock makes one, and this module's
    reads and writes of a GPU ask for it, so calling them outside the lock does
    not compile. It proves the lock is held only while the function that was
    given it runs: do not keep it. *)
type held

val with_gpu_partitioning_hold : (held -> unit) -> [`Ran | `Busy]
(** [with_gpu_partitioning_hold f] runs [f] while holding the lock of every
    evaluation of this host's GPU partitioning, and answers [`Ran]. [f] is given
    the proof that the lock is held. If an
    evaluation keeps the lock for longer than 30 s (a provisional value), [f]
    does not run and the answer is [`Busy]. *)

val converge_by_intent :
     __context:Context.t
  -> host:API.ref_host
  -> pgpu:API.ref_PGPU
  -> value:API.partition_mode_intent
  -> owed:(Xapi_gpu_converge.owed -> 'a)
  -> adopt:(unit -> (unit, string) result)
  -> not_read:(string -> 'a)
  -> converge:(unit -> 'a)
  -> turn_off:(unit -> 'a)
  -> nothing:(unit -> 'a)
  -> 'a
(** What a GPU's stored request [value] asks of a converge: [turn_off] runs for
    a request that is [disabled] itself, and for an [inherited] one whose group
    asks [disabled]; [converge] for one that resolves to enabled; for one that
    resolves [adopted], [adopt] reads the GPU once and takes over the
    partitions it shows, and the answer is [nothing ()], or [not_read] of the
    reason when the read failed. Nothing runs for the others, and the answer is
    [nothing ()]. Before any read or step, a host behind
    the pool's newest version answers [owed Host_behind], and a request that
    takes the GPU back to undivided answers [owed Update_running] while the
    pool is being updated *)

val reapply_partition_mode_intent :
  __context:Context.t -> host:API.ref_host -> pgpu:API.ref_PGPU -> unit
(** Runs again the request that is stored on one of the host's GPUs, as a new
    request would, but stores nothing and reads no fence: it adds one to the
    GPU's count of requests, and carries the stored request out. Raises
    OTHER_OPERATION_IN_PROGRESS for the GPU if an evaluation keeps the lock for
    more than the bound of {!with_gpu_partitioning_hold}, and the error of the
    run when it fails. A GPU that the host does not bind to the nvidia driver
    runs nothing. *)

val reapply_partition_mode_intent_within :
     hold:((held -> unit) -> [`Ran | `Busy])
  -> __context:Context.t
  -> host:API.ref_host
  -> pgpu:API.ref_PGPU
  -> converge:(held:held -> pgpu:API.ref_PGPU -> unit)
  -> turn_off:(held:held -> pgpu:API.ref_PGPU -> unit)
  -> unit
(** {!reapply_partition_mode_intent} with the hold given: [hold] stands in for
    {!with_gpu_partitioning_hold}, and [converge] and [turn_off] are the runs of
    the card, as {!scan_cards} takes them *)

val scan_cards :
     __context:Context.t
  -> host:API.ref_host
  -> timeout:Mtime.Span.t
  -> converge:(held:held -> pgpu:API.ref_PGPU -> unit)
  -> turn_off:(held:held -> pgpu:API.ref_PGPU -> unit)
  -> unit
(** For each GPU of the host bound to the nvidia driver, runs [converge] when
    the request stored on it resolves to turning the mode on, and [turn_off]
    when the request stored on it is [disabled] itself (an inherited request
    that resolves to disabled is left alone), all under one hold of the lock.
    Every GPU is run; the first failure is raised after the last one ran. A
    GPU not bound to the driver is skipped, and nothing is stored. Waits for
    the lock no longer than [timeout]; if the lock stays busy, raises
    OTHER_OPERATION_IN_PROGRESS naming the host, with the reason that the
    host's own evaluation of GPU requests held the GPUs, so that the caller
    tries again. The lock is held
    for all the cards' converges, so the call can run longer than [timeout],
    which bounds only the wait for the lock. *)

val apply_gpu_partitioning_to_cards :
     __context:Context.t
  -> host:API.ref_host
  -> timeout:Mtime.Span.t
  -> pgpu:API.ref_PGPU
  -> converge:(held:held -> pgpu:API.ref_PGPU -> unit)
  -> turn_off:(held:held -> pgpu:API.ref_PGPU -> unit)
  -> unit
(** The cards' step of {!apply_gpu_partitioning_by}. When [pgpu] is null it is
    {!scan_cards}. Otherwise it is {!reapply_partition_mode_intent_within} for
    that GPU alone, under a hold that waits as long as {!scan_cards} does for
    [timeout]. *)

val read_gpu :
     held:held
  -> __context:Context.t
  -> lock:Gpu_lock.t
  -> card:API.ref_PGPU
  -> (('c, 'd) Gpu_partition_helper.observation, string) result
(** What an observation of the one GPU [card] finds, when this start's GPU
    sync has refreshed the GPU records, as {!read_gpus} requires. [Error] says
    why the GPU was not read: the sync was held back or has not run, or the GPU
    lock is not engaged. A read that ran and failed is [Ok] of an unreadable
    reply. [Error] also says when the GPU's VF count cannot be read.
    Needs [held], so it runs inside {!with_gpu_partitioning_hold}. *)

val destroy_instance_on_gpu :
     held:held
  -> __context:Context.t
  -> lock:Gpu_lock.t
  -> card:API.ref_PGPU
  -> profile_id:int
  -> start:int
  -> Gpu_partition_probe.destroy_outcome
(** Removes the GPU instance of [profile_id] that starts at [start] from the
    one GPU [card], when this start's GPU sync has refreshed the GPU records,
    as {!read_gpu} requires; otherwise [Refused (Lock_refused _)], and nothing
    ran. Needs [held], so it runs inside {!with_gpu_partitioning_hold}. *)

val run_for_new_row :
     held:held
  -> __context:Context.t
  -> host:API.ref_host
  -> pgpu:API.ref_PGPU
  -> Xapi_gpu_partition.run_end
(** The run that {!Xapi_gpu_partition.create} asks for after it inserted a
    [pending] row: counts one more request on the GPU, converges it, and settles
    the request counts as the intent's setter does. Needs [held], so it runs
    inside {!with_gpu_partitioning_hold}. *)

val set_mig_mode_on_gpu :
     held:held
  -> __context:Context.t
  -> lock:Gpu_lock.t
  -> card:API.ref_PGPU
  -> enable:bool
  -> Gpu_partition_probe.mode_outcome
(** Sets the MIG mode of the one GPU [card], on if [enable], else off, behind
    the same gate as {!destroy_instance_on_gpu}; otherwise
    [Mode_refused (Lock_refused _)], and nothing ran. Needs [held], so it runs
    inside {!with_gpu_partitioning_hold}. *)

val create_instances_on_gpu :
     held:held
  -> __context:Context.t
  -> lock:Gpu_lock.t
  -> card:API.ref_PGPU
  -> instances:(int * int) list
  -> Gpu_partition_probe.create_outcome
(** Makes the GPU instances of [instances], each a pair of profile id and
    placement start, on the one GPU [card], behind the same gate as
    {!destroy_instance_on_gpu}; otherwise [Create_refused (Lock_refused _)],
    and nothing ran. Needs [held], so it runs inside
    {!with_gpu_partitioning_hold}. *)

(* Below exposed only for ease of testing *)

val scan_answer : __context:Context.t -> gpu_partitioning_outcome -> unit
(** What {!apply_gpu_partitioning_by} makes of how the evaluation ended *)

val gpu_partitioning_m : Mutex.t
(** Held by every evaluation of this host's GPU partitioning *)

val gpu_partitioning_started : bool Atomic.t
(** Set by {!write_gpu_partitioning_at_start}; tests set it themselves *)

val send_alert :
  (msg:string * int64 -> cls:API.cls -> obj_uuid:string -> body:string -> unit)
  ref
(** Sends an alert; tests replace it *)

val every_card_requested : bool Atomic.t
(** Set by the pool's switch, by every xapi start and by the two emergency
    calls, and taken by the next evaluation that wants partitioning, which
    makes every card of the host that is bound to the nvidia driver owe its
    stored request; tests set it themselves *)

val gpu_drain_attempt_cap : int
(** How many evaluations in a row may find a GPU not drained, or may fail a
    card's owed request in a way that asks for a retry, before the GPU or card
    is held with an error log *)

val sync_gpu_partitioning_on :
     ?read:
       (   __context:Context.t
        -> host:API.ref_host
        -> read_card:(string -> Gpu_partition_probe.reply)
        -> API.ref_PGPU list
       )
  -> ?converge:(held:held -> pgpu:API.ref_PGPU -> Xapi_gpu_converge.answer)
  -> ?turn_off:(held:held -> pgpu:API.ref_PGPU -> Xapi_gpu_converge.answer)
  -> ?finish_destroys:(held:held -> [`Settled | `Retry])
  -> lock:Gpu_lock.t
  -> retry:(unit -> unit)
  -> __context:Context.t
  -> unit
  -> gpu_partitioning_outcome
(** One evaluation on the given GPU lock, which tests make their own. [read]
    reads the GPUs, by default as {!Gpu_partition_helper.read_cards_at_start}
    does, and answers the GPUs it left unread. When every GPU was read, the
    evaluation runs [converge] (or [turn_off], for a request that is disabled)
    on each card whose request is owed, as the host does with its own
    converges. Each pass that asks for a retry, or whose converge raises, is
    counted on the card. A card whose request did so [gpu_drain_attempt_cap]
    evaluations in a row is held: the evaluation no longer converges it and
    asks for no retry for it. After the converges, [finish_destroys] (by
    default {!Xapi_gpu_partition.finish_owed_destroys} on this host) destroys
    the partitions that are asked to be destroyed, and the evaluation asks for
    a retry when it answers [`Retry] *)

val converge_cards :
     __context:Context.t
  -> cards:(API.ref_PGPU * API.pCI_t) list
  -> run:(API.ref_PGPU -> unit)
  -> (API.ref_PGPU * exn * Printexc.raw_backtrace) list
(** Runs [run] on every card, whatever one of them raises (except what cannot
    be survived), and answers every failure with its card and backtrace, in the
    order the cards ran *)

val set_gpu_partitioning_forced :
     __context:Context.t
  -> timeout:Mtime.Span.t
  -> Gpu.Host_partitioning.forced
  -> unit
(** As {!emergency_disable_gpu_partitioning} and
    {!emergency_reenable_gpu_partitioning} do, with [timeout] in place of
    their limit on the wait for the evaluation that applies the setting.
    Production code calls those *)
