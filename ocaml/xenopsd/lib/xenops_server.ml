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

open Xenops_interface
open Xenops_server_plugin
open Xenops_utils
open Xenops_task

let with_lock = Xapi_stdext_threads.Threadext.Mutex.execute

module D = Debug.Make (struct let name = "xenops_server" end)

open D

let internal_error fmt =
  Printf.ksprintf
    (fun str ->
      error "%s" str ;
      raise (Xenopsd_error (Internal_error str))
    )
    fmt

let rpc_of ty x = Rpcmarshal.marshal ty.Rpc.Types.ty x

let finally = Xapi_stdext_pervasives.Pervasiveext.finally

let domain_shutdown_ack_timeout = ref 60.

let xenopsd_vbd_plug_unplug_legacy = ref true

type context = {
    transferred_fd: Unix.file_descr option
        (** some API calls take a file descriptor argument *)
}

let make_context () = {transferred_fd= None}

let instance_id = Uuidx.(to_string (make ()))

let query _ _ _ =
  {
    Query.name= "xenops"
  ; vendor= "XCP"
  ; version= "0.1"
  ; features= []
  ; instance_id
  }

let cookie_vgpu_migration = "vgpu_migration"

let cookie_mem_migration = "mem_migration"

let cookie_mem_migration_value = Xapi_version.version

let cookie_mem_compression = "compress"

let cookie_mem_compression_value = "zstd"

let backend = ref None

let migration_compressor = ref "stream"

(* Balloon a VM down to its dynamic_min before migrating it to another host.
   When false, migrate it at its current size, and balloon it down only if the
   destination cannot take it at that size. *)
let migration_balloon_down_first = ref true

(* Let the balloon driver of a VM finish before it is suspended for a
   migration: pin a localhost migration at the size of the guest, not at
   memory_actual, move the target of a driver left active at it, and pin the
   VM again above its guest when the driver is still active after the first
   wait. False (the default) to pin and wait as before. *)
let migration_settle_balloon_driver = ref false

(* Once a VM is pinned for a migration, stop waiting for its balloon driver
   when the memory of its domain has not changed for that many seconds, if
   the VM can then be pinned again above its guest, which needs
   migration_settle_balloon_driver. 0 (the default) to wait for all of
   additional-ballooning-timeout. *)
let migration_ballooning_stall_timeout = ref 0.

let feature_flags_path = ref "/etc/xenserver/features.d"

let get_backend () =
  match !backend with
  | Some x ->
      x
  | None ->
      failwith "No backend implementation set"

let dom0_uuid = ref ""

let set_dom0_uuid uuid = dom0_uuid := uuid

let ignore_exception msg f x =
  try f x
  with Xenopsd_error e ->
    debug "%s: ignoring exception: %s" msg
      (e |> Rpcmarshal.marshal Errors.error.Rpc.Types.ty |> Jsonrpc.to_string)

let filter_prefix prefix xs =
  List.filter_map
    (fun x ->
      if Astring.String.is_prefix ~affix:prefix x then
        Some
          (String.sub x (String.length prefix)
             (String.length x - String.length prefix)
          )
      else
        None
    )
    xs

(* return last/element/in/a/path *)
let basename path =
  match Astring.String.cut ~sep:"/" ~rev:true path with
  | Some (_, base) ->
      base
  | None ->
      internal_error "invalid path: %s" path

type atomic =
  | VBD_eject of Vbd.id
  | VIF_plug of Vif.id
  | VIF_unplug of Vif.id * bool
  | VIF_move of Vif.id * Network.t
  | VIF_set_carrier of Vif.id * bool
  | VIF_set_locking_mode of Vif.id * Vif.locking_mode
  | VIF_set_pvs_proxy of Vif.id * Vif.PVS_proxy.t option
  | VIF_set_ipv4_configuration of Vif.id * Vif.ipv4_configuration
  | VIF_set_ipv6_configuration of Vif.id * Vif.ipv6_configuration
  | VIF_set_active of Vif.id * bool
  | VIF_set_trunks of Vif.id * int64 list
  (* During migration the domid of a uuid is not stable. To hide this from hooks
     that depend on domids, this allows the caller to provide an additonal uuid
     that can maintain the initial domid *)
  | VM_hook_script_stable of (Vm.id * Xenops_hooks.script * string * Vm.id)
  | VM_hook_script of (Vm.id * Xenops_hooks.script * string)
  | VBD_plug of Vbd.id
  | VBD_attach of Vbd.id
  | VBD_activate of Vbd.id
  | VBD_epoch_begin of (Vbd.id * disk * bool)
  | VBD_epoch_end of (Vbd.id * disk)
  | VBD_set_qos of Vbd.id
  | VBD_unplug of Vbd.id * bool
  | VBD_deactivate of Vbd.id * bool
  | VBD_detach of Vbd.id
  | VBD_insert of Vbd.id * disk
  | VBD_set_active of Vbd.id * bool
  | VM_remove of Vm.id
  | PCI_plug of Pci.id * bool (* use Qmp.add_device *)
  | PCI_unplug of Pci.id
  | PCI_dequarantine of Xenops_interface.Pci.address
  | VUSB_plug of Vusb.id
  | VUSB_unplug of Vusb.id
  | VGPU_set_active of Vgpu.id * bool
  | VGPU_start of (Vgpu.id list * bool)
  | VM_set_xsdata of (Vm.id * (string * string) list)
  | VM_set_vcpus of (Vm.id * int)
  | VM_set_shadow_multiplier of (Vm.id * float)
  | VM_set_memory_dynamic_range of (Vm.id * int64 * int64)
  | VM_pause of Vm.id
  | VM_softreboot of Vm.id
  | VM_unpause of Vm.id
  | VM_request_rdp of (Vm.id * bool)
  | VM_run_script of (Vm.id * string)
  | VM_set_domain_action_request of (Vm.id * domain_action_request option)
  | VM_create_device_model of (Vm.id * bool)
  | VM_destroy_device_model of Vm.id
  | VM_destroy of Vm.id
  | VM_create of (Vm.id * (int64 * int64 option) option * Vm.id option * bool)
    (*no_sharept*)
  | VM_build of (Vm.id * bool)
  | VM_shutdown_domain of (Vm.id * shutdown_request * float)
  | VM_s3suspend of Vm.id
  | VM_s3resume of Vm.id
  | VM_save of (Vm.id * flag list * data * data option)
      (** takes suspend data, plus optionally vGPU state data *)
  | VM_restore of (Vm.id * data * data option)
      (** takes suspend data, plus optionally vGPU state data *)
  | VM_fast_resume of Vm.id
  | VM_delay of (Vm.id * float)  (** used to suppress fast reboot loops *)
  | VM_rename of (Vm.id * Vm.id * rename_when)
  | VM_import_metadata of (Vm.id * Metadata.t)
  | Parallel of Vm.id * string * atomic list
  | Nested_parallel of Vm.id * string * atomic list
      (** used to make nested parallel atoms explicit, as each atom requires its own worker *)
  | Serial of Vm.id * string * atomic list
  | Best_effort of atomic
[@@deriving rpcty]

let string_of_atomic x = x |> rpc_of atomic |> Jsonrpc.to_string

let rec name_of_atomic = function
  | VBD_eject _ ->
      "VBD_eject"
  | VIF_plug _ ->
      "VIF_plug"
  | VIF_unplug _ ->
      "VIF_unplug"
  | VIF_move _ ->
      "VIF_move"
  | VIF_set_carrier _ ->
      "VIF_set_carrier"
  | VIF_set_locking_mode _ ->
      "VIF_set_locking_mode"
  | VIF_set_pvs_proxy _ ->
      "VIF_set_pvs_proxy"
  | VIF_set_ipv4_configuration _ ->
      "VIF_set_ipv4_configuration"
  | VIF_set_ipv6_configuration _ ->
      "VIF_set_ipv6_configuration"
  | VIF_set_active _ ->
      "VIF_set_active"
  | VIF_set_trunks _ ->
      "VIF_set_trunks"
  | VM_hook_script_stable _ ->
      "VM_hook_script_stable"
  | VM_hook_script _ ->
      "VM_hook_script"
  | VBD_plug _ ->
      "VBD_plug"
  | VBD_attach _ ->
      "VBD_attach"
  | VBD_activate _ ->
      "VBD_activate"
  | VBD_epoch_begin _ ->
      "VBD_epoch_begin"
  | VBD_epoch_end _ ->
      "VBD_epoch_end"
  | VBD_set_qos _ ->
      "VBD_set_qos"
  | VBD_unplug _ ->
      "VBD_unplug"
  | VBD_deactivate _ ->
      "VBD_deactivate"
  | VBD_detach _ ->
      "VBD_detach"
  | VBD_insert _ ->
      "VBD_insert"
  | VBD_set_active _ ->
      "VBD_set_active"
  | VM_remove _ ->
      "VM_remove"
  | PCI_plug _ ->
      "PCI_plug"
  | PCI_unplug _ ->
      "PCI_unplug"
  | PCI_dequarantine _ ->
      "PCI_dequarantine"
  | VUSB_plug _ ->
      "VUSB_plug"
  | VUSB_unplug _ ->
      "VUSB_unplug"
  | VGPU_set_active _ ->
      "VGPU_set_active"
  | VGPU_start _ ->
      "VGPU_start"
  | VM_set_xsdata _ ->
      "VM_set_xsdata"
  | VM_set_vcpus _ ->
      "VM_set_vcpus"
  | VM_set_shadow_multiplier _ ->
      "VM_set_shadow_multiplier"
  | VM_set_memory_dynamic_range _ ->
      "VM_set_memory_dynamic_range"
  | VM_pause _ ->
      "VM_pause"
  | VM_softreboot _ ->
      "VM_softreboot"
  | VM_unpause _ ->
      "VM_unpause"
  | VM_request_rdp _ ->
      "VM_request_rdp"
  | VM_run_script _ ->
      "VM_run_script"
  | VM_set_domain_action_request _ ->
      "VM_set_domain_action_request"
  | VM_create_device_model _ ->
      "VM_create_device_model"
  | VM_destroy_device_model _ ->
      "VM_destroy_device_model"
  | VM_destroy _ ->
      "VM_destroy"
  | VM_create _ ->
      "VM_create"
  | VM_build _ ->
      "VM_build"
  | VM_shutdown_domain _ ->
      "VM_shutdown_domain"
  | VM_s3suspend _ ->
      "VM_s3suspend"
  | VM_s3resume _ ->
      "VM_s3resume"
  | VM_save _ ->
      "VM_save"
  | VM_restore _ ->
      "VM_restore"
  | VM_fast_resume _ ->
      "VM_fast_resume"
  | VM_delay _ ->
      "VM_delay"
  | VM_rename _ ->
      "VM_rename"
  | VM_import_metadata _ ->
      "VM_import_metadata"
  | Parallel (_, _, atomics) ->
      Printf.sprintf "Parallel (%s)"
        (String.concat " | " (List.map name_of_atomic atomics))
  | Nested_parallel (_, _, atomics) ->
      Printf.sprintf "Nested_parallel (%s)"
        (String.concat " | " (List.map name_of_atomic atomics))
  | Serial (_, _, atomics) ->
      Printf.sprintf "Serial (%s)"
        (String.concat " & " (List.map name_of_atomic atomics))
  | Best_effort atomic ->
      Printf.sprintf "Best_effort (%s)" (name_of_atomic atomic)

let max_parallel_atoms = 10

let rec atomic_expires_after = function
  | Serial (_, _, ops) ->
      List.map atomic_expires_after ops |> List.fold_left ( +. ) 0.
  | Parallel (_, _, ops) | Nested_parallel (_, _, ops) ->
      let expires_of = List.map atomic_expires_after in
      let max_of = List.fold_left Float.max 0. in
      Xenops_utils.chunks max_parallel_atoms ops
      |> List.map (fun ops -> ops |> expires_of |> max_of)
      |> List.fold_left ( +. ) 0.
  | _ ->
      (* 20 minutes, in seconds *)
      1200.

(** Stream compression uses zstd, XenGuest relies on internal
    compression inside XenGuest *)
type compressor = Stream | XenGuest [@@deriving rpcty]

let compressor () =
  match String.lowercase_ascii !migration_compressor with
  | "xenguest" ->
      XenGuest
  | "stream" ->
      Stream
  | _ ->
      warn "%s: unknown migration compressor %S" __FUNCTION__
        !migration_compressor ;
      Stream

type vm_migrate_op = {
    vmm_id: Vm.id
  ; vmm_vdi_map: (string * string) list
  ; vmm_vif_map: (string * Network.t) list
  ; vmm_vgpu_pci_map: (string * Pci.address) list
  ; vmm_url: string
  ; vmm_tmp_src_id: Vm.id
  ; vmm_tmp_dest_id: Vm.id
  ; vmm_compress: bool
  ; vmm_compressor: compressor
  ; vmm_verify_dest: bool
  ; vmm_localhost_migration: bool
}
[@@deriving rpcty]

type vm_receive_op = {
    vmr_id: Vm.id
  ; vmr_final_id: Vm.id
  ; vmr_memory_limit: int64
  ; vmr_socket: Unix.file_descr
  ; vmr_handshake: string option  (** handshake protocol *)
  ; vmr_compressed: bool
  ; vmr_memory_total_source: int64 option [@default None]
}
[@@deriving rpcty]

type operation =
  | VM_start of (Vm.id * bool) (* VM id * 'force' *)
  | VM_poweroff of (Vm.id * float option)
  | VM_shutdown of (Vm.id * float option)
  | VM_reboot of (Vm.id * float option)
  | VM_suspend of (Vm.id * data)
  | VM_resume of (Vm.id * data)
  | VM_restore_vifs of Vm.id
  | VM_restore_devices of (Vm.id * bool)
  | VM_migrate of vm_migrate_op
  | VM_receive_memory of vm_receive_op
  | VBD_hotplug of Vbd.id
  | VBD_hotunplug of Vbd.id * bool
  | VIF_hotplug of Vbd.id
  | VIF_hotunplug of Vbd.id * bool
  | VM_check_state of Vm.id
  | PCI_check_state of Pci.id
  | VBD_check_state of Vbd.id
  | VIF_check_state of Vif.id
  | VUSB_check_state of Vusb.id
  | Atomic of atomic
[@@deriving rpcty]

let string_of_operation x = x |> rpc_of operation |> Jsonrpc.to_string

let name_of_operation = function
  | VM_start _ ->
      "VM_start"
  | VM_poweroff _ ->
      "VM_poweroff"
  | VM_shutdown _ ->
      "VM_shutdown"
  | VM_reboot _ ->
      "VM_reboot"
  | VM_suspend _ ->
      "VM_suspend"
  | VM_resume _ ->
      "VM_resume"
  | VM_restore_vifs _ ->
      "VM_restore_vifs"
  | VM_restore_devices _ ->
      "VM_restore_devices"
  | VM_migrate _ ->
      "VM_migrate"
  | VM_receive_memory _ ->
      "VM_receive_memory"
  | VBD_hotplug _ ->
      "VBD_hotplug"
  | VBD_hotunplug _ ->
      "VBD_hotunplug"
  | VIF_hotplug _ ->
      "VIF_hotplug"
  | VIF_hotunplug _ ->
      "VIF_hotunplug"
  | VM_check_state _ ->
      "VM_check_state"
  | PCI_check_state _ ->
      "PCI_check_state"
  | VBD_check_state _ ->
      "VBD_check_state"
  | VIF_check_state _ ->
      "VIF_check_state"
  | VUSB_check_state _ ->
      "VUSB_check_state"
  | Atomic atomic ->
      Printf.sprintf "Atomic (%s)" (name_of_atomic atomic)

module TASK = struct
  open Xenops_task

  let cancel _ _dbg id = Xenops_task.cancel (handle_of_id tasks id)

  let stat' id = handle_of_id tasks id |> to_interface_task

  let signal id =
    try
      let handle = handle_of_id tasks id in
      let state = get_state handle in
      debug "TASK.signal %s = %s" id
        (state |> rpc_of Task.state |> Jsonrpc.to_string) ;
      Updates.add (Dynamic.Task id) updates
    with Xenopsd_error (Does_not_exist _) ->
      debug "TASK.signal %s (object deleted)" id

  let stat _ _dbg id = stat' id

  let destroy' id =
    destroy (handle_of_id tasks id) ;
    Updates.remove (Dynamic.Task id) updates

  let destroy _ _dbg id = destroy' id

  let list _ _dbg = list tasks |> List.map Xenops_task.to_interface_task

  let destroy_on_finish () _dbg id =
    id |> handle_of_id tasks |> destroy_on_finish
end

module VM_DB = struct
  include TypedTable (struct
    include Vm

    let namespace = "VM"

    type key = id

    let key id = [id; "config"]
  end)

  let ids () : Vm.id list = list []

  let list () =
    debug "VM.list" ;
    let vms = ids () |> List.map read |> List.filter_map (fun x -> x) in
    let module B = (val get_backend () : S) in
    let states = List.map B.VM.get_state vms in
    List.combine vms states

  let m = Mutex.create ()

  let signal id =
    debug "VM_DB.signal %s" id ;
    with_lock m (fun () -> if exists id then Updates.add (Dynamic.Vm id) updates)

  let remove id =
    with_lock m (fun () ->
        Updates.remove (Dynamic.Vm id) updates ;
        remove id
    )

  let add' x =
    debug "VM.add %s" (Jsonrpc.to_string (rpc_of Vm.t x)) ;
    write x.id x ;
    let module B = (val get_backend () : S) in
    B.VM.add x ; x.id
end

module PCI_DB = struct
  include TypedTable (struct
    include Pci

    let namespace = "PCI"

    type key = id

    let key k = [fst k; "pci." ^ snd k]
  end)

  let vm_of = fst

  let string_of_id (a, b) = a ^ "." ^ b

  let ids vm : Pci.id list =
    list [vm] |> filter_prefix "pci." |> List.map (fun id -> (vm, id))

  let pcis vm = ids vm |> List.map read |> dropnone

  let list vm =
    debug "PCI.list" ;
    let xs = pcis vm in
    let module B = (val get_backend () : S) in
    let states = List.map (B.PCI.get_state vm) xs in
    List.combine xs states

  let m = Mutex.create ()

  let signal id =
    debug "PCI_DB.signal %s" (string_of_id id) ;
    with_lock m (fun () ->
        if exists id then Updates.add (Dynamic.Pci id) updates
    )

  let remove id =
    with_lock m (fun () ->
        Updates.remove (Dynamic.Pci id) updates ;
        remove id
    )

  let add' x =
    let open Pci in
    debug "PCI.add %s %s" (string_of_id x.id)
      (Jsonrpc.to_string (rpc_of Pci.t x)) ;
    (* Only if the corresponding VM actually exists *)
    let vm = vm_of x.id in
    if not (VM_DB.exists vm) then (
      debug "VM %s not managed by me" vm ;
      raise (Xenopsd_error (Does_not_exist ("VM", vm)))
    ) ;
    write x.id x ;
    x.id

  let remove' id =
    debug "PCI.remove %s" (string_of_id id) ;
    let module B = (val get_backend () : S) in
    if (B.PCI.get_state (vm_of id) (read_exn id)).Pci.plugged then
      raise (Xenopsd_error Device_is_connected)
    else
      remove id
end

module VBD_DB = struct
  include TypedTable (struct
    include Vbd

    let namespace = "VM"

    type key = id

    let key k = [fst k; "vbd." ^ snd k]
  end)

  let vm_of = fst

  let string_of_id (a, b) = a ^ "." ^ b

  let ids vm : Vbd.id list =
    list [vm] |> filter_prefix "vbd." |> List.map (fun id -> (vm, id))

  let vbds vm = ids vm |> List.map read |> dropnone

  let list vm =
    debug "VBD.list" ;
    let vbds' = vbds vm in
    let module B = (val get_backend () : S) in
    let states = List.map (B.VBD.get_state vm) vbds' in
    List.combine vbds' states

  let m = Mutex.create ()

  let signal id =
    debug "VBD_DB.signal %s" (string_of_id id) ;
    with_lock m (fun () ->
        if exists id then Updates.add (Dynamic.Vbd id) updates
    )

  let remove id =
    with_lock m (fun () ->
        Updates.remove (Dynamic.Vbd id) updates ;
        remove id
    )

  let add' x =
    debug "VBD.add %s %s" (string_of_id x.Vbd.id)
      (Jsonrpc.to_string (rpc_of Vbd.t x)) ;
    (* Only if the corresponding VM actually exists *)
    let vm = vm_of x.id in
    if not (VM_DB.exists vm || vm = !dom0_uuid) then (
      debug "VM %s not managed by me" vm ;
      raise (Xenopsd_error (Does_not_exist ("VM", vm)))
    ) ;
    write x.id x ;
    x.id

  let remove' id =
    debug "VBD.remove %s" (string_of_id id) ;
    let module B = (val get_backend () : S) in
    if (B.VBD.get_state (vm_of id) (read_exn id)).Vbd.plugged then
      raise (Xenopsd_error Device_is_connected)
    else
      remove id
end

module VIF_DB = struct
  include TypedTable (struct
    include Vif

    let namespace = "VM"

    type key = id

    let key k = [fst k; "vif." ^ snd k]
  end)

  let vm_of = fst

  let string_of_id (a, b) = a ^ "." ^ b

  let ids vm : Vif.id list =
    list [vm] |> filter_prefix "vif." |> List.map (fun id -> (vm, id))

  let vifs vm = ids vm |> List.map read |> dropnone

  let list vm =
    let vifs' = vifs vm in
    let module B = (val get_backend () : S) in
    let states = List.map (B.VIF.get_state vm) vifs' in
    List.combine vifs' states

  let m = Mutex.create ()

  let signal id =
    debug "VIF_DB.signal %s" (string_of_id id) ;
    with_lock m (fun () -> Updates.add (Dynamic.Vif id) updates)

  let remove id =
    with_lock m (fun () ->
        Updates.remove (Dynamic.Vif id) updates ;
        remove id
    )

  let add' x =
    debug "VIF.add %s" (Jsonrpc.to_string (rpc_of Vif.t x)) ;
    (* Only if the corresponding VM actually exists *)
    let vm = vm_of x.id in
    if not (VM_DB.exists vm) then (
      debug "VM %s not managed by me" vm ;
      raise (Xenopsd_error (Does_not_exist ("VM", vm)))
    ) ;
    (* Generate MAC if necessary *)
    let mac =
      match x.mac with
      | "random" ->
          Mac.random_local_mac ()
      | "" ->
          Mac.hashchain_local_mac x.position (vm_of x.id)
      | mac ->
          mac
    in
    write x.id {x with mac} ;
    x.id

  let remove' id =
    debug "VIF.remove %s" (string_of_id id) ;
    let module B = (val get_backend () : S) in
    if (B.VIF.get_state (vm_of id) (read_exn id)).Vif.plugged then
      raise (Xenopsd_error Device_is_connected)
    else
      remove id
end

module VGPU_DB = struct
  include TypedTable (struct
    include Vgpu

    let namespace = "VM"

    type key = id

    let key k = [fst k; "vgpu." ^ snd k]
  end)

  let vm_of = fst

  let string_of_id (a, b) = a ^ "." ^ b

  let id_of_string str =
    match Astring.String.cuts ~sep:"." str with
    | [a; b] ->
        (a, b)
    | _ ->
        internal_error "String cannot be interpreted as vgpu id: %s" str

  let ids vm : Vgpu.id list =
    list [vm] |> filter_prefix "vgpu." |> List.map (fun id -> (vm, id))

  let vgpus vm = ids vm |> List.map read |> dropnone

  let list vm =
    debug "VGPU.list" ;
    let xs = vgpus vm in
    let module B = (val get_backend () : S) in
    let states = List.map (B.VGPU.get_state vm) xs in
    List.combine xs states

  let m = Mutex.create ()

  let signal id =
    debug "VGPU_DB.signal %s" (string_of_id id) ;
    with_lock m (fun () ->
        if exists id then Updates.add (Dynamic.Vgpu id) updates
    )

  let remove id =
    with_lock m (fun () ->
        Updates.remove (Dynamic.Vgpu id) updates ;
        remove id
    )

  let add' x =
    debug "VGPU.add %s %s" (string_of_id x.Vgpu.id)
      (Jsonrpc.to_string (rpc_of Vgpu.t x)) ;
    (* Only if the corresponding VM actually exists *)
    let vm = vm_of x.id in
    if not (VM_DB.exists vm) then (
      debug "VM %s not managed by me" vm ;
      raise (Xenopsd_error (Does_not_exist ("VM", vm)))
    ) ;
    write x.id x ;
    x.id

  let remove' id =
    debug "VGPU.remove %s" (string_of_id id) ;
    let module B = (val get_backend () : S) in
    if (B.VGPU.get_state (vm_of id) (read_exn id)).Vgpu.plugged then
      raise (Xenopsd_error Device_is_connected)
    else
      remove id
end

module VUSB_DB = struct
  include TypedTable (struct
    include Vusb

    let namespace = "VM"

    type key = id

    let key k = [fst k; "vusb." ^ snd k]
  end)

  let vm_of = fst

  let string_of_id (a, b) = a ^ "." ^ b

  let ids vm : Vusb.id list =
    list [vm] |> filter_prefix "vusb." |> List.map (fun id -> (vm, id))

  let vusbs vm = ids vm |> List.map read |> dropnone

  let list vm =
    debug "VUSB.list" ;
    let vusbs' = vusbs vm in
    let module B = (val get_backend () : S) in
    let states = List.map (B.VUSB.get_state vm) vusbs' in
    List.combine vusbs' states

  let m = Mutex.create ()

  let signal id =
    debug "VUSB_DB.signal %s" (string_of_id id) ;
    with_lock m (fun () -> Updates.add (Dynamic.Vusb id) updates)

  let remove id =
    with_lock m (fun () ->
        Updates.remove (Dynamic.Vusb id) updates ;
        remove id
    )

  let add' x =
    debug "VUSB.add %s %s" (string_of_id x.Vusb.id)
      (Jsonrpc.to_string (rpc_of Vusb.t x)) ;
    (* Only if the corresponding VM actually exists *)
    let vm = vm_of x.id in
    if not (VM_DB.exists vm) then (
      debug "VM %s not managed by me" vm ;
      raise (Xenopsd_error (Does_not_exist ("VM", vm)))
    ) ;
    write x.id x ;
    x.id

  let remove' id =
    debug "VUSB.remove %s" (string_of_id id) ;
    let module B = (val get_backend () : S) in
    if (B.VUSB.get_state (vm_of id) (read_exn id)).Vusb.plugged then
      raise (Xenopsd_error Device_is_connected)
    else
      remove id
end

module TaskDump = struct
  type t = {
      id: string
    ; ctime: string
    ; dbg: string
    ; subtasks: (string * string) list
  }
  [@@deriving rpcty]

  let of_task t =
    let t' = Xenops_task.to_interface_task t in
    {
      id= t'.Task.id
    ; ctime= t'.Task.ctime |> Clock.Date.of_unix_time |> Clock.Date.to_rfc3339
    ; dbg= t'.Task.dbg
    ; subtasks=
        List.map
          (fun (name, state) ->
            (name, state |> rpc_of Task.state |> Jsonrpc.to_string)
          )
          t'.Task.subtasks
        |> List.rev
    }
end

module Work = struct
  type t = operation * Xenops_task.task_handle

  let make op task = (op, task)

  let describe_work (op, _) = string_of_operation op

  let dump_task (_, handle) = TaskDump.(of_task handle |> rpc_of t)

  let execute (op, handle) =
    let id = Xenops_task.id_of_handle handle in
    let t' = Xenops_task.to_interface_task handle in
    Debug.with_thread_associated t'.Task.dbg
      (fun () ->
        debug "Task %s reference %s: %s" id t'.Task.dbg (string_of_operation op) ;
        Xenops_task.run handle
      )
      ()

  let finally (_, handle) =
    let id = Xenops_task.id_of_handle handle in
    ( match Xenops_task.get_state handle with
    | Task.Pending _ ->
        error "Task %s has been left in a Pending state" id ;
        let e = Errors.Internal_error "Task left in Pending state" in
        let e = rpc_of Errors.error e in
        Xenops_task.set_state handle (Task.Failed e)
    | _ ->
        ()
    ) ;
    TASK.signal id

  let should_keep (op, _) prev =
    match op with
    | VM_check_state _
    | PCI_check_state _
    | VBD_check_state _
    | VUSB_check_state _
    | VIF_check_state _ ->
        let prev' = List.map fst prev in
        not (List.mem op prev')
    | _ ->
        true
end

include Xapi_work_queues.Make (Work)

(* Keep track of which VMs we're rebooting so we avoid transient glitches where
   the power_state becomes Halted *)
let rebooting_vms = ref []

let rebooting_vms_m = Mutex.create ()

let rebooting id f =
  with_lock rebooting_vms_m (fun () -> rebooting_vms := id :: !rebooting_vms) ;
  finally f (fun () ->
      with_lock rebooting_vms_m (fun () ->
          rebooting_vms := List.filter (fun x -> x <> id) !rebooting_vms
      )
  )

let is_rebooting id =
  with_lock rebooting_vms_m (fun () -> List.mem id !rebooting_vms)

let export_metadata vdi_map vif_map vgpu_pci_map id =
  let module B = (val get_backend () : S) in
  let vm_t = VM_DB.read_exn id in
  debug "Remapping bootloader VDIs" ;
  (* Remap the bootloader vdis *)
  let vm_t =
    {
      vm_t with
      Vm.ty=
        ( match vm_t.Vm.ty with
        | Vm.HVM _ ->
            vm_t.Vm.ty
        | Vm.PV pv_info ->
            Vm.PV
              {
                pv_info with
                Vm.boot=
                  ( match pv_info.Vm.boot with
                  | Vm.Direct _ ->
                      pv_info.Vm.boot
                  | Vm.Indirect pv_indirect_boot ->
                      Vm.Indirect
                        {
                          pv_indirect_boot with
                          Vm.devices=
                            List.map (remap_vdi vdi_map)
                              pv_indirect_boot.Vm.devices
                        }
                  )
              }
        | Vm.PVinPVH pv_info ->
            Vm.PVinPVH
              {
                pv_info with
                Vm.boot=
                  ( match pv_info.Vm.boot with
                  | Vm.Direct _ ->
                      pv_info.Vm.boot
                  | Vm.Indirect pv_indirect_boot ->
                      Vm.Indirect
                        {
                          pv_indirect_boot with
                          Vm.devices=
                            List.map (remap_vdi vdi_map)
                              pv_indirect_boot.Vm.devices
                        }
                  )
              }
        | Vm.PVH pv_info ->
            Vm.PVH
              {
                pv_info with
                Vm.boot=
                  ( match pv_info.Vm.boot with
                  | Vm.Direct _ ->
                      pv_info.Vm.boot
                  | Vm.Indirect pv_indirect_boot ->
                      Vm.Indirect
                        {
                          pv_indirect_boot with
                          Vm.devices=
                            List.map (remap_vdi vdi_map)
                              pv_indirect_boot.Vm.devices
                        }
                  )
              }
        )
    }
  in
  let diff src dst =
    let pf =
      match (src.Vgpu.physical_pci_address, dst.Vgpu.physical_pci_address) with
      | src, dst when src <> dst ->
          [(src, dst)]
      | _ ->
          []
    in
    let vf =
      match (src.Vgpu.virtual_pci_address, dst.Vgpu.virtual_pci_address) with
      | Some src, Some dst when src <> dst ->
          [(src, dst)]
      | _ ->
          []
    in
    List.concat [pf; vf]
  in
  let pci_map vgpus_src vgpus_dst =
    List.map2 diff vgpus_src vgpus_dst |> List.concat
  in
  let remap_pci pci_map pci =
    let to_string = Pci.string_of_address in
    match List.assoc_opt pci.Pci.address pci_map with
    | Some addr ->
        (* rewrite addr and id (which is constructed from addr *)
        debug "Remapping PCI %s -> %s"
          (to_string pci.Pci.address)
          (to_string addr) ;
        let vm = fst pci.Pci.id in
        let ad =
          Printf.sprintf "%04x:%02x:%02x.%01x" addr.Pci.domain addr.Pci.bus
            addr.Pci.dev addr.Pci.fn
        in
        {pci with Pci.id= (vm, ad); Pci.address= addr}
    | None ->
        pci
  in
  let vbds = VBD_DB.vbds id in
  let vifs = List.map (fun vif -> remap_vif vif_map vif) (VIF_DB.vifs id) in
  (* we update PCI addrs in vgpus and then apply these updates to PCIs *)
  let vgpus' = VGPU_DB.vgpus id in
  let vgpus = List.map (remap_vgpu vgpu_pci_map) (VGPU_DB.vgpus id) in
  let pcis = List.map (remap_pci @@ pci_map vgpus' vgpus) (PCI_DB.pcis id) in
  let vusbs = VUSB_DB.vusbs id in
  let domains = B.VM.get_internal_state vdi_map vif_map vm_t in
  (* Remap VDIs *)
  debug "Remapping normal VDIs" ;
  let vbds =
    List.map
      (fun vbd ->
        {vbd with Vbd.backend= Option.map (remap_vdi vdi_map) vbd.Vbd.backend}
      )
      vbds
  in
  {Metadata.vm= vm_t; vbds; vifs; pcis; vgpus; vusbs; domains= Some domains}
  |> rpc_of Metadata.t
  |> Jsonrpc.to_string

let import_metadata id md =
  let module B = (val get_backend () : S) in
  let platformdata = md.Metadata.vm.Vm.platformdata in
  debug "Platformdata:featureset=%s"
    (try List.assoc "featureset" platformdata with Not_found -> "(absent)") ;
  let platformdata =
    (* If platformdata does not contain a featureset, then we are
       importing a VM that comes from a levelling-v1 host. In this case,
       give it a featureset that contains all features that this host has
       to offer. *)
    if not (List.mem_assoc "featureset" platformdata) then (
      let fs =
        let stat = B.HOST.stat () in
        match md.Metadata.vm.Vm.ty with
        | HVM _ | PVinPVH _ | PVH _ ->
            Host.(stat.cpu_info.features_hvm)
        | PV _ ->
            Host.(stat.cpu_info.features_pv)
      in
      let fs' = CPU_policy.to_string fs in
      debug "Setting Platformdata:featureset=%s" fs' ;
      ("featureset", fs') :: platformdata
    ) else
      platformdata
  in
  let vm = VM_DB.add' {md.Metadata.vm with platformdata} in
  let vbds =
    List.map
      (fun x ->
        (* If receiving an HVM migration from XS 6.2 or earlier, the hd*
           device names need to be upgraded to xvd*. *)
        let new_device_name =
          Device_number.upgrade_linux_device (snd x.Vbd.id)
        in
        {x with Vbd.id= (vm, new_device_name)}
      )
      md.Metadata.vbds
  in
  let vifs =
    List.map (fun x -> {x with Vif.id= (vm, snd x.Vif.id)}) md.Metadata.vifs
  in
  let pcis =
    List.map (fun x -> {x with Pci.id= (vm, snd x.Pci.id)}) md.Metadata.pcis
  in
  let vgpus =
    List.map (fun x -> {x with Vgpu.id= (vm, snd x.Vgpu.id)}) md.Metadata.vgpus
  in
  let vusbs =
    List.map (fun x -> {x with Vusb.id= (vm, snd x.Vusb.id)}) md.Metadata.vusbs
  in
  (* Remove any VBDs, VIFs, PCIs and VGPUs not passed in - they must have
     been destroyed in the higher level *)
  let gc old cur remove =
    let set_difference a b = List.filter (fun x -> not (List.mem x b)) a in
    let to_remove = set_difference old cur in
    List.iter remove to_remove
  in
  gc (VBD_DB.ids id) (List.map (fun x -> x.Vbd.id) vbds) VBD_DB.remove' ;
  gc (VIF_DB.ids id) (List.map (fun x -> x.Vif.id) vifs) VIF_DB.remove' ;
  gc (PCI_DB.ids id) (List.map (fun x -> x.Pci.id) pcis) PCI_DB.remove' ;
  gc (VGPU_DB.ids id) (List.map (fun x -> x.Vgpu.id) vgpus) VGPU_DB.remove' ;
  gc (VUSB_DB.ids id) (List.map (fun x -> x.Vusb.id) vusbs) VUSB_DB.remove' ;
  let (_ : Vbd.id list) = List.map VBD_DB.add' vbds in
  let (_ : Vif.id list) = List.map VIF_DB.add' vifs in
  let (_ : Pci.id list) = List.map PCI_DB.add' pcis in
  let (_ : Vgpu.id list) = List.map VGPU_DB.add' vgpus in
  let (_ : Vusb.id list) = List.map VUSB_DB.add' vusbs in
  md.Metadata.domains
  |> Option.iter (B.VM.set_internal_state (VM_DB.read_exn vm)) ;
  vm

(* This is a symptom of the ordering-sensitivity of the SM backend: it is not
   possible to upgrade RO -> RW or downgrade RW -> RO on the fly. One possible
   fix is to always attach RW and enforce read/only-ness at the VBD-level.
   However we would need to fix the LVHD "attach provisioning mode". *)
let vbd_plug_sets vbds =
  List.partition (fun vbd -> vbd.Vbd.mode = Vbd.ReadWrite) vbds

let vbd_plug_order vbds =
  (* return RW devices first since the storage layer can't upgrade a 'RO attach'
     into a 'RW attach' *)
  let rw, ro = vbd_plug_sets vbds in
  rw @ ro

let vif_plug_order vifs =
  List.sort (fun a b -> compare a.Vif.position b.Vif.position) vifs

let pci_plug_order pcis =
  List.sort (fun a b -> compare a.Pci.position b.Pci.position) pcis

let vgpu_plug_order vgpus =
  List.sort (fun a b -> compare a.Vgpu.position b.Vgpu.position) vgpus

type vgpu_fd_info = {vgpu_fd: Unix.file_descr; vgpu_channel: unit Event.channel}

let vgpu_receiver_sync : (Vm.id, vgpu_fd_info) Hashtbl.t = Hashtbl.create 10

let vgpu_receiver_sync_m = Mutex.create ()

type mem_fd_info = {mem_fd: Unix.file_descr; mem_channel: unit Event.channel}

let mem_receiver_sync : (Vm.id, mem_fd_info) Hashtbl.t = Hashtbl.create 10

let mem_receiver_sync_m = Mutex.create ()

(* The IOMMU_NO_SHAREPT flag is required for domains that use SRIOV Nvidia
   VGPUs. This predicate identifies the situation *)
let is_no_sharept vgpu =
  match (vgpu.Vgpu.virtual_pci_address, vgpu.Vgpu.implementation) with
  | Some _, Vgpu.Nvidia _ ->
      true
  | _ ->
      false

(* [is_nvidia_sriov vgpus pci] is true, if [pci] belongs to an SRIOV Nvidia vGPU
   in [vgpus] and false otherwise *)
let is_nvidia_sriov vgpus pci =
  let is_sriov = function
    | Vgpu.{implementation= Nvidia _; virtual_pci_address= Some addr; _} ->
        addr = pci.Pci.address
    | _ ->
        false
  in
  List.exists is_sriov vgpus

let is_not_nvidia_sriov vgpus pci = not (is_nvidia_sriov vgpus pci)

(* [must_dequarantine] identifies GPUs that need to be de-quarantined *)
let must_dequarantine vgpu =
  Xenops_interface.Vgpu.(
    match vgpu.implementation with
    | GVT_g _ ->
        true
    | Nvidia _ ->
        true
    | _ ->
        false
  )

(* compute a list of PCI_dequarantine operations for PCI devices *)
let dequarantine_ops vgpus =
  vgpus
  |> List.filter must_dequarantine
  |> List.map
       Xenops_interface.Vgpu.(
         fun vgpu -> PCI_dequarantine vgpu.physical_pci_address
       )

(* Avoid generating list-based atoms with 1 or no actions in them *)
let collect_into apply = function [] -> [] | [op] -> [op] | lst -> apply lst

let parallel name ~id =
  collect_into (fun ls -> [Parallel (id, Printf.sprintf "%s VM=%s" name id, ls)])

let nested_parallel name ~id =
  collect_into (fun ls ->
      [Nested_parallel (id, Printf.sprintf "%s VM=%s" name id, ls)]
  )

let serial name ~id =
  collect_into (fun ls -> [Serial (id, Printf.sprintf "%s VM=%s" name id, ls)])

let parallel_concat name ~id lst = parallel name ~id (List.concat lst)

let serial_concat name ~id lst = serial name ~id (List.concat lst)

let parallel_map name ~id lst f = parallel name ~id (List.concat_map f lst)

let nested_parallel_map name ~id lst f =
  nested_parallel name ~id (List.concat_map f lst)

let map_or_empty f x = Option.value ~default:[] (Option.map f x)

(* Creates a Serial of 2 or more Atomics. If the number of Atomics could be
   less than this, use serial or serial_concat *)
let serial_of name ~id at1 at2 ats =
  Serial (id, Printf.sprintf "%s VM=%s" name id, at1 :: at2 :: ats)

let vbd_plug vbd_id =
  if !xenopsd_vbd_plug_unplug_legacy then
    VBD_plug vbd_id
  else
    serial_of "VBD.attach_and_activate" ~id:(VBD_DB.vm_of vbd_id)
      (VBD_attach vbd_id) (VBD_activate vbd_id) []

let vbd_unplug vbd_id force =
  if !xenopsd_vbd_plug_unplug_legacy then
    VBD_unplug (vbd_id, force)
  else
    serial_of "VBD.deactivate_and_detach" ~id:(VBD_DB.vm_of vbd_id)
      (VBD_deactivate (vbd_id, force))
      (VBD_detach vbd_id) []

let rec atomics_of_operation = function
  | VM_start (id, force) ->
      let vbds_rw, vbds_ro = VBD_DB.vbds id |> vbd_plug_sets in
      let vifs = VIF_DB.vifs id |> vif_plug_order in
      let vgpus = VGPU_DB.vgpus id in
      let pcis = PCI_DB.pcis id |> pci_plug_order in
      let vusbs = VUSB_DB.vusbs id in
      let pcis_sriov, pcis_other =
        List.partition (is_nvidia_sriov vgpus) pcis
      in
      let no_sharept = List.exists is_no_sharept vgpus in
      let plug_vbds typ vbds =
        let pf = Printf.sprintf in
        let name_multi = pf "VBDs.activate_epoch_and_plug %s" typ in
        let name_one = pf "VBD.activate_epoch_and_plug %s" typ in
        nested_parallel_map name_multi ~id vbds (fun vbd ->
            serial_concat name_one ~id
              [
                [VBD_set_active (vbd.Vbd.id, true)]
              ; map_or_empty
                  (fun x ->
                    [VBD_epoch_begin (vbd.Vbd.id, x, vbd.Vbd.persistent)]
                  )
                  vbd.Vbd.backend
              ; [vbd_plug vbd.Vbd.id]
              ]
        )
      in
      [
        dequarantine_ops vgpus
      ; [
          VM_hook_script
            (id, Xenops_hooks.VM_pre_start, Xenops_hooks.reason__none)
        ; VM_create (id, None, None, no_sharept)
        ; VM_build (id, force)
        ]
      ; parallel_concat "Devices.plug (no qemu)" ~id
          [
            (* rw vbds must be plugged before ro vbds, see vbd_plug_sets *)
            serial_concat "VBDs.acticate_epoch_and_plug RW+RO" ~id
              [plug_vbds "RW" vbds_rw; plug_vbds "RO" vbds_ro]
          ; List.concat_map
              (fun vif ->
                serial "VIF.activate_and_plug" ~id
                  [VIF_set_active (vif.Vif.id, true); VIF_plug vif.Vif.id]
              )
              vifs
          ; serial_concat "VGPUs.activate & PCI.plug (SRIOV)" ~id
              [
                nested_parallel_map "VGPUs.activate" ~id vgpus (fun vgpu ->
                    [VGPU_set_active (vgpu.Vgpu.id, true)]
                )
              ; nested_parallel_map "PCIs.plug (SRIOV)" ~id pcis_sriov
                  (fun pci -> [PCI_plug (pci.Pci.id, false)]
                )
              ]
          ]
      ; [VM_create_device_model (id, false)]
        (* PCI and USB devices are hot-plugged into HVM guests via QEMU, so the
           following operations occur after creating the device models.
           The order of PCI devices depends on the order they are plugged, they
           must be kept serialized. *)
      ; List.map (fun pci -> PCI_plug (pci.Pci.id, true)) pcis_other
      ; List.map (fun vusb -> VUSB_plug vusb.Vusb.id) vusbs
        (* At this point the domain is considered survivable. *)
      ; [VM_set_domain_action_request (id, None)]
      ]
      |> List.concat
  | VM_shutdown (id, timeout) ->
      let vbds = VBD_DB.vbds id in
      let vifs = VIF_DB.vifs id in
      let pcis = PCI_DB.pcis id in
      let vusbs = VUSB_DB.vusbs id in
      [
        map_or_empty (fun x -> [VM_shutdown_domain (id, PowerOff, x)]) timeout
        (* Before shutting down a VM, we need to unplug its VUSBs. *)
      ; parallel_map "VUSBs.unplug" ~id vusbs (fun vusb ->
            [VUSB_unplug vusb.Vusb.id]
        )
      ; [
          (* CA-315450: in a hard shutdown or snapshot revert, timeout=None and
             VM_shutdown_domain is not called. To avoid any interference, we
             pause the domain before destroying the device model. *)
          Best_effort (VM_pause id)
        ; VM_destroy_device_model id
        ]
      ; parallel_concat "Devices.unplug" ~id
          [
            List.map (fun vbd -> vbd_unplug vbd.Vbd.id true) vbds
          ; List.map (fun vif -> VIF_unplug (vif.Vif.id, true)) vifs
          ; List.map (fun pci -> PCI_unplug pci.Pci.id) pcis
          ]
      ; [VM_destroy id]
      ]
      |> List.concat
  | VM_restore_vifs id ->
      let vifs = VIF_DB.vifs id in
      parallel_map "VIFs.activate_and_plug" ~id vifs (fun vif ->
          serial "VIF.activate_and_plug" ~id
            [VIF_set_active (vif.Vif.id, true); VIF_plug vif.Vif.id]
      )
  | VM_restore_devices (id, migration) ->
      let restore_vifs = not migration in
      let vbds_rw, vbds_ro = VBD_DB.vbds id |> vbd_plug_sets in
      let vgpus = VGPU_DB.vgpus id in
      let pcis = PCI_DB.pcis id |> pci_plug_order in
      let pcis_other = List.filter (is_not_nvidia_sriov vgpus) pcis in
      let plug_vbds typ vbds =
        let pf = Printf.sprintf in
        let name_multi = pf "VBDs.activate_and_plug %s" typ in
        let name_one = pf "VBD.activate_and_plug %s" typ in
        parallel_map name_multi ~id vbds (fun vbd ->
            (* When migrating, attach early if the vbd's SM allows it.
               Note: there is a bug here for SxM if migrating between API
               versions as the Vbd's new SR won't have propagated to xenopsd
               yet. This means can_attach_early will be based on the origin SR.
               This is a non-issue as v1 <-> v3 migration is still experimental
               and v1 is already early-attaching in SxM through mirroring.
            *)
            if
              migration
              && (not !xenopsd_vbd_plug_unplug_legacy)
              && vbd.Vbd.can_attach_early
            then
              [VBD_activate vbd.Vbd.id]
            else
              serial name_one ~id
                [VBD_set_active (vbd.Vbd.id, true); vbd_plug vbd.Vbd.id]
        )
      in
      [
        (* rw vbds must be plugged before ro vbds, see vbd_plug_sets *)
        plug_vbds "RW" vbds_rw
      ; plug_vbds "RO" vbds_ro
      ; ( if restore_vifs then
            atomics_of_operation (VM_restore_vifs id)
          else
            []
        )
      ; (* Nvidia SRIOV PCI devices have been already been plugged *)
        parallel_map "VGPUs.activate" ~id vgpus (fun vgpu ->
            [VGPU_set_active (vgpu.Vgpu.id, true)]
        )
      ; [VM_create_device_model (id, true)]
        (* PCI and USB devices are hot-plugged into HVM guests via QEMU, so
           the following operations occur after creating the device models.
           The order of PCI devices depends on the order they are plugged, they
           must be kept serialized. *)
      ; List.map (fun pci -> PCI_plug (pci.Pci.id, true)) pcis_other
      ]
      |> List.concat
  | VM_poweroff (id, timeout) ->
      let vbds = VBD_DB.vbds id in
      let vifs = VIF_DB.vifs id in
      let vgpus = VGPU_DB.vgpus id in
      let reason =
        if timeout = None then
          Xenops_hooks.reason__hard_shutdown
        else
          Xenops_hooks.reason__clean_shutdown
      in
      let unplug_vbd vbd =
        serial_concat "VBD.epoch_and_deactivate" ~id
          [
            map_or_empty
              (fun x -> [VBD_epoch_end (vbd.Vbd.id, x)])
              vbd.Vbd.backend
          ; [VBD_set_active (vbd.Vbd.id, false)]
          ]
      in
      [
        [VM_hook_script (id, Xenops_hooks.VM_pre_destroy, reason)]
      ; atomics_of_operation (VM_shutdown (id, timeout))
      ; parallel_concat "Devices.deactivate" ~id
          [
            List.concat_map unplug_vbd vbds
          ; List.map (fun vif -> VIF_set_active (vif.Vif.id, false)) vifs
          ; List.map (fun vgpu -> VGPU_set_active (vgpu.Vgpu.id, false)) vgpus
          ]
      ; [VM_hook_script (id, Xenops_hooks.VM_post_destroy, reason)]
      ]
      |> List.concat
  | VM_reboot (id, timeout) ->
      let vbds = VBD_DB.vbds id in
      let reason =
        if timeout = None then
          Xenops_hooks.reason__hard_reboot
        else
          Xenops_hooks.reason__clean_reboot
      in
      [
        map_or_empty (fun x -> [VM_shutdown_domain (id, Reboot, x)]) timeout
      ; [VM_hook_script (id, Xenops_hooks.VM_pre_destroy, reason)]
      ; atomics_of_operation (VM_shutdown (id, None))
      ; parallel_map "VBD.epoch_end" ~id vbds (fun vbd ->
            map_or_empty
              (fun x -> [VBD_epoch_end (vbd.Vbd.id, x)])
              vbd.Vbd.backend
        )
      ; [
          VM_hook_script (id, Xenops_hooks.VM_post_destroy, reason)
        ; VM_hook_script
            (id, Xenops_hooks.VM_pre_reboot, Xenops_hooks.reason__none)
        ]
      ; atomics_of_operation (VM_start (id, false))
      ; [VM_unpause id]
      ]
      |> List.concat
  | VM_suspend (id, data) ->
      (* If we've got a vGPU, then save its state to the same file *)
      let vgpu_data =
        if VGPU_DB.ids id = [] then
          None
        else
          Some data
      in
      [
        [
          VM_hook_script
            (id, Xenops_hooks.VM_pre_suspend, Xenops_hooks.reason__suspend)
        ; VM_save (id, [], data, vgpu_data)
        ; VM_hook_script
            (id, Xenops_hooks.VM_pre_destroy, Xenops_hooks.reason__suspend)
        ]
      ; atomics_of_operation (VM_shutdown (id, None))
      ; [
          VM_hook_script
            (id, Xenops_hooks.VM_post_destroy, Xenops_hooks.reason__suspend)
        ]
      ]
      |> List.concat
  | VM_resume (id, data) ->
      (* If we've got a vGPU, then save its state will be in the same file *)
      let vgpu_data =
        if VGPU_DB.ids id = [] then
          None
        else
          Some data
      in
      let pcis = PCI_DB.pcis id |> pci_plug_order in
      let vgpu_start_operations =
        match VGPU_DB.ids id with
        | [] ->
            []
        | vgpus ->
            let vgpus' = VGPU_DB.vgpus id in
            let pcis_sriov = List.filter (is_nvidia_sriov vgpus') pcis in
            List.concat
              [
                List.map (fun pci -> PCI_plug (pci.Pci.id, false)) pcis_sriov
              ; [VGPU_start (vgpus, true)]
              ]
      in
      let vgpus = VGPU_DB.vgpus id in
      let no_sharept = List.exists is_no_sharept vgpus in
      [
        dequarantine_ops vgpus
      ; [
          VM_create (id, None, None, no_sharept)
        ; VM_hook_script
            (id, Xenops_hooks.VM_pre_resume, Xenops_hooks.reason__none)
        ]
      ; vgpu_start_operations
      ; [VM_restore (id, data, vgpu_data)]
      ; atomics_of_operation (VM_restore_devices (id, false))
      ; [
          (* At this point the domain is considered survivable. *)
          VM_set_domain_action_request (id, None)
        ; VM_hook_script
            (id, Xenops_hooks.VM_post_resume, Xenops_hooks.reason__none)
        ]
      ]
      |> List.concat
  | VBD_hotplug id ->
      [VBD_set_active (id, true); vbd_plug id]
  | VBD_hotunplug (id, force) ->
      [vbd_unplug id force; VBD_set_active (id, false)]
  | VIF_hotplug id ->
      [VIF_set_active (id, true); VIF_plug id]
  | VIF_hotunplug (id, force) ->
      [VIF_unplug (id, force); VIF_set_active (id, false)]
  | _ ->
      []

let rec perform_atomic ~progress_callback ?result (op : atomic)
    (t : Xenops_task.task_handle) : unit =
  let module B = (val get_backend () : S) in
  with_tracing ~name:(name_of_atomic op) ~task:t @@ fun () ->
  Xenops_task.check_cancelling t ;
  match op with
  | Best_effort atom -> (
    try perform_atomic ~progress_callback ?result atom t
    with e ->
      debug "Ignoring error during best-effort operation: %s"
        (Printexc.to_string e)
  )
  | Parallel (_id, description, atoms) as atom ->
      check_nesting atom ;
      parallel_atomic ~progress_callback ~description ~nested:false atoms t
  | Nested_parallel (_id, description, atoms) as atom ->
      check_nesting atom ;
      parallel_atomic ~progress_callback ~description ~nested:true atoms t
  | Serial (_, _, atoms) ->
      List.iter (Fun.flip (perform_atomic ~progress_callback) t) atoms
  | VIF_plug id ->
      debug "VIF.plug %s" (VIF_DB.string_of_id id) ;
      B.VIF.plug t (VIF_DB.vm_of id) (VIF_DB.read_exn id) ;
      VIF_DB.signal id
  | VIF_unplug (id, force) ->
      debug "VIF.unplug %s" (VIF_DB.string_of_id id) ;
      finally
        (fun () -> B.VIF.unplug t (VIF_DB.vm_of id) (VIF_DB.read_exn id) force)
        (fun () -> VIF_DB.signal id)
  | VIF_move (id, network) ->
      debug "VIF.move %s" (VIF_DB.string_of_id id) ;
      finally
        (fun () ->
          let vif = VIF_DB.read_exn id in
          (* Nb, this VIF_DB write needs to come before the call to move as the
             scripts will read from the disk! *)
          VIF_DB.write id {vif with Vif.backend= network} ;
          B.VIF.move t (VIF_DB.vm_of id) vif network
        )
        (fun () -> VIF_DB.signal id)
  | VIF_set_carrier (id, carrier) ->
      debug "VIF.set_carrier %s %b" (VIF_DB.string_of_id id) carrier ;
      finally
        (fun () ->
          let vif = VIF_DB.read_exn id in
          B.VIF.set_carrier t (VIF_DB.vm_of id) vif carrier ;
          VIF_DB.write id {vif with Vif.carrier}
        )
        (fun () -> VIF_DB.signal id)
  | VIF_set_locking_mode (id, mode) ->
      debug "VIF.set_locking_mode %s %s" (VIF_DB.string_of_id id)
        (mode |> rpc_of Vif.locking_mode |> Jsonrpc.to_string) ;
      finally
        (fun () ->
          let vif = VIF_DB.read_exn id in
          (* Nb, this VIF_DB write needs to come before the call to
             set_locking_mode as the scripts will read from the disk! *)
          VIF_DB.write id {vif with Vif.locking_mode= mode} ;
          B.VIF.set_locking_mode t (VIF_DB.vm_of id) vif mode
        )
        (fun () -> VIF_DB.signal id)
  | VIF_set_pvs_proxy (id, proxy) ->
      let s =
        match proxy with
        | None ->
            "(none)"
        | Some p ->
            p |> rpc_of Vif.PVS_proxy.t |> Jsonrpc.to_string
      in
      debug "VIF.set_pvs_proxy %s %s" (VIF_DB.string_of_id id) s ;
      finally
        (fun () ->
          let vif = VIF_DB.read_exn id in
          VIF_DB.write id {vif with Vif.pvs_proxy= proxy} ;
          B.VIF.set_pvs_proxy t (VIF_DB.vm_of id) vif proxy
        )
        (fun () -> VIF_DB.signal id)
  | VIF_set_ipv4_configuration (id, ipv4_configuration) ->
      let setting =
        match ipv4_configuration with
        | Vif.Unspecified4 ->
            "None"
        | Vif.Static4 (address, gateway) -> (
          match gateway with
          | None ->
              Printf.sprintf "Static: address:%s" (String.concat "; " address)
          | Some value ->
              Printf.sprintf "Static: address:%s gateway:%s"
                (String.concat "; " address)
                value
        )
        | Vif.DHCP4 ->
            "DHCP"
      in
      debug "VIF.set_ipv4_configuration %s %s" (VIF_DB.string_of_id id) setting ;
      finally
        (fun () ->
          let vif = VIF_DB.read_exn id in
          VIF_DB.write id {vif with Vif.ipv4_configuration} ;
          B.VIF.set_ipv4_configuration t (VIF_DB.vm_of id) vif
            ipv4_configuration
        )
        (fun () -> VIF_DB.signal id)
  | VIF_set_ipv6_configuration (id, ipv6_configuration) ->
      let setting =
        match ipv6_configuration with
        | Vif.Unspecified6 ->
            "None"
        | Vif.Static6 (address6, gateway6) -> (
          match gateway6 with
          | None ->
              Printf.sprintf "Static: address6:%s" (String.concat "; " address6)
          | Some value ->
              Printf.sprintf "Static: address6:%s gateway6:%s"
                (String.concat "; " address6)
                value
        )
        | Vif.Autoconf6 ->
            "Autoconf"
      in
      debug "VIF.set_ipv6_configuration %s %s" (VIF_DB.string_of_id id) setting ;
      finally
        (fun () ->
          let vif = VIF_DB.read_exn id in
          VIF_DB.write id {vif with Vif.ipv6_configuration} ;
          B.VIF.set_ipv6_configuration t (VIF_DB.vm_of id) vif
            ipv6_configuration
        )
        (fun () -> VIF_DB.signal id)
  | VIF_set_active (id, b) ->
      debug "VIF.set_active %s %b" (VIF_DB.string_of_id id) b ;
      B.VIF.set_active t (VIF_DB.vm_of id) (VIF_DB.read_exn id) b ;
      VIF_DB.signal id
  | VIF_set_trunks (id, trunks) ->
      debug "VIF.set_trunks %s %s" (VIF_DB.string_of_id id)
        (String.concat "," (List.map Int64.to_string trunks)) ;
      finally
        (fun () ->
          let vif = VIF_DB.read_exn id in
          B.VIF.set_trunks t (VIF_DB.vm_of id) vif trunks ;
          VIF_DB.write id {vif with Vif.trunks}
        )
        (fun () -> VIF_DB.signal id)
  | VM_hook_script_stable (id, script, reason, backend_vm_id) ->
      let extra_args = B.VM.get_hook_args backend_vm_id in
      Xenops_hooks.vm ~script ~reason ~id ~extra_args
  | VM_hook_script (id, script, reason) ->
      let extra_args = B.VM.get_hook_args id in
      Xenops_hooks.vm ~script ~reason ~id ~extra_args
  | VBD_plug id ->
      debug "VBD.plug %s" (VBD_DB.string_of_id id) ;
      B.VBD.attach t (VBD_DB.vm_of id) (VBD_DB.read_exn id) ;
      B.VBD.activate t (VBD_DB.vm_of id) (VBD_DB.read_exn id) ;
      VBD_DB.signal id
  | VBD_attach id ->
      debug "VBD.attach %s" (VBD_DB.string_of_id id) ;
      B.VBD.attach t (VBD_DB.vm_of id) (VBD_DB.read_exn id) ;
      VBD_DB.signal id
  | VBD_activate id ->
      debug "VBD.activate %s" (VBD_DB.string_of_id id) ;
      B.VBD.activate t (VBD_DB.vm_of id) (VBD_DB.read_exn id) ;
      VBD_DB.signal id
  | VBD_set_active (id, b) ->
      debug "VBD.set_active %s %b" (VBD_DB.string_of_id id) b ;
      B.VBD.set_active t (VBD_DB.vm_of id) (VBD_DB.read_exn id) b ;
      VBD_DB.signal id
  | VBD_epoch_begin (id, d, persistent) ->
      debug "VBD.epoch_begin %s" (d |> rpc_of disk |> Jsonrpc.to_string) ;
      B.VBD.epoch_begin t (VBD_DB.vm_of id) d persistent
  | VBD_epoch_end (id, d) ->
      debug "VBD.epoch_end %s" (d |> rpc_of disk |> Jsonrpc.to_string) ;
      B.VBD.epoch_end t (VBD_DB.vm_of id) d
  | VBD_set_qos id ->
      debug "VBD.set_qos %s" (VBD_DB.string_of_id id) ;
      B.VBD.set_qos t (VBD_DB.vm_of id) (VBD_DB.read_exn id) ;
      VBD_DB.signal id
  | VBD_unplug (id, force) ->
      debug "VBD.unplug %s" (VBD_DB.string_of_id id) ;
      finally
        (fun () -> B.VBD.unplug t (VBD_DB.vm_of id) (VBD_DB.read_exn id) force)
        (fun () -> VBD_DB.signal id)
  | VBD_deactivate (id, force) ->
      debug "VBD.deactivate %s" (VBD_DB.string_of_id id) ;
      finally
        (fun () ->
          B.VBD.deactivate t (VBD_DB.vm_of id) (VBD_DB.read_exn id) force
        )
        (fun () -> VBD_DB.signal id)
  | VBD_detach id ->
      debug "VBD.detach %s" (VBD_DB.string_of_id id) ;
      B.VBD.detach t (VBD_DB.vm_of id) (VBD_DB.read_exn id) ;
      VBD_DB.signal id
  | VBD_insert (id, disk) -> (
      (* NB this is also used to "refresh" ie signal a qemu that it should
         re-open a device, useful for when a physical CDROM is inserted into the
         host. *)
      debug "VBD.insert %s" (VBD_DB.string_of_id id) ;
      let vbd_t = VBD_DB.read_exn id in
      let power = (B.VM.get_state (VM_DB.read_exn (fst id))).Vm.power_state in
      match power with
      | Running | Paused ->
          B.VBD.insert t (VBD_DB.vm_of id) vbd_t disk ;
          VBD_DB.signal id
      | _ ->
          raise (Xenopsd_error (Bad_power_state (power, Running)))
    )
  | VBD_eject id -> (
      debug "VBD.eject %s" (VBD_DB.string_of_id id) ;
      let vbd_t = VBD_DB.read_exn id in
      if vbd_t.Vbd.ty = Vbd.Disk then raise (Xenopsd_error Media_not_ejectable) ;
      let power = (B.VM.get_state (VM_DB.read_exn (fst id))).Vm.power_state in
      match power with
      | Running | Paused ->
          B.VBD.eject t (VBD_DB.vm_of id) vbd_t ;
          VBD_DB.signal id
      | _ ->
          raise (Xenopsd_error (Bad_power_state (power, Running)))
    )
  | VM_remove id -> (
      debug "VM.remove %s" id ;
      let vm_t = VM_DB.read_exn id in
      let power = (B.VM.get_state vm_t).Vm.power_state in
      match power with
      | Running | Paused ->
          raise (Xenopsd_error (Bad_power_state (power, Halted)))
      | Halted | Suspended ->
          B.VM.remove vm_t ;
          List.iter (fun vbd -> VBD_DB.remove vbd.Vbd.id) (VBD_DB.vbds id) ;
          List.iter (fun vif -> VIF_DB.remove vif.Vif.id) (VIF_DB.vifs id) ;
          List.iter (fun pci -> PCI_DB.remove pci.Pci.id) (PCI_DB.pcis id) ;
          List.iter (fun vgpu -> VGPU_DB.remove vgpu.Vgpu.id) (VGPU_DB.vgpus id) ;
          List.iter (fun vusb -> VUSB_DB.remove vusb.Vusb.id) (VUSB_DB.vusbs id) ;
          VM_DB.remove id
    )
  | VM_rename (id1, id2, when') ->
      if id1 = id2 then (
        error "VM.rename called with the same src/dest = %s" id1 ;
        failwith "rename called with the same src/dest"
      ) ;
      debug "VM.rename %s -> %s" id1 id2 ;
      (* TODO: Check that there are no items in the queue for id2 *)
      let vbds = VBD_DB.vbds id1 in
      let vifs = VIF_DB.vifs id1 in
      let pcis = PCI_DB.pcis id1 in
      let vgpus = VGPU_DB.vgpus id1 in
      let vusbs = VUSB_DB.vusbs id1 in
      B.VM.rename id1 id2 when' ;
      let new_key (_, y) = (id2, y) in
      let fixup items rm add get_id set_id =
        List.iter
          (fun i ->
            let id = get_id i in
            rm id ;
            let id' = new_key id in
            add id' (set_id id' i)
          )
          items
      in
      let vm = VM_DB.read_exn id1 in
      VM_DB.remove id1 ;
      VM_DB.add id2 {vm with Vm.id= id2} ;
      fixup vbds VBD_DB.remove VBD_DB.add
        (fun vbd -> vbd.Vbd.id)
        (fun id' vbd -> {vbd with Vbd.id= id'}) ;
      fixup vifs VIF_DB.remove VIF_DB.add
        (fun vif -> vif.Vif.id)
        (fun id' vif -> {vif with Vif.id= id'}) ;
      fixup pcis PCI_DB.remove PCI_DB.add
        (fun pci -> pci.Pci.id)
        (fun id' pci -> {pci with Pci.id= id'}) ;
      fixup vgpus VGPU_DB.remove VGPU_DB.add
        (fun vgpu -> vgpu.Vgpu.id)
        (fun id' vgpu -> {vgpu with Vgpu.id= id'}) ;
      fixup vusbs VUSB_DB.remove VUSB_DB.add
        (fun vusb -> vusb.Vusb.id)
        (fun id' vusb -> {vusb with Vusb.id= id'})
  | VM_import_metadata (id, md) ->
      debug "VM.import_metadata: overwriting VM metadata for VM: %s" id ;
      let _ = import_metadata id md in
      ()
  | PCI_plug (id, qmp_add_device) ->
      debug "PCI.plug %s" (PCI_DB.string_of_id id) ;
      let vm = PCI_DB.vm_of id in
      let pci = PCI_DB.read_exn id in
      B.PCI.plug t vm pci qmp_add_device ;
      PCI_DB.signal id
  | PCI_unplug id ->
      debug "PCI.unplug %s" (PCI_DB.string_of_id id) ;
      finally
        (fun () -> B.PCI.unplug t (PCI_DB.vm_of id) (PCI_DB.read_exn id))
        (fun () -> PCI_DB.signal id)
  | PCI_dequarantine addr ->
      debug "PCI.dequarantine %s" (Xenops_interface.Pci.string_of_address addr) ;
      B.PCI.(dequarantine addr)
  | VUSB_plug id ->
      debug "VUSB.plug %s" (VUSB_DB.string_of_id id) ;
      B.VUSB.plug t (VUSB_DB.vm_of id) (VUSB_DB.read_exn id) ;
      VUSB_DB.signal id
  | VUSB_unplug id ->
      debug "VUSB.unplug %s" (VUSB_DB.string_of_id id) ;
      finally
        (fun () -> B.VUSB.unplug t (VUSB_DB.vm_of id) (VUSB_DB.read_exn id))
        (fun () -> VUSB_DB.signal id)
  | VGPU_set_active (id, b) ->
      debug "VGPU set_active %s %b" (VGPU_DB.string_of_id id) b ;
      B.VGPU.set_active t (VGPU_DB.vm_of id) (VGPU_DB.read_exn id) b ;
      VGPU_DB.signal id
  | VGPU_start (ids, saved_state) ->
      debug "VGPU.start %s"
        (ids |> List.map VGPU_DB.string_of_id |> String.concat " ") ;
      let vgpus = List.map (fun id -> VGPU_DB.read_exn id) ids in
      B.VGPU.start t (VGPU_DB.vm_of (List.hd ids)) vgpus saved_state
  | VM_set_xsdata (id, xsdata) ->
      debug "VM.set_xsdata (%s, [ %s ])" id
        (String.concat "; " (List.map (fun (k, v) -> k ^ ": " ^ v) xsdata)) ;
      B.VM.set_xsdata t (VM_DB.read_exn id) xsdata
  | VM_set_vcpus (id, n) ->
      debug "VM.set_vcpus (%s, %d)" id n ;
      let vm_t = VM_DB.read_exn id in
      if n <= 0 || n > vm_t.Vm.vcpu_max then
        raise (Xenopsd_error (Invalid_vcpus vm_t.Vm.vcpu_max)) ;
      B.VM.set_vcpus t vm_t n
  | VM_set_shadow_multiplier (id, m) ->
      debug "VM.set_shadow_multiplier (%s, %.2f)" id m ;
      B.VM.set_shadow_multiplier t (VM_DB.read_exn id) m ;
      VM_DB.signal id
  | VM_set_memory_dynamic_range (id, min, max) ->
      debug "VM.set_memory_dynamic_range (%s, %Ld, %Ld)" id min max ;
      B.VM.set_memory_dynamic_range t (VM_DB.read_exn id) min max ;
      VM_DB.signal id
  | VM_pause id ->
      debug "VM.pause %s" id ;
      B.VM.pause t (VM_DB.read_exn id) ;
      VM_DB.signal id
  | VM_unpause id -> (
      debug "VM.unpause %s" id ;
      let vm_t = VM_DB.read_exn id in
      let power = (B.VM.get_state vm_t).Vm.power_state in
      match power with
      | Paused ->
          B.VM.unpause t vm_t ; VM_DB.signal id
      | _ ->
          info "VM %s is not paused" id
    )
  | VM_request_rdp (id, enabled) ->
      debug "VM.request_rdp %s %b" id enabled ;
      B.VM.request_rdp (VM_DB.read_exn id) enabled
  | VM_run_script (id, script) -> (
      debug "VM.run_script %s %s" id script ;
      let res = B.VM.run_script t (VM_DB.read_exn id) script in
      VM_DB.signal id ;
      match result with None -> () | Some r -> r := Some res
    )
  | VM_set_domain_action_request (id, dar) ->
      debug "VM.set_domain_action_request %s %s" id
        (Option.value ~default:"None"
           (Option.map
              (fun x -> x |> rpc_of domain_action_request |> Jsonrpc.to_string)
              dar
           )
        ) ;
      B.VM.set_domain_action_request (VM_DB.read_exn id) dar
  | VM_create_device_model (id, save_state) ->
      debug "VM.create_device_model %s" id ;
      let vbds : Vbd.t list = VBD_DB.vbds id in
      let vifs : Vif.t list = VIF_DB.vifs id in
      let vgpus : Vgpu.t list = VGPU_DB.vgpus id in
      let vusbs : Vusb.t list = VUSB_DB.vusbs id in
      B.VM.create_device_model t (VM_DB.read_exn id) vbds vifs vgpus vusbs
        save_state ;
      List.iter VGPU_DB.signal (VGPU_DB.ids id) ;
      List.iter VUSB_DB.signal (VUSB_DB.ids id)
  | VM_destroy_device_model id ->
      debug "VM.destroy_device_model %s" id ;
      B.VM.destroy_device_model t (VM_DB.read_exn id)
  | VM_destroy id ->
      debug "VM.destroy %s" id ;
      B.VM.destroy t (VM_DB.read_exn id)
  | VM_create (id, memory_upper_bound_and_source, final_id, no_sharept) ->
      let num_of_vbds = List.length (VBD_DB.vbds id) in
      let num_of_vifs = List.length (VIF_DB.vifs id) in
      let memory_upper_bound = Option.map fst memory_upper_bound_and_source
      and memory_total_source =
        Option.map snd memory_upper_bound_and_source |> Option.join
      in
      debug
        "VM.create %s memory_upper_bound = %s, memory_total_source = %s, \
         num_of_vbds = %d, num_of_vifs = %d"
        id
        (Option.value ~default:"None"
           (Option.map Int64.to_string memory_upper_bound)
        )
        (Option.value ~default:"None"
           (Option.map Int64.to_string memory_total_source)
        )
        num_of_vbds num_of_vifs ;
      B.VM.create t memory_upper_bound memory_total_source (VM_DB.read_exn id)
        final_id no_sharept num_of_vbds num_of_vifs
  | VM_build (id, force) ->
      debug "VM.build %s" id ;
      let vbds : Vbd.t list = VBD_DB.vbds id |> vbd_plug_order in
      let vifs : Vif.t list = VIF_DB.vifs id |> vif_plug_order in
      let vgpus : Vgpu.t list = VGPU_DB.vgpus id |> vgpu_plug_order in
      let vusbs : Vusb.t list = VUSB_DB.vusbs id in
      let extras : string list =
        match PCI_DB.pcis id |> pci_plug_order with
        | [] ->
            []
        | pcis ->
            let sbdfs =
              List.map (fun p -> Pci.string_of_address p.Pci.address) pcis
            in
            ["-pci_passthrough"; String.concat "," sbdfs]
      in
      B.VM.build t (VM_DB.read_exn id) vbds vifs vgpus vusbs extras force
  | VM_shutdown_domain (id, reason, timeout) ->
      debug "VM.shutdown_domain %s, reason = %s, timeout = %f, ack timeout = %f"
        id
        (string_of_shutdown_request reason)
        timeout
        !domain_shutdown_ack_timeout ;
      let start = Unix.gettimeofday () in
      let vm = VM_DB.read_exn id in
      (* wait for a clean shutdown ack; this allows us to abort early. *)
      if
        not
          (B.VM.request_shutdown t vm reason
             (min !domain_shutdown_ack_timeout timeout)
          )
      then
        raise (Xenopsd_error Failed_to_acknowledge_shutdown_request) ;
      let remaining_timeout =
        max 0. (timeout -. (Unix.gettimeofday () -. start))
      in
      if not (B.VM.wait_shutdown t vm reason remaining_timeout) then
        raise (Xenopsd_error (Failed_to_shutdown (id, timeout)))
  | VM_s3suspend id ->
      debug "VM.s3suspend %s" id ;
      B.VM.s3suspend t (VM_DB.read_exn id) ;
      VM_DB.signal id
  | VM_s3resume id ->
      debug "VM.s3resume %s" id ;
      B.VM.s3resume t (VM_DB.read_exn id) ;
      VM_DB.signal id
  | VM_save (id, flags, data, vgpu_data) ->
      debug "VM.save %s" id ;
      let set_task_not_cancellable task =
        (* Prohibit cancelation of the task just before suspending the domain *)
        let task_id = Xenops_task.id_of_handle task in
        debug "VM %s will suspend, mark task %s to not cancellable." id task_id ;
        Xenops_task.prohibit_cancellation task ;
        TASK.signal task_id
      in
      B.VM.save t progress_callback (VM_DB.read_exn id) flags data vgpu_data
        set_task_not_cancellable
  | VM_restore (id, data, vgpu_data) ->
      debug "VM.restore %s" id ;
      if id |> VM_DB.exists |> not then
        failwith (Printf.sprintf "%s doesn't exist" id) ;
      let vbds : Vbd.t list = VBD_DB.vbds id in
      let vifs : Vif.t list = VIF_DB.vifs id in
      let extras = [] in
      B.VM.restore t progress_callback (VM_DB.read_exn id) vbds vifs data
        vgpu_data extras
  | VM_fast_resume id ->
      debug "VM.fast_resume %s" id ;
      B.VM.resume t (VM_DB.read_exn id)
  | VM_delay (id, t) ->
      debug "VM %s: waiting for %.2f before next VM action" id t ;
      Thread.delay t
  | VM_softreboot id ->
      debug "VM.soft_reset %s" id ;
      B.VM.soft_reset t (VM_DB.read_exn id)

and check_nesting atom =
  let msg_prefix = "Nested atomics error" in
  let rec check_nesting_inner found_parallel found_nested = function
    | Parallel (_, _, rem) ->
        if found_parallel then (
          warn
            "%s: Two or more Parallel atoms found, use Nested_parallel for the \
             inner atom"
            msg_prefix ;
          true
        ) else
          List.exists (check_nesting_inner true found_nested) rem
    | Nested_parallel (_, _, rem) ->
        if found_nested then (
          warn
            "%s: Two or more Nested_parallel atoms found, there should only be \
             one layer of nesting"
            msg_prefix ;
          true
        ) else
          List.exists (check_nesting_inner found_parallel true) rem
    | Serial (_, _, rem) ->
        List.exists (check_nesting_inner found_parallel found_nested) rem
    | _ ->
        false
  in
  ignore @@ check_nesting_inner false false atom

and parallel_atomic ~progress_callback ~description ~nested atoms t =
  (* parallel_id is a unused unique name prefix for a parallel worker queue *)
  let redirector =
    if nested then
      Redirector.nested_parallel_queues
    else
      Redirector.parallel_queues
  in
  let parallel_id =
    Printf.sprintf "%s:task=%s.atoms=%d.(%s)"
      (Redirector.to_string redirector)
      (Xenops_task.id_of_handle t)
      (List.length atoms) description
  in
  let with_tracing = id_with_tracing parallel_id t in
  debug "begin_%s" parallel_id ;
  let task_list =
    queue_atomics_and_wait ~progress_callback with_tracing parallel_id atoms
      redirector
  in
  debug "end_%s" parallel_id ;
  (* make sure that we destroy all the parallel tasks that finished *)
  let errors =
    List.map
      (fun (id, task_handle, task_state) ->
        match task_state with
        | Some (Task.Completed _) ->
            TASK.destroy' id ; None
        | Some (Task.Failed e) ->
            let backtrace =
              Xenops_task.backtrace_of (Xenops_task.handle_of_id tasks id)
            in
            TASK.destroy' id ;
            let e =
              match Rpcmarshal.unmarshal Errors.error.Rpc.Types.ty e with
              | Ok x ->
                  Xenopsd_error x
              | Error (`Msg x) ->
                  internal_error "Error unmarshalling failure: %s" x
            in
            Backtrace.add e backtrace ; Some e
        | None | Some (Task.Pending _) ->
            (* Because pending tasks are filtered out in
                queue_atomics_and_wait with task_ended the second case will
                never be encountered. The previous boolean used in
                event_wait was enough to express the possible cases *)
            let err_msg =
              Printf.sprintf "Timed out while waiting on task %s (%s)" id
                (Xenops_task.get_dbg task_handle)
            in
            error "%s" err_msg ;
            Xenops_task.cancel task_handle ;
            Some (Xenopsd_error (Internal_error err_msg))
      )
      task_list
  in
  (* if any error was present, raise first one, so that
      trigger_cleanup_after_failure is called *)
  List.iter (fun err -> match err with None -> () | Some e -> raise e) errors

and queue_atomic_int ~progress_callback dbg id op redirector =
  let task =
    Xenops_task.add tasks dbg
      (let r = ref None in
       fun t ->
         perform_atomic ~progress_callback ~result:r op t ;
         !r
      )
  in
  debug "Adding to %s queues" (Redirector.to_string redirector) ;
  let item = (Atomic op, task) in
  Redirector.push redirector id item ;
  task

and queue_atomics_and_wait ~progress_callback dbg id ops redirector =
  let from = Updates.last_id dbg updates in
  Xenops_utils.chunks max_parallel_atoms ops
  |> List.mapi (fun chunk_idx ops ->
      debug "queue_atomics_and_wait: %s: chunk of %d atoms" dbg (List.length ops) ;
      let task_list =
        List.mapi
          (fun atom_idx op ->
            (* atom_id is a unique name for a parallel atom worker queue *)
            let atom_id =
              Printf.sprintf "%s.chunk=%d.atom=%d" id chunk_idx atom_idx
            in
            (queue_atomic_int ~progress_callback dbg atom_id op redirector, op)
          )
          ops
      in
      let timeout_start = Unix.gettimeofday () in
      List.map
        (fun (task, op) ->
          let task_id = Xenops_task.id_of_handle task in
          let expiration = atomic_expires_after op in
          debug "Task %s expires_after=%f" task_id expiration ;
          let completion =
            event_wait updates task ~from ~timeout_start expiration
              (is_task task_id) task_ended
          in
          (task_id, task, completion)
        )
        task_list
  )
  |> List.concat

(* Used to divide up the progress (bar) amongst atomic operations *)
let weight_of_atomic = function
  | VM_save (_, _, _, _) ->
      10.
  | VM_restore (_, _, _) ->
      10.
  | _ ->
      1.

let progress_callback start len t y =
  let new_progress = start +. (y *. len) in
  let id = Xenops_task.id_of_handle t in
  Xenops_task.set_state t (Task.Pending new_progress) ;
  TASK.signal id

let perform_atomics atomics t =
  let total_weight =
    List.fold_left ( +. ) 0. (List.map weight_of_atomic atomics)
  in
  let (_ : float) =
    List.fold_left
      (fun progress x ->
        let weight = weight_of_atomic x in
        let progress_callback =
          progress_callback progress (weight /. total_weight) t
        in
        debug "Performing: %s" (string_of_atomic x) ;
        perform_atomic ~progress_callback x t ;
        progress_callback 1. ;
        progress +. (weight /. total_weight)
      )
      0. atomics
  in
  ()

let rec immediate_operation dbg _id op =
  let task = Xenops_task.add tasks dbg (fun t -> perform op t ; None) in
  let task_id = Xenops_task.id_of_handle task in
  TASK.destroy' task_id ;
  Debug.with_thread_associated dbg
    (fun () ->
      debug "Task %s reference %s: %s" task_id
        (Xenops_task.to_interface_task task).Task.dbg (string_of_operation op) ;
      Xenops_task.run task
    )
    () ;
  match Xenops_task.get_state task with
  | Task.Pending _ ->
      assert false
  | Task.Completed _ ->
      ()
  | Task.Failed e -> (
      let backtrace = Xenops_task.backtrace_of task in
      match Rpcmarshal.unmarshal Errors.error.Rpc.Types.ty e with
      | Ok e ->
          let e = Xenopsd_error e in
          Backtrace.add e backtrace ; raise e
      | Error (`Msg m) ->
          internal_error "Failed to unmarshal error: %s" m
    )

(* At all times we ensure that an operation which partially fails leaves the
   system in a recoverable state. All that should be necessary is to call the
   {VM,VBD,VIF,PCI}_check_state function. *)
and trigger_cleanup_after_failure op t =
  let dbg = (Xenops_task.to_interface_task t).Task.dbg in
  match op with
  | VM_check_state _
  | PCI_check_state _
  | VBD_check_state _
  | VUSB_check_state _
  | VIF_check_state _ ->
      () (* not state changing operations *)
  | VM_start (id, _)
  | VM_poweroff (id, _)
  | VM_reboot (id, _)
  | VM_shutdown (id, _)
  | VM_suspend (id, _)
  | VM_restore_vifs id
  | VM_restore_devices (id, _)
  | VM_resume (id, _) ->
      immediate_operation dbg id (VM_check_state id)
  | VM_receive_memory {vmr_id= id; vmr_final_id= final_id; _} ->
      immediate_operation dbg id (VM_check_state id) ;
      immediate_operation dbg final_id (VM_check_state final_id)
  | VM_migrate {vmm_id; vmm_tmp_src_id; _} ->
      immediate_operation dbg vmm_id (VM_check_state vmm_id) ;
      immediate_operation dbg vmm_tmp_src_id (VM_check_state vmm_tmp_src_id)
  | VBD_hotplug id | VBD_hotunplug (id, _) ->
      immediate_operation dbg (fst id) (VBD_check_state id)
  | VIF_hotplug id | VIF_hotunplug (id, _) ->
      immediate_operation dbg (fst id) (VIF_check_state id)
  | Atomic op ->
      trigger_cleanup_after_failure_atom op t

and trigger_cleanup_after_failure_atom op t =
  let dbg = (Xenops_task.to_interface_task t).Task.dbg in
  match op with
  | VBD_eject id
  | VBD_plug id
  | VBD_attach id
  | VBD_activate id
  | VBD_set_active (id, _)
  | VBD_epoch_begin (id, _, _)
  | VBD_epoch_end (id, _)
  | VBD_set_qos id
  | VBD_unplug (id, _)
  | VBD_deactivate (id, _)
  | VBD_detach id
  | VBD_insert (id, _) ->
      immediate_operation dbg (fst id) (VBD_check_state id)
  | VIF_plug id
  | VIF_set_active (id, _)
  | VIF_unplug (id, _)
  | VIF_move (id, _)
  | VIF_set_carrier (id, _)
  | VIF_set_locking_mode (id, _)
  | VIF_set_pvs_proxy (id, _)
  | VIF_set_ipv4_configuration (id, _)
  | VIF_set_ipv6_configuration (id, _)
  | VIF_set_trunks (id, _) ->
      immediate_operation dbg (fst id) (VIF_check_state id)
  | PCI_plug (id, _) | PCI_unplug id ->
      immediate_operation dbg (fst id) (PCI_check_state id)
  | PCI_dequarantine _ ->
      ()
  | VUSB_plug id | VUSB_unplug id ->
      immediate_operation dbg (fst id) (VUSB_check_state id)
  | VGPU_set_active (id, _) ->
      immediate_operation dbg (fst id) (VM_check_state (VGPU_DB.vm_of id))
  | VGPU_start (ids, _) ->
      let id = List.hd ids in
      immediate_operation dbg (fst id) (VM_check_state (VGPU_DB.vm_of id))
  | VM_hook_script_stable (id, _, _, _)
  | VM_hook_script (id, _, _)
  | VM_remove id
  | VM_set_xsdata (id, _)
  | VM_set_vcpus (id, _)
  | VM_set_shadow_multiplier (id, _)
  | VM_set_memory_dynamic_range (id, _, _)
  | VM_pause id
  | VM_unpause id
  | VM_request_rdp (id, _)
  | VM_run_script (id, _)
  | VM_set_domain_action_request (id, _)
  | VM_create_device_model (id, _)
  | VM_destroy_device_model id
  | VM_destroy id
  | VM_create (id, _, _, _)
  | VM_build (id, _)
  | VM_shutdown_domain (id, _, _)
  | VM_s3suspend id
  | VM_s3resume id
  | VM_save (id, _, _, _)
  | VM_restore (id, _, _)
  | VM_fast_resume id
  | VM_delay (id, _)
  | VM_softreboot id ->
      immediate_operation dbg id (VM_check_state id)
  | Best_effort op ->
      trigger_cleanup_after_failure_atom op t
  | Parallel (_id, _description, ops)
  | Nested_parallel (_id, _description, ops)
  | Serial (_id, _description, ops) ->
      List.iter (fun op -> trigger_cleanup_after_failure_atom op t) ops
  | VM_rename (id1, id2, _) ->
      immediate_operation dbg id1 (VM_check_state id1) ;
      immediate_operation dbg id2 (VM_check_state id2)
  | VM_import_metadata _ ->
      ()

and perform_exn ?result (op : operation) (t : Xenops_task.task_handle) : unit =
  let module B = (val get_backend () : S) in
  with_tracing ~name:(name_of_operation op) ~task:t @@ fun () ->
  match op with
  | VM_start (id, force) -> (
      debug "VM.start %s (force=%b)" id force ;
      let power = (B.VM.get_state (VM_DB.read_exn id)).Vm.power_state in
      match power with
      | Running ->
          info "VM %s is already running" id
      | _ ->
          perform_atomics (atomics_of_operation op) t ;
          VM_DB.signal id
    )
  | VM_poweroff (id, _timeout) ->
      debug "VM.poweroff %s" id ;
      perform_atomics (atomics_of_operation op) t ;
      VM_DB.signal id
  | VM_reboot (id, _timeout) ->
      debug "VM.reboot %s" id ;
      rebooting id (fun () -> perform_atomics (atomics_of_operation op) t) ;
      VM_DB.signal id
  | VM_shutdown (id, _timeout) ->
      debug "VM.shutdown %s" id ;
      perform_atomics (atomics_of_operation op) t ;
      VM_DB.signal id
  | VM_suspend (id, _data) ->
      debug "VM.suspend %s" id ;
      perform_atomics (atomics_of_operation op) t ;
      VM_DB.signal id
  | VM_restore_vifs id ->
      debug "VM_restore_vifs %s" id ;
      perform_atomics (atomics_of_operation op) t
  | VM_restore_devices (id, migration) ->
      (* XXX: this is delayed due to the 'attach'/'activate' behaviour *)
      debug "VM_restore_devices %s %b" id migration ;
      perform_atomics (atomics_of_operation op) t
  | VM_resume (id, _data) ->
      debug "VM.resume %s" id ;
      perform_atomics (atomics_of_operation op) t ;
      VM_DB.signal id
  | VBD_hotplug id ->
      debug "VBD_hotplug %s.%s" (fst id) (snd id) ;
      perform_atomics (atomics_of_operation op) t
  | VBD_hotunplug (id, force) ->
      debug "VBD_hotplug %s.%s %b" (fst id) (snd id) force ;
      perform_atomics (atomics_of_operation op) t
  | VIF_hotplug id ->
      debug "VIF_hotplug %s.%s" (fst id) (snd id) ;
      perform_atomics (atomics_of_operation op) t
  | VIF_hotunplug (id, force) ->
      debug "VIF_hotplug %s.%s %b" (fst id) (snd id) force ;
      perform_atomics (atomics_of_operation op) t
  | VM_migrate vmm ->
      debug "VM.migrate %s -> %s" vmm.vmm_id vmm.vmm_url ;
      let id = vmm.vmm_id in
      let new_src_id = vmm.vmm_tmp_src_id in
      let new_dest_id = vmm.vmm_tmp_dest_id in
      let vm = VM_DB.read_exn id in
      let dbg = (Xenops_task.to_interface_task t).Task.dbg in
      let url = Uri.of_string vmm.vmm_url in
      (* signal that that we use compression only if are using the
         "stream" compression method; the xenguest compressor method
         does not require setting up a pipeline *)
      let compress_memory = vmm.vmm_compress && vmm.vmm_compressor = Stream in
      let compress_xg = vmm.vmm_compress && vmm.vmm_compressor = XenGuest in
      let compress =
        match compress_memory with
        | true ->
            Zstd.Fast.compress
        | false ->
            fun fd fn -> fn fd
        (* do nothing *)
      in
      let compress_vgpu vgpu_fd f =
        match vgpu_fd with
        | Some (FD fd) when compress_memory ->
            compress fd (fun fd -> f (Some (FD fd)))
        | vgpu_fd ->
            f vgpu_fd
      in
      debug "%s compress memory: %b" __FUNCTION__ compress_memory ;
      let verify_cert =
        (* Stunnel_client.pool (which xapi normally uses) is not right here,
           because xenopsd does not get notified if certificate checking is
           turned on or off in xapi. Xapi takes the global on/off switch into
           account when setting `verify_dest`. *)
        if vmm.vmm_verify_dest then
          Some Stunnel.pool
        else
          None
      in
      (* We need to perform version exchange here *)
      let module B = (val get_backend () : S) in
      B.VM.assert_can_save vm ;
      let extra_args = B.VM.get_hook_args id in
      Xenops_hooks.vm ~script:Xenops_hooks.VM_pre_migrate
        ~reason:Xenops_hooks.reason__migrate_source ~id ~extra_args ;
      let module Remote = Xenops_interface.XenopsAPI (Idl.Exn.GenClient (struct
        let rpc =
          Xcp_client.xml_http_rpc ~srcstr:"xenops" ~dststr:"dst_xenops"
            ~verify_cert (fun () -> vmm.vmm_url
          )
      end)) in
      let regexp = Re.Pcre.regexp id in
      debug "Destination domain will be built with uuid=%s" new_dest_id ;
      debug "Original domain will be moved to uuid=%s" new_src_id ;
      (* Redirect operations on new_src_id to our worker thread. *)
      (* This is the id our domain will have when we've streamed its memory *)
      (* image to the destination. *)
      Redirector.alias ~tag:id ~alias:new_src_id ;
      let id' =
        let dbg = dbg_with_traceparent_of_task t in
        Remote.VM.import_metadata dbg
          (Re.replace_string regexp ~by:new_dest_id
             (export_metadata vmm.vmm_vdi_map vmm.vmm_vif_map
                vmm.vmm_vgpu_pci_map id
             )
          )
      in
      debug "Received vm-id = %s" id' ;
      let make_url snippet id_str =
        Uri.make ?scheme:(Uri.scheme url) ?host:(Uri.host url)
          ?port:(Uri.port url)
          ~path:(Uri.path_unencoded url ^ snippet ^ id_str)
          ~query:(Uri.query url) ()
      in
      (* True while the domain known as id has a pinned memory dynamic range:
         from the pin below (written to xenstore only) until that domain is
         suspended and renamed to new_src_id. If the migration fails or is
         cancelled meanwhile, the domain keeps running here: restore its
         range, otherwise it stays ballooned down. *)
      let range_pinned = ref false in
      let restore_memory_dynamic_range_on_failure f =
        try f ()
        with e ->
          Backtrace.is_important e ;
          if !range_pinned then (
            let min = vm.memory_dynamic_min and max = vm.memory_dynamic_max in
            debug "VM.migrate %s: restoring memory dynamic range (%Ld, %Ld)" id
              min max ;
            (* t may have been cancelled, and then every atomic performed with
               it fails: use a new task, like the cleanup actions *)
            try
              immediate_operation dbg id
                (Atomic (VM_set_memory_dynamic_range (id, min, max)))
            with e' ->
              warn "VM.migrate %s: failed to restore memory dynamic range: %s"
                id (Printexc.to_string e')
          ) ;
          raise e
      in
      restore_memory_dynamic_range_on_failure @@ fun () ->
      (* CA-78365: set the memory dynamic range to a single value
         to stop ballooning, if ballooning is enabled at all *)
      let set_pin size =
        let atomic = VM_set_memory_dynamic_range (id, size, size) in
        range_pinned := true ;
        perform_atomic ~progress_callback:(fun _ -> ()) atomic t
      in
      (* memory_actual also counts the pages the guest does not see
         (squeezed's memory-offset) *)
      let guest_size () =
        Int64.sub (B.VM.get_state vm).memory_actual (B.VM.get_memory_offset vm)
      in
      (* Pin the VM at [size], wait for its balloon driver, and return the
         size the VM is pinned at in the end. *)
      let pin_memory size =
        set_pin size ;
        (* Waiting here is not essential but adds a degree of safety and
           reducess unnecessary memory copying. *)
        (* VM_save waits for the balloon driver again, and fails if it is
           still active, because the Windows PV drivers ignore a suspend
           request while their balloon is active (CA-259579). They set
           control/balloon-active when their target changes and clear it
           only once their balloon has moved to the target: a guest that
           cannot shrink to [size] keeps it set, and so would a target at the
           size it holds, which leaves them nothing to do. If the wait ends
           while the driver is active, pin the VM 1 MiB above the size of its
           guest instead, which the guest reaches by taking memory, and send
           it at that size: squeezed raises the maxmem of the domain with its
           target, so memory_limit, read after this, covers it. Within
           dynamic_max, and only if that is more than 256 KiB above the
           guest's computed size, which can be up to 256 KiB below what its
           driver holds (a page per grant table frame, 64 frames for most
           domains): a pin closer to it could be what the driver holds,
           leaving it nothing to do, where the pin at [size] still lets a
           guest that starts to shrink late finish before VM_save gives up.
           Only with migration_settle_balloon_driver: the VM can then be sent
           larger than at dynamic_min. *)
        let repin guest =
          let size' =
            Int64.add guest 1048576L (* 1 MiB *)
            |> Int64.min vm.memory_dynamic_max
            |> Int64.max vm.memory_dynamic_min
          in
          if
            !migration_settle_balloon_driver
            && Int64.sub size' guest > 262144L (* 256 KiB *)
            && size' <> size
          then
            Some size'
          else
            None
        in
        let stall_timeout =
          if
            !migration_settle_balloon_driver
            && !migration_ballooning_stall_timeout > 0.
          then
            Some !migration_ballooning_stall_timeout
          else
            None
        in
        (* End the wait early, once the memory of the domain has not changed
           for the stall timeout, only if the VM can then be pinned again as
           above: the driver then has a target above its balloon, which it
           reaches by taking memory, and VM_save waits for it for the whole
           timeout. Otherwise, as for a guest that still holds dynamic_max,
           the driver may move again later, which only the whole wait leaves
           time for. *)
        let early = ref None in
        let may_end_early () =
          let guest = guest_size () in
          match repin guest with
          | Some size' ->
              early := Some (guest, size') ;
              true
          | None ->
              false
        in
        try
          B.VM.wait_ballooning ?stall_timeout ~may_end_early t vm ;
          size
        with Xenopsd_error Ballooning_timeout_before_migration -> (
          let repin =
            match !early with
            | Some _ as repin ->
                repin
            | None when not !migration_settle_balloon_driver ->
                (* as before: keep the pin, read nothing more *)
                None
            | None ->
                let guest = guest_size () in
                Option.map (fun size' -> (guest, size')) (repin guest)
          in
          match repin with
          | Some (guest, size') ->
              info
                "VM.migrate %s: the balloon driver is still active with the \
                 guest at %Ld bytes, target %Ld: pinning the VM at %Ld bytes"
                id guest size size' ;
              set_pin size' ;
              size'
          | None ->
              size
        )
      in
      (* Pin the VM at [size], and return the size it is pinned at in the end.
         The balloon driver of the Windows PV drivers sets
         control/balloon-active when it starts to move its balloon, clears it
         once the balloon has reached its target, and does nothing while the
         balloon is at its target: a driver left active at its target, as
         after a migration failed while its guest could not move, and the
         dynamic range was restored, stays active until its target changes,
         and the guest then ignores the suspend request of VM_save, which
         fails (CA-259579). A pin at that target would not change it.

         So when the pin would leave the target unchanged, the driver is
         active, the guest's size computed here is within 256 KiB of the
         target (the most it can be off for the 64 grant table frames of most
         domains: a driver with nothing to do), and the driver is seen stuck
         (the memory of its domain does not change for 2 s, and it is still
         active), give the driver something to do, which ends with the key
         cleared. A guest further from its target, or still moving, is pinned
         and waited for as before. Move the target up, which the driver
         reaches by taking memory: 1 MiB above what the guest holds, or as far
         as dynamic_max allows if that is more than 256 KiB, and send the VM at
         that size. Otherwise pin the VM 1 MiB below its target, which the
         driver reaches by giving back memory, wait up to 3 s for it (it acts
         on a new target at once, and retries every second), then pin it at
         its target again, which it reaches by taking back what it gave. A
         guest that could not give back any memory has nothing to do at its
         target again, and its driver stays active, as it would have. *)
      let pin_memory_or_nudge size =
        let state = B.VM.get_state vm in
        let target = state.Vm.memory_target
        and guest =
          Int64.sub state.Vm.memory_actual (B.VM.get_memory_offset vm)
        in
        let mib = 1048576L
        and error =
          262144L
          (* 256 KiB *)
        in
        let stuck () =
          let unchanged = ref false in
          ( try
              B.VM.wait_ballooning ~timeout:2.5 ~stall_timeout:2.
                ~may_end_early:(fun () ->
                  unchanged := true ;
                  true
                )
                t vm
            with Xenopsd_error Ballooning_timeout_before_migration -> ()
          ) ;
          !unchanged && B.VM.balloon_driver_active vm
        in
        if
          (not !migration_settle_balloon_driver)
          || size <> target
          || Int64.abs (Int64.sub guest target) > error
          || (not (B.VM.balloon_driver_active vm))
          || not (stuck ())
        then
          pin_memory size
        else
          let held = Int64.max guest target in
          let above = Int64.min (Int64.add held mib) vm.memory_dynamic_max
          and below = Int64.sub target mib in
          if Int64.sub above held > error then (
            info
              "VM.migrate %s: the balloon driver is stuck at its target %Ld \
               with the guest at %Ld bytes: pinning the VM at %Ld bytes"
              id target guest above ;
            pin_memory above
          ) else if below >= vm.memory_dynamic_min then (
            info
              "VM.migrate %s: the balloon driver is stuck at its target %Ld \
               with the guest at %Ld bytes: pinning the VM at %Ld bytes, then \
               at its target"
              id target guest below ;
            set_pin below ;
            ( try B.VM.wait_ballooning ~timeout:3. t vm
              with Xenopsd_error Ballooning_timeout_before_migration -> ()
            ) ;
            pin_memory size
          ) else
            pin_memory size
      in
      (* Find out the VM's current memory_limit: this will be used to allocate
         memory on the receiver *)
      let memory_state () =
        let state = B.VM.get_state vm in
        info "VM %s has memory_limit = %Ld" id state.Vm.memory_limit ;
        state
      in
      (* Unless migration_balloon_down_first is set, send the VM to another
         host at its current size, and balloon it down only if the destination
         cannot take it at that size. A VM with a vGPU cannot be sent a second
         time (the destination might not accept a new vGPU connection yet): it
         is ballooned down first, as by default. *)
      let balloon_down_on_refusal =
        (not vmm.vmm_localhost_migration)
        && (not !migration_balloon_down_first)
        && VGPU_DB.ids id = []
      in
      (* There's no need to balloon down when doing localhost migration -
         we're not copying any memory in the first place. This would
         likely increase VDI migration time as swap would be engaged.
         Instead change the ballooning target to the current state *)
      let pinned_size () =
        if vmm.vmm_localhost_migration && not !migration_settle_balloon_driver
        then
          (B.VM.get_state vm).memory_actual
        else if vmm.vmm_localhost_migration || balloon_down_on_refusal then (
          (* memory_actual also counts the pages the guest does not see
             (squeezed's memory-offset): a target that includes them is
             above the guest's size, above dynamic_max, even above
             static_max, for a guest at dynamic_max, and the guest could
             never reach it. Use the guest's size, within the dynamic
             range.

             That size is only known within a few pages: squeezed records
             memory-offset once per domain, and the Windows PV drivers later
             give pages back to Xen, outside their balloon, to map new grant
             table frames. Their balloon driver sets control/balloon-active
             when its target changes, and clears it only once it has moved
             its balloon to the target: an inflate that fails, or that it
             finds too slow, as it can for a few pages, leaves it set, and the
             guest then ignores the suspend request of VM_save, which fails
             (CA-259579). So when the guest is within 1 MiB of its target, keep
             that target, which leaves the balloon driver nothing to do; when it
             holds more, which the driver could not or did not yet give back,
             pin the VM 1 MiB above what it holds, which the guest reaches
             by taking memory. *)
          let state = B.VM.get_state vm in
          let target = state.Vm.memory_target
          and guest =
            Int64.sub state.Vm.memory_actual (B.VM.get_memory_offset vm)
          in
          (* How far the guest's size computed here may be from what its
             balloon driver holds, in either direction: the Windows PV
             drivers give Xen one page outside their balloon for each grant
             table frame they add, and similar holes for the shared info page
             or foreign mappings come and go. Grant frames dominate: xenopsd
             gives a domain max(64, 8 * (VIFs + 1) + VBDs + 1) of them, unless
             its platform data sets max_grant_frames: 64 frames (256 KiB) up
             to 6 VIFs, more beyond; 1 MiB covers 256 frames. Beyond this
             slack, a guest at its target would be pinned at its computed size
             and asked to give back at least 256 pages: the driver does not
             find that too slow, but a guest short of memory may not manage
             it, and its driver then stays active, as when it cannot shrink to
             dynamic_min. *)
          let slack =
            1048576L
            (* 1 MiB *)
          in
          let size =
            if guest > Int64.add target slack then
              Int64.add guest slack
            else if guest >= Int64.sub target slack then
              target
            else
              guest
          in
          debug
            "VM.migrate %s: guest at %Ld bytes, target %Ld: pinning at %Ld \
             bytes, within the dynamic range"
            id guest target size ;
          size
          |> Int64.min vm.memory_dynamic_max
          |> Int64.max vm.memory_dynamic_min
        ) else
          vm.memory_dynamic_min
      in
      (* Whether to balloon down and try again if the destination refuses the
         VM, and whether it did. The destination refuses it before any memory
         is sent if it cannot reserve memory_limit for the domain, even after
         squeezing its other VMs. Its VM_receive_memory has then ended,
         leaving the metadata imported above and no domain: it accepts another
         attempt. *)
      let retry_on_refusal = ref false and memory_refused = ref false in
      let with_memory_pinned send_vm =
        if vm.memory_dynamic_min = vm.memory_dynamic_max then
          send_vm (memory_state ())
        else
          let size = pin_memory_or_nudge (pinned_size ()) in
          retry_on_refusal :=
            balloon_down_on_refusal && size > vm.memory_dynamic_min ;
          let state = memory_state () in
          try send_vm state
          with Xenopsd_error _ as e when !memory_refused ->
            Backtrace.is_important e ;
            let give_up fmt =
              Printf.ksprintf
                (fun reason ->
                  error "cannot transmit vm to host: %s (%s)"
                    (Printexc.to_string e) reason ;
                  raise e
                )
                fmt
            in
            info
              "VM.migrate %s: the destination cannot take the VM at %Ld bytes \
               (%s): ballooning it down to dynamic_min %Ld"
              id size (Printexc.to_string e) vm.memory_dynamic_min ;
            ( try ignore (pin_memory vm.memory_dynamic_min : int64) with
            | Xenopsd_error (Cancelled _) as e' ->
                raise e'
            | e' ->
                give_up "cannot balloon down: %s" (Printexc.to_string e')
            ) ;
            let state' = memory_state () in
            if state'.Vm.memory_limit >= state.Vm.memory_limit then
              give_up "the VM did not balloon down" ;
            info "VM.migrate %s: trying again" id ;
            retry_on_refusal := false ;
            send_vm state'
      in
      let url = make_url "/migrate/vm/" new_dest_id in
      let https = Uri.scheme url = Some "https" in
      (* One transport for all the connections of this migration *)
      let tls =
        if https then
          Migrate_connect.transport ~feature_flags_path:!feature_flags_path
        else
          Migrate_connect.Migration_tls.Stunnel
      in
      with_memory_pinned @@ fun state ->
      Migrate_connect.with_open_uri ~verify_cert tls url (fun vm_fd ->
          let module Handshake = Xenops_migrate.Handshake in
          let do_request fd extra_cookies url =
            if not https then Sockopt.set_sock_keepalives fd ;
            let module Request =
              Cohttp.Request.Make (Cohttp_posix_io.Unbuffered_IO) in
            let cookies =
              List.concat
                [
                  [
                    ("instance_id", instance_id)
                  ; ("final_id", id)
                  ; ("dbg", dbg)
                  ; (cookie_mem_migration, cookie_mem_migration_value)
                  ]
                ; ( if compress_memory then
                      [(cookie_mem_compression, cookie_mem_compression_value)]
                    else
                      []
                  )
                ; extra_cookies
                ]
            in
            let headers =
              Cohttp.Header.of_list
                ([
                   Cohttp.Cookie.Cookie_hdr.serialize cookies
                 ; ("Connection", "keep-alive")
                 ; ("User-agent", "xenopsd")
                 ]
                @ traceparent_header_of_task t
                )
            in
            let request =
              Cohttp.Request.make ~meth:`PUT ~version:`HTTP_1_1 ~headers url
            in
            Request.write (fun _ -> ()) request fd
          in
          do_request vm_fd
            [
              ("memory_limit", Int64.to_string state.Vm.memory_limit)
            ; ("memory_total_source", Int64.to_string state.Vm.memory_actual)
            ]
            url ;
          let first_handshake () =
            ( match Handshake.recv vm_fd with
            | Handshake.Success ->
                ()
            | Handshake.Error msg ->
                let e =
                  match
                    Rpcmarshal.unmarshal Errors.error.Rpc.Types.ty
                      (Jsonrpc.of_string msg)
                  with
                  | Ok e ->
                      e
                  | Error _ ->
                      Internal_error msg
                  | exception _ ->
                      Internal_error msg
                in
                ( match e with
                | (Cannot_free_this_much_memory _ | Vms_failed_to_cooperate _)
                  when !retry_on_refusal ->
                    memory_refused := true ;
                    info "VM.migrate: the destination cannot reserve memory: %s"
                      msg
                | _ ->
                    error "cannot transmit vm to host: %s" msg
                ) ;
                raise (Xenopsd_error e)
            ) ;
            debug "VM.migrate: Synchronisation point 1"
          in
          let final_handshake () =
            Handshake.send vm_fd Handshake.Success ;
            debug "VM.migrate: Synchronisation point 3" ;
            match Handshake.recv vm_fd with
            | Success ->
                debug "VM.migrate: Synchronisation point 4"
            | Error msg ->
                (* at this point, the VM has already been transferred to
                   the destination host. even though the destination host
                   failed to respond successfully to our handshake, the VM
                   should still be running correctly *)
                internal_error
                  "VM.migrate: Failed during Synchronisation point 4. msg: %s"
                  msg
          in
          let save ?vgpu_fd () =
            let url = make_url "/migrate/mem/" new_dest_id in
            Migrate_connect.with_open_uri ~verify_cert tls url (fun mem_fd ->
                (* vm_fd: signaling channel, mem_fd: memory stream *)
                do_request mem_fd [] url ;
                Handshake.recv_success mem_fd ;
                debug "VM.migrate: Synchronisation point 1-mem" ;
                Handshake.send vm_fd Handshake.Success ;
                debug "VM.migrate: Synchronisation point 1-mem ACK" ;
                let flags =
                  List.concat
                    [
                      [Live]
                    ; ( if compress_xg then
                          [Compress]
                        else
                          []
                      )
                    ]
                in
                compress mem_fd @@ fun mem_fd ->
                compress_vgpu vgpu_fd @@ fun vgpu_fd ->
                perform_atomics
                  [
                    VM_save (id, flags, FD mem_fd, vgpu_fd)
                  ; VM_rename (id, new_src_id, Pre_migration)
                  ]
                  t ;
                range_pinned := false ;
                debug "VM.migrate: Synchronisation point 2"
            )
          in
          (* If we have a vGPU, kick off its migration process before starting
             the main VM migration sequence. *)
          match VGPU_DB.ids id with
          | [] ->
              first_handshake () ; save () ; final_handshake ()
          | (_vm_id, dev_id) :: _ ->
              let url =
                make_url "/migrate/vgpu/"
                  (VGPU_DB.string_of_id (new_dest_id, dev_id))
              in
              Migrate_connect.with_open_uri ~verify_cert tls url (fun vgpu_fd ->
                  if not https then Sockopt.set_sock_keepalives vgpu_fd ;
                  do_request vgpu_fd [(cookie_vgpu_migration, "")] url ;
                  Handshake.recv_success vgpu_fd ;
                  debug "VM.migrate: Synchronisation point 1-vgpu" ;
                  Handshake.send vm_fd Handshake.Success ;
                  debug "VM.migrate: Synchronisation point 1-vgpu ACK" ;
                  first_handshake () ;
                  save ~vgpu_fd:(FD vgpu_fd) ()
              ) ;
              final_handshake ()
      ) ;
      (* cleanup tmp src VM *)
      let atomics =
        [
          VM_hook_script_stable
            ( id
            , Xenops_hooks.VM_pre_destroy
            , Xenops_hooks.reason__suspend
            , new_src_id
            )
        ]
        @ atomics_of_operation (VM_shutdown (new_src_id, None))
        @ [
            VM_hook_script_stable
              ( id
              , Xenops_hooks.VM_post_destroy
              , Xenops_hooks.reason__suspend
              , new_src_id
              )
          ; VM_remove new_src_id
          ]
      in
      perform_atomics atomics t
  | VM_receive_memory
      {
        vmr_id= id
      ; vmr_final_id= final_id
      ; vmr_memory_limit= memory_limit
      ; vmr_memory_total_source= memory_total_source
      ; vmr_socket= s
      ; vmr_handshake= handshake
      ; vmr_compressed
      } -> (
      let decompress =
        match vmr_compressed with
        | true ->
            Zstd.Fast.decompress_passive
        | false ->
            fun fd fn -> fn fd
      in
      let decompress_vgpu vgpu_info f =
        match vgpu_info with
        | Some info when vmr_compressed ->
            decompress info.vgpu_fd (fun fd -> f (Some (FD fd)))
        | Some info ->
            f (Some (FD info.vgpu_fd))
        | None ->
            f None
      in

      if final_id <> id then
        (* Note: In the localhost case, there are necessarily two worker
           threads operating on the same VM. The first one is using tag
           xxxxxxxxxxxx-xxxx-xxxx-xxxx-xxxxxxxxx and has tag
           xxxxxxxxxxxx-xxxx-xxxx-xxxx-00000000 aliased to it (so actions
           being queued against either will get queued on that worker thread).
           The second worker thread has just started up at this point and has
           tag xxxxxxxxxxxx-xxxx-xxxx-xxxx-00000001. The following line will
           add a new alias of the original id to this second worker thread so
           we end up with a situation where there are two worker threads that
           can conceivably queue actions related to the original uuid
           xxxxxxxxxxxx-xxxx-xxxx-xxxx-xxxxxxxx. However, the alias is always
           resolved first and hence in practice any further actions related to
           the real uuid will be queued up on this worker thread's queue. *)
        Redirector.alias ~tag:id ~alias:final_id ;
      debug "VM.receive_memory: %s (compressed=%b)" id vmr_compressed ;
      Sockopt.set_sock_keepalives s ;
      let open Xenops_migrate in
      (* set up the destination domain *)
      debug "VM.receive_memory: creating domain and restoring VIFs" ;
      finally
        (fun () ->
          (* If we have a vGPU, wait for the vgpu-1 ACK, which indicates that
             the vgpu_receiver_sync entry for this vm id has already been
             initialised by the parallel receive_vgpu thread in this receiving
             host *)
          ( match VGPU_DB.ids id with
          | [] ->
              ()
          | _ ->
              Handshake.recv_success s ;
              debug "VM.receive_memory: Synchronisation point 1-vgpu ACK"
              (* After this point, vgpu_receiver_sync is initialised by the
                 corresponding receive_vgpu thread and therefore can be used
                 by this VM_receive_memory thread *)
          ) ;
          ( try
              let no_sharept = VGPU_DB.vgpus id |> List.exists is_no_sharept in
              debug "VM %s no_sharept=%b (%s)" id no_sharept __LOC__ ;
              (* If plug is split into activate and attach, we could attach
                 early so that it is outside of the VM downtime (if the SM
                 supports this) *)
              let early_attach =
                parallel_map "VBDs.set_active_and_attach" ~id (VBD_DB.vbds id)
                  (fun vbd ->
                    if
                      (not !xenopsd_vbd_plug_unplug_legacy)
                      && vbd.Vbd.can_attach_early
                    then
                      serial "VBD.set_active_and_attach" ~id
                        [
                          VBD_set_active (vbd.Vbd.id, true)
                        ; VBD_attach vbd.Vbd.id
                        ]
                    else
                      []
                )
              in
              perform_atomics
                ([
                   VM_create
                     ( id
                     , Some (memory_limit, memory_total_source)
                     , Some final_id
                     , no_sharept
                     )
                 ]
                (* Perform as many operations as possible on the destination
                   domain before pausing the original domain *)
                @ atomics_of_operation (VM_restore_vifs id)
                @ early_attach
                )
                t ;
              Handshake.send s Handshake.Success
            with e ->
              Backtrace.is_important e ;
              let msg =
                match e with
                | Xenopsd_error error ->
                    Rpcmarshal.marshal Errors.error.Rpc.Types.ty error
                    |> Jsonrpc.to_string
                | _ ->
                    Printexc.to_string e
              in
              Handshake.send s (Handshake.Error msg) ;
              raise e
          ) ;
          debug "VM.receive_memory: Synchronisation point 1" ;
          debug "VM.receive_memory: restoring VM" ;
          try
            (* Check if there is a separate vGPU data channel *)
            let vgpu_info =
              with_lock vgpu_receiver_sync_m (fun () ->
                  Hashtbl.find_opt vgpu_receiver_sync id
              )
            in
            let pcis = PCI_DB.pcis id |> pci_plug_order in
            let receive_mem_fd id s =
              debug "VM.receive_memory: using new handshake protocol for VM %s"
                id ;
              Handshake.recv_success s ;
              debug "VM.receive_memory: Synchronisation point 1-mem ACK" ;
              with_lock mem_receiver_sync_m @@ fun () ->
              match Hashtbl.find_opt mem_receiver_sync id with
              | Some fd ->
                  fd.mem_fd
              | None ->
                  error
                    "VM.receive_memory: Failed to receive FD for VM memory \
                     (id=%s)"
                    id ;
                  failwith __FUNCTION__
            in
            let vgpu_start_operations () =
              match VGPU_DB.ids id with
              | [] ->
                  []
              | vgpus ->
                  let vgpus' = VGPU_DB.vgpus id in
                  let pcis_sriov = List.filter (is_nvidia_sriov vgpus') pcis in
                  List.concat
                    [
                      dequarantine_ops vgpus'
                    ; List.map
                        (fun pci -> PCI_plug (pci.Pci.id, false))
                        pcis_sriov
                    ; [VGPU_start (vgpus, true)]
                    ]
            in
            let mem_fd =
              match handshake with
              | Some _ ->
                  receive_mem_fd id s (* new handshake protocol *)
              | None ->
                  s
              (* receiving memory on this connection *)
            in
            Sockopt.set_sock_keepalives mem_fd ;
            decompress mem_fd @@ fun mem_fd ->
            decompress_vgpu vgpu_info @@ fun vgpu_info ->
            perform_atomics
              (List.concat
                 [
                   vgpu_start_operations ()
                 ; [VM_restore (id, FD mem_fd, vgpu_info)]
                 ]
              )
              t ;
            debug "VM.receive_memory: restore complete"
          with e ->
            Backtrace.is_important e ;
            Debug.log_backtrace e (Backtrace.get e) ;
            debug "Caught %s during VM_restore: cleaning up VM state"
              (Printexc.to_string e) ;
            perform_atomics [VM_destroy id; VM_remove id] t
        )
        (fun () ->
          (* Inform the vgpu and mem handler threads we are done *)
          let vgpu_info =
            with_lock vgpu_receiver_sync_m (fun () ->
                Hashtbl.find_opt vgpu_receiver_sync id
            )
          in
          let mem_info =
            with_lock mem_receiver_sync_m (fun () ->
                Hashtbl.find_opt mem_receiver_sync id
            )
          in
          Option.iter
            (fun x -> Event.send x.vgpu_channel () |> Event.sync)
            vgpu_info ;
          Option.iter
            (fun x -> Event.send x.mem_channel () |> Event.sync)
            mem_info
        ) ;
      debug "VM.receive_memory: Synchronisation point 2" ;
      try
        (* Receive the all-clear to unpause *)
        Handshake.recv_success s ;
        debug "VM.receive_memory: Synchronisation point 3" ;
        if final_id <> id then (
          debug "VM.receive_memory: Renaming domain" ;
          perform_atomics [VM_rename (id, final_id, Post_migration)] t
        ) ;
        debug "VM.receive_memory: restoring remaining devices and unpausing" ;
        perform_atomics
          (atomics_of_operation (VM_restore_devices (final_id, true))
          @ [
              VM_unpause final_id
            ; VM_set_domain_action_request (final_id, None)
            ; VM_hook_script
                ( final_id
                , Xenops_hooks.VM_post_migrate
                , Xenops_hooks.reason__migrate_dest
                )
            ]
          )
          t ;
        with_tracing ~task:t ~name:"VM_migrate_downtime_end" Fun.id ;
        Handshake.send s Handshake.Success ;
        debug "VM.receive_memory: Synchronisation point 4"
      with e ->
        finally
          (fun () ->
            Backtrace.is_important e ;
            Debug.log_backtrace e (Backtrace.get e) ;
            debug "Caught %s: cleaning up VM state" (Printexc.to_string e) ;
            perform_atomics
              (atomics_of_operation (VM_shutdown (id, None)) @ [VM_remove id])
              t
          )
          (fun () -> Handshake.send s (Handshake.Error (Printexc.to_string e)))
    )
  | VM_check_state id ->
      let vm = VM_DB.read_exn id in
      let state = B.VM.get_state vm in
      let run_time = Unix.gettimeofday () -. state.Vm.last_start_time in
      let actions =
        match B.VM.get_domain_action_request vm with
        | Some Needs_reboot ->
            vm.Vm.on_reboot
        | Some Needs_poweroff ->
            vm.Vm.on_shutdown
        | Some Needs_crashdump ->
            (* A VM which crashes too quickly should be shutdown *)
            if run_time < 120. then (
              warn
                "VM %s crashed too quickly after start (%.2f seconds); \
                 shutting down"
                id run_time ;
              vm.Vm.on_crash
              |> List.map (function Vm.Start -> Vm.Shutdown | other -> other)
            ) else
              vm.Vm.on_crash
        | Some Needs_suspend ->
            warn "VM %s has unexpectedly suspended" id ;
            [Vm.Shutdown]
        | Some Needs_softreset ->
            vm.Vm.on_softreboot
        | None ->
            debug "VM %s is not requesting any attention" id ;
            []
      in
      let operations_of_action = function
        | Vm.Coredump ->
            []
        | Vm.Shutdown ->
            [VM_shutdown (id, None)]
        | Vm.Start ->
            let delay =
              if run_time < B.VM.minimum_reboot_delay then (
                debug "VM %s rebooted too quickly; inserting delay" id ;
                [Atomic (VM_delay (id, 15.))]
              ) else
                []
            in
            delay @ [VM_reboot (id, None)]
        | Vm.Pause ->
            [Atomic (VM_pause id)]
        | Vm.Softreboot ->
            [Atomic (VM_softreboot id)]
      in
      let operations = List.concat_map operations_of_action actions in
      List.iter (fun x -> perform_exn x t) operations ;
      VM_DB.signal id
  | PCI_check_state id ->
      debug "PCI.check_state %s" (PCI_DB.string_of_id id) ;
      let vif_t = PCI_DB.read_exn id in
      let vm_state = B.VM.get_state (VM_DB.read_exn (PCI_DB.vm_of id)) in
      let request =
        if vm_state.Vm.power_state = Running || vm_state.Vm.power_state = Paused
        then
          B.PCI.get_device_action_request (VIF_DB.vm_of id) vif_t
        else
          Some Needs_unplug
      in
      let operations_of_request = function
        | Needs_unplug ->
            Some (Atomic (PCI_unplug id))
        | Needs_set_qos ->
            None
      in
      let operations =
        List.filter_map operations_of_request (Option.to_list request)
      in
      List.iter (fun x -> perform_exn x t) operations
  | VBD_check_state id ->
      debug "VBD.check_state %s" (VBD_DB.string_of_id id) ;
      let vbd_t = VBD_DB.read_exn id in
      let vm_state = B.VM.get_state (VM_DB.read_exn (VBD_DB.vm_of id)) in
      let request =
        if vm_state.Vm.power_state = Running || vm_state.Vm.power_state = Paused
        then
          B.VBD.get_device_action_request (VBD_DB.vm_of id) vbd_t
        else (
          debug "VM %s is not running: VBD_unplug needed" (VBD_DB.vm_of id) ;
          Some Needs_unplug
        )
      in
      let operations_of_request = function
        | Needs_unplug ->
            Some (Atomic (VBD_unplug (id, true)))
        | Needs_set_qos ->
            Some (Atomic (VBD_set_qos id))
      in
      let operations =
        List.filter_map operations_of_request (Option.to_list request)
      in
      List.iter (fun x -> perform_exn x t) operations ;
      (* Needed (eg) to reflect a spontaneously-ejected CD *)
      VBD_DB.signal id
  | VIF_check_state id ->
      debug "VIF.check_state %s" (VIF_DB.string_of_id id) ;
      let vif_t = VIF_DB.read_exn id in
      let vm_state = B.VM.get_state (VM_DB.read_exn (VIF_DB.vm_of id)) in
      let request =
        if vm_state.Vm.power_state = Running || vm_state.Vm.power_state = Paused
        then
          B.VIF.get_device_action_request (VIF_DB.vm_of id) vif_t
        else
          Some Needs_unplug
      in
      let operations_of_request = function
        | Needs_unplug ->
            Some (Atomic (VIF_unplug (id, true)))
        | Needs_set_qos ->
            None
      in
      let operations =
        List.filter_map operations_of_request (Option.to_list request)
      in
      List.iter (fun x -> perform_exn x t) operations
  | VUSB_check_state id ->
      debug "VUSB.check_state %s" (VUSB_DB.string_of_id id) ;
      let vusb_t = VUSB_DB.read_exn id in
      let vm_state = B.VM.get_state (VM_DB.read_exn (VUSB_DB.vm_of id)) in
      let request =
        if vm_state.Vm.power_state = Running || vm_state.Vm.power_state = Paused
        then
          B.VUSB.get_device_action_request (VUSB_DB.vm_of id) vusb_t
        else (
          debug "VM %s is not running: VUSB_unplug needed" (VUSB_DB.vm_of id) ;
          Some Needs_unplug
        )
      in
      let operations_of_request = function
        | Needs_unplug ->
            Some (Atomic (VUSB_unplug id))
        | Needs_set_qos ->
            None
      in
      let operations =
        List.filter_map operations_of_request (Option.to_list request)
      in
      List.iter (fun x -> perform_exn x t) operations ;
      VUSB_DB.signal id
  | Atomic op ->
      let progress_callback = progress_callback 0. 1. t in
      perform_atomic ~progress_callback ?result op t

and verify_power_state op =
  let module B = (val get_backend () : S) in
  let assert_power_state_is vm_id expected =
    let power = (B.VM.get_state (VM_DB.read_exn vm_id)).Vm.power_state in
    if not (List.mem power expected) then
      let expected' =
        match expected with x :: _ -> x | [] -> failwith "Expectation missing"
      in
      raise (Xenopsd_error (Bad_power_state (power, expected')))
  in
  match op with
  | VM_start (id, _) ->
      assert_power_state_is id [Halted]
  | VM_reboot (id, _) ->
      assert_power_state_is id [Running; Paused]
  | VM_resume (id, _) ->
      (* We also accept Halted here: when resuming a pre-Lima VM, the
         suspend_memory_bytes field in the internal state is always 0, causing
         B.VM.get_state to return Halted. *)
      assert_power_state_is id [Suspended; Halted]
  | _ ->
      ()

and perform ?subtask ?result (op : operation) (t : Xenops_task.task_handle) :
    unit =
  let one op =
    verify_power_state op ;
    try perform_exn ?result op t
    with e ->
      Backtrace.is_important e ;
      info "Caught %s executing %s: triggering cleanup actions"
        (Printexc.to_string e) (string_of_operation op) ;
      ( try trigger_cleanup_after_failure op t
        with e ->
          Backtrace.is_important e ;
          error "Triggering cleanup actions failed: %s" (Printexc.to_string e)
      ) ;
      raise e
  in
  match subtask with
  | None ->
      one op
  | Some name ->
      Xenops_task.with_subtask t name (fun () -> one op)

let uses_mxgpu id =
  List.exists
    (fun vgpu_id ->
      let vgpu = VGPU_DB.read_exn vgpu_id in
      match vgpu.Vgpu.implementation with Vgpu.MxGPU _ -> true | _ -> false
    )
    (VGPU_DB.ids id)

let queue_operation_int ?traceparent ?(redirector = Redirector.default) dbg id
    op =
  let task =
    Xenops_task.add ?traceparent tasks dbg
      (let r = ref None in
       fun t -> perform ~result:r op t ; !r
      )
  in
  let tag =
    if uses_mxgpu id then
      "mxgpu"
    else
      id
  in
  Redirector.push redirector tag (op, task) ;
  task

let queue_operation ?traceparent ?redirector dbg id op =
  let task = queue_operation_int ?traceparent ?redirector dbg id op in
  Xenops_task.id_of_handle task

let queue_operation_and_wait dbg id op =
  let from = Updates.last_id dbg updates in
  let task = queue_operation_int dbg id op in
  let task_id = Xenops_task.id_of_handle task in
  event_wait updates task ~from 1200.0 (is_task task_id) task_ended |> ignore ;
  task

module PCI = struct
  open Pci
  module DB = PCI_DB

  let string_of_id (a, b) = a ^ "." ^ b

  let add _ dbg x = Debug.with_thread_associated dbg (fun () -> DB.add' x) ()

  let remove _ dbg id =
    Debug.with_thread_associated dbg (fun () -> DB.remove' id) ()

  let stat' id =
    debug "PCI.stat %s" (string_of_id id) ;
    let module B = (val get_backend () : S) in
    let pci_t = PCI_DB.read_exn id in
    let state = B.PCI.get_state (DB.vm_of id) pci_t in
    (pci_t, state)

  let stat _ dbg id = Debug.with_thread_associated dbg (fun () -> stat' id) ()

  let list _ dbg vm =
    Debug.with_thread_associated dbg
      (fun () -> debug "PCI.list %s" vm ; DB.list vm)
      ()

  let dequarantine _ dbg (pci_addr : Pci.address) =
    let module B = (val get_backend () : S) in
    let f () =
      debug "PCI.dequarantine %s" (string_of_address pci_addr) ;
      B.PCI.dequarantine pci_addr
    in
    Debug.with_thread_associated dbg f ()
end

module VGPU = struct
  module DB = VGPU_DB

  let string_of_id (a, b) = a ^ "." ^ b

  let add _ dbg x = Debug.with_thread_associated dbg (fun () -> DB.add' x) ()

  let remove _ dbg x =
    Debug.with_thread_associated dbg (fun () -> DB.remove' x) ()

  let stat' id =
    debug "VGPU.stat %s" (string_of_id id) ;
    let module B = (val get_backend () : S) in
    let vgpu_t = VGPU_DB.read_exn id in
    let state = B.VGPU.get_state (DB.vm_of id) vgpu_t in
    (vgpu_t, state)

  let stat _ dbg id = Debug.with_thread_associated dbg (fun () -> stat' id) ()

  let list _ dbg vm =
    Debug.with_thread_associated dbg
      (fun () -> debug "VGPU.list %s" vm ; DB.list vm)
      ()
end

module VUSB = struct
  module DB = VUSB_DB

  let string_of_id (a, b) = a ^ "." ^ b

  let add _ dbg x = Debug.with_thread_associated dbg (fun () -> DB.add' x) ()

  let plug _ dbg id = queue_operation dbg (DB.vm_of id) (Atomic (VUSB_plug id))

  let unplug _ dbg id =
    queue_operation dbg (DB.vm_of id) (Atomic (VUSB_unplug id))

  let remove _ dbg id =
    Debug.with_thread_associated dbg (fun () -> DB.remove' id) ()

  let stat' id =
    debug "VUSB.stat %s" (string_of_id id) ;
    let module B = (val get_backend () : S) in
    let vusb_t = VUSB_DB.read_exn id in
    let state = B.VUSB.get_state (DB.vm_of id) vusb_t in
    (vusb_t, state)

  let stat _ dbg id = Debug.with_thread_associated dbg (fun () -> stat' id) ()

  let list _ dbg vm =
    Debug.with_thread_associated dbg
      (fun () -> debug "VUSB.list %s" vm ; DB.list vm)
      ()
end

module VBD = struct
  module DB = VBD_DB

  let string_of_id (a, b) = a ^ "." ^ b

  let add _ dbg x = Debug.with_thread_associated dbg (fun () -> DB.add' x) ()

  let plug _ dbg id = queue_operation dbg (DB.vm_of id) (VBD_hotplug id)

  let unplug _ dbg id force =
    queue_operation dbg (DB.vm_of id) (VBD_hotunplug (id, force))

  let insert _ dbg id disk =
    queue_operation dbg (DB.vm_of id) (Atomic (VBD_insert (id, disk)))

  let eject _ dbg id = queue_operation dbg (DB.vm_of id) (Atomic (VBD_eject id))

  let remove _ dbg id =
    Debug.with_thread_associated dbg (fun () -> DB.remove' id) ()

  let stat' id =
    debug "VBD.stat %s" (string_of_id id) ;
    let module B = (val get_backend () : S) in
    let vbd_t = VBD_DB.read_exn id in
    let state = B.VBD.get_state (DB.vm_of id) vbd_t in
    (vbd_t, state)

  let stat _ dbg id = Debug.with_thread_associated dbg (fun () -> stat' id) ()

  let list _ dbg vm =
    Debug.with_thread_associated dbg
      (fun () -> debug "VBD.list %s" vm ; DB.list vm)
      ()
end

module VIF = struct
  module DB = VIF_DB

  let string_of_id (a, b) = a ^ "." ^ b

  let add _ dbg x = Debug.with_thread_associated dbg (fun () -> DB.add' x) ()

  let plug _ dbg id = queue_operation dbg (DB.vm_of id) (VIF_hotplug id)

  let unplug _ dbg id force =
    queue_operation dbg (DB.vm_of id) (VIF_hotunplug (id, force))

  let move _ dbg id network =
    queue_operation dbg (DB.vm_of id) (Atomic (VIF_move (id, network)))

  let set_carrier _ dbg id carrier =
    queue_operation dbg (DB.vm_of id) (Atomic (VIF_set_carrier (id, carrier)))

  let set_locking_mode _ dbg id mode =
    queue_operation dbg (DB.vm_of id) (Atomic (VIF_set_locking_mode (id, mode)))

  let set_pvs_proxy _ dbg id proxy =
    queue_operation dbg (DB.vm_of id) (Atomic (VIF_set_pvs_proxy (id, proxy)))

  let set_ipv4_configuration _ dbg id ipv4_configuration =
    queue_operation dbg (DB.vm_of id)
      (Atomic (VIF_set_ipv4_configuration (id, ipv4_configuration)))

  let set_ipv6_configuration _ dbg id ipv6_configuration =
    queue_operation dbg (DB.vm_of id)
      (Atomic (VIF_set_ipv6_configuration (id, ipv6_configuration)))

  let set_trunks _ dbg id trunks =
    queue_operation dbg (DB.vm_of id) (Atomic (VIF_set_trunks (id, trunks)))

  let remove _ dbg id =
    Debug.with_thread_associated dbg (fun () -> DB.remove' id) ()

  let stat' id =
    debug "VIF.stat %s" (string_of_id id) ;
    let module B = (val get_backend () : S) in
    let vif_t = VIF_DB.read_exn id in
    let state = B.VIF.get_state (DB.vm_of id) vif_t in
    (vif_t, state)

  let stat _ dbg id = Debug.with_thread_associated dbg (fun () -> stat' id) ()

  let list _ dbg vm =
    Debug.with_thread_associated dbg
      (fun () -> debug "VIF.list %s" vm ; DB.list vm)
      ()
end

let default_numa_affinity_policy = ref Xenops_interface.Host.Best_effort

let numa_placement = ref !default_numa_affinity_policy

type affinity = Soft | Hard

let string_of_numa_affinity_policy =
  let open Xenops_interface.Host in
  function
  | Any ->
      "any"
  | Best_effort ->
      "best-effort"
  | Best_effort_hard ->
      "best-effort-hard"
  | Prio_mem_only ->
      "prio-mem-only"

let affinity_of_numa_affinity_policy =
  let open Xenops_interface.Host in
  function
  | Any | Best_effort | Prio_mem_only ->
      Soft
  | Best_effort_hard ->
      Hard

let cores_of_numa_affinity_policy policy ~vcpus =
  let open Xenops_interface.Host in
  match policy with Any | Prio_mem_only -> 0 | _ -> vcpus

module HOST = struct
  let stat _ dbg =
    Debug.with_thread_associated dbg
      (fun () ->
        debug "HOST.stat" ;
        let module B = (val get_backend () : S) in
        B.HOST.stat ()
      )
      ()

  let set_numa_affinity_policy _ dbg =
    Debug.with_thread_associated dbg @@ fun policy ->
    debug "HOST.set_numa_affinity_policy" ;
    match policy with
    | None ->
        info "Enforcing default NUMA affinity policy (%s)"
          (string_of_numa_affinity_policy !default_numa_affinity_policy) ;
        numa_placement := !default_numa_affinity_policy
    | Some p ->
        info "Enforcing '%s' NUMA affinity policy"
          (string_of_numa_affinity_policy p) ;
        numa_placement := p

  let get_console_data _ dbg =
    Debug.with_thread_associated dbg
      (fun () ->
        debug "HOST.get_console_data" ;
        let module B = (val get_backend () : S) in
        B.HOST.get_console_data ()
      )
      ()

  let get_total_memory_mib _ dbg =
    Debug.with_thread_associated dbg
      (fun () ->
        debug "HOST.get_total_memory_mib" ;
        let module B = (val get_backend () : S) in
        B.HOST.get_total_memory_mib ()
      )
      ()

  let send_debug_keys _ dbg keys =
    Debug.with_thread_associated dbg
      (fun () ->
        debug "HOST.send_debug_keys %s" keys ;
        let module B = (val get_backend () : S) in
        B.HOST.send_debug_keys keys
      )
      ()

  let set_worker_pool_size _ dbg size =
    Debug.with_thread_associated dbg
      (fun () ->
        debug "HOST.set_worker_pool_size %d" size ;
        WorkerPool.set_size size
      )
      ()

  let update_guest_agent_features _ dbg features =
    Debug.with_thread_associated dbg
      (fun () ->
        debug "HOST.update_guest_agent_features %s"
          (Rpc.Enum (List.map (rpc_of Host.guest_agent_feature) features)
          |> Jsonrpc.to_string
          ) ;
        let module B = (val get_backend () : S) in
        B.HOST.update_guest_agent_features features
      )
      ()

  let combine_cpu_policies _ dbg policy1 policy2 =
    Debug.with_thread_associated dbg
      (fun () ->
        debug "HOST.combine_cpu_policies %s %s"
          (CPU_policy.to_string policy1)
          (CPU_policy.to_string policy2) ;
        let module B = (val get_backend () : S) in
        B.HOST.combine_cpu_policies policy1 policy2
      )
      ()

  let is_compatible _ dbg vm_policy host_policy =
    Debug.with_thread_associated dbg
      (fun () ->
        debug "HOST.is_compatible %s %s"
          (CPU_policy.to_string vm_policy)
          (CPU_policy.to_string host_policy) ;
        let module B = (val get_backend () : S) in
        B.HOST.is_compatible vm_policy host_policy
      )
      ()
end

module VM = struct
  module DB = VM_DB

  let add _ dbg x =
    Debug_info.with_dbg ~with_thread:true ~name:__FUNCTION__ ~dbg @@ fun _ ->
    DB.add' x

  let rename _ dbg id1 id2 when' =
    queue_operation dbg id1 (Atomic (VM_rename (id1, id2, when')))

  let remove _ dbg id =
    let task = queue_operation_and_wait dbg id (Atomic (VM_remove id)) in
    let task_id = Xenops_task.id_of_handle task in
    match Xenops_task.get_state task with
    | Task.Completed _ ->
        TASK.destroy' task_id
    | Task.Failed e ->
        TASK.destroy' task_id ;
        let e =
          match Rpcmarshal.unmarshal Errors.error.Rpc.Types.ty e with
          | Ok e ->
              Xenopsd_error e
          | Error (`Msg m) ->
              internal_error "Error unmarshalling error: %s" m
        in
        raise e
    | Task.Pending _ ->
        error "VM.remove: queue_operation_and_wait returned a pending task" ;
        Xenops_task.cancel task ;
        raise (Xenopsd_error (Cancelled task_id))

  let stat' x =
    debug "VM.stat %s" x ;
    let module B = (val get_backend () : S) in
    let vm_t = VM_DB.read_exn x in
    let state = B.VM.get_state vm_t in
    (* If we're rebooting the VM then keep the power state running *)
    let state =
      if is_rebooting x then
        {state with Vm.power_state= Running}
      else
        state
    in
    (vm_t, state)

  let stat _ dbg id =
    Debug_info.with_dbg ~with_thread:true ~name:__FUNCTION__ ~dbg @@ fun _ ->
    stat' id

  let exists _ dbg id =
    Debug_info.with_dbg ~name:__FUNCTION__ ~dbg @@ fun _ ->
    match DB.read id with Some _ -> true | None -> false

  let list _ dbg () =
    Debug_info.with_dbg ~with_thread:true ~name:__FUNCTION__ ~dbg @@ fun _ ->
    DB.list ()

  let create _ dbg id =
    let no_sharept = false in
    queue_operation dbg id (Atomic (VM_create (id, None, None, no_sharept)))

  let build _ dbg id force =
    queue_operation dbg id (Atomic (VM_build (id, force)))

  let create_device_model _ dbg id save_state =
    queue_operation dbg id (Atomic (VM_create_device_model (id, save_state)))

  let destroy _ dbg id = queue_operation dbg id (Atomic (VM_destroy id))

  let pause _ dbg id = queue_operation dbg id (Atomic (VM_pause id))

  let unpause _ dbg id = queue_operation dbg id (Atomic (VM_unpause id))

  let request_rdp _ dbg id enabled =
    queue_operation dbg id (Atomic (VM_request_rdp (id, enabled)))

  let run_script _ dbg id script =
    queue_operation dbg id (Atomic (VM_run_script (id, script)))

  let set_xsdata _ dbg id xsdata =
    queue_operation dbg id (Atomic (VM_set_xsdata (id, xsdata)))

  let set_vcpus _ dbg id n =
    queue_operation dbg id (Atomic (VM_set_vcpus (id, n)))

  let set_shadow_multiplier _ dbg id n =
    queue_operation dbg id (Atomic (VM_set_shadow_multiplier (id, n)))

  let set_memory_dynamic_range _ dbg id min max =
    queue_operation dbg id (Atomic (VM_set_memory_dynamic_range (id, min, max)))

  let delay _ dbg id t = queue_operation dbg id (Atomic (VM_delay (id, t)))

  let start _ dbg id force = queue_operation dbg id (VM_start (id, force))

  let shutdown _ dbg id timeout =
    queue_operation dbg id (VM_poweroff (id, timeout))

  let reboot _ dbg id timeout = queue_operation dbg id (VM_reboot (id, timeout))

  let suspend _ dbg id disk = queue_operation dbg id (VM_suspend (id, Disk disk))

  let resume _ dbg id disk = queue_operation dbg id (VM_resume (id, Disk disk))

  let fast_resume _ dbg id = queue_operation dbg id (Atomic (VM_fast_resume id))

  let s3suspend _ dbg id = queue_operation dbg id (Atomic (VM_s3suspend id))

  let s3resume _ dbg id = queue_operation dbg id (Atomic (VM_s3resume id))

  let migrate _context dbg id vmm_vdi_map vmm_vif_map vmm_vgpu_pci_map vmm_url
      (compress : bool) (verify_dest : bool) (localhost_migration : bool) =
    let tmp_uuid_of uuid ~kind =
      Printf.sprintf "%s00000000000%c" (String.sub uuid 0 24)
        (match kind with `dest -> '1' | `src -> '0')
    in
    queue_operation dbg id
      (VM_migrate
         {
           vmm_id= id
         ; vmm_vdi_map
         ; vmm_vif_map
         ; vmm_vgpu_pci_map
         ; vmm_url
         ; vmm_tmp_src_id= tmp_uuid_of id ~kind:`src
         ; vmm_tmp_dest_id= tmp_uuid_of id ~kind:`dest
         ; vmm_compress= compress
         ; vmm_compressor= compressor ()
         ; vmm_verify_dest= verify_dest
         ; vmm_localhost_migration= localhost_migration
         }
      )

  let migrate_receive_memory _ _ _ _ _ _ = failwith "Unimplemented"

  let get_compression cookies =
    let key = cookie_mem_compression in
    match List.assoc_opt key cookies with Some _ -> true | _ -> false

  let not_found_response =
    let headers = Cohttp.Header.of_list [("User-agent", "xenopsd")] in
    Cohttp.Response.make ~version:`HTTP_1_1 ~status:`Not_found ~headers ()

  let receive_memory uri cookies traceparent s context : unit =
    let module Response = Cohttp.Response.Make (Cohttp_posix_io.Unbuffered_IO) in
    let dbg = List.assoc "dbg" cookies in
    let memory_limit = List.assoc "memory_limit" cookies |> Int64.of_string in
    let memory_total_source =
      List.assoc_opt "memory_total_source" cookies |> Option.map Int64.of_string
    in
    let handshake = List.assoc_opt cookie_mem_migration cookies in
    let compressed_memory = get_compression cookies in
    Debug.with_thread_associated dbg
      (fun () ->
        debug "traceparent: %s" (Option.value ~default:"(none)" traceparent) ;
        let id, final_id =
          (* The URI is /service/xenops/memory/id *)
          let bits = Astring.String.cuts ~sep:"/" (Uri.path_unencoded uri) in
          let id = bits |> List.rev |> List.hd in
          let final_id =
            match List.assoc_opt "final_id" cookies with
            | Some x ->
                x
            | None ->
                id
          in
          debug "VM.receive_memory id = %s, final_id=%s" id final_id ;
          (id, final_id)
        in
        match context.transferred_fd with
        | Some transferred_fd ->
            let op =
              VM_receive_memory
                {
                  vmr_id= id
                ; vmr_final_id= final_id
                ; vmr_memory_limit= memory_limit
                ; vmr_socket= transferred_fd
                ; vmr_handshake= handshake
                ; vmr_compressed= compressed_memory
                ; vmr_memory_total_source= memory_total_source
                }
            in
            let task =
              Some
                (queue_operation ?traceparent
                   ~redirector:Redirector.receive_memory_queues dbg id op
                )
            in
            Option.iter
              (fun t -> t |> Xenops_client.wait_for_task dbg |> ignore)
              task
        | None ->
            Response.write (fun _ -> ()) not_found_response s
      )
      ()

  (* This is modelled closely on receive_memory and there is significant scope
     for refactoring. *)
  let receive_vgpu uri cookies _traceparent s context : unit =
    let module Response = Cohttp.Response.Make (Cohttp_posix_io.Unbuffered_IO) in
    let dbg = List.assoc "dbg" cookies in
    Debug.with_thread_associated dbg
      (fun () ->
        let vgpu_id =
          (* The URI is /service/xenops/migrate-vgpu/id *)
          let path = Uri.path_unencoded uri in
          let bits = Astring.String.cut ~sep:"/" ~rev:true path in
          let vgpu_id_str =
            match bits with
            | Some (_, vgpu_id_str) ->
                vgpu_id_str
            | None ->
                internal_error "Could not retrieve vgpu id from path %s" path
          in
          let vgpu_id = VGPU_DB.id_of_string vgpu_id_str in
          debug "VM.receive_vgpu vgpu_id_str = %s" vgpu_id_str ;
          vgpu_id
        in
        let vm_id = VGPU_DB.vm_of vgpu_id in
        match context.transferred_fd with
        | Some transferred_fd ->
            (* prevent vgpu-migration from pre-Jura to Jura and later *)
            if not (List.mem_assoc cookie_vgpu_migration cookies) then (
              (* only Jura and later hosts send this cookie; fail the migration
                 from pre-Jura hosts *)
              let msg =
                Printf.sprintf
                  "VM.migrate: version of sending host incompatible with \
                   receiving host: no cookie %s"
                  cookie_vgpu_migration
              in
              Xenops_migrate.(
                Handshake.send transferred_fd (Handshake.Error msg)
              ) ;
              debug "VM.receive_vgpu: Synchronisation point 1-vgpu ERR %s" msg ;
              raise (Xenopsd_error (Internal_error msg))
            ) ;
            debug "VM.receive_vgpu: passed fd %d" (Obj.magic transferred_fd) ;
            (* Store away the fd for VM_receive_memory/restore to use *)
            let info =
              {vgpu_fd= transferred_fd; vgpu_channel= Event.new_channel ()}
            in
            with_lock vgpu_receiver_sync_m (fun () ->
                Hashtbl.add vgpu_receiver_sync vm_id info
            ) ;
            (* Inform the sender that everything is in place to start
               save/restore *)
            Xenops_migrate.(Handshake.send transferred_fd Handshake.Success) ;
            debug "VM.receive_vgpu: Synchronisation point 1-vgpu" ;
            (* Keep the thread/connection open until the restore is done on the
               other thread *)
            Event.receive info.vgpu_channel |> Event.sync ;
            debug "VM.receive_vgpu: Synchronisation point 2-vgpu" ;
            with_lock vgpu_receiver_sync_m (fun () ->
                Hashtbl.remove vgpu_receiver_sync vm_id
            )
        | None ->
            Response.write (fun _ -> ()) not_found_response s
      )
      ()

  (* This handler /service/xenops/migrate-mem/id  receives a connection for
     VM memory. *)
  let receive_mem uri cookies _traceparent socket context : unit =
    let module Response = Cohttp.Response.Make (Cohttp_posix_io.Unbuffered_IO) in
    let dbg = List.assoc "dbg" cookies in
    Debug.with_thread_associated dbg
      (fun () ->
        let vm = basename (Uri.path_unencoded uri) in
        match context.transferred_fd with
        | Some fd ->
            debug "VM.receive_mem: passed fd %d" (Obj.magic fd) ;
            debug "VM.receive_mem: vm=%s" vm ;
            (* Store away the fd for VM_receive_memory/restore to use *)
            let info = {mem_fd= fd; mem_channel= Event.new_channel ()} in
            with_lock mem_receiver_sync_m (fun () ->
                Hashtbl.add mem_receiver_sync vm info
            ) ;
            (* Inform the sender that everything is in place to start
               save/restore *)
            Xenops_migrate.(Handshake.send fd Handshake.Success) ;
            debug "VM.receive_mem: Synchronisation point 1-mem" ;
            (* Keep the thread/connection open until the restore is done on the
               other thread *)
            Event.receive info.mem_channel |> Event.sync ;
            debug "VM.receive_mem Synchronisation point 2-mem" ;
            with_lock mem_receiver_sync_m (fun () ->
                Hashtbl.remove mem_receiver_sync vm
            )
        | None ->
            Response.write (fun _ -> ()) not_found_response socket
      )
      ()

  let generate_state_string _ _dbg vm =
    let module B = (val get_backend () : S) in
    B.VM.generate_state_string vm

  let export_metadata _ _dbg id = export_metadata [] [] [] id

  let parse_metadata s =
    let module B = (val get_backend () : S) in
    let md =
      match
        Rpcmarshal.unmarshal Metadata.t.Rpc.Types.ty (s |> Jsonrpc.of_string)
      with
      | Ok md ->
          md
      | Error (`Msg m) ->
          internal_error "Unable to unmarshal metadata: %s" m
    in
    (md.Metadata.vm.Vm.id, md)

  let import_metadata _ dbg s =
    Debug.with_thread_associated dbg
      (fun () ->
        let id, md = parse_metadata s in
        let op = Atomic (VM_import_metadata (id, md)) in
        (* We allow a higher-level toolstack to replace the metadata of a
           running VM. Any changes will take place on next reboot.
           The metadata update will be queued so that ongoing operations
           do not see unexpected state changes. *)
        if DB.exists id then
          ignore (queue_operation_and_wait dbg id op)
        else
          immediate_operation dbg id op ;
        id
      )
      ()

  let import_metadata_async _ dbg s =
    let id, md = parse_metadata s in
    queue_operation dbg id (Atomic (VM_import_metadata (id, md)))
end

module DEBUG = struct
  let trigger _ dbg cmd args =
    Debug.with_thread_associated dbg
      (fun () ->
        let module B = (val get_backend () : S) in
        match (cmd, args) with
        | "set-cancel-trigger", [dbg; n] ->
            debug "Will automatically cancel any task with dbg = %s at step %s"
              dbg n ;
            Xenops_task.set_cancel_trigger tasks dbg (int_of_string n)
        | _, _ ->
            B.DEBUG.trigger cmd args
      )
      ()

  let shutdown _ dbg () =
    Debug.with_thread_associated dbg
      (fun () -> debug "DEBUG.shutdown" ; exit 0)
      ()
end

module UPDATES = struct
  let get _ dbg last timeout =
    Debug.with_thread_associated dbg
      (fun () -> Updates.get dbg last timeout updates)
      ()

  let last_id _ dbg =
    Debug.with_thread_associated dbg (fun () -> Updates.last_id dbg updates) ()

  let inject_barrier _ dbg vm_id id =
    Debug.with_thread_associated dbg
      (fun () ->
        debug "UPDATES.inject_barrier %s %d" vm_id id ;
        let filter k =
          match k with
          | Dynamic.Task _ ->
              false
          | Dynamic.Vm id
          | Dynamic.Vbd (id, _)
          | Dynamic.Vif (id, _)
          | Dynamic.Pci (id, _)
          | Dynamic.Vusb (id, _)
          | Dynamic.Vgpu (id, _) ->
              id = vm_id
        in
        Updates.inject_barrier id filter updates
      )
      ()

  let remove_barrier _ dbg id =
    Debug.with_thread_associated dbg
      (fun () ->
        debug "UPDATES.remove_barrier %d" id ;
        Updates.remove_barrier id updates
      )
      ()

  let refresh_vm _ dbg id =
    Debug.with_thread_associated dbg
      (fun () ->
        debug "UPDATES.refresh_vm %s" id ;
        VM_DB.signal id ;
        List.iter VBD_DB.signal (VBD_DB.ids id) ;
        List.iter VIF_DB.signal (VIF_DB.ids id) ;
        List.iter PCI_DB.signal (PCI_DB.ids id) ;
        List.iter VGPU_DB.signal (VGPU_DB.ids id) ;
        List.iter VUSB_DB.signal (VUSB_DB.ids id) ;
        ()
      )
      ()
end

let internal_event_thread = ref None

let internal_event_thread_body =
  Debug.with_thread_associated "events" (fun () ->
      debug "Starting internal event thread" ;
      let dbg = "events" in
      let module B = (val get_backend () : S) in
      let id = ref None in
      while true do
        try
          while true do
            let _, updates, next_id = B.UPDATES.get !id None in
            (* Note, backend updates don't use barriers so we should always get
               updates. *)
            if updates = [] then
              error
                "Event thread received an empty list of events: this should \
                 never happen" ;
            List.iter
              (function
                | Dynamic.Vm id ->
                    debug "Received an event on managed VM %s" id ;
                    queue_operation dbg id (VM_check_state id) |> TASK.destroy'
                | Dynamic.Vbd id ->
                    debug "Received an event on managed VBD %s.%s" (fst id)
                      (snd id) ;
                    queue_operation dbg (VBD_DB.vm_of id) (VBD_check_state id)
                    |> TASK.destroy'
                | Dynamic.Vif id ->
                    debug "Received an event on managed VIF %s.%s" (fst id)
                      (snd id) ;
                    queue_operation dbg (VIF_DB.vm_of id) (VIF_check_state id)
                    |> TASK.destroy'
                | Dynamic.Pci id ->
                    debug "Received an event on managed PCI %s.%s" (fst id)
                      (snd id) ;
                    queue_operation dbg (PCI_DB.vm_of id) (PCI_check_state id)
                    |> TASK.destroy'
                | Dynamic.Vusb id ->
                    debug "Received an event on managed VUSB %s.%s" (fst id)
                      (snd id) ;
                    queue_operation dbg (VUSB_DB.vm_of id) (VUSB_check_state id)
                    |> TASK.destroy'
                | x ->
                    debug "Ignoring event on %s"
                      (Jsonrpc.to_string (rpc_of Dynamic.id x))
                )
              updates ;
            id := Some next_id
          done
        with e ->
          error "Event thread caught: %s; restarting after 5s"
            (Printexc.to_string e) ;
          Thread.delay 5.
      done
  )

let set_backend m =
  backend := m ;
  (* start the internal event thread *)
  internal_event_thread := Some (Thread.create internal_event_thread_body ()) ;
  let module B = (val get_backend () : S) in
  B.init ()

let register_objects () =
  (* Make sure all objects are 'registered' with the updates system *)
  List.iter
    (fun vm ->
      VM_DB.signal vm ;
      List.iter VBD_DB.signal (VBD_DB.ids vm) ;
      List.iter VBD_DB.signal (VIF_DB.ids vm) ;
      List.iter PCI_DB.signal (PCI_DB.ids vm) ;
      List.iter VGPU_DB.signal (VGPU_DB.ids vm) ;
      List.iter VUSB_DB.signal (VUSB_DB.ids vm)
    )
    (VM_DB.ids ())

let upgrade_internal_state_of_running_vms () =
  (* B.VM.set_internal_state contains upgrade code, needed for the case that
     the type of the backend's internal state is extended in a xenopsd update. *)
  let module B = (val get_backend () : S) in
  List.iter
    (fun vm ->
      try
        let vm_t = VM_DB.read_exn vm in
        B.VM.get_internal_state [] [] vm_t |> B.VM.set_internal_state vm_t
      with
      | Xenops_interface.Xenopsd_error (Does_not_exist _) ->
          warn "Missing VM extra metadata for VM %s" vm
      | e ->
          warn "VM metadata upgrade failed for VM %s (%s)" vm
            (Printexc.to_string e)
    )
    (VM_DB.ids ())

type rpc_t = Rpc.t

let typ_of_rpc_t =
  Rpc.Types.(
    Abstract
      {
        aname= "Rpc.t"
      ; test_data= [Rpc.Null]
      ; rpc_of= (fun x -> x)
      ; of_rpc= (fun x -> Ok x)
      }
  )

module Diagnostics = struct
  type t = {
      queues: Redirector.Dump.t
    ; workers: WorkerPool.Dump.t
    ; scheduler: rpc_t
    ; updates: rpc_t
    ; tasks: TaskDump.t list
    ; vm_actions: (string * domain_action_request option) list
  }
  [@@deriving rpcty]

  let make () =
    let module B = (val get_backend () : S) in
    {
      queues= Redirector.Dump.make ()
    ; workers= WorkerPool.Dump.make ()
    ; scheduler= Scheduler.Dump.make scheduler |> Scheduler.Dump.rpc_of_dump
    ; updates= Updates.Dump.make updates |> Updates.Dump.rpc_of_dump
    ; tasks= List.map TaskDump.of_task (Xenops_task.list tasks)
    ; vm_actions=
        List.filter_map
          (fun id ->
            match VM_DB.read id with
            | Some vm ->
                Some (id, B.VM.get_domain_action_request vm)
            | None ->
                None
          )
          (VM_DB.ids ())
    }
end

module Observer = struct
  let create _ dbg uuid name_label attributes endpoints enabled =
    debug "Observer.create : dbg=%s" dbg ;
    Debug.with_thread_associated dbg
      (fun () ->
        Tracing.TracerProvider.create ~uuid ~name_label ~attributes ~endpoints
          ~enabled
      )
      ()

  let destroy _ dbg uuid =
    debug "Observer.destroy : dbg=%s" dbg ;
    Debug.with_thread_associated dbg
      (fun () -> Tracing.TracerProvider.destroy ~uuid)
      ()

  let set_enabled _ dbg uuid enabled =
    debug "Observer.set_enabled : dbg=%s" dbg ;
    Debug.with_thread_associated dbg
      (fun () -> Tracing.TracerProvider.set ~uuid ~enabled ())
      ()

  let set_attributes _ dbg uuid attributes =
    debug "Observer.set_attributes : dbg=%s" dbg ;
    Debug.with_thread_associated dbg
      (fun () -> Tracing.TracerProvider.set ~uuid ~attributes ())
      ()

  let set_endpoints _ dbg uuid endpoints =
    debug "Observer.set_endpoint : dbg=%s" dbg ;
    Debug.with_thread_associated dbg
      (fun () -> Tracing.TracerProvider.set ~uuid ~endpoints ())
      ()

  let init _ dbg =
    debug "Observer.init : dbg=%s" dbg ;
    Debug.with_thread_associated dbg
      (fun () -> ignore @@ Tracing_export.main ())
      ()

  let set_trace_log_dir _ dbg dir =
    debug "Observer.set_trace_log_dir : dbg=%s" dbg ;
    Debug.with_thread_associated dbg
      (fun () -> Tracing_export.Destination.File.set_trace_log_dir dir)
      ()

  let set_export_interval _ dbg interval =
    debug "Observer.set_export_interval : dbg=%s" dbg ;
    Debug.with_thread_associated dbg
      (fun () -> Tracing_export.set_export_interval interval)
      ()

  let set_export_chunk_size _ dbg size =
    debug "Observer.set_export_chunk_size : dbg=%s" dbg ;
    Debug.with_thread_associated dbg
      (fun () -> Tracing_export.set_export_chunk_size size)
      ()

  let set_max_spans _ dbg spans =
    debug "Observer.set_max_spans : dbg=%s" dbg ;
    Debug.with_thread_associated dbg
      (fun () -> Tracing.Spans.set_max_spans spans)
      ()

  let set_max_traces _ dbg traces =
    debug "Observer.set_max_traces : dbg=%s" dbg ;
    Debug.with_thread_associated dbg
      (fun () -> Tracing.Spans.set_max_traces traces)
      ()

  let set_max_depth _ dbg depth =
    debug "Observer.set_max_depth : dbg=%s" dbg ;
    Debug.with_thread_associated dbg
      (fun () -> Tracing.Spans.set_max_depth depth)
      ()

  let set_max_file_size _ dbg file_size =
    debug "Observer.set_max_file_size : dbg=%s" dbg ;
    Debug.with_thread_associated dbg
      (fun () -> Tracing_export.Destination.File.set_max_file_size file_size)
      ()

  let set_host_id _ dbg host_id =
    debug "Observer.set_host_id : dbg=%s" dbg ;
    Debug.with_thread_associated dbg
      (fun () -> Tracing_export.set_host_id host_id)
      ()

  let set_compress_tracing_files _ dbg enabled =
    debug "Observer.set_compress_tracing_files : dbg=%s" dbg ;
    Debug.with_thread_associated dbg
      (fun () ->
        Tracing_export.Destination.File.set_compress_tracing_files enabled
      )
      ()
end

let get_diagnostics _ _ () =
  Diagnostics.make () |> rpc_of Diagnostics.t |> Jsonrpc.to_string

module Server = Xenops_interface.XenopsAPI (Idl.Exn.GenServer ())

let _ =
  Server.query (query ()) ;
  Server.get_diagnostics (get_diagnostics ()) ;
  Server.TASK.cancel (TASK.cancel ()) ;
  Server.TASK.stat (TASK.stat ()) ;
  Server.TASK.list (TASK.list ()) ;
  Server.TASK.destroy (TASK.destroy ()) ;
  Server.TASK.destroy_on_finish (TASK.destroy_on_finish ()) ;
  Server.HOST.stat (HOST.stat ()) ;
  Server.HOST.set_numa_affinity_policy (HOST.set_numa_affinity_policy ()) ;
  Server.HOST.get_console_data (HOST.get_console_data ()) ;
  Server.HOST.get_total_memory_mib (HOST.get_total_memory_mib ()) ;
  Server.HOST.send_debug_keys (HOST.send_debug_keys ()) ;
  Server.HOST.set_worker_pool_size (HOST.set_worker_pool_size ()) ;
  Server.HOST.update_guest_agent_features (HOST.update_guest_agent_features ()) ;
  Server.HOST.combine_cpu_policies (HOST.combine_cpu_policies ()) ;
  Server.HOST.is_compatible (HOST.is_compatible ()) ;
  Server.VM.add (VM.add ()) ;
  Server.VM.remove (VM.remove ()) ;
  Server.VM.migrate (VM.migrate ()) ;
  Server.VM.create (VM.create ()) ;
  Server.VM.build (VM.build ()) ;
  Server.VM.create_device_model (VM.create_device_model ()) ;
  Server.VM.destroy (VM.destroy ()) ;
  Server.VM.pause (VM.pause ()) ;
  Server.VM.unpause (VM.unpause ()) ;
  Server.VM.request_rdp (VM.request_rdp ()) ;
  Server.VM.run_script (VM.run_script ()) ;
  Server.VM.set_xsdata (VM.set_xsdata ()) ;
  Server.VM.set_vcpus (VM.set_vcpus ()) ;
  Server.VM.set_shadow_multiplier (VM.set_shadow_multiplier ()) ;
  Server.VM.set_memory_dynamic_range (VM.set_memory_dynamic_range ()) ;
  Server.VM.stat (VM.stat ()) ;
  Server.VM.exists (VM.exists ()) ;
  Server.VM.list (VM.list ()) ;
  Server.VM.delay (VM.delay ()) ;
  Server.VM.start (VM.start ()) ;
  Server.VM.shutdown (VM.shutdown ()) ;
  Server.VM.reboot (VM.reboot ()) ;
  Server.VM.suspend (VM.suspend ()) ;
  Server.VM.resume (VM.resume ()) ;
  Server.VM.fast_resume (VM.fast_resume ()) ;
  Server.VM.s3suspend (VM.s3suspend ()) ;
  Server.VM.s3resume (VM.s3resume ()) ;
  Server.VM.export_metadata (VM.export_metadata ()) ;
  Server.VM.import_metadata (VM.import_metadata ()) ;
  Server.VM.import_metadata_async (VM.import_metadata_async ()) ;
  Server.VM.generate_state_string (VM.generate_state_string ()) ;
  Server.PCI.add (PCI.add ()) ;
  Server.PCI.remove (PCI.remove ()) ;
  Server.PCI.stat (PCI.stat ()) ;
  Server.PCI.list (PCI.list ()) ;
  Server.PCI.dequarantine (PCI.dequarantine ()) ;
  Server.VBD.add (VBD.add ()) ;
  Server.VBD.remove (VBD.remove ()) ;
  Server.VBD.stat (VBD.stat ()) ;
  Server.VBD.list (VBD.list ()) ;
  Server.VBD.plug (VBD.plug ()) ;
  Server.VBD.unplug (VBD.unplug ()) ;
  Server.VBD.eject (VBD.eject ()) ;
  Server.VBD.insert (VBD.insert ()) ;
  Server.VUSB.add (VUSB.add ()) ;
  Server.VUSB.remove (VUSB.remove ()) ;
  Server.VUSB.stat (VUSB.stat ()) ;
  Server.VUSB.list (VUSB.list ()) ;
  Server.VUSB.plug (VUSB.plug ()) ;
  Server.VUSB.unplug (VUSB.unplug ()) ;
  Server.VIF.add (VIF.add ()) ;
  Server.VIF.remove (VIF.remove ()) ;
  Server.VIF.move (VIF.move ()) ;
  Server.VIF.stat (VIF.stat ()) ;
  Server.VIF.list (VIF.list ()) ;
  Server.VIF.plug (VIF.plug ()) ;
  Server.VIF.unplug (VIF.unplug ()) ;
  Server.VIF.set_carrier (VIF.set_carrier ()) ;
  Server.VIF.set_locking_mode (VIF.set_locking_mode ()) ;
  Server.VIF.set_ipv4_configuration (VIF.set_ipv4_configuration ()) ;
  Server.VIF.set_ipv6_configuration (VIF.set_ipv6_configuration ()) ;
  Server.VIF.set_pvs_proxy (VIF.set_pvs_proxy ()) ;
  Server.VIF.set_trunks (VIF.set_trunks ()) ;
  Server.VGPU.add (VGPU.add ()) ;
  Server.VGPU.remove (VGPU.remove ()) ;
  Server.VGPU.stat (VGPU.stat ()) ;
  Server.VGPU.list (VGPU.list ()) ;
  Server.UPDATES.get (UPDATES.get ()) ;
  Server.UPDATES.last_id (UPDATES.last_id ()) ;
  Server.UPDATES.inject_barrier (UPDATES.inject_barrier ()) ;
  Server.UPDATES.remove_barrier (UPDATES.remove_barrier ()) ;
  Server.UPDATES.refresh_vm (UPDATES.refresh_vm ()) ;
  Server.DEBUG.trigger (DEBUG.trigger ()) ;
  Server.DEBUG.shutdown (DEBUG.shutdown ()) ;
  Server.Observer.create (Observer.create ()) ;
  Server.Observer.destroy (Observer.destroy ()) ;
  Server.Observer.set_enabled (Observer.set_enabled ()) ;
  Server.Observer.set_attributes (Observer.set_attributes ()) ;
  Server.Observer.set_endpoints (Observer.set_endpoints ()) ;
  Server.Observer.init (Observer.init ()) ;
  Server.Observer.set_trace_log_dir (Observer.set_trace_log_dir ()) ;
  Server.Observer.set_export_interval (Observer.set_export_interval ()) ;
  Server.Observer.set_export_chunk_size (Observer.set_export_chunk_size ()) ;
  Server.Observer.set_max_spans (Observer.set_max_spans ()) ;
  Server.Observer.set_max_traces (Observer.set_max_traces ()) ;
  Server.Observer.set_max_depth (Observer.set_max_depth ()) ;
  Server.Observer.set_max_file_size (Observer.set_max_file_size ()) ;
  Server.Observer.set_host_id (Observer.set_host_id ()) ;
  Server.Observer.set_compress_tracing_files
    (Observer.set_compress_tracing_files ())
