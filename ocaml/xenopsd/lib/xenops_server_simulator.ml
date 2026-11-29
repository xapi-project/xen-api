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

module D = Debug.Make (struct let name = "xenops_server_simulator" end)

open D

let with_lock = Xapi_stdext_threads.Threadext.Mutex.execute

module Domain = struct
  type t = {
      domid: int
    ; uuid: string
    ; hvm: bool
    ; domain_action_request: domain_action_request option
    ; paused: bool
    ; built: bool
    ; vcpus: int
    ; shadow_multiplier: float
    ; memory_dynamic_min: int64
    ; memory_dynamic_max: int64
    ; qemu_created: bool
    ; suspended: bool
    ; vbds: Vbd.t list
    ; (* maintained in reverse-plug order *)
      vifs: Vif.t list
    ; pcis: Pci.t list
    ; vgpus: Vgpu.t list
    ; vusbs: Vusb.t list
    ; xsdata: (string * string) list
    ; last_create_time: float
  }
  [@@deriving rpcty]
end

module DB = TypedTable (struct
  include Domain

  let namespace = "domain"

  type key = string

  let key x = [x]
end)

let updates = Updates.empty scheduler

let next_domid =
  let next = ref None in
  (* unknown *)
  let get_next () =
    match !next with
    | None ->
        let domains = List.filter_map DB.read (DB.list []) in
        let domids = List.map (fun x -> x.Domain.domid) domains in
        let highest = List.fold_left max 0 domids in
        next := Some (highest + 1) ;
        highest + 1
    | Some x ->
        x
  in
  let incr_next () = next := Option.map (fun x -> x + 1) !next in
  fun () ->
    let result = get_next () in
    incr_next () ;
    debug "using domid %d" result ;
    result

let m = Mutex.create ()

let create_nolock _ vm () =
  debug "Domain.create vm=%s" vm.Vm.id ;
  if DB.exists vm.Vm.id then (
    let d = DB.read_exn vm.Vm.id in
    if not d.Domain.suspended then (
      debug "VM.create_nolock %s: Already_exists" vm.Vm.id ;
      raise (Xenopsd_error (Already_exists ("domain", vm.Vm.id)))
    )
  ) else
    let open Domain in
    let domain =
      {
        domid= next_domid ()
      ; uuid= vm.Vm.id
      ; hvm= (match vm.Vm.ty with Vm.HVM _ -> true | _ -> false)
      ; domain_action_request= None
      ; paused= true
      ; built= false
      ; vcpus= vm.Vm.vcpus
      ; shadow_multiplier=
          ( match vm.Vm.ty with
          | Vm.HVM {Vm.shadow_multiplier= x; _} ->
              x
          | _ ->
              1.
          )
      ; memory_dynamic_min= vm.Vm.memory_dynamic_min
      ; memory_dynamic_max= vm.Vm.memory_dynamic_max
      ; qemu_created= false
      ; suspended= false
      ; vifs= []
      ; vbds= []
      ; pcis= []
      ; vgpus= []
      ; vusbs= []
      ; xsdata= vm.Vm.xsdata
      ; last_create_time= Unix.gettimeofday ()
      }
    in
    DB.write vm.Vm.id domain

(* Like Xen, count in memory_actual some pages of a domain that its guest
   does not see, which squeezed records as memory-offset. Keep it within the
   1 MiB that xapi tolerates between memory_actual and memory_target. *)
let memory_offset = Int64.mul 512L 1024L

(* TESTING: the memory the guest of a running domain uses, given the target
   of the domain. By default the balloon driver reaches it at once. *)
let guest_memory = ref Fun.id

(* TESTING: when set, the target squeezed gives a domain whose memory dynamic
   range is not pinned, within that range, as when it squeezes the domain to
   make room for others. By default it is dynamic_max. *)
let squeezed_target = ref None

let target_of d =
  let open Domain in
  match !squeezed_target with
  | Some target when d.memory_dynamic_min < d.memory_dynamic_max ->
      target |> Int64.min d.memory_dynamic_max |> Int64.max d.memory_dynamic_min
  | _ ->
      d.memory_dynamic_max

(* TESTING: how much the memory-offset that squeezed recorded exceeds the
   pages the guest does not see, as after the Windows PV drivers have given
   pages back to Xen to map new grant table frames *)
let memory_offset_error = ref 0L

(* TESTING: when set, the next VM.set_memory_dynamic_range sets the range,
   then fails, as when squeezed fails to rebalance *)
let fail_next_range = ref false

(* TESTING: when set, model the balloon driver of the Windows PV drivers,
   which writes control/balloon-active: it sets it when its target changes,
   unless the guest already holds that target, and clears it once the guest
   has reached a target; meanwhile it ignores suspend requests. The ids of
   the domains whose driver is active are in [balloon_active], with whether
   the driver is still moving its balloon towards its target: it then tries
   again every second, and clears the key once the guest reaches the target;
   a driver whose balloon is at its target has nothing to do, and stays
   active until its target changes. *)
let balloon_active_driver = ref false

let balloon_active : (Vm.id, bool) Hashtbl.t = Hashtbl.create 1

(* TESTING: a clock, in seconds, that only the waits for a balloon driver
   advance, by a second at a time: [guest_memory] can read it, to model a
   guest whose balloon driver moves slowly *)
let clock = ref 0.

(* TESTING: when set, with [balloon_active_driver], the balloon driver is
   active when the guest starts even if the guest holds its target, as the
   Windows PV drivers stay after a migration failed while their balloon could
   not move: they clear control/balloon-active only once they have moved their
   balloon to a target, and do nothing while it is at their target *)
let balloon_active_at_start = ref false

(* TESTING: what VM_migrate asked of the domains, the latest first: the memory
   dynamic ranges set by VM.set_memory_dynamic_range, and the timeout of each
   VM.wait_ballooning, None for the default *)
type event = Dynamic_range of int64 * int64 | Wait_ballooning of float option

let events : event list ref = ref []

(* TESTING: when set to [s], a VM.wait_ballooning for at most [s] seconds
   fails as if the migration task was cancelled during it *)
let cancel_wait : float option ref = ref None

(* The balloon driver of [id] sees its target change from [old_target] to
   [target] *)
let balloon_driver_nolock id ~old_target target =
  if !balloon_active_driver then
    if !guest_memory old_target = target then (
      if
        (* nothing to do: an active driver stays active *)
        Hashtbl.mem balloon_active id
      then
        Hashtbl.replace balloon_active id false
    ) else if !guest_memory target = target then
      Hashtbl.remove balloon_active id
    else
      Hashtbl.replace balloon_active id true

let get_state_nolock vm () =
  if DB.exists vm.Vm.id then
    let d = DB.read_exn vm.Vm.id in
    let memory =
      if d.Domain.suspended then
        halted_vm
      else
        let target = target_of d in
        let actual = Int64.add (!guest_memory target) memory_offset in
        {
          halted_vm with
          Vm.memory_target= target
        ; memory_actual= actual
        ; memory_limit= actual
        }
    in
    {
      memory with
      Vm.power_state=
        ( if d.Domain.suspended then
            Suspended
          else
            Running
        )
    ; domids= [d.Domain.domid]
    ; vcpu_target= d.Domain.vcpus
    ; last_start_time= d.Domain.last_create_time
    }
  else
    halted_vm

let get_domain_action_request_nolock vm () =
  if DB.exists vm.Vm.id then
    let d = DB.read_exn vm.Vm.id in
    d.Domain.domain_action_request
  else
    Some Needs_poweroff

let destroy_nolock vm () =
  debug "Domain.destroy vm=%s" vm.Vm.id ;
  (* Idempotent *)
  if DB.exists vm.Vm.id then
    let d = DB.read_exn vm.Vm.id in
    (* Preserve the domain state if it has suspended *)
    if not d.Domain.suspended then DB.delete vm.Vm.id

let build_nolock vm _vbds _vifs _vgpus _vusbs _extras () =
  debug "Domain.build vm=%s" vm.Vm.id ;
  debug "setting built <- true" ;
  let d = DB.read_exn vm.Vm.id in
  (* the balloon driver of the guest moves to its target (the domain is never
     reported paused, so it does not wait for VM_unpause) *)
  if
    !balloon_active_driver
    && (!balloon_active_at_start || !guest_memory (target_of d) <> target_of d)
  then
    Hashtbl.replace balloon_active vm.Vm.id (not !balloon_active_at_start) ;
  DB.write vm.Vm.id {d with Domain.built= true}

let create_device_model_nolock vm () =
  debug "Domain.create_device_model vm=%s" vm.Vm.id ;
  DB.write vm.Vm.id {(DB.read_exn vm.Vm.id) with Domain.qemu_created= true}

let destroy_device_model_nolock vm () =
  debug "Domain.destroy_device_model vm=%s" vm.Vm.id ;
  if DB.exists vm.Vm.id then
    DB.write vm.Vm.id {(DB.read_exn vm.Vm.id) with Domain.qemu_created= false}
  else
    warn "Domain.destroy_device_model vm=%s: no device model exists" vm.Vm.id

let request_shutdown_nolock vm reason () =
  DB.write vm.Vm.id
    {
      (DB.read_exn vm.Vm.id) with
      Domain.domain_action_request=
        Some
          ( match reason with
          | Halt | PowerOff ->
              Needs_poweroff
          | Reboot ->
              Needs_reboot
          | Suspend | S3Suspend ->
              Needs_suspend
          )
    } ;
  Updates.add (Dynamic.Vm vm.Vm.id) updates ;
  true

(* TESTING: the stall_timeout of every wait for a balloon driver, the latest
   first *)
let ballooning_waits : float option list ref = ref []

(* Like xenops_server_xen: wait for the balloon driver, which would ignore the
   suspend request while it is active, on [clock], with the memory of the
   domain in KiB; [locked] if the caller holds the lock of the simulator *)
let wait_ballooning_with ~locked
    ?(timeout = !Xenopsd.additional_ballooning_timeout) ?stall_timeout
    ?may_end_early vm =
  ballooning_waits := stall_timeout :: !ballooning_waits ;
  let exclusive f =
    if locked then
      f ()
    else
      with_lock m f
  in
  let id = vm.Vm.id in
  let active () =
    exclusive (fun () ->
        ( match Hashtbl.find_opt balloon_active id with
        | Some true when DB.exists id ->
            let target = target_of (DB.read_exn id) in
            if !guest_memory target = target then
              Hashtbl.remove balloon_active id
        | _ ->
            ()
        ) ;
        Hashtbl.mem balloon_active id
    )
  in
  if active () then
    let wait_inactive s =
      (* a wait of no time would never advance the clock *)
      if s <= 0. then failwith "wait_ballooning: a wait of no time" ;
      let until = !clock +. s in
      let rec wait () =
        if not (active ()) then
          true
        else if !clock >= until then
          false
        else (
          clock := Float.min until (!clock +. 1.) ;
          wait ()
        )
      in
      wait ()
    and memory () =
      exclusive (fun () ->
          let target = target_of (DB.read_exn id) in
          Int64.div (Int64.add (!guest_memory target) memory_offset) 1024L
      )
    in
    Xenops_utils.wait_balloon_driver ?stall_timeout ?may_end_early ~timeout
      ~now:(fun () -> !clock)
      ~memory ~wait_inactive ()

let save_nolock vm _ _data _vgpu_data () =
  wait_ballooning_with ~locked:true vm ;
  DB.write vm.Vm.id {(DB.read_exn vm.Vm.id) with Domain.suspended= true}

let restore_nolock vm _vbds _vifs _data _vgpu_data _extras () =
  DB.write vm.Vm.id
    {(DB.read_exn vm.Vm.id) with Domain.built= true; suspended= false}

let do_pause_unpause_nolock vm paused () =
  let d = DB.read_exn vm.Vm.id in
  if (not d.Domain.built) || (d.Domain.hvm && not d.Domain.qemu_created) then
    raise (Xenopsd_error Domain_not_built)
  else
    DB.write vm.Vm.id {d with Domain.paused}

let do_set_xsdata_nolock vm xsdata () =
  let d = DB.read_exn vm.Vm.id in
  DB.write vm.Vm.id {d with Domain.xsdata}

let do_set_vcpus_nolock vm n () =
  let d = DB.read_exn vm.Vm.id in
  if (not d.Domain.built) || (d.Domain.hvm && not d.Domain.qemu_created) then
    raise (Xenopsd_error Domain_not_built)
  else
    DB.write vm.Vm.id {d with Domain.vcpus= n}

let do_set_shadow_multiplier_nolock vm m () =
  let d = DB.read_exn vm.Vm.id in
  if (not d.Domain.built) || (d.Domain.hvm && not d.Domain.qemu_created) then
    raise (Xenopsd_error Domain_not_built)
  else
    DB.write vm.Vm.id {d with Domain.shadow_multiplier= m}

let do_set_memory_dynamic_range_nolock vm min max () =
  let d = DB.read_exn vm.Vm.id in
  let fail = !fail_next_range in
  fail_next_range := false ;
  let d' = {d with Domain.memory_dynamic_min= min; memory_dynamic_max= max} in
  events := Dynamic_range (min, max) :: !events ;
  balloon_driver_nolock vm.Vm.id ~old_target:(target_of d) (target_of d') ;
  DB.write vm.Vm.id d' ;
  if fail then
    raise (Xenopsd_error (Internal_error "simulated failure to rebalance"))

let add_vif vm vif () =
  let d = DB.read_exn vm in
  let existing_positions =
    List.map (fun vif -> vif.Vif.position) d.Domain.vifs
  in
  if List.mem vif.Vif.position existing_positions then (
    debug "VIF.plug %s.%s: Already exists" (fst vif.Vif.id) (snd vif.Vif.id) ;
    raise
      (Xenopsd_error (Already_exists ("vif", string_of_int vif.Vif.position)))
  ) else
    DB.write vm {d with Domain.vifs= vif :: d.Domain.vifs}

let add_vbd (vm : Vm.id) (vbd : Vbd.t) () =
  debug "add_vbd" ;
  let d = DB.read_exn vm in
  (* there shouldn't be any None values in here anyway *)
  let dns = List.filter_map (fun vbd -> vbd.Vbd.position) d.Domain.vbds in
  let indices = List.map Device_number.disk dns in
  let next_index = List.fold_left max (-1) indices + 1 in
  let next_dn = Device_number.of_disk_number d.Domain.hvm next_index in
  let next_dn =
    match next_dn with
    | None ->
        raise
          (Xenopsd_error
             (Internal_error "Ran out of available device numbers for the vbd")
          )
    | Some dn ->
        dn
  in
  let this_dn = Option.value ~default:next_dn vbd.Vbd.position in
  if List.mem this_dn dns then (
    debug "VBD.plug %s.%s: Already exists" (fst vbd.Vbd.id) (snd vbd.Vbd.id) ;
    raise
      (Xenopsd_error
         (Already_exists ("vbd", Device_number.to_debug_string this_dn))
      )
  ) else
    DB.write vm
      {
        d with
        Domain.vbds= {vbd with Vbd.position= Some this_dn} :: d.Domain.vbds
      }

let move_vif vm vif network () =
  let d = DB.read_exn vm in
  let this_one x = x.Vif.id = vif.Vif.id in
  match List.filter this_one d.Domain.vifs with
  | [vif] ->
      let vifs = List.filter (fun x -> not (this_one x)) d.Domain.vifs in
      let vif = {vif with Vif.backend= network} in
      DB.write vm {d with Domain.vifs= vif :: vifs}
  | [] ->
      raise
        (Xenopsd_error
           (Does_not_exist
              ("VIF", Printf.sprintf "%s.%s" (fst vif.Vif.id) (snd vif.Vif.id))
           )
        )
  | _ ->
      assert false

(* at most one *)

let add_pci (vm : Vm.id) (pci : Pci.t) () =
  debug "add_pci" ;
  let d = DB.read_exn vm in
  let existing_positions =
    List.map (fun pci -> pci.Pci.position) d.Domain.pcis
  in
  if List.mem pci.Pci.position existing_positions then (
    debug "PCI.plug %s.%s: Already exists" (fst pci.Pci.id) (snd pci.Pci.id) ;
    raise
      (Xenopsd_error (Already_exists ("pci", string_of_int pci.Pci.position)))
  ) else
    DB.write vm {d with Domain.pcis= pci :: d.Domain.pcis}

let pci_state vm pci () =
  if not (DB.exists vm) then
    unplugged_pci
  else
    let d = DB.read_exn vm in
    let this_one x = x.Pci.id = pci.Pci.id in
    match List.filter this_one d.Domain.pcis with
    | [_pci] ->
        {Pci.plugged= true}
    | [] ->
        unplugged_pci
    | _ ->
        assert false

(* at most one *)

let vgpu_state vm vgpu () =
  if not (DB.exists vm) then
    unplugged_vgpu
  else
    let d = DB.read_exn vm in
    let this_one x = x.Vgpu.id = vgpu.Vgpu.id in
    match List.filter this_one d.Domain.vgpus with
    | [_vgpu] ->
        {unplugged_vgpu with Vgpu.plugged= true}
    | [] ->
        unplugged_vgpu
    | _ ->
        assert false

(* at most one *)

let vusb_state vm vusb () =
  if not (DB.exists vm) then
    unplugged_vusb
  else
    let d = DB.read_exn vm in
    let this_one x = x.Vusb.id = vusb.Vusb.id in
    match List.filter this_one d.Domain.vusbs with
    | [_vusb] ->
        {Vusb.plugged= true}
    | [] ->
        unplugged_vusb
    | _ ->
        assert false

(* at most one *)

let vbd_state vm vbd () =
  if not (DB.exists vm) then
    unplugged_vbd
  else
    let d = DB.read_exn vm in
    let this_one x = x.Vbd.id = vbd.Vbd.id in
    match List.filter this_one d.Domain.vbds with
    | [vbd] ->
        {unplugged_vbd with Vbd.plugged= true; backend_present= vbd.Vbd.backend}
    | [] ->
        unplugged_vbd
    | _ ->
        assert false

(* at most one *)

let vif_state vm vif () =
  if not (DB.exists vm) then
    unplugged_vif
  else
    let d = DB.read_exn vm in
    let this_one x = x.Vif.id = vif.Vif.id in
    match List.filter this_one d.Domain.vifs with
    | [_domain] ->
        {unplugged_vif with Vif.plugged= true}
    | [] ->
        unplugged_vif
    | _ ->
        assert false

(* at most one *)

let remove_vif vm vif () =
  let d = DB.read_exn vm in
  let this_one x = x.Vif.id = vif.Vif.id in
  if List.filter this_one d.Domain.vifs = [] then
    raise
      (Xenopsd_error
         (Does_not_exist
            ("VIF", Printf.sprintf "%s.%s" (fst vif.Vif.id) (snd vif.Vif.id))
         )
      )
  else
    DB.write vm
      {
        d with
        Domain.vifs= List.filter (fun x -> not (this_one x)) d.Domain.vifs
      }

let set_carrier vm vif carrier () =
  let d = DB.read_exn vm in
  let this_one x = x.Vif.id = vif.Vif.id in
  let vifs =
    List.map
      (fun vif ->
        {
          vif with
          Vif.carrier=
            ( if this_one vif then
                carrier
              else
                vif.Vif.carrier
            )
        }
      )
      d.Domain.vifs
  in
  DB.write vm {d with Domain.vifs}

let set_locking_mode vm vif mode () =
  let d = DB.read_exn vm in
  let this_one x = x.Vif.id = vif.Vif.id in
  let vifs =
    List.map
      (fun vif ->
        {
          vif with
          Vif.locking_mode=
            ( if this_one vif then
                mode
              else
                vif.Vif.locking_mode
            )
        }
      )
      d.Domain.vifs
  in
  DB.write vm {d with Domain.vifs}

let set_ipv4_configuration vm vif ipv4_configuration () =
  let d = DB.read_exn vm in
  let this_one x = x.Vif.id = vif.Vif.id in
  let vifs =
    List.map
      (fun vif ->
        {
          vif with
          Vif.ipv4_configuration=
            ( if this_one vif then
                ipv4_configuration
              else
                vif.Vif.ipv4_configuration
            )
        }
      )
      d.Domain.vifs
  in
  DB.write vm {d with Domain.vifs}

let set_ipv6_configuration vm vif ipv6_configuration () =
  let d = DB.read_exn vm in
  let this_one x = x.Vif.id = vif.Vif.id in
  let vifs =
    List.map
      (fun vif ->
        {
          vif with
          Vif.ipv6_configuration=
            ( if this_one vif then
                ipv6_configuration
              else
                vif.Vif.ipv6_configuration
            )
        }
      )
      d.Domain.vifs
  in
  DB.write vm {d with Domain.vifs}

let set_pvs_proxy vm vif proxy () =
  let d = DB.read_exn vm in
  let this_one x = x.Vif.id = vif.Vif.id in
  let vifs =
    List.map
      (fun vif ->
        {
          vif with
          Vif.pvs_proxy=
            ( if this_one vif then
                proxy
              else
                vif.Vif.pvs_proxy
            )
        }
      )
      d.Domain.vifs
  in
  DB.write vm {d with Domain.vifs}

let set_trunks vm vif trunks () =
  let d = DB.read_exn vm in
  let this_one x = x.Vif.id = vif.Vif.id in
  let vifs =
    List.map
      (fun vif ->
        {
          vif with
          Vif.trunks=
            ( if this_one vif then
                trunks
              else
                vif.Vif.trunks
            )
        }
      )
      d.Domain.vifs
  in
  DB.write vm {d with Domain.vifs}

let remove_pci vm pci () =
  let d = DB.read_exn vm in
  let this_one x = x.Pci.id = pci.Pci.id in
  if List.filter this_one d.Domain.pcis = [] then
    raise
      (Xenopsd_error
         (Does_not_exist
            ("PCI", Printf.sprintf "%s.%s" (fst pci.Pci.id) (snd pci.Pci.id))
         )
      )
  else
    DB.write vm
      {
        d with
        Domain.pcis= List.filter (fun x -> not (this_one x)) d.Domain.pcis
      }

let remove_vbd vm vbd () =
  let d = DB.read_exn vm in
  let this_one x = x.Vbd.id = vbd.Vbd.id in
  if List.filter this_one d.Domain.vbds = [] then
    raise
      (Xenopsd_error
         (Does_not_exist
            ("VBD", Printf.sprintf "%s.%s" (fst vbd.Vbd.id) (snd vbd.Vbd.id))
         )
      )
  else
    DB.write vm
      {
        d with
        Domain.vbds= List.filter (fun x -> not (this_one x)) d.Domain.vbds
      }

let set_qos_vbd vm vbd () =
  let d = DB.read_exn vm in
  let this_one x = x.Vbd.id = vbd.Vbd.id in
  if List.filter this_one d.Domain.vbds = [] then
    raise
      (Xenopsd_error
         (Does_not_exist
            ("VBD", Printf.sprintf "%s.%s" (fst vbd.Vbd.id) (snd vbd.Vbd.id))
         )
      ) ;
  (* XXX *)
  ()

module HOST = struct
  include Xenops_server_skeleton.HOST

  let get_console_data () = "Xen simulator"

  let get_total_memory_mib () = Int64.mul 1024L 1024L (* 1 TiB *)

  let send_debug_keys _ = ()
end

module VM = struct
  include Xenops_server_skeleton.VM

  let add _vm = ()

  let remove _vm = ()

  let create _ memory_limit _ vm _ _ _ _ =
    with_lock m (create_nolock memory_limit vm)

  let destroy _ vm = with_lock m (destroy_nolock vm)

  let pause _ vm = with_lock m (do_pause_unpause_nolock vm true)

  let unpause _ vm = with_lock m (do_pause_unpause_nolock vm false)

  let set_xsdata _ vm xs = with_lock m (do_set_xsdata_nolock vm xs)

  let set_vcpus _ vm n = with_lock m (do_set_vcpus_nolock vm n)

  let set_shadow_multiplier _ vm n =
    with_lock m (do_set_shadow_multiplier_nolock vm n)

  let set_memory_dynamic_range _ vm min max =
    with_lock m (do_set_memory_dynamic_range_nolock vm min max)

  let build ?restore_fd:_ _ vm vbds vifs vgpus vusbs extras _force =
    with_lock m (build_nolock vm vbds vifs vgpus vusbs extras)

  let create_device_model _ vm _vbds _vifs _vgpus _vusbs _ =
    with_lock m (create_device_model_nolock vm)

  let destroy_device_model _ vm = with_lock m (destroy_device_model_nolock vm)

  let request_shutdown _ vm reason _ack_delay =
    with_lock m (request_shutdown_nolock vm reason)

  let wait_shutdown _ _vm _reason _timeout = true

  let assert_can_save _vm = ()

  let save _ _cb vm flags data vgpu_data _pre_suspend_callback =
    with_lock m (save_nolock vm flags data vgpu_data)

  let restore _ _cb vm vbds vifs data vgpu_data extras =
    with_lock m (restore_nolock vm vbds vifs data vgpu_data extras)

  let s3suspend _ _vm = ()

  let s3resume _ _vm = ()

  let soft_reset _ _vm = ()

  let get_state vm = with_lock m (get_state_nolock vm)

  let get_memory_offset _vm = Int64.add memory_offset !memory_offset_error

  let balloon_driver_active vm =
    with_lock m (fun () -> Hashtbl.mem balloon_active vm.Vm.id)

  let request_rdp _vm _enabled = ()

  let run_script _ _vm _script =
    Rpc.Dict
      [("rc", Rpc.Int 0L); ("stdout", Rpc.String ""); ("stderr", Rpc.String "")]

  let set_domain_action_request _vm _request = ()

  let get_domain_action_request vm =
    with_lock m (get_domain_action_request_nolock vm)

  let get_hook_args (_vm_uuid : Vm.id) = []

  let generate_state_string _vm = ""

  let get_internal_state vdi_map vif_map vm =
    let state = Option.get (DB.read vm.Vm.id) in
    let vbds =
      List.map
        (fun vbd ->
          {vbd with Vbd.backend= Option.map (remap_vdi vdi_map) vbd.Vbd.backend}
        )
        state.Domain.vbds
    in
    let vifs = List.map (fun vif -> remap_vif vif_map vif) state.Domain.vifs in
    {state with Domain.vbds; Domain.vifs}
    |> rpc_of Domain.t
    |> Jsonrpc.to_string

  let set_internal_state vm s =
    match Rpcmarshal.unmarshal Domain.t.Rpc.Types.ty (Jsonrpc.of_string s) with
    | Ok s ->
        DB.write vm.Vm.id s
    | Error (`Msg m) ->
        raise
          (Xenopsd_error
             (Internal_error
                (Printf.sprintf "Failed to unmarshal Domain.t: %s" m)
             )
          )

  let wait_ballooning ?timeout ?stall_timeout ?may_end_early _ vm =
    events := Wait_ballooning timeout :: !events ;
    if timeout <> None && timeout = !cancel_wait then
      raise (Xenopsd_error (Cancelled "simulated")) ;
    wait_ballooning_with ~locked:false ?timeout ?stall_timeout ?may_end_early vm

  let minimum_reboot_delay = 0.
end

module PCI = struct
  let plug _ (vm : Vm.id) (pci : Pci.t) _ = with_lock m (add_pci vm pci)

  let unplug _ vm pci = with_lock m (remove_pci vm pci)

  let get_state vm pci = with_lock m (pci_state vm pci)

  let get_device_action_request _vm _pci = None

  let dequarantine _ = ()
end

module VGPU = struct
  include Xenops_server_skeleton.VGPU

  let get_state vm vgpu = with_lock m (vgpu_state vm vgpu)
end

module VUSB = struct
  let plug _ _vm _vusb = ()

  let unplug _ _vm _vusb = ()

  let get_state vm vusb = with_lock m (vusb_state vm vusb)

  let get_device_action_request _vm _vusb = None
end

module VBD = struct
  let set_active _ (_vm : Vm.id) (_vbd : Vbd.t) (_b : bool) = ()

  let epoch_begin _ (_vm : Vm.id) (_disk : disk) (_persistent : bool) = ()

  let epoch_end _ (_vm : Vm.id) (_disk : disk) = ()

  let attach _ (vm : Vm.id) (vbd : Vbd.t) = with_lock m (add_vbd vm vbd)

  let activate _ (_vm : Vm.id) (_vbd : Vbd.t) = ()

  let unplug _ vm vbd _ = with_lock m (remove_vbd vm vbd)

  let deactivate _ vm vbd _ = with_lock m (remove_vbd vm vbd)

  let detach _ _vm _vbd = ()

  let insert _ _vm _vbd _disk = ()

  let eject _ _vm _vbd = ()

  let set_qos _ vm vbd = with_lock m (set_qos_vbd vm vbd)

  let get_state vm vbd = with_lock m (vbd_state vm vbd)

  let get_device_action_request _vm _vbd = None
end

module VIF = struct
  let set_active _ (_vm : Vm.id) (_vif : Vif.t) (_b : bool) = ()

  let plug _ vm vif = with_lock m (add_vif vm vif)

  let unplug _ vm vif _ = with_lock m (remove_vif vm vif)

  let move _ vm vif network = with_lock m (move_vif vm vif network)

  let set_carrier _ vm vif carrier = with_lock m (set_carrier vm vif carrier)

  let set_locking_mode _ vm vif mode = with_lock m (set_locking_mode vm vif mode)

  let set_ipv4_configuration _ vm vif ipv4_configuration =
    with_lock m (set_ipv4_configuration vm vif ipv4_configuration)

  let set_ipv6_configuration _ vm vif ipv6_configuration =
    with_lock m (set_ipv6_configuration vm vif ipv6_configuration)

  let set_pvs_proxy _ vm vif proxy = with_lock m (set_pvs_proxy vm vif proxy)

  let get_state vm vif = with_lock m (vif_state vm vif)

  let get_device_action_request _vm _vif = None

  let set_trunks _ vm vif trunks = with_lock m (set_trunks vm vif trunks)
end

module UPDATES = struct
  let get last timeout = Updates.get "UPDATES.get" last timeout updates
end

module DEBUG = struct
  let trigger cmd args =
    match (cmd, args) with
    | "reboot", [k] ->
        let d = DB.read_exn k in
        DB.write k {d with Domain.domain_action_request= Some Needs_reboot} ;
        Updates.add (Dynamic.Vm k) updates
    | "halt", [k] ->
        let d = DB.read_exn k in
        DB.write k {d with Domain.domain_action_request= Some Needs_poweroff} ;
        Updates.add (Dynamic.Vm k) updates
    | "check-vbd-plug-ordering", [k] ->
        let d = DB.read_exn k in
        let open Vbd in
        let plug_order = List.rev d.Domain.vbds in
        let rw, ro =
          List.partition (fun vbd -> vbd.mode = ReadWrite) plug_order
        in
        if rw @ ro <> plug_order then (
          debug "DEBUG.trigger: check-vbd-plug-ordering: ordering violation" ;
          raise (Xenopsd_error (Internal_error "check-vbd-plug-ordering"))
        )
    | _ ->
        debug "DEBUG.trigger cmd=%s Not_supported" cmd ;
        raise (Xenopsd_error (Unimplemented cmd))
end

let init () = ()
