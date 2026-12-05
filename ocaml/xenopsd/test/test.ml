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
(** @group Storage *)

open Xenops_interface
open Xenops_utils

module Client = Xenops_interface.XenopsAPI (Idl.Exn.GenClient (struct
  let rpc = Xenopsd.rpc_fn
end))

let dbg = "test"

let finally = Xapi_stdext_pervasives.Pervasiveext.finally

let expect_exception pred f =
  let exn =
    try
      f () ;
      failwith "Unexpected success"
    with Xenopsd_error e -> e
  in
  if pred exn then
    ()
  else
    raise (Xenopsd_error exn)

let fail_running f =
  expect_exception
    (function Bad_power_state (Running, Halted) -> true | _ -> false)
    f

let fail_connected f =
  expect_exception (function Device_is_connected -> true | _ -> false) f

let event_wait p =
  let finished = ref false in
  let event_id = ref None in
  while not !finished do
    let _, deltas, next_id = Client.UPDATES.get dbg !event_id (Some 30) in
    event_id := Some next_id ;
    List.iter (fun d -> if p d then finished := true) deltas
  done

let task_ended dbg id =
  match (Client.TASK.stat dbg id).Task.state with
  | Task.Completed _ | Task.Failed _ ->
      true
  | Task.Pending _ ->
      false

let wait_for_task id =
  let finished = function
    | Dynamic.Task id' ->
        id = id' && task_ended dbg id
    | _x ->
        false
  in
  event_wait finished ; id

let verbose_timings = ref false

let wait_for_tasks id =
  let module StringSet = Set.Make (struct
    type t = string

    let compare = compare
  end) in
  let ids =
    ref (List.fold_left (fun set x -> StringSet.add x set) StringSet.empty id)
  in
  let event_id = ref None in
  while not (StringSet.is_empty !ids) do
    let _, deltas, next_id = Client.UPDATES.get dbg !event_id (Some 30) in
    if !verbose_timings then (
      Printf.fprintf stderr "next_id = %d; deltas = %d" next_id
        (List.length deltas) ;
      flush stderr
    ) ;
    if deltas = [] then
      failwith (Printf.sprintf "no deltas, next_id = %d" next_id) ;
    event_id := Some next_id ;
    List.iter
      (function
        | Dynamic.Task id' ->
            (* ignore events on tasks that are not ours, they may have been deleted *)
            if StringSet.mem id' !ids && task_ended dbg id' then
              ids := StringSet.remove id' !ids
        | _ ->
            ()
        )
      deltas
  done

let success_task id =
  let t = Client.TASK.stat dbg id in
  D.debug "%s: destroying task %s" __FUNCTION__ id ;
  Client.TASK.destroy dbg id ;
  match t.Task.state with
  | Task.Completed _ ->
      ()
  | Task.Failed x -> (
    match Rpcmarshal.unmarshal Errors.error.Rpc.Types.ty x with
    | Ok x ->
        raise (Xenops_interface.Xenopsd_error x)
    | Error _ ->
        raise
          (Xenops_interface.Xenopsd_error
             (Errors.Internal_error (Jsonrpc.to_string x))
          )
  )
  | Task.Pending _ ->
      failwith "task pending"

let fail_not_built_task id =
  let t = Client.TASK.stat dbg id in
  D.debug "%s: destroying task %s" __FUNCTION__ id ;
  Client.TASK.destroy dbg id ;
  match t.Task.state with
  | Task.Completed _ ->
      failwith "task completed successfully: expected Domain_not_built"
  | Task.Failed x -> (
    match Rpcmarshal.unmarshal Xenops_interface.Errors.error.Rpc.Types.ty x with
    | Ok Errors.Domain_not_built ->
        ()
    | Ok x ->
        raise (Xenops_interface.Xenopsd_error x)
    | Error _ ->
        raise
          (Xenops_interface.Xenopsd_error
             (Errors.Internal_error (Jsonrpc.to_string x))
          )
  )
  | Task.Pending _ ->
      failwith "task pending"

let fail_invalid_vcpus_task id =
  let t = Client.TASK.stat dbg id in
  D.debug "%s: destroying task %s" __FUNCTION__ id ;
  Client.TASK.destroy dbg id ;
  match t.Task.state with
  | Task.Completed _ ->
      failwith "task completed successfully: expected Invalid_vcpus"
  | Task.Failed x -> (
    match Rpcmarshal.unmarshal Errors.error.Rpc.Types.ty x with
    | Ok (Invalid_vcpus _) ->
        ()
    | Ok x ->
        raise (Xenops_interface.Xenopsd_error x)
    | Error _ ->
        raise
          (Xenops_interface.Xenopsd_error
             (Errors.Internal_error (Jsonrpc.to_string x))
          )
  )
  | Task.Pending _ ->
      failwith "task pending"

let test_query _ =
  let (_ : Query.t) = Client.query dbg () in
  ()

let missing_vm = "missing"

let vm_test_remove_missing _ =
  let exn =
    try
      Client.VM.remove dbg missing_vm ;
      Some (Failure "VDI.remove succeeded")
    with
    | Xenopsd_error (Does_not_exist (_, _)) ->
        None
    | e ->
        Some e
  in
  Option.iter raise exn

let example_uuid = "c0ffeec0-ffee-c0ff-eec0-ffeec0ffeec0"

let ( ** ) = Int64.mul

let create_vm vmid =
  let open Vm in
  let _ =
    PV
      {
        framebuffer= false
      ; framebuffer_ip= Some "0.0.0.0"
      ; vncterm= true
      ; vncterm_ip= None
      ; pci_passthrough= false
      ; Vm.boot=
          Indirect
            {
              bootloader= "pygrub"
            ; extra_args= "extra"
            ; legacy_args= "legacy"
            ; bootloader_args= "bootloader"
            ; devices= [Local "0"; Local "1"]
            }
      }
  in
  let hvm =
    HVM
      {
        hap= true
      ; shadow_multiplier= 1.
      ; timeoffset= ""
      ; video_mib= 4
      ; video= Cirrus
      ; acpi= true
      ; serial= None
      ; keymap= Some "en-gb"
      ; vnc_ip= Some "hello"
      ; pci_emulations= ["1"]
      ; pci_passthrough= false
      ; boot_order= "boot"
      ; qemu_disk_cmdline= false
      ; qemu_stubdom= false
      ; firmware= Bios
      ; tpm= None
      }
  in
  {
    id= vmid
  ; name= "Example: " ^ vmid
  ; ssidref= 1l
  ; xsdata= [("xs", "data")]
  ; platformdata= [("platform", "data")]
  ; bios_strings= [("bios", "strings")]
  ; ty= hvm
  ; suppress_spurious_page_faults= true
  ; machine_address_size= None
  ; memory_static_max= 128L ** 1024L ** 1024L
  ; memory_dynamic_max= 128L ** 1024L ** 1024L
  ; memory_dynamic_min= 128L ** 1024L ** 1024L
  ; vcpu_max= 2
  ; vcpus= 2
  ; scheduler_params= {priority= None; affinity= []}
  ; on_crash= [Vm.Shutdown]
  ; on_shutdown= [Vm.Shutdown]
  ; on_reboot= [Vm.Start]
  ; on_softreboot= [Vm.Softreboot]
  ; pci_msitranslate= true
  ; pci_power_mgmt= false
  ; has_vendor_device= false
  ; generation_id= None
  ; pxe_dhcp_ipv4_allowed= true
  ; pxe_dhcp_ipv6_allowed= true
  }

let sl x =
  Printf.sprintf "[ %s ]"
    (String.concat "; " (List.map (fun (k, v) -> k ^ ":" ^ v) x))

let rpc_of_action = Rpcmarshal.marshal Vm.action.Rpc.Types.ty

let rpc_of_video_card = Rpcmarshal.marshal Vm.video_card.Rpc.Types.ty

type disk_list = Xenops_types.TopLevel.disk list [@@deriving rpcty]

let rpc_of_disk = Rpcmarshal.marshal Xenops_types.TopLevel.disk.Rpc.Types.ty

let rpc_of_disk_list = Rpcmarshal.marshal disk_list.Rpc.Types.ty

let rpc_of_network_t = Rpcmarshal.marshal Network.t.Rpc.Types.ty

let rpc_of_qos_scheduler = Rpcmarshal.marshal Vbd.qos_scheduler.Rpc.Types.ty

let assert_equal (type a) ~msg ?printer (a : a) b =
  match printer with
  | None ->
      Alcotest.(check bool) msg true (a = b)
  | Some printer ->
      let module T = struct
        type t = a

        let pp ppf (v : t) = Fmt.of_to_string printer ppf v

        let equal = ( = )
      end in
      Alcotest.(check (module T)) msg a b

let vm_assert_equal vm vm' =
  let open Vm in
  assert_equal ~msg:"id" ~printer:(fun x -> x) vm.id vm'.id ;
  assert_equal ~msg:"name" ~printer:(fun x -> x) vm.name vm'.name ;
  assert_equal ~msg:"ssidref" ~printer:Int32.to_string vm.ssidref vm'.ssidref ;
  assert_equal ~msg:"xsdata" ~printer:sl vm.xsdata vm'.xsdata ;
  assert_equal ~msg:"platformdata" ~printer:sl vm.platformdata vm'.platformdata ;
  assert_equal ~msg:"bios_strings" ~printer:sl vm.bios_strings vm'.bios_strings ;
  assert_equal ~msg:"suppress_spurious_page_faults" ~printer:string_of_bool
    vm.suppress_spurious_page_faults vm'.suppress_spurious_page_faults ;
  assert_equal ~msg:"machine_address_size"
    ~printer:(function None -> "None" | Some x -> string_of_int x)
    vm.machine_address_size vm'.machine_address_size ;
  assert_equal ~msg:"memory_static_max" ~printer:Int64.to_string
    vm.memory_static_max vm'.memory_static_max ;
  assert_equal ~msg:"memory_dynamic_max" ~printer:Int64.to_string
    vm.memory_dynamic_max vm'.memory_dynamic_max ;
  assert_equal ~msg:"memory_dynamic_min" ~printer:Int64.to_string
    vm.memory_dynamic_min vm'.memory_dynamic_min ;
  assert_equal ~msg:"vcpu_max" ~printer:string_of_int vm.vcpu_max vm'.vcpu_max ;
  assert_equal ~msg:"vcpus" ~printer:string_of_int vm.vcpus vm'.vcpus ;
  assert_equal ~msg:"on_crash"
    ~printer:(fun x ->
      String.concat ", "
        (List.map (fun x -> x |> rpc_of_action |> Jsonrpc.to_string) x)
    )
    vm.on_crash vm'.on_crash ;
  assert_equal ~msg:"on_shutdown"
    ~printer:(fun x ->
      String.concat ", "
        (List.map (fun x -> x |> rpc_of_action |> Jsonrpc.to_string) x)
    )
    vm.on_shutdown vm'.on_shutdown ;
  assert_equal ~msg:"on_reboot"
    ~printer:(fun x ->
      String.concat ", "
        (List.map (fun x -> x |> rpc_of_action |> Jsonrpc.to_string) x)
    )
    vm.on_reboot vm'.on_reboot ;
  assert_equal ~msg:"has_vendor_device" ~printer:string_of_bool
    vm.has_vendor_device vm'.has_vendor_device ;
  assert_equal ~msg:"pxe_dhcp_ipv4_allowed" ~printer:string_of_bool
    vm.pxe_dhcp_ipv4_allowed vm'.pxe_dhcp_ipv4_allowed ;
  assert_equal ~msg:"pxe_dhcp_ipv6_allowed" ~printer:string_of_bool
    vm.pxe_dhcp_ipv6_allowed vm'.pxe_dhcp_ipv6_allowed ;
  let is_hvm vm =
    match vm.ty with HVM _ -> true | PV _ | PVinPVH _ | PVH _ -> false
  in
  assert_equal ~msg:"HVM-ness" ~printer:string_of_bool (is_hvm vm) (is_hvm vm') ;
  match (vm.ty, vm'.ty) with
  | HVM _, (PV _ | PVinPVH _ | PVH _) | (PV _ | PVinPVH _ | PVH _), HVM _ ->
      failwith "HVM-ness"
  | HVM h, HVM h' ->
      assert_equal ~msg:"HAP" ~printer:string_of_bool h.hap h'.hap ;
      assert_equal ~msg:"shadow_multipler" ~printer:string_of_float
        h.shadow_multiplier h'.shadow_multiplier ;
      assert_equal ~msg:"timeoffset"
        ~printer:(fun x -> x)
        h.timeoffset h'.timeoffset ;
      assert_equal ~msg:"video_mib" ~printer:string_of_int h.video_mib
        h'.video_mib ;
      assert_equal ~msg:"video"
        ~printer:(fun x -> x |> rpc_of_video_card |> Jsonrpc.to_string)
        h.video h'.video ;
      assert_equal ~msg:"acpi" ~printer:string_of_bool h.acpi h'.acpi ;
      assert_equal ~msg:"serial"
        ~printer:(Option.value ~default:"None")
        h.serial h'.serial ;
      assert_equal ~msg:"keymap"
        ~printer:(Option.value ~default:"None")
        h.keymap h'.keymap ;
      assert_equal ~msg:"vnc_ip"
        ~printer:(Option.value ~default:"None")
        h.vnc_ip h'.vnc_ip ;
      assert_equal ~msg:"pci_emulations" ~printer:(String.concat ";")
        h.pci_emulations h'.pci_emulations ;
      assert_equal ~msg:"pci_passthrough" ~printer:string_of_bool
        h.pci_passthrough h'.pci_passthrough ;
      assert_equal ~msg:"boot_order"
        ~printer:(fun x -> x)
        h.boot_order h'.boot_order ;
      assert_equal ~msg:"qemu_disk_cmdline" ~printer:string_of_bool
        h.qemu_disk_cmdline h'.qemu_disk_cmdline
  | (PV p | PVinPVH p | PVH p), (PV p' | PVinPVH p' | PVH p') -> (
      assert_equal ~msg:"framebuffer" ~printer:string_of_bool p.framebuffer
        p'.framebuffer ;
      assert_equal ~msg:"vncterm" ~printer:string_of_bool p.vncterm p'.vncterm ;
      assert_equal ~msg:"vncterm_ip"
        ~printer:(Option.value ~default:"None")
        p.vncterm_ip p'.vncterm_ip ;
      match (p.boot, p'.boot) with
      | Direct _, Indirect _ | Indirect _, Direct _ ->
          failwith "pv-boot-ness"
      | Direct x, Direct x' ->
          assert_equal ~msg:"kernel" ~printer:(fun x -> x) x.kernel x'.kernel ;
          assert_equal ~msg:"cmdline" ~printer:(fun x -> x) x.cmdline x'.cmdline ;
          assert_equal ~msg:"ramdisk"
            ~printer:(function None -> "None" | Some x -> x)
            x.ramdisk x'.ramdisk
      | Indirect x, Indirect x' ->
          assert_equal ~msg:"bootloader"
            ~printer:(fun x -> x)
            x.bootloader x'.bootloader ;
          assert_equal ~msg:"extra_args"
            ~printer:(fun x -> x)
            x.extra_args x'.extra_args ;
          assert_equal ~msg:"legacy_args"
            ~printer:(fun x -> x)
            x.legacy_args x'.legacy_args ;
          assert_equal ~msg:"bootloader_args"
            ~printer:(fun x -> x)
            x.bootloader_args x'.bootloader_args ;
          assert_equal ~msg:"devices"
            ~printer:(fun x -> x |> rpc_of_disk_list |> Jsonrpc.to_string)
            x.devices x'.devices
    )

let with_vm id f =
  let vm = create_vm id in
  let (id : Vm.id) = Client.VM.add dbg vm in
  finally
    (fun () -> f id)
    (fun () ->
      let _, state = Client.VM.stat dbg id in
      ( match state.Vm.power_state with
      | Running | Paused -> (
          Printf.fprintf stderr "VM is running or paused; shutting down" ;
          try Client.VM.shutdown dbg id None |> wait_for_task |> success_task
          with e ->
            Printf.fprintf stderr "Caught failure during with_vm cleanup: %s"
              (Printexc.to_string e) ;
            raise e
        )
      | _ ->
          ()
      ) ;
      try Client.VM.remove dbg id
      with e ->
        Printf.fprintf stderr "Caught failure during with_vm cleanup: %s"
          (Printexc.to_string e) ;
        raise e
    )

let vm_test_add_remove _ = with_vm example_uuid (fun _ -> ())

let vm_test_create_destroy _ =
  with_vm example_uuid (fun id ->
      Client.VM.create dbg id |> wait_for_task |> success_task ;
      Client.VM.destroy dbg id |> wait_for_task |> success_task
  )

let vm_test_pause_unpause _ =
  with_vm example_uuid (fun id ->
      Client.VM.create dbg id |> wait_for_task |> success_task ;
      Client.VM.pause dbg id |> wait_for_task |> fail_not_built_task ;
      Client.VM.destroy dbg id |> wait_for_task |> success_task
  )

let vm_test_build_pause_unpause _ =
  with_vm example_uuid (fun id ->
      Client.VM.create dbg id |> wait_for_task |> success_task ;
      Client.VM.build dbg id false |> wait_for_task |> success_task ;
      Client.VM.unpause dbg id |> wait_for_task |> success_task ;
      Client.VM.create_device_model dbg id false
      |> wait_for_task
      |> success_task ;
      Client.VM.unpause dbg id |> wait_for_task |> success_task ;
      Client.VM.pause dbg id |> wait_for_task |> success_task ;
      Client.VM.destroy dbg id |> wait_for_task |> success_task
  )

let vm_test_build_vcpus _ =
  with_vm example_uuid (fun id ->
      Client.VM.create dbg id |> wait_for_task |> success_task ;
      Client.VM.build dbg id false |> wait_for_task |> success_task ;
      Client.VM.set_vcpus dbg id 1 |> wait_for_task |> fail_not_built_task ;
      Client.VM.create_device_model dbg id false
      |> wait_for_task
      |> success_task ;
      Client.VM.unpause dbg id |> wait_for_task |> success_task ;
      Client.VM.set_vcpus dbg id 1 |> wait_for_task |> success_task ;
      let state = Client.VM.stat dbg id |> snd in
      if state.Vm.vcpu_target <> 1 then
        failwith (Printf.sprintf "vcpu_target %d <> 1" state.Vm.vcpu_target) ;
      Client.VM.set_vcpus dbg id 2 |> wait_for_task |> success_task ;
      let state = Client.VM.stat dbg id |> snd in
      if state.Vm.vcpu_target <> 2 then
        failwith (Printf.sprintf "vcpu_target %d <> 2" state.Vm.vcpu_target) ;
      Client.VM.set_vcpus dbg id 4 |> wait_for_task |> fail_invalid_vcpus_task ;
      Client.VM.set_vcpus dbg id 0 |> wait_for_task |> fail_invalid_vcpus_task ;
      Client.VM.destroy dbg id |> wait_for_task |> success_task
  )

let vm_test_add_list_remove _ =
  with_vm example_uuid (fun id ->
      let vm = create_vm example_uuid in
      let (vms : (Vm.t * Vm.state) list) = Client.VM.list dbg () in
      let vm' = List.find (fun x -> x.Vm.id = id) (List.map fst vms) in
      vm_assert_equal vm vm'
  )

let vm_remove_running _ =
  with_vm example_uuid (fun id ->
      Client.VM.create dbg id |> wait_for_task |> success_task ;
      Client.VM.build dbg id false |> wait_for_task |> success_task ;
      Client.VM.create_device_model dbg id false
      |> wait_for_task
      |> success_task ;
      Client.VM.unpause dbg id |> wait_for_task |> success_task ;
      fail_running (fun () -> Client.VM.remove dbg id) ;
      Client.VM.destroy dbg id |> wait_for_task |> success_task
  )

let vm_test_start_shutdown _ =
  with_vm example_uuid (fun id ->
      Client.VM.start dbg id false |> wait_for_task |> success_task ;
      fail_running (fun () -> Client.VM.remove dbg id) ;
      Client.VM.shutdown dbg id None |> wait_for_task |> success_task
  )

let vm_test_parallel_start_shutdown _ =
  let ints = List.init (1000 + 1) string_of_int in
  let t = Unix.gettimeofday () in
  let ids =
    List.map
      (fun x ->
        let vm = create_vm x in
        Client.VM.add dbg vm
      )
      ints
  in
  if !verbose_timings then (
    Printf.fprintf stderr "VM.adds took %.1f\n" (Unix.gettimeofday () -. t) ;
    flush stderr
  ) ;
  let t = Unix.gettimeofday () in
  let tasks = List.map (fun id -> Client.VM.start dbg id false) ids in
  D.debug "Waiting for tasks: %s" (String.concat ", " tasks) ;
  wait_for_tasks tasks ;
  if !verbose_timings then (
    Printf.fprintf stderr "Cleaning up tasks\n" ;
    flush stderr
  ) ;
  List.iter success_task tasks ;
  if !verbose_timings then (
    Printf.fprintf stderr "VM.starts took %.1f\n" (Unix.gettimeofday () -. t) ;
    flush stderr
  ) ;
  let t = Unix.gettimeofday () in
  let tasks = List.map (fun id -> Client.VM.shutdown dbg id None) ids in
  wait_for_tasks tasks ;
  if !verbose_timings then (
    Printf.fprintf stderr "Cleaning up tasks\n" ;
    flush stderr
  ) ;
  List.iter success_task tasks ;
  if !verbose_timings then (
    Printf.fprintf stderr "VM.shutdown took %.1f\n" (Unix.gettimeofday () -. t) ;
    flush stderr
  ) ;
  let t = Unix.gettimeofday () in
  List.iter (fun id -> Client.VM.remove dbg id) ids ;
  if !verbose_timings then (
    Printf.fprintf stderr "VM.remove took %.1f\n" (Unix.gettimeofday () -. t) ;
    flush stderr
  ) ;
  ()

let vm_test_consoles _ = ()

let vm_test_reboot _ =
  with_vm example_uuid (fun id ->
      Client.VM.create dbg id |> wait_for_task |> success_task ;
      Client.VM.build dbg id false |> wait_for_task |> success_task ;
      Client.VM.create_device_model dbg id false
      |> wait_for_task
      |> success_task ;
      Client.VM.unpause dbg id |> wait_for_task |> success_task ;
      let state : Vm.state = Client.VM.stat dbg id |> snd in
      Client.DEBUG.trigger dbg "reboot" [id] ;
      (* ... need to wait for the domain id to change *)
      event_wait (function
        | Dynamic.Vm id' -> (
            id = id'
            &&
            match try Some (Client.VM.stat dbg id) with _ -> None with
            | Some (_, vm_state) ->
                vm_state.Vm.domids <> state.Vm.domids
            | _ ->
                false
          )
        | _ ->
            false
        ) ;
      Client.VM.shutdown dbg id None |> wait_for_task |> success_task
  )

let vm_test_halt _ =
  with_vm example_uuid (fun id ->
      Client.VM.create dbg id |> wait_for_task |> success_task ;
      Client.VM.build dbg id false |> wait_for_task |> success_task ;
      Client.VM.create_device_model dbg id false
      |> wait_for_task
      |> success_task ;
      Client.VM.unpause dbg id |> wait_for_task |> success_task ;
      Client.DEBUG.trigger dbg "halt" [id] ;
      (* ... need to wait for the domain ids to disappear *)
      event_wait (function
        | Dynamic.Vm id' -> (
            id = id'
            &&
            match try Some (Client.VM.stat dbg id) with _ -> None with
            | Some (_, vm_state) ->
                vm_state.Vm.domids = []
            | _ ->
                false
          )
        | _ ->
            false
        )
  )

let vm_test_suspend_resume _ =
  with_vm example_uuid (fun id ->
      Client.VM.create dbg id |> wait_for_task |> success_task ;
      Client.VM.build dbg id false |> wait_for_task |> success_task ;
      Client.VM.create_device_model dbg id false
      |> wait_for_task
      |> success_task ;
      Client.VM.unpause dbg id |> wait_for_task |> success_task ;
      Client.VM.suspend dbg id (Local "/tmp/suspend-image")
      |> wait_for_task
      |> success_task ;
      Client.VM.resume dbg id (Local "/tmp/suspend-image")
      |> wait_for_task
      |> success_task ;
      Client.VM.unpause dbg id |> wait_for_task |> success_task ;
      Client.VM.shutdown dbg id None |> wait_for_task |> success_task ;
      Client.VM.destroy dbg id |> wait_for_task |> success_task
  )

module Handshake = Xenops_migrate.Handshake

(* What the destination of a migration does with each connection on
   /migrate/vm: the source opens a new one for every attempt to send the VM *)
type fake_attempt =
  | Refuse of Errors.error
      (** report this error, as the destination does when it cannot reserve
          memory for the VM *)
  | Cancel  (** accept the VM, then cancel the migration task *)
  | Cancel_and_refuse of Errors.error
      (** cancel the migration task, then refuse the VM with this error *)
  | Complete  (** receive the VM *)
  | Accept
      (** accept the VM and its memory connection, until the source closes
          them *)
  | Receive  (** receive the VM if the source sends it, as [Complete] *)
  | Receive_up_to of int64
      (** as [Receive] if the memory_limit sent is at most this, otherwise
          refuse it with Cannot_free_this_much_memory, as a destination with
          only that much free memory *)
  | Refuse_after_vgpu of Errors.error
      (** for a VM with a vGPU: accept its vGPU connection, then refuse the VM
          with this error *)
  | Fail_after_save of Errors.error
      (** receive the memory of the VM, then report this error at the last
          synchronisation point, once the source has suspended the VM *)

(* For each attempt: the memory dynamic range of the source domain and the
   memory_limit the source sent *)
type fake_observed = {pinned: int64 * int64; memory_limit: int64}

(* Act as the destination of the migration [task] of [id] on [sock], following
   [attempts], and return what each attempt observed. The source runs on a
   xenopsd worker thread. Every connection is closed when leaving, even on
   error, so that the source never waits for us. *)
let fake_destination sock id task attempts =
  let with_connection f =
    let fd, _ = Unix.accept sock in
    finally
      (fun () ->
        Unix.setsockopt_float fd Unix.SO_RCVTIMEO 30. ;
        f fd
      )
      (fun () -> Unix.close fd)
  in
  (* Return the headers, with lowercase names *)
  let read_request fd =
    let ic = Unix.in_channel_of_descr fd in
    let rec read_headers acc =
      match String.trim (input_line ic) with
      | "" ->
          acc
      | line -> (
        match String.index_opt line ':' with
        | Some i ->
            let name = String.lowercase_ascii (String.sub line 0 i) in
            let value =
              String.trim (String.sub line (i + 1) (String.length line - i - 1))
            in
            read_headers ((name, value) :: acc)
        | None ->
            read_headers acc
      )
    in
    let headers = read_headers [] in
    let length =
      Option.fold ~none:0 ~some:int_of_string
        (List.assoc_opt "content-length" headers)
    in
    let (_ : string) = really_input_string ic length in
    headers
  in
  let cookie headers key =
    List.assoc "cookie" headers
    |> String.split_on_char ';'
    |> List.find_map (fun kv ->
        match String.split_on_char '=' (String.trim kv) with
        | [k; v] when k = key ->
            Some v
        | _ ->
            None
    )
    |> Option.get
  in
  let write fd s =
    let (_ : int) = Unix.write_substring fd s 0 (String.length s) in
    ()
  in
  (* Wait until the source closes the connection *)
  let drain fd =
    let buf = Bytes.create 4096 in
    let rec loop () =
      match Unix.read fd buf 0 (Bytes.length buf) with
      | 0 ->
          ()
      | _ ->
          loop ()
      | exception Unix.Unix_error _ ->
          ()
    in
    loop ()
  in
  (* VM.import_metadata, the source only logs the id it returns *)
  with_connection (fun fd ->
      let (_ : (string * string) list) = read_request fd in
      let response = Xmlrpc.string_of_response (Rpc.success (Rpc.String "")) in
      write fd
        (Printf.sprintf "HTTP/1.1 200 OK\r\ncontent-length: %d\r\n\r\n%s"
           (String.length response) response
        )
  ) ;
  let attempt what =
    with_connection @@ fun vm_fd ->
    let headers = read_request vm_fd in
    ( match what with
    | Refuse_after_vgpu _ ->
        (* the source then sends its vGPU, before the first handshake *)
        with_connection (fun vgpu_fd ->
            let (_ : (string * string) list) = read_request vgpu_fd in
            Handshake.send vgpu_fd Handshake.Success ;
            (* Synchronisation point 1-vgpu *)
            Handshake.recv_success vm_fd
        )
    | _ ->
        ()
    ) ;
    let domain = Xenops_server_simulator.DB.read_exn id in
    let observed =
      {
        pinned=
          Xenops_server_simulator.Domain.
            (domain.memory_dynamic_min, domain.memory_dynamic_max)
      ; memory_limit= Int64.of_string (cookie headers "memory_limit")
      }
    in
    let what =
      match what with
      | Receive_up_to limit when observed.memory_limit > limit ->
          Refuse (Cannot_free_this_much_memory (observed.memory_limit, limit))
      | Receive_up_to _ ->
          Receive
      | Refuse_after_vgpu error ->
          Refuse error
      | what ->
          what
    in
    ( match what with
    | Refuse error ->
        let error = Rpcmarshal.marshal Errors.error.Rpc.Types.ty error in
        Handshake.send vm_fd (Handshake.Error (Jsonrpc.to_string error))
    | Cancel ->
        (* the source notices at its next cancellation point, in VM_save *)
        Client.TASK.cancel dbg task ;
        Handshake.send vm_fd Handshake.Success ;
        with_connection (fun mem_fd ->
            let (_ : (string * string) list) = read_request mem_fd in
            Handshake.send mem_fd Handshake.Success ;
            drain mem_fd
        )
    | Cancel_and_refuse error ->
        Client.TASK.cancel dbg task ;
        let error = Rpcmarshal.marshal Errors.error.Rpc.Types.ty error in
        Handshake.send vm_fd (Handshake.Error (Jsonrpc.to_string error))
    | (Complete | Receive) as what -> (
        Handshake.send vm_fd Handshake.Success ;
        with_connection (fun mem_fd ->
            let (_ : (string * string) list) = read_request mem_fd in
            Handshake.send mem_fd Handshake.Success ;
            (* Synchronisation point 1-mem ACK *)
            Handshake.recv_success vm_fd ;
            (* the memory image, until the source has suspended the VM *)
            drain mem_fd
        ) ;
        (* Synchronisation points 3 and 4, unless the source failed to
           suspend the VM *)
        try
          Handshake.recv_success vm_fd ;
          Handshake.send vm_fd Handshake.Success
        with e when what = Receive ->
          D.debug "no VM: %s" (Printexc.to_string e)
      )
    | Accept ->
        Handshake.send vm_fd Handshake.Success ;
        with_connection (fun mem_fd ->
            let (_ : (string * string) list) = read_request mem_fd in
            Handshake.send mem_fd Handshake.Success ;
            drain mem_fd
        )
    | Fail_after_save error ->
        let vm, _ = Client.VM.stat dbg id in
        Handshake.send vm_fd Handshake.Success ;
        with_connection (fun mem_fd ->
            let (_ : (string * string) list) = read_request mem_fd in
            Handshake.send mem_fd Handshake.Success ;
            Handshake.recv_success vm_fd ;
            drain mem_fd
        ) ;
        (* Synchronisation point 3, then an error instead of point 4. The
           source has renamed its VM: a destination on the same host now has
           a VM with the original id *)
        Handshake.recv_success vm_fd ;
        let (_ : Vm.id) = Client.VM.add dbg vm in
        let error = Rpcmarshal.marshal Errors.error.Rpc.Types.ty error in
        Handshake.send vm_fd (Handshake.Error (Jsonrpc.to_string error))
    | Receive_up_to _ | Refuse_after_vgpu _ ->
        assert false
    ) ;
    drain vm_fd ; observed
  in
  List.map attempt attempts

let mib = 1024L ** 1024L

(* By default the VM of the migration tests balloons between 64 and 128 MiB *)
let ballooning vm = {vm with Vm.memory_dynamic_min= 64L ** mib}

(* Run [f] with the simulator reporting [guest_memory] as the memory of the
   guest, given its dynamic_max *)
let with_guest_memory guest_memory f =
  let old = !Xenops_server_simulator.guest_memory in
  Xenops_server_simulator.guest_memory := guest_memory ;
  finally f (fun () -> Xenops_server_simulator.guest_memory := old)

(* Run [f] with migration-balloon-down-first set to [value] *)
let with_balloon_down_first value f =
  let old = !Xenops_server.migration_balloon_down_first in
  Xenops_server.migration_balloon_down_first := value ;
  finally f (fun () -> Xenops_server.migration_balloon_down_first := old)

type migration_outcome =
  | Fails of (Errors.error -> bool)
      (** the migration fails with an error that satisfies this predicate, and
          the VM keeps running with its original memory dynamic range *)
  | Succeeds  (** the VM is migrated away *)
  | Observe of bool ref
      (** either, and the VM keeps its original memory dynamic range if it is
          not migrated away; set to whether it was *)
  | Fails_suspended of (Errors.error -> bool)
      (** the migration fails, after the source suspended the VM, with an
          error that satisfies this predicate, and the VM keeps the range it
          was suspended with *)

(* Start a VM whose guest uses [guest_memory] and migrate it to
   [fake_destination], which follows [attempts], then check [outcome]. Return
   what the destination observed. *)
let migrate_to_fake_destination ?(customise = ballooning)
    ?(guest_memory = Fun.id) ?(localhost = false) ?(vgpu = false) attempts
    outcome =
  with_guest_memory guest_memory @@ fun () ->
  let vm = customise (create_vm example_uuid) in
  let id = Client.VM.add dbg vm in
  ( if vgpu then
      match Rpcmarshal.unmarshal Vgpu.t.Rpc.Types.ty Rpc.(Dict []) with
      | Ok vgpu ->
          let (_ : Vgpu.id) =
            Client.VGPU.add dbg {vgpu with Vgpu.id= (id, "0")}
          in
          ()
      | Error (`Msg m) ->
          failwith m
  ) ;
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  let sock_closed = ref false in
  let close_sock () =
    if not !sock_closed then (
      sock_closed := true ;
      Unix.close sock
    )
  in
  finally
    (fun () ->
      Client.VM.create dbg id |> wait_for_task |> success_task ;
      Client.VM.build dbg id false |> wait_for_task |> success_task ;
      Client.VM.create_device_model dbg id false
      |> wait_for_task
      |> success_task ;
      Client.VM.unpause dbg id |> wait_for_task |> success_task ;
      (* in case the source never connects *)
      Unix.setsockopt_float sock Unix.SO_RCVTIMEO 30. ;
      Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0)) ;
      Unix.listen sock 1 ;
      let port =
        match Unix.getsockname sock with
        | Unix.ADDR_INET (_, port) ->
            port
        | _ ->
            assert false
      in
      let url = Printf.sprintf "http://127.0.0.1:%d" port in
      let task = Client.VM.migrate dbg id [] [] [] url false false localhost in
      let observed = fake_destination sock id task attempts in
      (* Make any further attempt of the source fail, rather than wait *)
      close_sock () ;
      let restored () =
        let domain = Xenops_server_simulator.DB.read_exn id in
        assert_equal ~msg:"memory_dynamic_min" ~printer:Int64.to_string
          vm.Vm.memory_dynamic_min
          domain.Xenops_server_simulator.Domain.memory_dynamic_min ;
        assert_equal ~msg:"memory_dynamic_max" ~printer:Int64.to_string
          vm.Vm.memory_dynamic_max
          domain.Xenops_server_simulator.Domain.memory_dynamic_max
      and gone () =
        expect_exception
          (function Does_not_exist _ -> true | _ -> false)
          (fun () -> ignore (Client.VM.stat dbg id))
      in
      ( match outcome with
      | Fails error ->
          expect_exception error (fun () -> wait_for_task task |> success_task) ;
          restored ()
      | Succeeds ->
          wait_for_task task |> success_task ;
          gone ()
      | Observe migrated -> (
        match wait_for_task task |> success_task with
        | () ->
            migrated := true ;
            gone ()
        | exception Xenopsd_error _ ->
            migrated := false ;
            restored ()
      )
      | Fails_suspended error ->
          expect_exception error (fun () -> wait_for_task task |> success_task) ;
          let domain = Xenops_server_simulator.DB.read_exn id in
          assert_equal ~msg:"suspended" ~printer:string_of_bool true
            domain.Xenops_server_simulator.Domain.suspended ;
          assert_equal ~msg:"pinned" ~printer:Int64.to_string
            domain.Xenops_server_simulator.Domain.memory_dynamic_min
            domain.Xenops_server_simulator.Domain.memory_dynamic_max
      ) ;
      observed
    )
    (fun () ->
      close_sock () ;
      if vgpu then Client.VGPU.remove dbg (id, "0") ;
      match Client.VM.stat dbg id with
      | _, {Vm.power_state= Running | Paused; _} ->
          Client.VM.shutdown dbg id None |> wait_for_task |> success_task ;
          Client.VM.remove dbg id
      | _ ->
          Client.VM.remove dbg id ;
          (* a domain left suspended by a migration that failed late *)
          if Xenops_server_simulator.DB.exists id then
            Xenops_server_simulator.DB.delete id
      | exception Xenopsd_error (Does_not_exist _) ->
          (* migrated away: only the suspended domain remains here *)
          Xenops_server_simulator.DB.delete id
    )

(* The source pinned the memory dynamic range at [expected], then sent the
   memory_limit of the domain with a guest that uses [guest_memory] *)
let assert_pinned ?(guest_memory = Fun.id) ~msg expected observed =
  let printer (min, max) = Printf.sprintf "(%Ld, %Ld)" min max in
  assert_equal ~msg ~printer (expected, expected) observed.pinned ;
  assert_equal ~msg:(msg ^ ": memory_limit") ~printer:Int64.to_string
    (Int64.add (guest_memory expected) Xenops_server_simulator.memory_offset)
    observed.memory_limit

(* A failed or cancelled migration must restore the memory dynamic range of
   the source VM, which it pinned to stop ballooning *)
let vm_test_migrate_failure_restores_memory ~cancel _ =
  let attempts =
    if cancel then
      [Cancel]
    else
      [Refuse (Vms_failed_to_cooperate [])]
  in
  let observed =
    migrate_to_fake_destination attempts
      (Fails
         (function
         | Cancelled _ ->
             cancel
         | Vms_failed_to_cooperate _ ->
             not cancel
         | _ ->
             false
         )
      )
  in
  (* By default the VM is ballooned down first, and not sent again *)
  match observed with
  | [o] ->
      let vm = ballooning (create_vm example_uuid) in
      assert_pinned ~msg:"pinned at dynamic_min" vm.Vm.memory_dynamic_min o
  | _ ->
      Alcotest.fail "one attempt expected"

(* Run [f] with the simulator modelling the balloon driver of the Windows PV
   drivers (unless [driver] is false), squeezed giving the domain [target]
   until it is pinned, and the memory-offset that squeezed recorded exceeding
   the pages the guest does not see by [offset_error] *)
let with_balloon_active_driver ?(settle = true) ?(driver = true) ?target
    ?(offset_error = 0L) f =
  let open Xenops_server_simulator in
  Xenops_server.migration_settle_balloon_driver := settle ;
  balloon_active_driver := driver ;
  squeezed_target := target ;
  memory_offset_error := offset_error ;
  clock := 0. ;
  finally f (fun () ->
      Xenops_server.migration_settle_balloon_driver := false ;
      balloon_active_driver := false ;
      balloon_active_at_start := false ;
      squeezed_target := None ;
      memory_offset_error := 0L ;
      Hashtbl.reset balloon_active
  )

(* The sizes at which VM_migrate pinned the memory of the VM, in order *)
let pinned_sizes () =
  List.rev !Xenops_server_simulator.events
  |> List.filter_map (function
    | Xenops_server_simulator.Dynamic_range (min, max) when min = max ->
        Some min
    | _ ->
        None
    )

(* A guest that cannot shrink below 96 MiB *)
let stalls_at_96_mib = Int64.max (96L ** mib)

(* Migrate a VM whose guest uses [guest_memory], by default a guest that
   cannot shrink below 96 MiB, to a destination that follows [attempts], and
   check that the attempts were pinned at [expected]. With [driver], the guest
   has the balloon driver of the Windows PV drivers: when the guest cannot
   shrink to the pin, the driver stays active and the guest would ignore the
   suspend request of VM_save. The VM is then pinned again 1 MiB above the size
   of its guest, which the guest reaches by giving back memory, and sent at
   that size. *)
let vm_test_migrate_stalled_balloon ?(balloon_down_first = true)
    ?(driver = true) ?(guest_memory = stalls_at_96_mib) attempts expected _ =
  with_balloon_down_first balloon_down_first @@ fun () ->
  let migrate () =
    migrate_to_fake_destination ~guest_memory attempts Succeeds
  in
  let observed =
    if driver then
      with_balloon_active_driver migrate
    else
      migrate ()
  in
  assert_equal ~msg:"attempts" ~printer:string_of_int (List.length expected)
    (List.length observed) ;
  List.iter2
    (fun size o -> assert_pinned ~guest_memory ~msg:"pinned" size o)
    expected observed

(* The balloon driver is active and the VM cannot be pinned above the size of
   its guest, which holds dynamic_max: VM_save fails as before, and the
   original range is restored *)
let vm_test_migrate_stalled_balloon_at_dynamic_max _ =
  with_balloon_active_driver @@ fun () ->
  let guest_memory = Fun.const (128L ** mib) in
  let observed =
    migrate_to_fake_destination ~guest_memory [Accept]
      (Fails
         (function Ballooning_timeout_before_migration -> true | _ -> false)
      )
  in
  match observed with
  | [o] ->
      assert_pinned ~guest_memory ~msg:"pinned at dynamic_min" (64L ** mib) o
  | _ ->
      Alcotest.fail "one attempt expected"

(* Xenops_utils.wait_balloon_driver, with additional-ballooning-timeout 120 s
   and a clock that advances only while it waits. The balloon driver becomes
   inactive at [inactive_at], never by default; the memory of the domain at
   time t is [memory t]. Check that the wait ends at [ends], with
   Ballooning_timeout_before_migration if [timed_out]. *)
let vm_test_wait_balloon_driver ?stall_timeout ?may_end_early ?inactive_at
    memory ~ends ~timed_out _ =
  let clock = ref 0. in
  let wait_inactive s =
    if s <= 0. then Alcotest.fail "a wait of no time" ;
    match inactive_at with
    | Some t when t <= !clock +. s ->
        clock := Float.max !clock t ;
        true
    | _ ->
        clock := !clock +. s ;
        false
  in
  let timed_out' =
    try
      Xenops_utils.wait_balloon_driver ?stall_timeout
        ?may_end_early:(Option.map (fun f () -> f !clock) may_end_early)
        ~timeout:120.
        ~now:(fun () -> !clock)
        ~memory:(fun () -> memory !clock)
        ~wait_inactive () ;
      false
    with Xenopsd_error Ballooning_timeout_before_migration -> true
  in
  assert_equal ~msg:"timed out" ~printer:string_of_bool timed_out timed_out' ;
  assert_equal ~msg:"end of the wait" ~printer:string_of_float ends !clock

(* The memory of a guest that gives back memory at the times at which a
   Windows guest using most of its memory did, in seconds after it was pinned
   at dynamic_min, then stalls *)
let slowly_ballooning t =
  List.length
    (List.filter
       (fun t' -> t' <= t)
       [1.; 2.; 20.; 25.; 26.; 33.; 44.; 51.; 63.; 64.; 66.; 78.]
    )
  |> Int64.of_int

(* Migrate a VM with migration-ballooning-stall-timeout set to [configured],
   or left at its default, and migration_settle_balloon_driver to [settle],
   true unless said, and check the stall_timeout of each wait for its balloon
   driver: [expected], the wait after the pin first, then the one of VM_save,
   which never has one *)
let vm_test_migrate_ballooning_waits ?(settle = true) ?configured expected _ =
  let old = !Xenops_server.migration_ballooning_stall_timeout in
  Xenops_server.migration_settle_balloon_driver := settle ;
  Option.iter
    (( := ) Xenops_server.migration_ballooning_stall_timeout)
    configured ;
  Xenops_server_simulator.ballooning_waits := [] ;
  finally
    (fun () ->
      let (_ : fake_observed list) =
        migrate_to_fake_destination [Complete] Succeeds
      in
      let printer l =
        String.concat "; "
          (List.map (Option.fold ~none:"None" ~some:string_of_float) l)
      in
      assert_equal ~msg:"stall_timeout of the waits" ~printer expected
        (List.rev !Xenops_server_simulator.ballooning_waits)
    )
    (fun () ->
      Xenops_server.migration_ballooning_stall_timeout := old ;
      Xenops_server.migration_settle_balloon_driver := false
    )

(* A memory sampler that must not be called *)
let no_memory _ = Alcotest.fail "the memory of the domain was read"

(* A guest that cannot grow above 60 MiB, below dynamic_min, whose driver
   stays active: the VM is not pinned again below dynamic_min, which the
   destination would not expect, and VM_save fails as before *)
let vm_test_migrate_stalled_below_dynamic_min _ =
  with_balloon_active_driver @@ fun () ->
  Xenops_server_simulator.events := [] ;
  let (_ : fake_observed list) =
    migrate_to_fake_destination
      ~guest_memory:(Fun.const (60L ** mib))
      [Accept]
      (Fails
         (function Ballooning_timeout_before_migration -> true | _ -> false)
      )
  in
  let pins = pinned_sizes () in
  let printer l = String.concat "; " (List.map Int64.to_string l) in
  assert_equal ~msg:"pins" ~printer [64L ** mib] pins

(* A check that must not be called *)
let not_asked _ = Alcotest.fail "may_end_early was called"

(* With migration-ballooning-stall-timeout [stall_timeout], or its default
   (0), migrate a VM with
   the balloon driver of the Windows PV drivers whose guest holds
   [schedule t] at the time t, on the clock of the simulator, which starts
   when the VM is pinned, or its target if that is more: a driver that gives
   back memory at its own pace, and takes any memory at once. Return whether
   the VM was migrated away, the sizes it was pinned at, in MiB, and when the
   migration ended, on that clock; check that it was sent at the last pin. *)
let migrate_slow_driver ?stall_timeout schedule =
  let old = !Xenops_server.migration_ballooning_stall_timeout in
  Option.iter
    (( := ) Xenops_server.migration_ballooning_stall_timeout)
    stall_timeout ;
  finally
    (fun () ->
      with_balloon_active_driver @@ fun () ->
      Xenops_server_simulator.events := [] ;
      let guest_memory target =
        Int64.max target (schedule !Xenops_server_simulator.clock)
      in
      let migrated = ref false in
      let observed =
        migrate_to_fake_destination ~guest_memory [Receive] (Observe migrated)
      in
      let pins = pinned_sizes () in
      (* memory_limit is read before VM_save waits, while the guest may
         still give back memory *)
      ( match (observed, List.rev pins) with
      | [o], last :: _ ->
          let printer (min, max) = Printf.sprintf "(%Ld, %Ld)" min max in
          assert_equal ~msg:"sent at the last pin" ~printer (last, last)
            o.pinned
      | _ ->
          Alcotest.fail "one attempt expected"
      ) ;
      ( !migrated
      , List.map (fun p -> Int64.div p mib) pins
      , !Xenops_server_simulator.clock
      )
    )
    (fun () -> Xenops_server.migration_ballooning_stall_timeout := old)

(* Check [migrate_slow_driver]: the VM is migrated away if [migrated], after
   being pinned at each of [pins] (MiB), and the migration ends at [ends] *)
let vm_test_migrate_slow_driver ?stall_timeout schedule ~migrated ~pins ~ends _
    =
  let migrated', pins', ends' = migrate_slow_driver ?stall_timeout schedule in
  let printer l = String.concat "; " (List.map Int64.to_string l) in
  assert_equal ~msg:"pins" ~printer pins pins' ;
  assert_equal ~msg:"migrated" ~printer:string_of_bool migrated migrated' ;
  assert_equal ~msg:"end" ~printer:string_of_float ends ends'

(* A guest that holds dynamic_max (128 MiB) for 84 s after it is pinned, then
   gives back 512 KiB every second from 85 s, as a loaded Windows guest pinned
   at dynamic_min did on XCP-ng 8.3 *)
let shrinks_after_84_s t =
  if t < 84. then
    128L ** mib
  else
    Int64.sub (128L ** mib)
      (Int64.mul (Int64.of_float (t -. 84.)) (Int64.div mib 2L))

(* A guest that gives back [mib] MiB 25 s after it is pinned, then stalls *)
let gives_back_at_25_s mib' t =
  if t < 25. then
    128L ** mib
  else
    Int64.sub (128L ** mib) mib'

(* Ending the first wait early never makes a migration fail that the whole
   wait would have let succeed: for guests that give back memory at random
   times, also after long stalls, from dynamic_max or below, sometimes down to
   dynamic_min, a migration that succeeds without the stall timeout also
   succeeds with it, 20 s or 30 s. Some of them end earlier with it. *)
let vm_test_migrate_stall_timeout_never_hurts _ =
  let random = Random.State.make [|17|] in
  let schedules =
    List.init 40 (fun _ ->
        let start =
          [|128L; 128L; 128L; 127L; 120L; 100L|].(Random.State.int random 6)
        and steps =
          List.init (Random.State.int random 6) (fun _ ->
              ( float_of_int (Random.State.int random 240)
              , Int64.of_int (1 + Random.State.int random 30)
              )
          )
        in
        fun t ->
          List.fold_left
            (fun m (t', step) ->
              if t' <= t then
                Int64.sub m step
              else
                m
            )
            start steps
          |> Int64.max 1L
          |> Int64.mul mib
    )
  in
  let earlier = ref 0 in
  List.iteri
    (fun i schedule ->
      let migrated, _, ends = migrate_slow_driver ~stall_timeout:0. schedule in
      List.iter
        (fun stall_timeout ->
          let migrated', _, ends' =
            migrate_slow_driver ~stall_timeout schedule
          in
          if migrated && not migrated' then
            Alcotest.failf
              "schedule %d: migrated without the stall timeout, not with %.0f s"
              i stall_timeout ;
          if migrated' && ends' < ends then incr earlier
        )
        [20.; 30.]
    )
    schedules ;
  if !earlier = 0 then Alcotest.fail "no migration ended earlier"

(* The balloon driver is active, and the guest's size, computed with a
   memory-offset [offset_error] too high, is within 256 KiB of dynamic_max:
   the VM is not pinned again, at dynamic_max, which could be what the driver
   holds; VM_save fails as before *)
let vm_test_migrate_stalled_balloon_near_dynamic_max ?(offset_error = 0L) guest
    _ =
  with_balloon_active_driver ~offset_error @@ fun () ->
  let guest_memory = Fun.const guest in
  let observed =
    migrate_to_fake_destination ~guest_memory [Accept]
      (Fails
         (function Ballooning_timeout_before_migration -> true | _ -> false)
      )
  in
  match observed with
  | [o] ->
      assert_pinned ~guest_memory ~msg:"pinned at dynamic_min" (64L ** mib) o
  | _ ->
      Alcotest.fail "one attempt expected"

(* With migration_settle_balloon_driver false, the default, a stalled guest
   whose balloon driver is active is not pinned again: VM_save fails as
   before, and the original range is restored *)
let vm_test_migrate_stalled_balloon_by_default _ =
  with_balloon_active_driver ~settle:false @@ fun () ->
  let guest_memory = stalls_at_96_mib in
  let observed =
    migrate_to_fake_destination ~guest_memory [Accept]
      (Fails
         (function Ballooning_timeout_before_migration -> true | _ -> false)
      )
  in
  match observed with
  | [o] ->
      assert_pinned ~guest_memory ~msg:"pinned at dynamic_min" (64L ** mib) o
  | _ ->
      Alcotest.fail "one attempt expected"

(* A pin that fails after it changed the range, as when squeezed fails to
   rebalance: the migration fails, and the original range is restored *)
let vm_test_migrate_pin_fails _ =
  Xenops_server_simulator.fail_next_range := true ;
  finally
    (fun () ->
      let (_ : fake_observed list) =
        migrate_to_fake_destination []
          (Fails (function Internal_error _ -> true | _ -> false))
      in
      ()
    )
    (fun () -> Xenops_server_simulator.fail_next_range := false)

(* A failure after the source suspended and renamed the VM, at the last
   synchronisation point: no range is restored, although a VM has the
   original id again, as on a destination on the same host *)
let vm_test_migrate_fails_after_save _ =
  let (_ : fake_observed list) =
    finally
      (fun () ->
        migrate_to_fake_destination
          [Fail_after_save (Internal_error "test")]
          (Fails_suspended (function Internal_error _ -> true | _ -> false))
      )
      (fun () ->
        (* VM_save renamed the VM before the failure *)
        List.iter
          (fun ((vm : Vm.t), _) ->
            (try Client.VM.remove dbg vm.Vm.id with Xenopsd_error _ -> ()) ;
            if Xenops_server_simulator.DB.exists vm.Vm.id then
              Xenops_server_simulator.DB.delete vm.Vm.id
          )
          (Client.VM.list dbg ())
      )
  in
  ()

(* By default, a guest that holds dynamic_max (128 MiB) while pinned at
   dynamic_min (120 MiB), with its driver active, until 150 s, then shrinks:
   its size computed with a memory-offset [offset_error] too high is too close
   to dynamic_max for a pin 1 MiB above it, so the VM stays pinned at
   dynamic_min after the first wait, and VM_save, which waits until 240 s,
   sees the guest finish at 150 s *)
let vm_test_migrate_holds_dynamic_max_until_150_s ~offset_error _ =
  with_balloon_active_driver ~offset_error @@ fun () ->
  Xenops_server_simulator.events := [] ;
  let guest_memory target =
    Int64.max target
      ( if !Xenops_server_simulator.clock < 150. then
          128L ** mib
        else
          120L ** mib
      )
  in
  let observed =
    migrate_to_fake_destination
      ~customise:(fun vm -> {vm with Vm.memory_dynamic_min= 120L ** mib})
      ~guest_memory [Complete] Succeeds
  in
  let pins = pinned_sizes () in
  let printer l = String.concat "; " (List.map Int64.to_string l) in
  assert_equal ~msg:"pins" ~printer [120L ** mib] pins ;
  assert_equal ~msg:"end" ~printer:string_of_float 150.
    !Xenops_server_simulator.clock ;
  match observed with [_] -> () | _ -> Alcotest.fail "one attempt expected"

(* A localhost migration pins the memory of the VM at the size of its guest,
   which uses [guest_memory] of its target, within the dynamic range:
   memory_actual also counts the pages the guest does not see. With [driver],
   the guest has the balloon driver of the Windows PV drivers; squeezed gives
   the domain [target] (dynamic_max by default), and memory-offset is
   [offset_error] too high. The destination refuses the VM, after the pin,
   whatever migration-balloon-down-first is ([balloon_down_first]). With
   [settle] false, migration_settle_balloon_driver keeps its default. *)
let vm_test_migrate_localhost_pins ?settle ?(balloon_down_first = true)
    ?(driver = false) ?target ?(offset_error = 0L) ~guest_memory expected _ =
  with_balloon_down_first balloon_down_first @@ fun () ->
  with_balloon_active_driver ?settle ~driver ?target ~offset_error @@ fun () ->
  let observed =
    migrate_to_fake_destination ~guest_memory ~localhost:true
      [Refuse (Vms_failed_to_cooperate [])]
      (Fails (function Vms_failed_to_cooperate _ -> true | _ -> false))
  in
  match observed with
  | [o] ->
      assert_pinned ~guest_memory ~msg:"pinned at the guest's size" expected o
  | _ ->
      Alcotest.fail "one attempt expected"

(* With migration-balloon-down-first false, the VM is sent at its guest's
   size, which is [guest_memory] of its dynamic_max, here [first]. If the
   destination cannot reserve that much memory, the VM is ballooned down to
   dynamic_min and sent again, once. [attempts] are the answers of the
   destination, the first one a refusal; [outcome] is checked as in
   [migrate_to_fake_destination]. *)
let vm_test_migrate_at_current_size ?(guest_memory = Fun.id) ~first attempts
    outcome _ =
  with_balloon_down_first false @@ fun () ->
  let observed = migrate_to_fake_destination ~guest_memory attempts outcome in
  let vm = ballooning (create_vm example_uuid) in
  match observed with
  | [o1; o2] ->
      assert_pinned ~guest_memory ~msg:"first attempt at the guest's size" first
        o1 ;
      assert_pinned ~guest_memory ~msg:"second attempt at dynamic_min"
        vm.Vm.memory_dynamic_min o2
  | _ ->
      Alcotest.fail "two attempts expected"

let refused = Refuse (Cannot_free_this_much_memory (1L, 0L))

let is_refused = function
  | Errors.Cannot_free_this_much_memory _ ->
      true
  | _ ->
      false

(* No second attempt when it cannot help: the destination failed for another
   reason, the VM does not balloon, it is already at dynamic_min, it does not
   balloon down, or it has a vGPU ([vgpu]), which is ballooned down first.
   The VM is sent once, pinned at [pinned], the destination answers
   [attempt], and the migration fails with an error that satisfies
   [reported]; the memory dynamic ranges set are [ranges], if given. *)
let vm_test_migrate_at_current_size_once ?(customise = ballooning)
    ?(guest_memory = Fun.id) ?(reported = is_refused) ?(vgpu = false) ?ranges
    ~pinned attempt _ =
  with_balloon_down_first false @@ fun () ->
  Xenops_server_simulator.events := [] ;
  let observed =
    migrate_to_fake_destination ~customise ~guest_memory ~vgpu [attempt]
      (Fails reported)
  in
  (* the memory dynamic ranges set, in order, if given *)
  Option.iter
    (fun ranges ->
      let printer l =
        String.concat "; "
          (List.map (fun (a, b) -> Printf.sprintf "(%Ld, %Ld)" a b) l)
      in
      assert_equal ~msg:"ranges" ~printer ranges
        (List.rev !Xenops_server_simulator.events
        |> List.filter_map (function
          | Xenops_server_simulator.Dynamic_range (min, max) ->
              Some (min, max)
          | _ ->
              None
          )
        )
    )
    ranges ;
  match observed with
  | [o] ->
      assert_pinned ~guest_memory ~msg:"one attempt" pinned o
  | _ ->
      Alcotest.fail "one attempt expected"

(* With migration-balloon-down-first false, a guest whose driver has not taken
   back its target (dynamic_max) holds 64 MiB and 256 KiB, and cannot shrink
   below that until 150 s; memory-offset is 256 KiB too high, so its computed
   size is dynamic_min. The VM is pinned at dynamic_min, then again at 65 MiB
   after the first wait, and sent at that size; the destination refuses it,
   and the VM is ballooned down to dynamic_min, which the guest reaches at
   150 s, and sent again *)
let vm_test_migrate_repinned_refused_falls_back _ =
  with_balloon_down_first false @@ fun () ->
  with_balloon_active_driver ~offset_error:(256L ** 1024L) @@ fun () ->
  Xenops_server_simulator.events := [] ;
  let holds = Int64.add (64L ** mib) (256L ** 1024L) in
  let guest_memory target =
    if target > 65L ** mib then
      holds
    else if !Xenops_server_simulator.clock < 150. then
      Int64.max target holds
    else
      target
  in
  let observed =
    migrate_to_fake_destination ~guest_memory
      [Refuse (Cannot_free_this_much_memory (1L, 0L)); Complete]
      Succeeds
  in
  let printer l = String.concat "; " (List.map Int64.to_string l) in
  assert_equal ~msg:"pins" ~printer
    [64L ** mib; 65L ** mib; 64L ** mib]
    (pinned_sizes ()) ;
  match observed with
  | [o1; o2] ->
      assert_pinned ~guest_memory ~msg:"first attempt" (65L ** mib) o1 ;
      assert_pinned ~guest_memory ~msg:"second attempt" (64L ** mib) o2
  | _ ->
      Alcotest.fail "two attempts expected"

(* A guest that cannot give back any memory below 128 MiB, which its balloon
   driver holds: the driver stays active if its target goes below *)
let holds_128_mib = Int64.max (128L ** mib)

(* With migration-balloon-down-first false, or for a localhost migration, the
   VM is pinned at its guest's size, which xenopsd knows from memory_actual
   and memory-offset; the guest has the balloon driver of the Windows PV
   drivers, uses [guest_memory] of its target, which is [target], and
   memory-offset is [offset_error] too high. The VM is sent at [expected]
   and the migration succeeds: the driver had nothing to do, or reached the
   pin by taking memory. The localhost migration is refused, after the
   pin. Without [driver], the guest has no such driver. *)
let vm_test_migrate_at_driver_size ?(localhost = false) ?driver ?target
    ?(offset_error = 0L) ~guest_memory expected _ =
  with_balloon_down_first false @@ fun () ->
  with_balloon_active_driver ?driver ?target ~offset_error @@ fun () ->
  let attempt, outcome =
    if localhost then
      ( Refuse (Vms_failed_to_cooperate [])
      , Fails (function Vms_failed_to_cooperate _ -> true | _ -> false)
      )
    else
      (Complete, Succeeds)
  in
  match
    migrate_to_fake_destination ~guest_memory ~localhost [attempt] outcome
  with
  | [o] ->
      assert_pinned ~guest_memory ~msg:"pinned" expected o
  | _ ->
      Alcotest.fail "one attempt expected"

(* The guest has the balloon driver of the Windows PV drivers, left active
   at its target, which is [target] (dynamic_max by default) and which its
   guest holds, as after an earlier migration failed while the guest could not
   move to its pin; with [inactive], the driver is not active; without
   [driver], the guest has no such driver. With migration-balloon-down-first
   [balloon_down_first] (false by default), the guest using [guest_memory] of
   its target and memory-offset [offset_error] too high, the VM is pinned at
   each of [pins] in turn, and sent at the last one; with [short_wait], the
   first pin is followed by a wait of 3 s for the driver, otherwise there is
   no such wait; then the migration ends with [outcome], and a localhost
   migration, which the destination refuses, fails. With [settle] false,
   migration_settle_balloon_driver keeps its default. *)
let vm_test_migrate_driver_active_at_target ?settle
    ?(balloon_down_first = false) ?(customise = ballooning) ?(localhost = false)
    ?(inactive = false) ?driver ?target ?(offset_error = 0L)
    ?(guest_memory = Fun.id) ?(short_wait = false) ?(check_limit = true) ~pins
    outcome _ =
  with_balloon_down_first balloon_down_first @@ fun () ->
  with_balloon_active_driver ?settle ?driver ?target ~offset_error @@ fun () ->
  Xenops_server_simulator.balloon_active_at_start := not inactive ;
  Xenops_server_simulator.events := [] ;
  let attempt, outcome =
    if localhost then
      ( Refuse (Vms_failed_to_cooperate [])
      , Fails (function Vms_failed_to_cooperate _ -> true | _ -> false)
      )
    else
      match outcome with Succeeds -> (Complete, Succeeds) | o -> (Accept, o)
  in
  let observed =
    migrate_to_fake_destination ~customise ~guest_memory ~localhost [attempt]
      outcome
  in
  let events = List.rev !Xenops_server_simulator.events in
  let pinned =
    List.filter_map
      (function
        | Xenops_server_simulator.Dynamic_range (min, max) when min = max ->
            Some min
        | _ ->
            None
        )
      events
  in
  let printer l = String.concat "; " (List.map Int64.to_string l) in
  assert_equal ~msg:"pins" ~printer pins pinned ;
  let rec short_wait' = function
    | Xenops_server_simulator.Dynamic_range _ :: Wait_ballooning (Some 3.) :: _
      ->
        true
    | _ :: events ->
        short_wait' events
    | [] ->
        false
  in
  assert_equal ~msg:"wait of 3 s after the first pin" ~printer:string_of_bool
    short_wait (short_wait' events) ;
  (* the pin the VM is meant to be sent at, the first, or the second after a
     move down, is waited for as any pin *)
  let rec after_pin n = function
    | Xenops_server_simulator.Dynamic_range (min, max) :: rest when min = max ->
        if n = 0 then
          rest
        else
          after_pin (n - 1) rest
    | _ :: rest ->
        after_pin n rest
    | [] ->
        []
  in
  ( match
      after_pin
        ( if short_wait then
            1
          else
            0
        )
        events
    with
  | Xenops_server_simulator.Wait_ballooning None :: _ ->
      ()
  | _ ->
      Alcotest.fail "the pin is not waited for"
  ) ;
  match (observed, List.rev pins) with
  | [o], last :: _ when check_limit ->
      assert_pinned ~guest_memory ~msg:"sent at the last pin" last o
  | [_], _ :: _ when not check_limit ->
      ()
  | _ ->
      Alcotest.fail "one attempt expected"

(* A guest at its target whose domain loses a page every second: its driver
   is not stuck *)
let moves_a_page_a_second target =
  Int64.sub target
    (Int64.mul 4096L (Int64.of_float !Xenops_server_simulator.clock))

(* With migration-balloon-down-first, a VM that squeezed has already set to
   dynamic_min (64 MiB) while its guest still gives back memory, from
   100 MiB, 1 MiB a second: its driver is active at the target of the pin,
   but the guest is not at it. It is pinned at dynamic_min, waited for, and
   sent at dynamic_min, without a nudge *)
let vm_test_migrate_shrinking_at_dynamic_min ?stall_timeout _ =
  let old = !Xenops_server.migration_ballooning_stall_timeout in
  Option.iter
    (( := ) Xenops_server.migration_ballooning_stall_timeout)
    stall_timeout ;
  finally
    (fun () ->
      with_balloon_down_first true @@ fun () ->
      with_balloon_active_driver ~target:(64L ** mib) @@ fun () ->
      Xenops_server_simulator.events := [] ;
      let guest_memory target =
        Int64.max target
          (Int64.sub (100L ** mib)
             (Int64.mul (Int64.of_float !Xenops_server_simulator.clock) mib)
          )
      in
      let observed =
        migrate_to_fake_destination ~guest_memory [Complete] Succeeds
      in
      let printer l = String.concat "; " (List.map Int64.to_string l) in
      assert_equal ~msg:"pins" ~printer [64L ** mib] (pinned_sizes ()) ;
      match observed with
      | [o] ->
          assert_pinned ~msg:"sent at dynamic_min" (64L ** mib) o
      | _ ->
          Alcotest.fail "one attempt expected"
    )
    (fun () -> Xenops_server.migration_ballooning_stall_timeout := old)

(* With migration-balloon-down-first false, a driver active at dynamic_min
   (64 MiB): the VM is pinned 1 MiB above it; refused there, it is ballooned
   down to dynamic_min and sent again *)
let vm_test_migrate_driver_active_refused_falls_back _ =
  with_balloon_down_first false @@ fun () ->
  with_balloon_active_driver ~target:(64L ** mib) @@ fun () ->
  Xenops_server_simulator.balloon_active_at_start := true ;
  Xenops_server_simulator.events := [] ;
  let observed =
    migrate_to_fake_destination
      [Refuse (Cannot_free_this_much_memory (1L, 0L)); Complete]
      Succeeds
  in
  let printer l = String.concat "; " (List.map Int64.to_string l) in
  assert_equal ~msg:"pins" ~printer [65L ** mib; 64L ** mib] (pinned_sizes ()) ;
  match observed with
  | [o1; o2] ->
      assert_pinned ~msg:"first attempt" (65L ** mib) o1 ;
      assert_pinned ~msg:"second attempt" (64L ** mib) o2
  | _ ->
      Alcotest.fail "two attempts expected"

(* The migration is cancelled while the VM is pinned 1 MiB below dynamic_max
   for a driver stuck there: it fails as cancelled, with its range restored,
   without another pin *)
let vm_test_migrate_cancelled_while_driver_moves_down _ =
  with_balloon_down_first false @@ fun () ->
  with_balloon_active_driver @@ fun () ->
  Xenops_server_simulator.balloon_active_at_start := true ;
  Xenops_server_simulator.events := [] ;
  Xenops_server_simulator.cancel_wait := Some 3. ;
  finally
    (fun () ->
      let (_ : fake_observed list) =
        migrate_to_fake_destination []
          (Fails (function Cancelled _ -> true | _ -> false))
      in
      let printer l = String.concat "; " (List.map Int64.to_string l) in
      assert_equal ~msg:"pins" ~printer [127L ** mib] (pinned_sizes ())
    )
    (fun () -> Xenops_server_simulator.cancel_wait := None)

(* With the default, squeezed has set the VM to dynamic_min (64 MiB); its
   guest is 512 KiB above it, its driver active and still moving: it reaches
   64 MiB 5 s later, and the destination has room for that size only. The VM
   is waited for and sent at dynamic_min, not pinned above it *)
let vm_test_migrate_moving_above_dynamic_min _ =
  with_balloon_active_driver ~target:(64L ** mib) @@ fun () ->
  Xenops_server_simulator.events := [] ;
  let guest_memory target =
    Int64.max target
      ( if !Xenops_server_simulator.clock < 5. then
          Int64.add (64L ** mib) (512L ** 1024L)
        else
          64L ** mib
      )
  in
  let observed =
    migrate_to_fake_destination ~guest_memory
      [
        Receive_up_to
          (Int64.add (64L ** mib)
             (Int64.add Xenops_server_simulator.memory_offset (512L ** 1024L))
          )
      ]
      Succeeds
  in
  let printer l = String.concat "; " (List.map Int64.to_string l) in
  assert_equal ~msg:"pins" ~printer [64L ** mib] (pinned_sizes ()) ;
  match observed with
  | [o] ->
      assert_pinned ~msg:"sent at dynamic_min" (64L ** mib) o
  | _ ->
      Alcotest.fail "one attempt expected"

(* A cancellation while the driver is checked for being stuck, before any
   pin: the migration fails as cancelled, and the range is not changed *)
let vm_test_migrate_cancelled_while_checking_stuck _ =
  with_balloon_down_first false @@ fun () ->
  with_balloon_active_driver @@ fun () ->
  Xenops_server_simulator.balloon_active_at_start := true ;
  Xenops_server_simulator.events := [] ;
  Xenops_server_simulator.cancel_wait := Some 2.5 ;
  finally
    (fun () ->
      let (_ : fake_observed list) =
        migrate_to_fake_destination []
          (Fails (function Cancelled _ -> true | _ -> false))
      in
      let printer l = String.concat "; " (List.map Int64.to_string l) in
      assert_equal ~msg:"pins" ~printer [] (pinned_sizes ())
    )
    (fun () -> Xenops_server_simulator.cancel_wait := None)

let fails_to_balloon = function
  | Errors.Ballooning_timeout_before_migration ->
      true
  | _ ->
      false

module type DEVICE = sig
  type t

  type state

  val assert_equal : t -> t -> unit

  type position

  val positions : position list

  type id

  val ids : id list

  val create : id -> position -> t

  val add : t -> id

  val remove : id -> unit

  val plug : id -> Task.id

  val unplug : id -> Task.id

  val list : Vm.id -> (t * state) list

  val find : id -> (t * state) list -> t
end

module DeviceTests =
functor
  (D : DEVICE)
  ->
  struct
    open D

    let add_remove _ =
      with_vm example_uuid (fun _id ->
          let dev = create (List.hd ids) (List.hd positions) in
          let (dev_id : id) = add dev in
          remove dev_id
      )

    let with_added_vm id f =
      with_vm id (fun id ->
          Client.VM.create dbg id |> wait_for_task |> success_task ;
          finally
            (fun () -> f id)
            (fun () -> Client.VM.destroy dbg id |> wait_for_task |> success_task)
      )

    let add_plug_unplug_remove _ =
      with_added_vm example_uuid (fun _id ->
          let dev = create (List.hd ids) (List.hd positions) in
          let (dev_id : id) = add dev in
          plug dev_id |> wait_for_task |> success_task ;
          unplug dev_id |> wait_for_task |> success_task ;
          remove dev_id
      )

    let add_plug_unplug_many_remove _ =
      with_added_vm example_uuid (fun _id ->
          let ids =
            List.map
              (fun (id, position) ->
                let dev = create id position in
                let id = add dev in
                plug id |> wait_for_task |> success_task ;
                id
              )
              (List.combine ids positions)
          in
          List.iter
            (fun id ->
              unplug id |> wait_for_task |> success_task ;
              remove id
            )
            ids
      )

    let add_list_remove _ =
      with_vm example_uuid (fun id ->
          let dev = create (List.hd ids) (List.hd positions) in
          let (dev_id : id) = add dev in
          let (devs : (t * state) list) = list id in
          let dev' = find dev_id devs in
          assert_equal dev dev' ; remove dev_id
      )

    let add_vm_remove _ =
      with_vm example_uuid (fun _id ->
          let dev = create (List.hd ids) (List.hd positions) in
          let (_ : id) = add dev in
          ()
      )

    let remove_running _ =
      with_added_vm example_uuid (fun _id ->
          let dev = create (List.hd ids) (List.hd positions) in
          let (dev_id : id) = add dev in
          plug dev_id |> wait_for_task |> success_task ;
          (* no unplug *)
          fail_connected (fun () -> remove dev_id
          )
      )
  end

let default_of t =
  match Rpcmarshal.unmarshal t.Rpc.Types.ty Rpc.(Dict []) with
  | Ok x ->
      x
  | Error (`Msg m) ->
      failwith (Printf.sprintf "Error creating default_t: %s" m)

let vbd_default_t = default_of Vbd.t

module VbdDeviceTests = DeviceTests (struct
  type t = Vbd.t

  type id = Vbd.id

  type state = Vbd.state

  type position = Device_number.t option

  let positions = [None; None; None]

  let ids = List.map (fun x -> (example_uuid, x)) ["0"; "1"; "2"]

  let create vid position =
    let open Vbd in
    {
      vbd_default_t with
      Vbd.id= vid
    ; position
    ; mode= ReadWrite
    ; backend= Some (Local "/dev/zero")
    ; ty= Disk
    ; unpluggable= true
    ; extra_backend_keys= [("backend", "keys")]
    ; extra_private_keys= [("private", "keys")]
    ; qos= None
    }

  let add = Client.VBD.add dbg

  let remove = Client.VBD.remove dbg

  let plug = Client.VBD.plug dbg

  let unplug id = Client.VBD.unplug dbg id false

  let list = Client.VBD.list dbg

  let find id vbds = List.find (fun (x, _) -> x.Vbd.id = id) vbds |> fst

  let assert_equal vbd vbd' =
    let open Vbd in
    assert_equal ~msg:"id"
      ~printer:(fun (a, b) -> Printf.sprintf "%s.%s" a b)
      vbd.id vbd'.id ;
    assert_equal ~msg:"mode"
      ~printer:(function ReadWrite -> "RW" | ReadOnly -> "RO")
      vbd.mode vbd'.mode ;
    assert_equal ~msg:"backend"
      ~printer:(fun x ->
        Option.value ~default:"None"
          (Option.map (fun x -> x |> rpc_of_disk |> Jsonrpc.to_string) x)
      )
      vbd.backend vbd'.backend ;
    assert_equal ~msg:"unpluggable" ~printer:string_of_bool vbd.unpluggable
      vbd'.unpluggable ;
    assert_equal ~msg:"extra_backend_keys" ~printer:sl vbd.extra_backend_keys
      vbd'.extra_backend_keys ;
    assert_equal ~msg:"extra_private_keys" ~printer:sl vbd.extra_private_keys
      vbd'.extra_private_keys
end)

module VifDeviceTests = DeviceTests (struct
  type t = Vif.t

  type id = Vif.id

  type state = Vif.state

  type position = int

  let positions = [0; 1; 2]

  let ids = List.map (fun x -> (example_uuid, x)) ["0"; "1"; "2"]

  let default_t = default_of Vif.t

  let create vid position =
    let open Vif in
    {
      default_t with
      id= vid
    ; position
    ; mac= "c0:ff:ee:c0:ff:ee"
    ; carrier= false
    ; mtu= 1450
    ; rate= Some (1L, 2L)
    ; backend= Network.Local "xenbr0"
    ; other_config= [("other", "config")]
    ; locking_mode= Vif.Unlocked
    ; extra_private_keys= [("private", "keys")]
    }

  let add = Client.VIF.add dbg

  let remove = Client.VIF.remove dbg

  let plug = Client.VIF.plug dbg

  let unplug id = Client.VIF.unplug dbg id false

  let list = Client.VIF.list dbg

  let find id vifs = List.find (fun (x, _) -> x.Vif.id = id) vifs |> fst

  let assert_equal vif vif' =
    let open Vif in
    assert_equal ~msg:"id"
      ~printer:(fun (a, b) -> Printf.sprintf "%s.%s" a b)
      vif.id vif'.id ;
    assert_equal ~msg:"position" ~printer:string_of_int vif.position
      vif'.position ;
    assert_equal ~msg:"mac" ~printer:(fun x -> x) vif.mac vif'.mac ;
    assert_equal ~msg:"carrier" ~printer:string_of_bool vif.carrier vif'.carrier ;
    assert_equal ~msg:"mtu" ~printer:string_of_int vif.mtu vif'.mtu ;
    assert_equal ~msg:"rate"
      ~printer:(function
        | Some (a, b) -> Printf.sprintf "Some %Ld %Ld" a b | None -> "None"
        )
      vif.rate vif'.rate ;
    assert_equal ~msg:"backend"
      ~printer:(fun x -> x |> rpc_of_network_t |> Jsonrpc.to_string)
      vif.backend vif'.backend ;
    assert_equal ~msg:"other_config" ~printer:sl vif.other_config
      vif'.other_config ;
    assert_equal ~msg:"extra_private_keys" ~printer:sl vif.extra_private_keys
      vif'.extra_private_keys
end)

let vbd_plug_ordering_good _ =
  let open Vbd in
  let rw position vid =
    {
      vbd_default_t with
      Vbd.id= (vid, position)
    ; position= None
    ; mode= ReadWrite
    ; backend= Some (Local "/dev/zero")
    ; ty= Disk
    ; unpluggable= true
    ; extra_backend_keys= [("backend", "keys")]
    ; extra_private_keys= [("private", "keys")]
    ; qos= None
    }
  in
  let ro position id = {(rw position id) with mode= ReadOnly} in
  (* We'll try adding the VBDs in both a good order and a bad order. The
     VM.start should plug them in the correct order. *)
  let vbds = [[ro "0"; rw "1"]; [rw "0"; ro "1"]] in
  List.iter
    (fun vbds ->
      with_vm example_uuid (fun id ->
          List.iter
            (fun vbd ->
              let (_ : Vbd.id) = Client.VBD.add dbg (vbd id) in
              ()
            )
            vbds ;
          Client.VM.start dbg id false |> wait_for_task |> success_task ;
          Client.DEBUG.trigger dbg "check-vbd-plug-ordering" [id] ;
          Client.VM.shutdown dbg id None |> wait_for_task |> success_task
      )
    )
    vbds

let ionice_qos_scheduler _ =
  let open Vbd in
  (* Check that we can parse and print the qos_scheduler values *)
  let prios = [Highest; High; Normal; Low; Lowest; Other 499] in
  let xs =
    (Idle :: List.map (fun x -> RealTime x) prios)
    @ List.map (fun x -> BestEffort x) prios
  in
  List.iter
    (fun x ->
      let cls, param = Ionice.to_class_param x in
      let y =
        Ionice.of_class_param_exn (string_of_int cls) (string_of_int param)
      in
      assert_equal ~msg:"qos"
        ~printer:(fun x -> x |> rpc_of_qos_scheduler |> Jsonrpc.to_string)
        x y
    )
    xs

let ionice_output _ =
  let open Vbd in
  let equals =
    [
      ("none: prio 4", None)
    ; ("best-effort: prio 2", Some (BestEffort High))
    ; ("realtime: prio 6", Some (RealTime Low))
    ; ("idle: prio 7", Some Idle)
    ]
  in
  List.iter
    (fun (x, y) ->
      let x' = try Ionice.parse_result_exn x with _ -> None in
      assert_equal ~msg:"qos"
        ~printer:(function
          | None ->
              "None"
          | Some x ->
              x |> rpc_of_qos_scheduler |> Jsonrpc.to_string
          )
        x' y
    )
    equals

let barrier_ordering () =
  (* Test that barriers come out of Updates in the order they are injected *)
  let barrier_ids = [1; 2; 3] in
  List.iter (Client.UPDATES.inject_barrier dbg "barrier") barrier_ids ;
  let barriers, _, _ = Client.UPDATES.get dbg (Some 1) None in
  List.map fst barriers
  |> assert_equal ~msg:"Barriers not in correct order" barrier_ids

let test_ca351823 () =
  let open Suspend_image.Xenops_record in
  let s =
    {|((time 20210219T17:16:27Z)(word_size 64)(vm_str "((id 434d1235-c58b-99f4-f652-c79d57e50719)(name vm-generic-linux)(ssidref 0)(xsdata((vm-data \"\")))(platformdata((featureset 17cbfbff-f7fa3223-2d93fbff-00000023-00000001-000007ab-00000000-00000000-00001000-9c000400)(generation-id \"\")(timeoffset 0)(usb true)(usb_tablet true)(device-model qemu-upstream-compat)(acpi 1)(apic true)(pae true)(hpet true)(vga std)(videoram 8)(nx true)(viridian false)(device_id 0001)))(bios_strings((bios-vendor Xen)(bios-version \"\")(system-manufacturer Xen)(system-product-name \"HVM domU\")(system-version \"\")(system-serial-number \"\")(hp-rombios \"\")(oem-1 Xen)(oem-2 MS_VM_CERT/SHA1/bdbeb6e0a816d43fa6d3fe8aaef04c2bad9d3e3d)))(ty(HVM((hap true)(shadow_multiplier 1)(timeoffset 0)(video_mib 8)(video Standard_VGA)(acpi true)(serial(pty))(keymap())(vnc_ip())(pci_emulations())(pci_passthrough false)(boot_order c)(qemu_disk_cmdline false)(qemu_stubdom false))))(suppress_spurious_page_faults false)(machine_address_size())(memory_static_max 4294967296)(memory_dynamic_max 4294967296)(memory_dynamic_min 4294967296)(vcpu_max 2)(vcpus 2)(scheduler_params((priority((256 0)))(affinity())))(on_softreboot(Pause))(on_crash(Pause))(on_shutdown(Shutdown))(on_reboot(Start))(pci_msitranslate true)(pci_power_mgmt false)(has_vendor_device false))")(xs_subtree()))|}
  in
  match of_string s with
  | Ok _ ->
      ()
  | Error e ->
      Printf.sprintf "test_ca351823 failed: %s" (Printexc.to_string e)
      |> failwith

let _ =
  Xenops_utils.set_fs_backend
    (Some (module Xenops_utils.MemFS : Xenops_utils.FS)) ;
  Xenops_server.register_objects () ;
  Xenops_server.set_backend
    (Some (module Xenops_server_simulator : Xenops_server_plugin.S)) ;
  Xcp_client.use_switch := true ;
  Xenops_server.WorkerPool.start 16 ;
  Printexc.record_backtrace true ;
  let suite =
    ( "xenops test"
    , [
        ("test_query", `Quick, test_query)
      ; ("vm_test_remove_missing", `Quick, vm_test_remove_missing)
      ; ("vm_test_add_remove", `Quick, vm_test_add_remove)
      ; ("vm_test_create_destroy", `Quick, vm_test_create_destroy)
      ; ("vm_test_pause_unpause", `Quick, vm_test_pause_unpause)
      ; ("vm_test_build_pause_unpause", `Quick, vm_test_build_pause_unpause)
      ; ("vm_test_build_vcpus", `Quick, vm_test_build_vcpus)
      ; ("vm_test_add_list_remove", `Quick, vm_test_add_list_remove)
      ; ("vm_remove_running", `Quick, vm_remove_running)
      ; ("vm_test_start_shutdown", `Quick, vm_test_start_shutdown)
      ; ( "vm_test_parallel_start_shutdown"
        , `Slow
        , vm_test_parallel_start_shutdown
        )
      ; ("vm_test_consoles", `Quick, vm_test_consoles)
      ; ("vm_test_reboot", `Quick, vm_test_reboot)
      ; ("vm_test_halt", `Quick, vm_test_halt)
      ; ("vbd_test_add_remove", `Quick, VbdDeviceTests.add_remove)
      ; ("vbd_test_add_list_remove", `Quick, VbdDeviceTests.add_list_remove)
      ; ("vbd_test_add_vm_remove", `Quick, VbdDeviceTests.add_vm_remove)
      ; ( "vbd_test_add_plug_unplug_remove"
        , `Quick
        , VbdDeviceTests.add_plug_unplug_remove
        )
      ; ( "vbd_test_add_plug_unplug_many_remove"
        , `Quick
        , VbdDeviceTests.add_plug_unplug_many_remove
        )
      ; ("vbd_remove_running", `Quick, VbdDeviceTests.remove_running)
      ; ("vbd_plug_ordering_good", `Quick, vbd_plug_ordering_good)
      ; ("vif_test_add_remove", `Quick, VifDeviceTests.add_remove)
      ; ("vif_test_add_list_remove", `Quick, VifDeviceTests.add_list_remove)
      ; ("vif_test_add_vm_remove", `Quick, VifDeviceTests.add_vm_remove)
      ; ( "vif_test_add_plug_unplug_remove"
        , `Quick
        , VifDeviceTests.add_plug_unplug_remove
        )
      ; ( "vif_test_add_plug_unplug_many_remove"
        , `Quick
        , VifDeviceTests.add_plug_unplug_many_remove
        )
      ; ("vif_remove_running", `Quick, VifDeviceTests.remove_running)
      ; ("vm_test_suspend_resume", `Quick, vm_test_suspend_resume)
      ; ( "vm_test_migrate_failure_restores_memory"
        , `Quick
        , vm_test_migrate_failure_restores_memory ~cancel:false
        )
      ; ( "vm_test_migrate_cancel_restores_memory"
        , `Quick
        , vm_test_migrate_failure_restores_memory ~cancel:true
        )
      ; ( "vm_test_migrate_stalled_balloon"
        , `Quick
        , vm_test_migrate_stalled_balloon [Complete] [97L ** mib]
        )
      ; ( "vm_test_migrate_stalled_balloon_by_default"
        , `Quick
        , vm_test_migrate_stalled_balloon_by_default
        )
      ; ( "vm_test_migrate_balloon_reaches_dynamic_min"
        , `Quick
        , vm_test_migrate_stalled_balloon ~guest_memory:Fun.id [Complete]
            [64L ** mib]
        )
      ; ( "vm_test_migrate_stalled_balloon_at_dynamic_max"
        , `Quick
        , vm_test_migrate_stalled_balloon_at_dynamic_max
        )
      ; ( "vm_test_migrate_stalled_balloon_256_kib_below_dynamic_max"
        , `Quick
        , vm_test_migrate_stalled_balloon_near_dynamic_max
            (Int64.sub (128L ** mib) (256L ** 1024L))
        )
      ; ( "vm_test_migrate_stalled_balloon_half_a_mib_below_dynamic_max"
        , `Quick
        , vm_test_migrate_stalled_balloon
            ~guest_memory:
              (Int64.max (Int64.sub (128L ** mib) (Int64.div mib 2L)))
            [Complete]
            [128L ** mib]
        )
      ; ( "vm_test_migrate_stalled_balloon_at_dynamic_max_offset_256_kib_high"
        , `Quick
        , vm_test_migrate_stalled_balloon_near_dynamic_max
            ~offset_error:(256L ** 1024L) (128L ** mib)
        )
      ; ("vm_test_migrate_pin_fails", `Quick, vm_test_migrate_pin_fails)
      ; ( "vm_test_migrate_fails_after_save"
        , `Quick
        , vm_test_migrate_fails_after_save
        )
      ; ( "vm_test_migrate_stalled_balloon_falls_back"
        , `Quick
        , vm_test_migrate_stalled_balloon ~balloon_down_first:false
            [refused; Complete]
            [128L ** mib; 97L ** mib]
        )
      ; ( "vm_test_migrate_stalled_balloon_without_driver"
        , `Quick
        , vm_test_migrate_stalled_balloon ~driver:false [Complete] [64L ** mib]
        )
      ; ( "vm_test_wait_balloon_driver_stalled"
        , `Quick
        , vm_test_wait_balloon_driver ~stall_timeout:20. (Fun.const 0L)
            ~ends:20. ~timed_out:true
        )
      ; ( "vm_test_wait_balloon_driver_stalls_later"
        , `Quick
        , vm_test_wait_balloon_driver ~stall_timeout:20.
            (fun t -> Int64.of_float (Float.min 5. t))
            ~ends:25. ~timed_out:true
        )
      ; ( "vm_test_wait_balloon_driver_slowly_ballooning"
        , `Quick
        , vm_test_wait_balloon_driver ~stall_timeout:20. slowly_ballooning
            ~ends:98. ~timed_out:true
        )
      ; ( "vm_test_wait_balloon_driver_slowly_ballooning_finishes"
        , `Quick
        , vm_test_wait_balloon_driver ~stall_timeout:20. ~inactive_at:90.
            slowly_ballooning ~ends:90. ~timed_out:false
        )
      ; ( "vm_test_wait_balloon_driver_finishes"
        , `Quick
        , vm_test_wait_balloon_driver ~stall_timeout:20. ~inactive_at:7.5
            (Fun.const 0L) ~ends:7.5 ~timed_out:false
        )
      ; ( "vm_test_wait_balloon_driver_still_ballooning"
        , `Quick
        , vm_test_wait_balloon_driver ~stall_timeout:20. Int64.of_float
            ~ends:120. ~timed_out:true
        )
      ; ( "vm_test_wait_balloon_driver_changes_at_the_stall_timeout"
        , `Quick
        , vm_test_wait_balloon_driver ~stall_timeout:20.
            (fun t ->
              if t >= 20. then
                1L
              else
                0L
            )
            ~ends:40. ~timed_out:true
        )
      ; ( "vm_test_wait_balloon_driver_slowly_ballooning_30_s"
        , `Quick
        , vm_test_wait_balloon_driver ~stall_timeout:30. slowly_ballooning
            ~ends:108. ~timed_out:true
        )
      ; ( "vm_test_migrate_ballooning_waits_default"
        , `Quick
        , vm_test_migrate_ballooning_waits [None; None]
        )
      ; ( "vm_test_migrate_ballooning_waits_configured"
        , `Quick
        , vm_test_migrate_ballooning_waits ~configured:7. [Some 7.; None]
        )
      ; ( "vm_test_migrate_ballooning_waits_configured_without_settle"
        , `Quick
        , vm_test_migrate_ballooning_waits ~settle:false ~configured:7.
            [None; None]
        )
      ; ( "vm_test_migrate_ballooning_waits_without_stall_timeout"
        , `Quick
        , vm_test_migrate_ballooning_waits ~configured:0. [None; None]
        )
      ; ( "vm_test_wait_balloon_driver_without_stall_timeout"
        , `Quick
        , vm_test_wait_balloon_driver no_memory ~ends:120. ~timed_out:true
        )
      ; ( "vm_test_wait_balloon_driver_stalled_may_not_end"
        , `Quick
        , vm_test_wait_balloon_driver ~stall_timeout:20.
            ~may_end_early:(Fun.const false) (Fun.const 0L) ~ends:120.
            ~timed_out:true
        )
      ; ( "vm_test_wait_balloon_driver_stalled_may_end_after_a_refusal"
        , `Quick
        , vm_test_wait_balloon_driver ~stall_timeout:20.
            ~may_end_early:(fun t -> t >= 50.)
            (Fun.const 0L) ~ends:50. ~timed_out:true
        )
      ; ( "vm_test_wait_balloon_driver_stalled_may_end_later"
        , `Quick
        , vm_test_wait_balloon_driver ~stall_timeout:20.
            ~may_end_early:(fun t -> t >= 60.)
            (Fun.const 0L) ~ends:60. ~timed_out:true
        )
      ; ( "vm_test_wait_balloon_driver_not_asked_while_ballooning"
        , `Quick
        , vm_test_wait_balloon_driver ~stall_timeout:20.
            ~may_end_early:not_asked Int64.of_float ~ends:120. ~timed_out:true
        )
      ; ( "vm_test_wait_balloon_driver_not_asked_before_the_stall_timeout"
        , `Quick
        , vm_test_wait_balloon_driver ~stall_timeout:20.
            ~may_end_early:(fun t ->
              if t < 20. then
                not_asked ()
              else
                true
            )
            (Fun.const 0L) ~ends:20. ~timed_out:true
        )
      ; ( "vm_test_wait_balloon_driver_not_asked_without_stall_timeout"
        , `Quick
        , vm_test_wait_balloon_driver ~may_end_early:not_asked no_memory
            ~ends:120. ~timed_out:true
        )
      ; ( "vm_test_migrate_at_dynamic_max_shrinks_after_84_s_stall_20_s"
        , `Quick
        , vm_test_migrate_slow_driver ~stall_timeout:20. shrinks_after_84_s
            ~migrated:true ~pins:[64L; 111L] ~ends:120.
        )
      ; ( "vm_test_migrate_at_dynamic_max_shrinks_after_84_s_stall_30_s"
        , `Quick
        , vm_test_migrate_slow_driver ~stall_timeout:30. shrinks_after_84_s
            ~migrated:true ~pins:[64L; 111L] ~ends:120.
        )
      ; ( "vm_test_migrate_at_dynamic_max_shrinks_after_84_s_without_stall"
        , `Quick
        , vm_test_migrate_slow_driver ~stall_timeout:0. shrinks_after_84_s
            ~migrated:true ~pins:[64L; 111L] ~ends:120.
        )
      ; ( "vm_test_migrate_gives_back_2_mib_then_stalls_20_s"
        , `Quick
        , vm_test_migrate_slow_driver ~stall_timeout:20.
            (gives_back_at_25_s (2L ** mib))
            ~migrated:true ~pins:[64L; 127L] ~ends:45.
        )
      ; ( "vm_test_migrate_gives_back_2_mib_then_stalls_30_s"
        , `Quick
        , vm_test_migrate_slow_driver ~stall_timeout:30.
            (gives_back_at_25_s (2L ** mib))
            ~migrated:true ~pins:[64L; 127L] ~ends:55.
        )
      ; ( "vm_test_migrate_gives_back_2_mib_then_stalls_without_stall"
        , `Quick
        , vm_test_migrate_slow_driver ~stall_timeout:0.
            (gives_back_at_25_s (2L ** mib))
            ~migrated:true ~pins:[64L; 127L] ~ends:120.
        )
      ; ( "vm_test_migrate_gives_back_1_mib_then_stalls_20_s"
        , `Quick
        , vm_test_migrate_slow_driver ~stall_timeout:20.
            (gives_back_at_25_s mib) ~migrated:true ~pins:[64L; 128L] ~ends:45.
        )
      ; ( "vm_test_migrate_gives_back_half_a_mib_then_stalls_20_s"
        , `Quick
        , vm_test_migrate_slow_driver ~stall_timeout:20.
            (gives_back_at_25_s (Int64.div mib 2L))
            ~migrated:true ~pins:[64L; 128L] ~ends:45.
        )
      ; ( "vm_test_migrate_at_dynamic_max_never_shrinks_stall_20_s"
        , `Quick
        , vm_test_migrate_slow_driver ~stall_timeout:20.
            (Fun.const (128L ** mib))
            ~migrated:false ~pins:[64L] ~ends:240.
        )
      ; ( "vm_test_migrate_at_dynamic_max_never_shrinks_stall_30_s"
        , `Quick
        , vm_test_migrate_slow_driver ~stall_timeout:30.
            (Fun.const (128L ** mib))
            ~migrated:false ~pins:[64L] ~ends:240.
        )
      ; ( "vm_test_migrate_at_dynamic_max_shrinks_after_84_s_by_default"
        , `Quick
        , vm_test_migrate_slow_driver shrinks_after_84_s ~migrated:true
            ~pins:[64L; 111L] ~ends:120.
        )
      ; ( "vm_test_migrate_gives_back_2_mib_then_stalls_by_default"
        , `Quick
        , vm_test_migrate_slow_driver
            (gives_back_at_25_s (2L ** mib))
            ~migrated:true ~pins:[64L; 127L] ~ends:120.
        )
      ; ( "vm_test_migrate_stalled_below_dynamic_min"
        , `Quick
        , vm_test_migrate_stalled_below_dynamic_min
        )
      ; ( "vm_test_migrate_holds_dynamic_max_until_150_s"
        , `Quick
        , vm_test_migrate_holds_dynamic_max_until_150_s ~offset_error:0L
        )
      ; ( "vm_test_migrate_holds_dynamic_max_until_150_s_offset_a_page_high"
        , `Quick
        , vm_test_migrate_holds_dynamic_max_until_150_s ~offset_error:4096L
        )
      ; ( "vm_test_migrate_holds_dynamic_max_until_150_s_offset_256_kib_high"
        , `Quick
        , vm_test_migrate_holds_dynamic_max_until_150_s
            ~offset_error:(256L ** 1024L)
        )
      ; ( "vm_test_migrate_stall_timeout_never_hurts"
        , `Quick
        , vm_test_migrate_stall_timeout_never_hurts
        )
      ; ( "vm_test_migrate_localhost_pins_memory_actual_by_default"
        , `Quick
        , vm_test_migrate_localhost_pins ~settle:false ~guest_memory:Fun.id
            (Int64.add (128L ** mib) Xenops_server_simulator.memory_offset)
        )
      ; ( "vm_test_migrate_localhost_pins_at_dynamic_max"
        , `Quick
        , vm_test_migrate_localhost_pins ~guest_memory:Fun.id (128L ** mib)
        )
      ; ( "vm_test_migrate_localhost_pins_above_dynamic_max"
        , `Quick
        , vm_test_migrate_localhost_pins
            ~guest_memory:(Fun.const (160L ** mib))
            (128L ** mib)
        )
      ; ( "vm_test_migrate_localhost_pins_without_balloon_down_first"
        , `Quick
        , vm_test_migrate_localhost_pins ~balloon_down_first:false
            ~guest_memory:(Int64.min (96L ** mib))
            (96L ** mib)
        )
      ; ( "vm_test_migrate_at_current_size_falls_back"
        , `Quick
        , vm_test_migrate_at_current_size ~first:(128L ** mib)
            [refused; Complete] Succeeds
        )
      ; ( "vm_test_migrate_at_current_size_falls_back_after_vms_failed_to_cooperate"
        , `Quick
        , vm_test_migrate_at_current_size ~first:(128L ** mib)
            [Refuse (Vms_failed_to_cooperate []); Complete]
            Succeeds
        )
      ; ( "vm_test_migrate_at_current_size_with_vgpu"
        , `Quick
        , vm_test_migrate_at_current_size_once ~vgpu:true ~pinned:(64L ** mib)
            (Refuse_after_vgpu (Cannot_free_this_much_memory (1L, 0L)))
        )
      ; ( "vm_test_migrate_repinned_refused_falls_back"
        , `Quick
        , vm_test_migrate_repinned_refused_falls_back
        )
      ; ( "vm_test_migrate_at_guest_size_falls_back"
        , `Quick
        , vm_test_migrate_at_current_size
            ~guest_memory:(Int64.min (96L ** mib))
            ~first:(96L ** mib) [refused; Complete] Succeeds
        )
      ; ( "vm_test_migrate_at_current_size_refused_twice"
        , `Quick
        , vm_test_migrate_at_current_size ~first:(128L ** mib)
            [refused; Refuse (Vms_failed_to_cooperate [])]
            (Fails (function Vms_failed_to_cooperate _ -> true | _ -> false))
        )
      ; ( "vm_test_migrate_at_current_size_cancelled"
        , `Quick
        , vm_test_migrate_at_current_size ~first:(128L ** mib) [refused; Cancel]
            (Fails (function Cancelled _ -> true | _ -> false))
        )
      ; ( "vm_test_migrate_at_current_size_other_error"
        , `Quick
        , vm_test_migrate_at_current_size_once
            ~reported:(function Internal_error "test" -> true | _ -> false)
            ~ranges:[(128L ** mib, 128L ** mib); (64L ** mib, 128L ** mib)]
            ~pinned:(128L ** mib) (Refuse (Internal_error "test"))
        )
      ; ( "vm_test_migrate_at_current_size_no_ballooning"
        , `Quick
        , vm_test_migrate_at_current_size_once ~customise:Fun.id ~ranges:[]
            ~pinned:(128L ** mib) refused
        )
      ; ( "vm_test_migrate_at_current_size_at_dynamic_min"
        , `Quick
        , vm_test_migrate_at_current_size_once
            ~guest_memory:(Int64.min (32L ** mib))
            ~ranges:[(64L ** mib, 64L ** mib); (64L ** mib, 128L ** mib)]
            ~pinned:(64L ** mib) refused
        )
      ; ( "vm_test_migrate_at_current_size_does_not_balloon_down"
        , `Quick
        , vm_test_migrate_at_current_size_once
            ~guest_memory:(Fun.const (128L ** mib))
            ~ranges:
              [
                (128L ** mib, 128L ** mib)
              ; (64L ** mib, 64L ** mib)
              ; (64L ** mib, 128L ** mib)
              ]
            ~pinned:(128L ** mib) refused
        )
      ; ( "vm_test_migrate_at_current_size_cancelled_on_refusal"
        , `Quick
        , vm_test_migrate_at_current_size_once
            ~reported:(function Cancelled _ -> true | _ -> false)
            ~pinned:(128L ** mib)
            (Cancel_and_refuse (Cannot_free_this_much_memory (1L, 0L)))
        )
      ; ( "vm_test_migrate_localhost_pins_at_guest_size"
        , `Quick
        , vm_test_migrate_localhost_pins
            ~guest_memory:(Int64.min (96L ** mib))
            (96L ** mib)
        )
      ; ( "vm_test_migrate_localhost_pins_at_dynamic_min"
        , `Quick
        , vm_test_migrate_localhost_pins
            ~guest_memory:(Int64.min (32L ** mib))
            (64L ** mib)
        )
      ; ( "vm_test_migrate_localhost_at_target_with_offset_a_page_high"
        , `Quick
        , vm_test_migrate_localhost_pins ~driver:true
            ~guest_memory:(Int64.max (128L ** mib))
            ~offset_error:4096L (128L ** mib)
        )
      ; ( "vm_test_migrate_localhost_at_target_with_offset_a_page_low"
        , `Quick
        , vm_test_migrate_localhost_pins ~driver:true ~target:(96L ** mib)
            ~guest_memory:Fun.id ~offset_error:(-4096L) (96L ** mib)
        )
      ; ( "vm_test_migrate_localhost_above_target_pins_above_guest"
        , `Quick
        , vm_test_migrate_localhost_pins ~driver:true ~target:(64L ** mib)
            ~guest_memory:(Int64.max (96L ** mib))
            (97L ** mib)
        )
      ; ( "vm_test_migrate_localhost_1_mib_above_target_pins_at_target"
        , `Quick
        , vm_test_migrate_localhost_pins ~target:(96L ** mib)
            ~guest_memory:(Fun.const (97L ** mib))
            (96L ** mib)
        )
      ; ( "vm_test_migrate_localhost_1_mib_and_a_page_above_target_pins_above_guest"
        , `Quick
        , vm_test_migrate_localhost_pins ~target:(96L ** mib)
            ~guest_memory:(Fun.const (Int64.add (97L ** mib) 4096L))
            (Int64.add (98L ** mib) 4096L)
        )
      ; ( "vm_test_migrate_localhost_1_mib_below_target_pins_at_target"
        , `Quick
        , vm_test_migrate_localhost_pins ~target:(96L ** mib)
            ~guest_memory:(Fun.const (95L ** mib))
            (96L ** mib)
        )
      ; ( "vm_test_migrate_localhost_1_mib_and_a_page_below_target_pins_at_guest"
        , `Quick
        , vm_test_migrate_localhost_pins ~target:(96L ** mib)
            ~guest_memory:(Fun.const (Int64.sub (95L ** mib) 4096L))
            (Int64.sub (95L ** mib) 4096L)
        )
      ; ( "vm_test_migrate_at_target_with_offset_a_page_high"
        , `Quick
        , vm_test_migrate_at_driver_size ~guest_memory:holds_128_mib
            ~offset_error:4096L (128L ** mib)
        )
      ; ( "vm_test_migrate_at_target_with_offset_a_page_low"
        , `Quick
        , vm_test_migrate_at_driver_size ~target:(96L ** mib)
            ~guest_memory:Fun.id ~offset_error:(-4096L) (96L ** mib)
        )
      ; ( "vm_test_migrate_above_target_pins_above_guest"
        , `Quick
        , vm_test_migrate_at_driver_size ~target:(64L ** mib)
            ~guest_memory:(Int64.max (96L ** mib))
            (97L ** mib)
        )
      ; ( "vm_test_migrate_1_mib_above_target_pins_at_target"
        , `Quick
        , vm_test_migrate_at_driver_size ~driver:false ~target:(96L ** mib)
            ~guest_memory:(Fun.const (97L ** mib))
            (96L ** mib)
        )
      ; ( "vm_test_migrate_1_mib_and_a_page_above_target_pins_above_guest"
        , `Quick
        , vm_test_migrate_at_driver_size ~driver:false ~target:(96L ** mib)
            ~guest_memory:(Fun.const (Int64.add (97L ** mib) 4096L))
            (Int64.add (98L ** mib) 4096L)
        )
      ; ( "vm_test_migrate_1_mib_below_target_pins_at_target"
        , `Quick
        , vm_test_migrate_at_driver_size ~driver:false ~target:(96L ** mib)
            ~guest_memory:(Fun.const (95L ** mib))
            (96L ** mib)
        )
      ; ( "vm_test_migrate_1_mib_and_a_page_below_target_pins_at_guest"
        , `Quick
        , vm_test_migrate_at_driver_size ~driver:false ~target:(96L ** mib)
            ~guest_memory:(Fun.const (Int64.sub (95L ** mib) 4096L))
            (Int64.sub (95L ** mib) 4096L)
        )
      ; ( "vm_test_migrate_driver_active_at_target_pins_above_guest"
        , `Quick
        , vm_test_migrate_driver_active_at_target ~target:(96L ** mib)
            ~pins:[97L ** mib]
            Succeeds
        )
      ; ( "vm_test_migrate_driver_active_at_target_with_offset_a_page_high"
        , `Quick
        , vm_test_migrate_driver_active_at_target ~target:(96L ** mib)
            ~offset_error:4096L
            ~pins:[97L ** mib]
            Succeeds
        )
      ; ( "vm_test_migrate_driver_active_at_target_1_mib_below_dynamic_max"
        , `Quick
        , vm_test_migrate_driver_active_at_target ~target:(127L ** mib)
            ~pins:[128L ** mib]
            Succeeds
        )
      ; ( "vm_test_migrate_driver_active_at_dynamic_max_moves_down_and_up"
        , `Quick
        , vm_test_migrate_driver_active_at_target ~short_wait:true
            ~pins:[127L ** mib; 128L ** mib]
            Succeeds
        )
      ; ( "vm_test_migrate_driver_active_near_dynamic_max_moves_up_to_it"
        , `Quick
        , vm_test_migrate_driver_active_at_target
            ~target:(Int64.add (127L ** mib) (Int64.div mib 2L))
            ~pins:[128L ** mib]
            Succeeds
        )
      ; ( "vm_test_migrate_driver_active_512_kib_below_dynamic_max_cannot_give_back"
        , `Quick
        , vm_test_migrate_driver_active_at_target
            ~target:(Int64.add (127L ** mib) (Int64.div mib 2L))
            ~guest_memory:
              (Int64.max (Int64.add (127L ** mib) (Int64.div mib 2L)))
            ~pins:[128L ** mib]
            Succeeds
        )
      ; ( "vm_test_migrate_driver_active_260_kib_below_dynamic_max_moves_up_to_it"
        , `Quick
        , vm_test_migrate_driver_active_at_target
            ~target:(Int64.sub (128L ** mib) (260L ** 1024L))
            ~pins:[128L ** mib]
            Succeeds
        )
      ; ( "vm_test_migrate_driver_active_256_kib_below_dynamic_max_moves_down_and_up"
        , `Quick
        , vm_test_migrate_driver_active_at_target ~short_wait:true
            ~target:(Int64.sub (128L ** mib) (256L ** 1024L))
            ~pins:
              [
                Int64.sub (127L ** mib) (256L ** 1024L)
              ; Int64.sub (128L ** mib) (256L ** 1024L)
              ]
            Succeeds
        )
      ; ( "vm_test_migrate_driver_active_at_dynamic_max_offset_256_kib_high"
        , `Quick
        , vm_test_migrate_driver_active_at_target ~short_wait:true
            ~offset_error:(256L ** 1024L)
            ~pins:[127L ** mib; 128L ** mib]
            Succeeds
        )
      ; ( "vm_test_migrate_driver_active_at_target_offset_256_kib_high"
        , `Quick
        , vm_test_migrate_driver_active_at_target ~target:(96L ** mib)
            ~offset_error:(256L ** 1024L)
            ~pins:[97L ** mib]
            Succeeds
        )
      ; ( "vm_test_migrate_driver_active_at_target_offset_260_kib_high_repinned"
        , `Quick
        , vm_test_migrate_driver_active_at_target ~target:(96L ** mib)
            ~offset_error:(260L ** 1024L)
            ~pins:[96L ** mib; Int64.sub (97L ** mib) (260L ** 1024L)]
            Succeeds
        )
      ; ( "vm_test_migrate_driver_active_252_kib_below_dynamic_max_moves_down_and_up"
        , `Quick
        , vm_test_migrate_driver_active_at_target ~short_wait:true
            ~target:(Int64.sub (128L ** mib) (252L ** 1024L))
            ~pins:
              [
                Int64.sub (127L ** mib) (252L ** 1024L)
              ; Int64.sub (128L ** mib) (252L ** 1024L)
              ]
            Succeeds
        )
      ; ( "vm_test_migrate_driver_active_at_dynamic_max_with_offset_a_page_high"
        , `Quick
        , vm_test_migrate_driver_active_at_target ~short_wait:true
            ~offset_error:4096L
            ~pins:[127L ** mib; 128L ** mib]
            Succeeds
        )
      ; ( "vm_test_migrate_driver_active_at_dynamic_max_still_moving"
        , `Quick
        , vm_test_migrate_driver_active_at_target
            ~guest_memory:moves_a_page_a_second ~check_limit:false
            ~pins:[128L ** mib]
            (Fails fails_to_balloon)
        )
      ; ( "vm_test_migrate_balloon_down_first_shrinking_at_dynamic_min"
        , `Quick
        , vm_test_migrate_shrinking_at_dynamic_min ?stall_timeout:None
        )
      ; ( "vm_test_migrate_balloon_down_first_shrinking_at_dynamic_min_30_s"
        , `Quick
        , vm_test_migrate_shrinking_at_dynamic_min ~stall_timeout:30.
        )
      ; ( "vm_test_migrate_driver_active_at_dynamic_min_refused_falls_back"
        , `Quick
        , vm_test_migrate_driver_active_refused_falls_back
        )
      ; ( "vm_test_migrate_cancelled_while_driver_moves_down"
        , `Quick
        , vm_test_migrate_cancelled_while_driver_moves_down
        )
      ; ( "vm_test_migrate_driver_active_at_dynamic_max_cannot_give_back"
        , `Quick
        , vm_test_migrate_driver_active_at_target ~short_wait:true
            ~guest_memory:holds_128_mib
            ~pins:[127L ** mib; 128L ** mib]
            (Fails fails_to_balloon)
        )
      ; ( "vm_test_migrate_driver_active_at_target_with_offset_a_page_low"
        , `Quick
        , vm_test_migrate_driver_active_at_target ~target:(96L ** mib)
            ~offset_error:(-4096L)
            ~pins:[Int64.add (97L ** mib) 4096L]
            Succeeds
        )
      ; ( "vm_test_migrate_driver_active_in_a_range_of_1_mib"
        , `Quick
        , vm_test_migrate_driver_active_at_target ~short_wait:true
            ~customise:(fun vm -> {vm with Vm.memory_dynamic_min= 127L ** mib})
            ~pins:[127L ** mib; 128L ** mib]
            Succeeds
        )
      ; ( "vm_test_migrate_driver_active_in_a_narrow_range"
        , `Quick
        , vm_test_migrate_driver_active_at_target
            ~customise:(fun vm ->
              {vm with Vm.memory_dynamic_min= Int64.sub (128L ** mib) 4096L}
            )
            ~pins:[128L ** mib]
            (Fails fails_to_balloon)
        )
      ; ( "vm_test_migrate_driver_inactive_at_target_pins_at_target"
        , `Quick
        , vm_test_migrate_driver_active_at_target ~inactive:true
            ~target:(96L ** mib)
            ~pins:[96L ** mib]
            Succeeds
        )
      ; ( "vm_test_migrate_driver_inactive_at_dynamic_max_pins_at_target"
        , `Quick
        , vm_test_migrate_driver_active_at_target ~inactive:true
            ~pins:[128L ** mib]
            Succeeds
        )
      ; ( "vm_test_migrate_no_driver_at_target_pins_at_target"
        , `Quick
        , vm_test_migrate_driver_active_at_target ~driver:false
            ~target:(96L ** mib)
            ~pins:[96L ** mib]
            Succeeds
        )
      ; ( "vm_test_migrate_localhost_driver_active_at_target"
        , `Quick
        , vm_test_migrate_driver_active_at_target ~localhost:true
            ~target:(96L ** mib)
            ~pins:[97L ** mib]
            Succeeds
        )
      ; ( "vm_test_migrate_balloon_down_first_driver_active_at_dynamic_min"
        , `Quick
        , vm_test_migrate_driver_active_at_target ~balloon_down_first:true
            ~target:(64L ** mib)
            ~pins:[65L ** mib]
            Succeeds
        )
      ; ( "vm_test_migrate_driver_active_at_dynamic_min_not_moved_by_default"
        , `Quick
        , vm_test_migrate_driver_active_at_target ~settle:false
            ~balloon_down_first:true ~target:(64L ** mib)
            ~pins:[64L ** mib]
            (Fails
               (function
               | Ballooning_timeout_before_migration ->
                   true
               | _ ->
                   false
               )
            )
        )
      ; ( "vm_test_migrate_balloon_down_first_driver_active_above_dynamic_min"
        , `Quick
        , vm_test_migrate_driver_active_at_target ~balloon_down_first:true
            ~pins:[64L ** mib]
            Succeeds
        )
      ; ( "vm_test_migrate_moving_above_dynamic_min"
        , `Quick
        , vm_test_migrate_moving_above_dynamic_min
        )
      ; ( "vm_test_migrate_cancelled_while_checking_stuck"
        , `Quick
        , vm_test_migrate_cancelled_while_checking_stuck
        )
      ; ("ionice_qos_scheduler", `Quick, ionice_qos_scheduler)
      ; ("ionice_output", `Quick, ionice_output)
      ; ("barrier_ordering", `Quick, barrier_ordering)
      ; ("test_ca351823", `Quick, test_ca351823)
      ]
    )
  in
  Debug.log_to_stdout () ;
  Alcotest.run "xenops test" [suite]
