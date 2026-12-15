(*
 * Copyright (c) Cloud Software Group, Inc.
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

(* End-to-end tests of Xapi_vm_snapshot.revert_vbds on an SR that cannot
   revert a VDI in place, so every snapshot disk is cloned. The storage calls
   are answered by a fake RPC on the test database. *)

module T = Test_common

let make_task ~__context =
  let self = Ref.make () in
  Db.Task.create ~__context ~ref:self ~uuid:(T.make_uuid ()) ~name_label:"task"
    ~name_description:"" ~created:API.Date.epoch ~finished:API.Date.epoch
    ~status:`pending ~session:Ref.null ~resident_on:!Xapi_globs.localhost_ref
    ~progress:0. ~_type:"<none/>" ~result:"" ~error_info:[]
    ~allowed_operations:[] ~current_operations:[] ~subtask_of:Ref.null
    ~other_config:[] ~stunnelpid:(-1L) ~forwarded:false ~forwarded_to:Ref.null
    ~externalpid:(-1L) ~backtrace:"" ;
  self

(* [scan_on_destroy]: after a VDI is destroyed, reset the snapshot_of of every
   VDI that pointed at it to null, as an SR.scan that runs between the
   destroy and the end of the revert does. *)
let fake_storage ~__context ~sr ~scan_on_destroy (call : Rpc.call) =
  let ok contents = Rpc.success contents in
  match (String.lowercase_ascii call.Rpc.name, call.Rpc.params) with
  | "vdi.revert", _ ->
      Rpc.failure (Rpc.Enum [Rpc.String Api_errors.sr_operation_not_supported])
  | "vbd.destroy", [_; self] ->
      Db.VBD.destroy ~__context ~self:(API.ref_VBD_of_rpc self) ;
      ok Rpc.Null
  | "vdi.destroy", [_; self] ->
      let self = API.ref_VDI_of_rpc self in
      Db.VDI.destroy ~__context ~self ;
      if scan_on_destroy then
        Db.VDI.get_all ~__context
        |> List.iter (fun vdi ->
            if Db.VDI.get_snapshot_of ~__context ~self:vdi = self then
              Db.VDI.set_snapshot_of ~__context ~self:vdi ~value:Ref.null
        ) ;
      ok Rpc.Null
  | "async.vdi.clone", _ :: _ ->
      let clone = T.make_vdi ~__context ~sR:sr ~snapshot_of:Ref.null () in
      let task = make_task ~__context in
      Db.Task.set_status ~__context ~self:task ~value:`success ;
      Db.Task.set_result ~__context ~self:task
        ~value:(Printf.sprintf "<value>%s</value>" (Ref.string_of clone)) ;
      ok (API.rpc_of_ref_task task)
  | "task.get_record", [_; self] ->
      ok
        (API.rpc_of_task_t
           (Db.Task.get_record ~__context ~self:(API.ref_task_of_rpc self))
        )
  | "task.destroy", [_; self] ->
      Db.Task.destroy ~__context ~self:(API.ref_task_of_rpc self) ;
      ok Rpc.Null
  | "vbd.get_record", [_; self] ->
      ok
        (API.rpc_of_vBD_t
           (Db.VBD.get_record ~__context ~self:(API.ref_VBD_of_rpc self))
        )
  | name, _ ->
      failwith ("unexpected RPC " ^ name)

type pool = {ctx: Context.t; sr: [`SR] Ref.t}

let make_pool () =
  let base = T.make_test_database () in
  let ctx =
    Context.make_subcontext ~__context:base ~task_in_database:true "revert"
  in
  let sr = T.make_sr ~__context:ctx () in
  {ctx; sr}

let make_vm {ctx= __context; sr} =
  let vm = T.make_vm ~__context () in
  let disk = T.make_vdi ~__context ~sR:sr ~snapshot_of:Ref.null () in
  let (_ : _ Ref.t) =
    T.make_vbd ~__context ~vM:vm ~vDI:disk ~userdevice:"0" ()
  in
  (vm, disk)

(* A snapshot of [vm] whose disk's snapshot_of is [pointer] *)
let make_snapshot {ctx= __context; sr} ~vm ~pointer =
  let snap = T.make_vm ~__context () in
  Db.VM.set_is_a_snapshot ~__context ~self:snap ~value:true ;
  Db.VM.set_snapshot_of ~__context ~self:snap ~value:vm ;
  let disk =
    T.make_vdi ~__context ~sR:sr ~is_a_snapshot:true ~snapshot_of:pointer ()
  in
  let (_ : _ Ref.t) =
    T.make_vbd ~__context ~vM:snap ~vDI:disk ~userdevice:"0" ()
  in
  (snap, disk)

let current_disk {ctx= __context; _} vm =
  match Db.VM.get_VBDs ~__context ~self:vm with
  | [vbd] ->
      Db.VBD.get_VDI ~__context ~self:vbd
  | _ ->
      Alcotest.fail "the VM should have exactly one disk"

let revert ?(scan_on_destroy = false) ({ctx= __context; sr} as pool) ~snapshot
    ~vm =
  let rpc = fake_storage ~__context ~sr ~scan_on_destroy in
  Context.set_test_rpc __context rpc ;
  ( match
      Xapi_vm_snapshot.revert_vbds ~__context ~rpc ~session_id:Ref.null
        ~snapshot ~vm
    with
  | Ok _ ->
      ()
  | Error (e, _) ->
      raise e
  ) ;
  current_disk pool vm

let points_at {ctx= __context; _} msg ~disk expected =
  Alcotest.(check string)
    msg (Ref.string_of expected)
    (Ref.string_of (Db.VDI.get_snapshot_of ~__context ~self:disk))

let destroyed {ctx= __context; _} msg disk =
  Alcotest.(check bool) msg false (Db.is_valid_ref __context disk)

(* Correct pointers: the old disk is destroyed, and every snapshot of it
   follows the new disk. *)
let test_own_disk () =
  let pool = make_pool () in
  let vm, disk = make_vm pool in
  let s1, s1_disk = make_snapshot pool ~vm ~pointer:disk in
  let _, s2_disk = make_snapshot pool ~vm ~pointer:disk in
  let new_disk = revert pool ~snapshot:s1 ~vm in
  destroyed pool "the old disk is destroyed" disk ;
  points_at pool "the reverted snapshot follows" ~disk:s1_disk new_disk ;
  points_at pool "the other snapshot follows" ~disk:s2_disk new_disk

(* Null pointers on several VMs: reverting one VM must not pull the other
   VMs' snapshot disks or live disks into its tree. *)
let test_null_does_not_spread () =
  let pool = make_pool () in
  let vm0, _ = make_vm pool in
  let s0, _ = make_snapshot pool ~vm:vm0 ~pointer:Ref.null in
  let vm1, vm1_disk = make_vm pool in
  let _, s1_disk = make_snapshot pool ~vm:vm1 ~pointer:Ref.null in
  let (_ : _ Ref.t) = revert pool ~snapshot:s0 ~vm:vm0 in
  points_at pool "other VM's snapshot disk keeps null" ~disk:s1_disk Ref.null ;
  points_at pool "other VM's disk keeps null" ~disk:vm1_disk Ref.null

(* A null pointer on the reverted snapshot: the first revert cannot know which
   disk to destroy, but afterwards the snapshot must point at the VM's disk so
   that the next revert destroys it. *)
let test_null_heals () =
  let pool = make_pool () in
  let vm, _ = make_vm pool in
  let s, s_disk = make_snapshot pool ~vm ~pointer:Ref.null in
  let first = revert pool ~snapshot:s ~vm in
  points_at pool "the snapshot points at the new disk" ~disk:s_disk first ;
  let (_ : _ Ref.t) = revert pool ~snapshot:s ~vm in
  destroyed pool "the second revert destroys the first clone" first

(* XSI-2444's state: both VMs' snapshots point at vm0's disk. Reverting vm1
   must leave vm0's snapshot alone, so that reverting vm0 still destroys its
   disk. *)
let test_shared_with_other_vm () =
  let pool = make_pool () in
  let vm0, vm0_disk = make_vm pool in
  let s0, s0_disk = make_snapshot pool ~vm:vm0 ~pointer:vm0_disk in
  let vm1, _ = make_vm pool in
  let s1, _ = make_snapshot pool ~vm:vm1 ~pointer:vm0_disk in
  let (_ : _ Ref.t) = revert pool ~snapshot:s1 ~vm:vm1 in
  points_at pool "vm0's snapshot still points at vm0's disk" ~disk:s0_disk
    vm0_disk ;
  let (_ : _ Ref.t) = revert pool ~snapshot:s0 ~vm:vm0 in
  destroyed pool "reverting vm0 destroys its old disk" vm0_disk

(* An SR.scan between the destroy of the old disk and the end of the revert
   resets the snapshot disks' pointers to null. Every snapshot of the old disk
   must still follow the new disk. *)
let test_scan_race () =
  let pool = make_pool () in
  let vm, disk = make_vm pool in
  let s1, s1_disk = make_snapshot pool ~vm ~pointer:disk in
  let s2, s2_disk = make_snapshot pool ~vm ~pointer:disk in
  let new_disk = revert ~scan_on_destroy:true pool ~snapshot:s1 ~vm in
  destroyed pool "the old disk is destroyed" disk ;
  points_at pool "the reverted snapshot follows" ~disk:s1_disk new_disk ;
  points_at pool "the other snapshot follows" ~disk:s2_disk new_disk ;
  let (_ : _ Ref.t) = revert ~scan_on_destroy:true pool ~snapshot:s2 ~vm in
  destroyed pool "reverting the other snapshot destroys the new disk" new_disk

(* A snapshot whose VM was destroyed and whose snapshot_of is null names no
   VM, so reverting it must re-point only the snapshot itself, not every VM
   whose snapshot_of is null. The test RPC answers VM.create with a new VM. *)
let test_vm_null_snapshot_of () =
  let __context = T.make_test_database () in
  let rpc (call : Rpc.call) =
    match call.Rpc.name with
    | "VM.create" | "VM.create_from_record" ->
        let vm = T.make_vm ~__context ~name_label:"re-created" () in
        Rpc.
          {
            success= true
          ; contents= API.rpc_of_ref_VM vm
          ; is_notification= false
          }
    | name ->
        failwith ("unexpected RPC " ^ name)
  in
  Context.set_test_rpc __context rpc ;
  let other_vm = T.make_vm ~__context ~name_label:"other VM" () in
  let other_snapshot = T.make_vm ~__context ~name_label:"other snapshot" () in
  Db.VM.set_is_a_snapshot ~__context ~self:other_snapshot ~value:true ;
  let vm = T.make_vm ~__context () in
  let snapshot = T.make_vm ~__context ~name_label:"snapshot" () in
  Db.VM.set_is_a_snapshot ~__context ~self:snapshot ~value:true ;
  Db.VM.set_snapshot_metadata ~__context ~self:snapshot
    ~value:(Helpers.vm_to_string __context vm) ;
  Db.VM.destroy ~__context ~self:vm ;
  Db.VM.set_snapshot_of ~__context ~self:snapshot ~value:Ref.null ;
  let others =
    List.filter (fun self -> self <> snapshot) (Db.VM.get_all ~__context)
  in
  ignore (Xapi_vm_snapshot.create_vm_from_snapshot ~__context ~snapshot) ;
  let new_vm = Db.VM.get_snapshot_of ~__context ~self:snapshot in
  Alcotest.(check bool)
    "the snapshot names the re-created VM" true
    (Db.is_valid_ref __context new_vm
    && new_vm <> snapshot
    && not (List.mem new_vm others)
    ) ;
  Alcotest.(check bool)
    "the test has a control domain, a VM and another snapshot" true
    (List.exists
       (fun self -> Db.VM.get_is_control_domain ~__context ~self)
       others
    && List.mem other_vm others
    && List.mem other_snapshot others
    ) ;
  Alcotest.(check bool)
    "every other VM still has a null snapshot_of" true
    (List.for_all
       (fun self -> Db.VM.get_snapshot_of ~__context ~self = Ref.null)
       (new_vm :: others)
    )

let test =
  [
    ("Revert with correct pointers", `Quick, test_own_disk)
  ; ("Revert does not spread null", `Quick, test_null_does_not_spread)
  ; ("Revert repairs a null pointer", `Quick, test_null_heals)
  ; ("Revert with pointers shared", `Quick, test_shared_with_other_vm)
  ; ("Revert racing SR.scan", `Quick, test_scan_race)
  ; ("Revert VM with null snapshot_of", `Quick, test_vm_null_snapshot_of)
  ]
