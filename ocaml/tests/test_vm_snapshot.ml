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

module T = Test_common
module S = Xapi_vm_snapshot

(* A VM with one disk, and a snapshot of it whose disk has [snapshot_of] *)
let vm_with_snapshot ~__context ~snapshot_of =
  let vm = T.make_vm ~__context () in
  let disk = T.make_vdi ~__context () in
  let (_ : _ Ref.t) =
    T.make_vbd ~__context ~vM:vm ~vDI:disk ~userdevice:"0" ()
  in
  let snap = T.make_vm ~__context () in
  Db.VM.set_is_a_snapshot ~__context ~self:snap ~value:true ;
  Db.VM.set_snapshot_of ~__context ~self:snap ~value:vm ;
  let snap_disk =
    T.make_vdi ~__context ~is_a_snapshot:true ~snapshot_of:(snapshot_of disk) ()
  in
  let (_ : _ Ref.t) =
    T.make_vbd ~__context ~vM:snap ~vDI:snap_disk ~userdevice:"0" ()
  in
  (vm, disk, snap, snap_disk)

let vdis = Alcotest.(slist string String.compare)

let check msg expected actual =
  Alcotest.check vdis msg
    (List.map Ref.string_of expected)
    (List.map Ref.string_of actual)

let repoint ~__context ~vm ~snapshot_disk ~replaced =
  S.vdis_to_repoint ~__context ~vm ~snapshot_disk
    ~previous:(Db.VDI.get_snapshot_of ~__context ~self:snapshot_disk)
    ~replaced_disks:(S.VDISet.of_list replaced)

(* Correct pointers: all snapshots of the replaced disk follow the new disk,
   including a VDI snapshot with no VM, but not another VM's snapshot disk
   that points at it by mistake. *)
let test_own_disk () =
  let __context = T.make_test_database () in
  let vm, disk, snap, snap_disk =
    vm_with_snapshot ~__context ~snapshot_of:Fun.id
  in
  let older = T.make_vdi ~__context ~is_a_snapshot:true ~snapshot_of:disk () in
  let (_ : _ Ref.t) =
    T.make_vbd ~__context ~vM:snap ~vDI:older ~userdevice:"1" ()
  in
  let standalone =
    T.make_vdi ~__context ~is_a_snapshot:true ~snapshot_of:disk ()
  in
  let (_ : _ * _ * _ * _) =
    vm_with_snapshot ~__context ~snapshot_of:(fun _ -> disk)
  in
  check "own snapshots and VDI snapshots of the replaced disk"
    [snap_disk; older; standalone]
    (repoint ~__context ~vm ~snapshot_disk:snap_disk ~replaced:[disk])

(* XSI-2444: snapshot disks with a null snapshot_of. Reverting one VM must not
   pull the other VMs' snapshot disks, or any other VDI, into its tree. *)
let test_null_snapshot_of () =
  let __context = T.make_test_database () in
  let vm, _, _, snap_disk =
    vm_with_snapshot ~__context ~snapshot_of:(fun _ -> Ref.null)
  in
  let (_ : _ * _ * _ * _) =
    vm_with_snapshot ~__context ~snapshot_of:(fun _ -> Ref.null)
  in
  check "only the cloned snapshot disk" [snap_disk]
    (repoint ~__context ~vm ~snapshot_disk:snap_disk ~replaced:[])

(* Pointers already shared with another VM's live disk: only this VM's
   snapshot disks move, the other VM's snapshot keeps pointing at its disk. *)
let test_shared_with_other_vm () =
  let __context = T.make_test_database () in
  let _, other_disk, _, other_snap_disk =
    vm_with_snapshot ~__context ~snapshot_of:Fun.id
  in
  let vm, _, _, snap_disk =
    vm_with_snapshot ~__context ~snapshot_of:(fun _ -> other_disk)
  in
  let result = repoint ~__context ~vm ~snapshot_disk:snap_disk ~replaced:[] in
  check "only this VM's snapshot disk" [snap_disk] result ;
  Alcotest.(check bool)
    "other VM's snapshot untouched" false
    (List.mem other_snap_disk result)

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
  ignore (S.create_vm_from_snapshot ~__context ~snapshot) ;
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
    ("Revert repoints own snapshots", `Quick, test_own_disk)
  ; ("Revert with null snapshot_of", `Quick, test_null_snapshot_of)
  ; ("Revert with snapshot_of shared", `Quick, test_shared_with_other_vm)
  ; ("Revert VM with null snapshot_of", `Quick, test_vm_null_snapshot_of)
  ]
