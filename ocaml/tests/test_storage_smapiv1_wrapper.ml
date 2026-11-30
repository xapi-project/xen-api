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

open Storage_smapiv1_wrapper
open Vdi

let state_pp fmt state =
  Format.fprintf fmt "%s" (Vdi_automaton.string_of_state state)

let vdi_pp fmt {dps; leaked; dpv; _} =
  Format.fprintf fmt "{attach_info=_;dps=%a;leaked=%a;dpv=%a}"
    Fmt.(Dump.list @@ pair ~sep:comma string state_pp)
    dps
    Fmt.(Dump.list @@ string)
    leaked
    Fmt.(Dump.list @@ pair ~sep:comma string Storage_interface.vm_pp)
    dpv

let test_add_dp () =
  let vdi = Vdi.empty () in
  let dp = "vbd/1/vdaa" in
  let vm = Storage_interface.Vm.of_string "1" in
  let vdi =
    Vdi.add_or_update_dp dp vm (Vdi_automaton.Attached Vdi_automaton.RW) vdi
  in
  let vdi_record = Alcotest.testable vdi_pp ( = ) in
  Alcotest.(check @@ vdi_record)
    "dp has been added to vdi"
    {
      attach_info= None
    ; dps= [(dp, Vdi_automaton.Attached Vdi_automaton.RW)]
    ; leaked= []
    ; dpv= [(dp, vm)]
    }
    vdi

let test_add_dp_detached () =
  let vdi = Vdi.empty () in
  let dp = "vbd/1/vdaa" in
  let vm = Storage_interface.Vm.of_string "1" in
  let vdi = Vdi.add_or_update_dp dp vm Vdi_automaton.Detached vdi in
  let vdi_record = Alcotest.testable vdi_pp ( = ) in
  Alcotest.(check @@ vdi_record)
    "Detached dp is not added to the Vdi"
    {attach_info= None; dps= []; leaked= []; dpv= []}
    vdi

let test_remove_dp () =
  let vdi = Vdi.empty () in
  let dp = "vbd/1/vdaa" in
  let vm = Storage_interface.Vm.of_string "1" in
  let vdi =
    Vdi.add_or_update_dp dp vm (Vdi_automaton.Attached Vdi_automaton.RW) vdi
  in
  let vdi = Vdi.add_or_update_dp dp vm Vdi_automaton.Detached vdi in
  let vdi_record = Alcotest.testable vdi_pp ( = ) in
  Alcotest.(check @@ vdi_record)
    "dp has been added to vdi"
    {attach_info= None; dps= []; leaked= []; dpv= []}
    vdi

let test_bad_dp_query () =
  let vdi = Vdi.empty () in
  let vm = Vdi.get_dp_vm "I am not a real dp" vdi in
  let state = Vdi.get_dp_state "I am not a real dp" vdi in
  let vm_record = Alcotest.testable Storage_interface.vm_pp ( = ) in
  Alcotest.(check @@ vm_record)
    "Blank vm and Detached state are returned from a dp that is not on the vdi"
    (Storage_interface.Vm.of_string "")
    vm ;
  let state_record = Alcotest.testable state_pp ( = ) in
  Alcotest.(check @@ state_record)
    "Detached state returned from bad dp" Vdi_automaton.Detached state

let test_vm_query () =
  let vdi = Vdi.empty () in
  let dp = "vbd/1/vdaa" in
  let vm = Storage_interface.Vm.of_string "1" in
  let vdi =
    Vdi.add_or_update_dp dp vm (Vdi_automaton.Attached Vdi_automaton.RW) vdi
  in
  let vm = Vdi.get_dp_vm dp vdi in
  let vm_record = Alcotest.testable Storage_interface.vm_pp ( = ) in
  Alcotest.(check @@ vm_record)
    "Blank vm and Detached state are returned from a dp that is not on the vdi"
    (Storage_interface.Vm.of_string "1")
    vm

(* A backend that serves a VDI without a tapdisk: whether it mirrors the VDI
   itself decides whether the VDI can receive a mirror. *)
let backend_mirrors = ref false

let import_activations = ref 0

module Backend : Storage_interface.Server_impl = struct
  include (
    Storage_skeleton :
      module type of Storage_skeleton with module DATA := Storage_skeleton.DATA
  )

  module DATA = struct
    include Storage_skeleton.DATA

    let mirror_supported _ctx ~dbg:_ ~sr:_ ~vdi:_ = !backend_mirrors

    let import_activate _ctx ~dbg:_ ~dp:_ ~sr:_ ~vdi:_ ~vm:_ =
      incr import_activations ; "/backend/import.sock"
  end
end

module W = Wrapper (Backend)

let dbg = "test_storage_smapiv1_wrapper"

let dp = "vbd/1/xvda"

let vm = Storage_interface.Vm.of_string "1"

let no_tapdisk =
  Storage_interface.Storage_error
    (Backend_error (Api_errors.internal_error, ["No tapdisk attach info found"]))

(* Registers an activated VDI whose attach result has no tapdisk, only an NBD
   server at [nbd_uri]. *)
let with_vdi ~mirrors ~nbd_uri f =
  let sr = Storage_interface.Sr.of_string "receive_sr" in
  let vdi = Storage_interface.Vdi.of_string "receive_vdi" in
  let attach_info : Storage_interface.backend =
    {
      implementations=
        [
          XenDisk {params= nbd_uri; extra= []; backend_type= "qdisk"}
        ; Nbd {uri= nbd_uri}
        ]
    }
  in
  let vdi_t =
    {
      (Vdi.add_or_update_dp dp vm (Vdi_automaton.Activated RW) (Vdi.empty ())) with
      attach_info= Some attach_info
    }
  in
  let sr_t = Sr.empty () in
  Sr.add_or_replace vdi vdi_t sr_t ;
  Host.add_or_replace sr sr_t !Host.host ;
  backend_mirrors := mirrors ;
  import_activations := 0 ;
  Fun.protect ~finally:(fun () -> Host.remove sr !Host.host) @@ fun () ->
  f ~sr ~vdi

let nbd_uri = "nbd:unix:/nonexistent/backend.sock:exportname=receive_vdi"

let test_backend_receives () =
  with_vdi ~mirrors:true ~nbd_uri @@ fun ~sr ~vdi ->
  Alcotest.(check string)
    "NBD server of the attach result" "/nonexistent/backend.sock"
    (W.DATA.get_nbd_server () ~dbg ~dp ~sr ~vdi ~vm) ;
  Alcotest.(check string)
    "socket of the backend" "/backend/import.sock"
    (W.DATA.import_activate () ~dbg ~dp ~sr ~vdi ~vm)

let test_backend_does_not_receive () =
  with_vdi ~mirrors:false ~nbd_uri @@ fun ~sr ~vdi ->
  Alcotest.check_raises "no NBD server" no_tapdisk (fun () ->
      ignore (W.DATA.get_nbd_server () ~dbg ~dp ~sr ~vdi ~vm)
  ) ;
  Alcotest.check_raises "no socket" no_tapdisk (fun () ->
      ignore (W.DATA.import_activate () ~dbg ~dp ~sr ~vdi ~vm)
  ) ;
  Alcotest.(check int) "import_activate not called" 0 !import_activations

let no_nbd_server =
  Storage_interface.Storage_error
    (Backend_error
       (Api_errors.internal_error, ["No NBD server in the attach result"])
    )

let test_no_nbd_server () =
  with_vdi ~mirrors:true ~nbd_uri:"" @@ fun ~sr ~vdi ->
  Alcotest.check_raises "empty NBD URI" no_nbd_server (fun () ->
      ignore (W.DATA.get_nbd_server () ~dbg ~dp ~sr ~vdi ~vm)
  )

let test_receive =
  [
    ("Backend that mirrors the VDI", `Quick, test_backend_receives)
  ; ( "Backend that does not mirror the VDI"
    , `Quick
    , test_backend_does_not_receive
    )
  ; ("Backend without an NBD server", `Quick, test_no_nbd_server)
  ]

let test_modification =
  [
    ("Adding a dp to a Vdi", `Quick, test_add_dp)
  ; ("Adding a detached dp to a Vdi", `Quick, test_add_dp_detached)
  ; ("Removing a dp from a Vdi", `Quick, test_remove_dp)
  ]

let test_querying =
  [
    ("Querying for a non existing dp", `Quick, test_bad_dp_query)
  ; ("Querying for an existing dp", `Quick, test_vm_query)
  ]

let () =
  Alcotest.run "Testing storage_impl Vdi"
    [
      ("Testing add_or_replace_dp to modify dps on a vdi", test_modification)
    ; ("Testing get_dp_vm to query vms on a vdi", test_querying)
    ; ("Receiving a mirror without a tapdisk", test_receive)
    ]
