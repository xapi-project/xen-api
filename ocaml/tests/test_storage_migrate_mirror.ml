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

open Storage_interface
module State = Storage_migrate_helper.State

let mirror_kind =
  Alcotest.testable (Fmt.of_to_string State.string_of_mirror_kind) ( = )

let v1_sr = Sr.of_string "smapiv1-sr"

let v3_sr = Sr.of_string "smapiv3-sr"

let unknown_sr = Sr.of_string "unregistered-sr"

(* The SRs are only asked for their SMAPI version: no call reaches them. *)
let with_srs f =
  let register sr smapi_version =
    Storage_mux_reg.register sr
      (fun _ -> Alcotest.fail "unexpected SMAPI call")
      ""
      {
        driver= ""
      ; name= ""
      ; description= ""
      ; vendor= ""
      ; copyright= ""
      ; version= ""
      ; required_api_version= ""
      ; features= []
      ; configuration= []
      ; required_cluster_stack= []
      ; supported_image_formats= []
      ; smapi_version
      }
  in
  register v1_sr SMAPIv1 ;
  register v3_sr SMAPIv3 ;
  State.persist_root := Test_common.working_area ;
  State.clear () ;
  Fun.protect
    ~finally:(fun () ->
      State.clear () ;
      List.iter Storage_mux_reg.unregister [v1_sr; v3_sr]
    )
    f

let mirror_id sr = State.mirror_id_of (sr, Vdi.of_string "vdi")

let send_state mirror_kind =
  State.Send_state.
    {
      url= "url"
    ; dest_sr= Sr.of_string "dest_sr"
    ; remote_info= None
    ; local_dp= "local_dp"
    ; tapdev= None
    ; failed= false
    ; watchdog= None
    ; vdi= Vdi.of_string "vdi"
    ; live_vm= Vm.of_string "0"
    ; mirror_key= None
    ; mirror_kind
    }

let receive_state mirror_kind =
  State.Receive_state.
    {
      sr= Sr.of_string "dest_sr"
    ; dummy_vdi= Vdi.of_string "dummy_vdi"
    ; leaf_vdi= Vdi.of_string "leaf_vdi"
    ; leaf_dp= "leaf_dp"
    ; parent_vdi= Vdi.of_string "parent_vdi"
    ; remote_vdi= Vdi.of_string "vdi"
    ; mirror_vm= Vm.of_string "mirror_vm"
    ; url= "url"
    ; verify_dest= false
    ; mirror_kind
    }

let check name expected sr =
  Alcotest.check mirror_kind name expected
    (Storage_migrate.recorded_mirror_kind ~mirror_id:(mirror_id sr) ~sr)

let test_recorded_mirror_kind () =
  with_srs @@ fun () ->
  let id = mirror_id v1_sr in
  State.add id (State.Send_op (send_state (Some State.Smapiv3_backend))) ;
  State.add id (State.Recv_op (receive_state (Some State.Smapiv3_backend))) ;
  check "the sender's record" State.Smapiv3_backend v1_sr ;
  State.remove_local_mirror id ;
  check "the receiver's record once the sender's is gone" State.Smapiv3_backend
    v1_sr ;
  State.add id (State.Send_op (send_state None)) ;
  check "the receiver's record when the sender kept none" State.Smapiv3_backend
    v1_sr

let test_fallback () =
  with_srs @@ fun () ->
  check "no record, SMAPIv1 SR" State.Smapiv1_tapdisk v1_sr ;
  check "no record, SMAPIv3 SR" State.Smapiv3_backend v3_sr ;
  let id = mirror_id v1_sr in
  State.add id (State.Send_op (send_state None)) ;
  State.add id (State.Recv_op (receive_state None)) ;
  check "records without a kind, SMAPIv1 SR" State.Smapiv1_tapdisk v1_sr

(* On the destination of a cross-pool migration the source SR is not
   registered, so only the receiver's record can answer. *)
let test_unregistered_source () =
  with_srs @@ fun () ->
  State.add (mirror_id unknown_sr)
    (State.Recv_op (receive_state (Some State.Smapiv1_tapdisk))) ;
  check "the receiver's record" State.Smapiv1_tapdisk unknown_sr ;
  State.remove_receive_mirror (mirror_id unknown_sr) ;
  Alcotest.check_raises "no record"
    (Storage_error (No_storage_plugin_for_sr (Sr.string_of unknown_sr)))
    (fun () ->
      ignore
        (Storage_migrate.recorded_mirror_kind ~mirror_id:(mirror_id unknown_sr)
           ~sr:unknown_sr
        )
    )

let test =
  [
    ("recorded mirror kind", `Quick, test_recorded_mirror_kind)
  ; ("mirror kind without a record", `Quick, test_fallback)
  ; ( "mirror kind of an unregistered source SR"
    , `Quick
    , test_unregistered_source
    )
  ]
