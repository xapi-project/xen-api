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

open Test_common
open Xapi_database

(* If we delete a record after making a Db.get_all_records call, but before the
 * call returns, then Db.get_all_records should return successfully (not throw
 * an Db_exn.DBCache_NotFound("missing row",...) exception, and the return
 * value should include the deleted record. *)
let test_db_get_all_records_race () =
  let __context = make_test_database () in
  let (vm_ref : API.ref_VM) = make_vm ~__context () in
  Db_cache_impl.fist_delay_read_records_where := true ;
  (* Kick off the thread which will destroy a VM. *)
  let destroyer_thread =
    Thread.create (fun self -> Db.VM.destroy ~__context ~self) vm_ref
  in
  (* Call get_all_records *)
  let _ =
    try Db.VM.get_all_records ~__context
    with Db_exn.DBCache_NotFound ("missing row", _, _) ->
      Alcotest.fail "Race condition present"
  in
  Thread.join destroyer_thread

let tear_down () = Db_cache_impl.fist_delay_read_records_where := false

let test_db_get_all_records_race () =
  Xapi_stdext_pervasives.Pervasiveext.finally test_db_get_all_records_race
    tear_down

let test_idempotent_map () =
  Db_globs.idempotent_map := false ;
  let __context = make_test_database () in
  let (vm_ref : API.ref_VM) = make_vm ~__context () in
  Db.VM.add_to_other_config ~__context ~self:vm_ref ~key:"test" ~value:"value" ;
  Alcotest.check_raises "add existing (key, value) pair to non-idempotent map"
    (Db_exn.Duplicate_key ("VM", "other_config", Ref.string_of vm_ref, "test"))
    (fun () ->
      Db.VM.add_to_other_config ~__context ~self:vm_ref ~key:"test"
        ~value:"value"
    ) ;
  Alcotest.check_raises
    "add existing key with different value to non-idempotent map"
    (Db_exn.Duplicate_key ("VM", "other_config", Ref.string_of vm_ref, "test"))
    (fun () ->
      Db.VM.add_to_other_config ~__context ~self:vm_ref ~key:"test"
        ~value:"value2"
    ) ;
  Db_globs.idempotent_map := true ;
  let __context = make_test_database () in
  let (vm_ref : API.ref_VM) = make_vm ~__context () in
  Db.VM.add_to_other_config ~__context ~self:vm_ref ~key:"test" ~value:"value" ;
  Alcotest.(check unit)
    "add existing (key, value) pair to idempotent map" ()
    (Db.VM.add_to_other_config ~__context ~self:vm_ref ~key:"test"
       ~value:"value"
    ) ;
  Alcotest.check_raises
    "add existing key with different value to idempotent map"
    (Db_exn.Duplicate_key ("VM", "other_config", Ref.string_of vm_ref, "test"))
    (fun () ->
      Db.VM.add_to_other_config ~__context ~self:vm_ref ~key:"test"
        ~value:"value2"
    ) ;
  Db_globs.idempotent_map := false

let test_slave_uses_nonlegacy_addmap () =
  let operation = Db_cache_types.AddMapLegacy in
  let operation' =
    Db_rpc_common_v1.marshall_structured_op operation
    |> Db_rpc_common_v1.unmarshall_structured_op
  in
  Alcotest.check Alcotest_comparators.db_cache_structured_op
    "same operation after marshall -> unmarshall roundtrip" operation'
    Db_cache_types.AddMap ;
  let operationv2 =
    Db_rpc_common_v2.Request.Process_structured_field
      (("", ""), "", "", "", Db_cache_types.AddMapLegacy)
  in
  let operationv2' =
    Db_rpc_common_v2.Request.(operationv2 |> rpc_of_t |> t_of_rpc)
  in
  Alcotest.check Alcotest_comparators.db_rpc_request
    "same request after rpc_of -> of_rpc roundtrip" operationv2'
    (Db_rpc_common_v2.Request.Process_structured_field
       (("", ""), "", "", "", Db_cache_types.AddMap)
    )

let test_empty_key_in_map () =
  let __context = make_test_database () in
  let (vm_ref : API.ref_VM) = make_vm ~__context () in
  Alcotest.check_raises "add_to_other_config: empty key" Db_exn.Empty_key_in_map
    (fun () ->
      Db.VM.add_to_other_config ~__context ~self:vm_ref ~key:"" ~value:"value"
  ) ;
  Alcotest.check_raises "set_other_config: empty key" Db_exn.Empty_key_in_map
    (fun () ->
      Db.VM.set_other_config ~__context ~self:vm_ref ~value:[("", "value")]
  )

let test_utf8 () =
  let __context = make_test_database () in
  let (vm_ref : API.ref_VM) = make_vm ~__context () in
  Alcotest.check_raises "non-utf8 Db.set raises exception" Db_exn.Invalid_value
    (fun () -> Db.VM.set_name_label ~__context ~self:vm_ref ~value:"abc\xffdef"
  )

(* A member's create of a row that exists with another uuid, as sent again
   after a lost reply when the row changed, fails with the integrity error *)
let test_member_integrity_error () =
  let __context = make_test_database () in
  let self = make_vm ~__context () in
  let uuid = Db.VM.get_uuid ~__context ~self in
  let module Member = Db_rpc_client_v1.Make (struct
    let initialise () = ()

    (* As the coordinator's HTTP server, answer an exception of the listener
       with an error status, on which the member sends the request again *)
    let rpc request =
      try
        Xml.parse_string request
        |> Db_remote_cache_access_v1.DBCacheRemoteListener.process_xmlrpc
        |> Xml.to_string
      with e -> raise (Http_client.Http_error ("500", Printexc.to_string e))
  end) in
  Alcotest.check_raises "the member's create"
    (Db_exn.Integrity_violation ("VM", "uuid", uuid))
    (fun () ->
      Member.create_row Db_ref.Remote "VM"
        [("uuid", "another uuid")]
        (Ref.string_of self)
    )

let test =
  [
    ("test_db_get_all_records_race", `Quick, test_db_get_all_records_race)
  ; ("test_db_idempotent_map", `Quick, test_idempotent_map)
  ; ( "test_slaves_use_nonlegacy_addmap"
    , `Quick
    , test_slave_uses_nonlegacy_addmap
    )
  ; ("test_empty_key_in_map", `Quick, test_empty_key_in_map)
  ; ("test_utf8", `Quick, test_utf8)
  ; ("test_member_integrity_error", `Quick, test_member_integrity_error)
  ]
