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
module SMAPIv1 = Storage_smapiv1.SMAPIv1

let fails_to_parse name f =
  match f () with
  | _ ->
      Alcotest.failf "%s: parsed" name
  | exception Storage_error (Backend_error (code, _)) ->
      Alcotest.(check string) name Api_errors.sr_backend_failure code

let mirror_status =
  Alcotest.testable
    (Fmt.of_to_string (fun s -> Rpc.to_string (rpc_of Mirror.status s)))
    ( = )

let status ?progress () =
  XMLRPC.To.structure
    ([("failed", XMLRPC.To.boolean false); ("complete", XMLRPC.To.boolean true)]
    @ Option.fold ~none:[] ~some:(fun p -> [("progress", p)]) progress
    )

let test_parse_bool () =
  Alcotest.(check bool) "true" true (Sm_exec.parse_bool (XMLRPC.To.boolean true)) ;
  Alcotest.(check bool)
    "false" false
    (Sm_exec.parse_bool (XMLRPC.To.boolean false)) ;
  fails_to_parse "not a boolean" (fun () ->
      Sm_exec.parse_bool (XMLRPC.To.string "true")
  )

let test_parse_mirror_status () =
  let parse = Sm_exec.parse_mirror_status in
  let check name progress xml =
    Alcotest.check mirror_status name
      Mirror.{failed= false; complete= true; progress}
      (parse xml)
  in
  check "progress" (Some 0.5) (status ~progress:(XMLRPC.To.double 0.5) ()) ;
  check "integer progress" (Some 1.) (status ~progress:(XMLRPC.To.int 1l) ()) ;
  check "negative progress" None (status ~progress:(XMLRPC.To.double (-1.)) ()) ;
  check "missing progress" None (status ()) ;
  check "nil progress" None (status ~progress:(XMLRPC.To.nil ()) ()) ;
  fails_to_parse "progress of the wrong type" (fun () ->
      parse (status ~progress:(XMLRPC.To.string "0.5") ())
  ) ;
  fails_to_parse "missing failed" (fun () ->
      parse (XMLRPC.To.structure [("complete", XMLRPC.To.boolean true)])
  )

(* forkexecd does not run in the tests, so a call that reaches the SM fails to
   connect to it. *)
let driver = "mirror_test"

let with_mirror_sr ?(pbd = true) ~mirror_nbd f =
  let features =
    if mirror_nbd then
      [(Smint.Feature.Vdi_mirror_nbd, 1L)]
    else
      []
  in
  Hashtbl.replace Sm.driver_info_cache driver
    {
      Smint.sr_driver_filename= "/nonexistent/" ^ driver
    ; sr_driver_name= driver
    ; sr_driver_description= ""
    ; sr_driver_vendor= ""
    ; sr_driver_copyright= ""
    ; sr_driver_version= ""
    ; sr_driver_required_api_version= ""
    ; sr_driver_features= features
    ; sr_driver_text_features= List.map Smint.Feature.to_string features
    ; sr_driver_configuration= []
    ; sr_driver_required_cluster_stack= []
    ; sr_driver_supported_image_formats= []
    ; sr_smapi_version= SMAPIv1
    } ;
  let finally () = Hashtbl.remove Sm.driver_info_cache driver in
  Fun.protect ~finally @@ fun () ->
  let __context = Test_common.make_test_database () in
  let uuid = Test_common.make_uuid () in
  let sR = Test_common.make_sr ~__context ~uuid ~_type:driver () in
  let host = Helpers.get_localhost ~__context in
  if pbd then ignore (Test_common.make_pbd ~__context ~host ~sR () : API.ref_PBD) ;
  let location = "mirror_test_vdi" in
  let (_ : API.ref_VDI) = Test_common.make_vdi ~__context ~sR ~location () in
  f ~sr:(Sr.of_string uuid) ~vdi:(Vdi.of_string location)

let dbg = "test_storage_smapiv1"

let vm = Vm.of_string "0"

let key = Mirror.MirrorV1 "op"

let unimplemented name f =
  match f () with
  | _ ->
      Alcotest.failf "%s: did not fail" name
  | exception Storage_error (Unimplemented _) ->
      ()

let reaches_sm name f =
  match f () with
  | _ ->
      Alcotest.failf "%s: did not fail" name
  | exception Unix.Unix_error (Unix.ENOENT, "connect", _) ->
      ()
  | exception e ->
      Alcotest.failf "%s: did not reach the SM: %s" name (Printexc.to_string e)

let gone = Vdi.of_string "gone"

let test_without_mirror_nbd () =
  with_mirror_sr ~mirror_nbd:false @@ fun ~sr ~vdi ->
  Alcotest.(check bool)
    "mirror_supported" false
    (SMAPIv1.DATA.mirror_supported () ~dbg ~sr ~vdi) ;
  Alcotest.(check bool)
    "mirror_supported of a missing VDI" false
    (SMAPIv1.DATA.mirror_supported () ~dbg ~sr ~vdi:gone) ;
  unimplemented "mirror" (fun () ->
      SMAPIv1.DATA.mirror () ~dbg ~sr ~vdi ~image_format:"" ~vm ~dest:""
  ) ;
  unimplemented "stat" (fun () -> SMAPIv1.DATA.stat () ~dbg ~sr ~vdi ~vm ~key) ;
  SMAPIv1.DATA.cancel () ~dbg ~sr ~vdi ~vm ~key ;
  unimplemented "import_activate" (fun () ->
      SMAPIv1.DATA.import_activate () ~dbg ~dp:"" ~sr ~vdi ~vm
  )

let test_with_mirror_nbd () =
  with_mirror_sr ~mirror_nbd:true @@ fun ~sr ~vdi ->
  reaches_sm "mirror_supported" (fun () ->
      SMAPIv1.DATA.mirror_supported () ~dbg ~sr ~vdi
  ) ;
  reaches_sm "mirror" (fun () ->
      SMAPIv1.DATA.mirror () ~dbg ~sr ~vdi ~image_format:"" ~vm ~dest:""
  ) ;
  reaches_sm "stat" (fun () -> SMAPIv1.DATA.stat () ~dbg ~sr ~vdi ~vm ~key) ;
  reaches_sm "cancel" (fun () -> SMAPIv1.DATA.cancel () ~dbg ~sr ~vdi ~vm ~key) ;
  reaches_sm "import_activate" (fun () ->
      SMAPIv1.DATA.import_activate () ~dbg ~dp:"" ~sr ~vdi ~vm
  ) ;
  unimplemented "stat of a copy" (fun () ->
      SMAPIv1.DATA.stat () ~dbg ~sr ~vdi ~vm ~key:(Mirror.CopyV1 "op")
  ) ;
  SMAPIv1.DATA.cancel () ~dbg ~sr ~vdi ~vm ~key:(Mirror.CopyV1 "op") ;
  match SMAPIv1.DATA.cancel () ~dbg ~sr ~vdi:gone ~vm ~key with
  | () ->
      Alcotest.fail "cancel of a missing VDI: succeeded"
  | exception Storage_error (Vdi_does_not_exist _) ->
      ()

(* A cancel on an SR this host has no PBD for: no job can run here. *)
let test_cancel_without_pbd () =
  with_mirror_sr ~pbd:false ~mirror_nbd:true @@ fun ~sr ~vdi ->
  SMAPIv1.DATA.cancel () ~dbg ~sr ~vdi ~vm ~key

let test =
  [
    ("parse_bool", `Quick, test_parse_bool)
  ; ("parse_mirror_status", `Quick, test_parse_mirror_status)
  ; ("mirror calls without VDI_MIRROR_NBD", `Quick, test_without_mirror_nbd)
  ; ("mirror calls with VDI_MIRROR_NBD", `Quick, test_with_mirror_nbd)
  ; ("cancel without a PBD", `Quick, test_cancel_without_pbd)
  ]
