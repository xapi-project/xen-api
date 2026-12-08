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

let large_size = Int64.add Constants.max_vhd_size 1L

(* Builds the destination SR, whose SM advertises LARGE_VDI or not, and the
   export of one VDI of [virtual_size] from an SR of [content_type]. *)
let setup ?(sm_config = []) ~large_vdi ~content_type ~virtual_size () =
  let __context = Test_common.make_test_database () in
  let _type = "dest" in
  let features =
    if large_vdi then
      ("LARGE_VDI", 1L) :: Test_common.default_sm_features
    else
      Test_common.default_sm_features
  in
  let _ : API.ref_SM = Test_common.make_sm ~__context ~_type ~features () in
  let sr = Test_common.make_sr ~__context ~_type () in
  let src_sr = Test_common.make_sr ~__context ~content_type () in
  let vdi =
    Test_common.make_vdi ~__context ~sR:src_sr ~virtual_size ~sm_config ()
  in
  let obj cls self snapshot =
    Importexport.{cls; id= Ref.string_of self; snapshot}
  in
  let xs =
    [
      obj Datamodel_common._sr src_sr
        (API.rpc_of_sR_t (Db.SR.get_record ~__context ~self:src_sr))
    ; obj Datamodel_common._vdi vdi
        (API.rpc_of_vDI_t (Db.VDI.get_record ~__context ~self:vdi))
    ]
  in
  (__context, sr, xs, Db.VDI.get_uuid ~__context ~self:vdi)

let check ~large_vdi ~content_type ~virtual_size () =
  let __context, sr, xs, _ = setup ~large_vdi ~content_type ~virtual_size () in
  Import.assert_vdis_fit_in_sr ~__context ~sr xs

let test_raw () =
  let __context, sr, xs, _ =
    setup
      ~sm_config:[("type", "raw")]
      ~large_vdi:false ~content_type:"" ~virtual_size:large_size ()
  in
  Import.assert_vdis_fit_in_sr ~__context ~sr xs

let test_too_large () =
  let __context, sr, xs, uuid =
    setup ~large_vdi:false ~content_type:"" ~virtual_size:large_size ()
  in
  Alcotest.check_raises "VDI_TOO_LARGE"
    Api_errors.(
      Server_error
        (vdi_too_large, [uuid; Int64.to_string Constants.max_vhd_size])
    )
    (fun () -> Import.assert_vdis_fit_in_sr ~__context ~sr xs)

let tests =
  [
    ( "import_assert_vdis_fit_in_sr"
    , [
        ("VDI above the maximum, no LARGE_VDI", `Quick, test_too_large)
      ; ( "VDI at the maximum, no LARGE_VDI"
        , `Quick
        , check ~large_vdi:false ~content_type:""
            ~virtual_size:Constants.max_vhd_size
        )
      ; ( "VDI above the maximum, LARGE_VDI"
        , `Quick
        , check ~large_vdi:true ~content_type:"" ~virtual_size:large_size
        )
      ; ( "ISO VDI above the maximum, no LARGE_VDI"
        , `Quick
        , check ~large_vdi:false ~content_type:"iso" ~virtual_size:large_size
        )
      ; ("Raw VDI above the maximum, no LARGE_VDI", `Quick, test_raw)
      ]
    )
  ]
