(*
 * Copyright (C) 2013 Citrix Systems Inc.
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

open Test_vgpu_common

let assert_true msg b = Alcotest.(check bool) msg true b

let test_supported_enabled_types () =
  let __context = Test_common.make_test_database () in
  (* Create a GPU group containing a single K2 PGPU. *)
  let host = List.hd (Db.Host.get_all ~__context) in
  let gPU_group = Test_common.make_gpu_group ~__context () in
  let pgpu = make_pgpu ~__context ~host ~gPU_group default_k2 in
  (* Update the group's enabled and supported types, and check that they
     	 * contain all the types enabled and supported by the PGPU. *)
  Xapi_gpu_group.update_supported_VGPU_types ~__context ~self:gPU_group ;
  Xapi_gpu_group.update_enabled_VGPU_types ~__context ~self:gPU_group ;
  let vgpu_types_and_refs =
    List.map
      (fun vgpu_type ->
        (vgpu_type, Xapi_vgpu_type.find_or_create ~__context vgpu_type)
      )
      k2_vgpu_types
  in
  let group_supported_types =
    Db.GPU_group.get_supported_VGPU_types ~__context ~self:gPU_group
  in
  let group_enabled_types =
    Db.GPU_group.get_enabled_VGPU_types ~__context ~self:gPU_group
  in
  List.iter
    (fun (vgpu_type, vgpu_type_ref) ->
      let msg_supported =
        Printf.sprintf "GPU group does not list %s as supported"
          vgpu_type.Xapi_vgpu_type.model_name
      in
      let msg_enabled =
        Printf.sprintf "GPU group does not list %s as enabled"
          vgpu_type.Xapi_vgpu_type.model_name
      in
      assert_true msg_supported (List.mem vgpu_type_ref group_supported_types) ;
      assert_true msg_enabled (List.mem vgpu_type_ref group_enabled_types)
    )
    vgpu_types_and_refs ;
  (* Invalidate the PGPU's host ref, and run a GC pass; this should destroy the
     	 * pgpu, and clear the group's supported and enabled types. *)
  Db.PGPU.set_host ~__context ~self:pgpu ~value:Ref.null ;
  Db_gc_util.gc_PGPUs ~__context ;
  let group_supported_types =
    Db.GPU_group.get_supported_VGPU_types ~__context ~self:gPU_group
  in
  let group_enabled_types =
    Db.GPU_group.get_enabled_VGPU_types ~__context ~self:gPU_group
  in
  Alcotest.(check bool)
    "PGPU has not been destroyed" false
    (Db.is_valid_ref __context pgpu) ;
  Alcotest.(check (list (Alcotest_comparators.ref ())))
    "GPU group still has supported types after GC" [] group_supported_types ;
  Alcotest.(check (list (Alcotest_comparators.ref ())))
    "GPU group still has enabled types after GC" [] group_enabled_types

(* A writer changes a PGPU's list and recomputes the group's list while a
   recompute of that group is under way. The test holds the database lock, as
   the database GC does for its whole pass, while the recompute starts; the
   group's list ends with the change *)
let recompute_after_a_writer ~update ~set ~get () =
  let __context = Test_common.make_test_database () in
  let a = Xapi_vgpu_type.find_or_create ~__context k100 in
  let b = Xapi_vgpu_type.find_or_create ~__context k140q in
  let self = Test_common.make_gpu_group ~__context () in
  let pgpu =
    Test_common.make_pgpu ~__context ~gPU_group:self ~supported_VGPU_types:[a]
      ~enabled_VGPU_types:[a] ()
  in
  let thread =
    Xapi_database.Db_lock.with_lock (fun () ->
        let thread = Thread.create (fun () -> update ~__context ~self) () in
        Thread.delay 0.05 ;
        set ~__context ~self:pgpu ~value:[a; b] ;
        update ~__context ~self ;
        thread
    )
  in
  Thread.join thread ;
  Alcotest.(check (slist (Alcotest_comparators.ref ()) Ref.compare))
    "the group's list" [a; b] (get ~__context ~self)

(* The group setter *)

let intent_name group = API.partition_mode_intent_to_string group

let stored_intent ~__context ~self =
  intent_name (Db.GPU_group.get_partition_mode_intent ~__context ~self)

let value_not_supported value reason =
  Api_errors.(
    Server_error
      (value_not_supported, ["partition_mode_intent"; intent_name value; reason])
  )

(* Planted fault: the setter does not store *)
let the_group_setter_stores_inherited () =
  let __context = Test_common.make_test_database () in
  let self =
    Test_common.make_gpu_group ~__context ~partition_mode_intent:`disabled ()
  in
  Xapi_gpu_group.set_partition_mode_intent ~__context ~self ~value:`inherited ;
  Alcotest.(check string)
    "the stored request" "inherited"
    (stored_intent ~__context ~self)

(* Planted fault: the arm for [`adopted] stores it, or keeps another reason *)
let the_group_setter_refuses_adopted () =
  let __context = Test_common.make_test_database () in
  let self = Test_common.make_gpu_group ~__context () in
  Alcotest.check_raises "adopted is refused"
    (value_not_supported `adopted "this release does not adopt a GPU yet")
    (fun () ->
      Xapi_gpu_group.set_partition_mode_intent ~__context ~self ~value:`adopted
  ) ;
  Alcotest.(check string)
    "nothing stored" "inherited"
    (stored_intent ~__context ~self)

(* Planted fault: the arm for [`enabled], [`disabled], [`not_checked] or
   [`delegated] stores it, or keeps another reason *)
let the_group_setter_refuses reason value () =
  let __context = Test_common.make_test_database () in
  let self = Test_common.make_gpu_group ~__context () in
  Alcotest.check_raises "refused" (value_not_supported value reason) (fun () ->
      Xapi_gpu_group.set_partition_mode_intent ~__context ~self ~value
  ) ;
  Alcotest.(check string)
    "nothing stored" "inherited"
    (stored_intent ~__context ~self)

(* Planted fault: the setter stores before it asks whether a pool update is in
   progress *)
let the_group_setter_is_refused_during_an_update_before_storing () =
  let __context = Test_common.make_test_database () in
  let self =
    Test_common.make_gpu_group ~__context ~partition_mode_intent:`disabled ()
  in
  Db.Pool.add_to_other_config ~__context
    ~self:(Helpers.get_pool ~__context)
    ~key:Xapi_globs.rolling_upgrade_in_progress ~value:"true" ;
  Alcotest.check_raises "refused during an update"
    Api_errors.(Server_error (not_supported_during_upgrade, []))
    (fun () ->
      Xapi_gpu_group.set_partition_mode_intent ~__context ~self
        ~value:`inherited
    ) ;
  Alcotest.(check string)
    "the stored request is the one before" "disabled"
    (stored_intent ~__context ~self)

let test =
  [
    ("test_supported_enabled_types", `Quick, test_supported_enabled_types)
  ; ( "enabled_types_recomputed_after_a_writer"
    , `Quick
    , recompute_after_a_writer ~update:Xapi_gpu_group.update_enabled_VGPU_types
        ~set:Db.PGPU.set_enabled_VGPU_types
        ~get:Db.GPU_group.get_enabled_VGPU_types
    )
  ; ( "supported_types_recomputed_after_a_writer"
    , `Quick
    , recompute_after_a_writer
        ~update:Xapi_gpu_group.update_supported_VGPU_types
        ~set:Db.PGPU.set_supported_VGPU_types
        ~get:Db.GPU_group.get_supported_VGPU_types
    )
  ; ( "the group setter stores inherited on a GPU group"
    , `Quick
    , the_group_setter_stores_inherited
    )
  ; ( "the group setter refuses adopted, saying adoption is not in this release"
    , `Quick
    , the_group_setter_refuses_adopted
    )
  ; ( "the group setter refuses not_checked"
    , `Quick
    , the_group_setter_refuses "no call sets it" `not_checked
    )
  ; ( "the group setter refuses delegated"
    , `Quick
    , the_group_setter_refuses "no call sets it" `delegated
    )
  ; ( "the group setter refuses enabled, saying it is not yet on a GPU group"
    , `Quick
    , the_group_setter_refuses "not yet on a GPU group" `enabled
    )
  ; ( "the group setter refuses disabled, saying it is not yet on a GPU group"
    , `Quick
    , the_group_setter_refuses "not yet on a GPU group" `disabled
    )
  ; ( "the group setter is refused during an update before storing"
    , `Quick
    , the_group_setter_is_refused_during_an_update_before_storing
    )
  ]
