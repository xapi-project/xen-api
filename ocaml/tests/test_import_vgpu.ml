(*
 * Copyright (C) Cloud Software Group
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

(* Import.assert_can_live_import_vgpu: which failures mean "no GPU here". *)

open Test_vgpu_common

(* A VGPU in [group] of [vgpu_type], on [pgpus] all on the local host, as
   the import sees it. *)
let setup ~pgpus vgpu_type =
  let __context = Test_common.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let gPU_group = Test_common.make_gpu_group ~__context () in
  let pgpu_refs =
    List.map (fun pgpu -> make_pgpu ~__context ~host ~gPU_group pgpu) pgpus
  in
  let vgpu = make_vgpu ~__context ~gPU_group vgpu_type in
  (__context, pgpu_refs, Db.VGPU.get_record ~__context ~self:vgpu)

let assert_vm_requires_gpu f =
  match f () with
  | () ->
      Alcotest.fail "expected VM_REQUIRES_GPU, but the import was accepted"
  | exception Api_errors.Server_error (code, _)
    when code = Api_errors.vm_requires_gpu ->
      ()

let test_room_on_empty_pgpu () =
  let __context, _, vgpu = setup ~pgpus:[default_k1] k100 in
  Import.assert_can_live_import_vgpu ~__context vgpu

let test_full_pgpu_refused () =
  let full =
    {default_k1 with resident_VGPU_types= List.init 8 (fun _ -> k100)}
  in
  let __context, _, vgpu = setup ~pgpus:[full] k100 in
  assert_vm_requires_gpu (fun () ->
      Import.assert_can_live_import_vgpu ~__context vgpu
  )

(* The local PGPUs in the order the import sees them. *)
let pgpus_as_the_import_sees_them ~__context vgpu =
  let host = Helpers.get_localhost ~__context in
  Db.PGPU.get_refs_where ~__context
    ~expr:
      Xapi_database.Db_filter_types.(
        And
          ( Eq
              ( Field "GPU_group"
              , Literal (Ref.string_of vgpu.API.vGPU_GPU_group)
              )
          , Eq (Field "host", Literal (Ref.string_of host))
          )
      )

(* A VGPU resident on [pgpu] whose type no longer exists, so checking
   [pgpu] fails with DBCache_NotFound naming [missing_type]. *)
let break ~__context ~missing_type pgpu =
  let vgpu = make_vgpu ~__context ~resident_on:pgpu k100 in
  Db.VGPU.set_type ~__context ~self:vgpu ~value:(Ref.of_string missing_type)

(* Runs [f] on two PGPUs, [odd] and [other]. The database does not promise
   the order it returns PGPUs in, and in practice it varies from one database
   to the next, so this sets up afresh until [odd] has been looked at both
   first and second; otherwise the test could pass without covering one of
   the orders. *)
let in_both_orders ?(vgpu_type = k100) ~odd ~other f =
  let rec go attempt ~seen_first ~seen_second =
    if seen_first && seen_second then
      ()
    else if attempt >= 64 then
      Alcotest.fail "the odd PGPU was not looked at in both orders"
    else
      let odd_index = attempt mod 2 in
      let pgpus =
        if odd_index = 0 then
          [odd; other]
        else
          [other; odd]
      in
      let __context, pgpu_refs, vgpu = setup ~pgpus vgpu_type in
      let odd_ref = List.nth pgpu_refs odd_index in
      let other_ref = List.nth pgpu_refs (1 - odd_index) in
      let odd_first =
        pgpus_as_the_import_sees_them ~__context vgpu = [odd_ref; other_ref]
      in
      f ~__context ~odd:odd_ref ~other:other_ref vgpu ;
      go (attempt + 1) ~seen_first:(seen_first || odd_first)
        ~seen_second:(seen_second || not odd_first)
  in
  go 0 ~seen_first:false ~seen_second:false

let full_k1 = {default_k1 with resident_VGPU_types= List.init 8 (fun _ -> k100)}

(* A refusal from one PGPU must not stop the search, whichever PGPU comes
   first: the other one has room. *)
let test_refusal_moves_on () =
  in_both_orders ~odd:full_k1 ~other:default_k1
    (fun ~__context ~odd:_ ~other:_ vgpu ->
      Import.assert_can_live_import_vgpu ~__context vgpu
  )

(* A failure checking one PGPU does not stop an import that another PGPU
   can take, whichever comes first. *)
let test_failure_does_not_hide_room () =
  in_both_orders ~odd:default_k1 ~other:default_k1
    (fun ~__context ~odd ~other:_ vgpu ->
      break ~__context ~missing_type:"OpaqueRef:missing" odd ;
      Import.assert_can_live_import_vgpu ~__context vgpu
  )

(* With no PGPU that fits, the failure of the first one checked is raised,
   not VM_REQUIRES_GPU. *)
let test_all_failing_raises_the_first () =
  in_both_orders ~odd:default_k1 ~other:default_k1
    (fun ~__context ~odd ~other vgpu ->
      break ~__context ~missing_type:"OpaqueRef:missing-odd" odd ;
      break ~__context ~missing_type:"OpaqueRef:missing-other" other ;
      let expected =
        match pgpus_as_the_import_sees_them ~__context vgpu with
        | first :: _ when first = odd ->
            "OpaqueRef:missing-odd"
        | _ ->
            "OpaqueRef:missing-other"
      in
      match Import.assert_can_live_import_vgpu ~__context vgpu with
      | () ->
          Alcotest.fail "expected a database failure, but accepted"
      | exception Db_exn.DBCache_NotFound (_, _, key) ->
          Alcotest.(check string) "the first PGPU's failure" expected key
  )

(* A type whose size is still 0 fits no PGPU, and the import says why
   instead of asking for a GPU on a host with an empty card. *)
let test_unread_type_is_named () =
  let __context, _, vgpu = setup ~pgpus:[k1_with_unread_type] unread_type in
  match Import.assert_can_live_import_vgpu ~__context vgpu with
  | () ->
      Alcotest.fail "expected VGPU_TYPE_DEFINITION_UNAVAILABLE, but accepted"
  | exception Api_errors.Server_error (code, params) ->
      Alcotest.(check string)
        "error code" Api_errors.vgpu_type_definition_unavailable code ;
      Alcotest.(check (list string))
        "parameters"
        [Ref.string_of vgpu.API.vGPU_type]
        params
  | exception Division_by_zero ->
      Alcotest.fail "the size-0 type was divided by"

(* As an import leaves it, no PGPU lists the type, since a host whose driver
   provides it reads its size before listing it. Each PGPU then refuses it as
   unsupported, before its size is read, and the import asks for a GPU. *)
let test_unlisted_unread_type_needs_a_gpu () =
  let __context, _, vgpu = setup ~pgpus:[default_k1] unread_type in
  assert_vm_requires_gpu (fun () ->
      Import.assert_can_live_import_vgpu ~__context vgpu
  )

(* A type whose definition has not been read is a fact about the type, not
   one PGPU, so it is what the import reports, whichever PGPU comes first,
   even when checking another PGPU fails. *)
let test_unread_type_named_over_failure () =
  in_both_orders ~vgpu_type:unread_type ~odd:k1_with_unread_type
    ~other:k1_with_unread_type (fun ~__context ~odd ~other:_ vgpu ->
      break ~__context ~missing_type:"OpaqueRef:missing" odd ;
      match Import.assert_can_live_import_vgpu ~__context vgpu with
      | () ->
          Alcotest.fail
            "expected VGPU_TYPE_DEFINITION_UNAVAILABLE, but accepted"
      | exception Api_errors.Server_error (code, _) ->
          Alcotest.(check string)
            "error code" Api_errors.vgpu_type_definition_unavailable code
  )

(* A database failure while deciding is not a refusal. Before the catch-all
   was narrowed this came back as VM_REQUIRES_GPU, on a card with room for
   the VGPU. *)
let test_database_failure_propagates () =
  let __context, pgpu, vgpu =
    match setup ~pgpus:[default_k1] k100 with
    | __context, [pgpu], vgpu ->
        (__context, pgpu, vgpu)
    | _ ->
        Alcotest.fail "expected exactly one PGPU"
  in
  (* An allocated VGPU whose type no longer exists: reading its compatible
     types fails. *)
  let broken = make_vgpu ~__context ~resident_on:pgpu k100 in
  Db.VGPU.set_type ~__context ~self:broken ~value:Ref.null ;
  match Import.assert_can_live_import_vgpu ~__context vgpu with
  | () ->
      Alcotest.fail "expected the database failure, but the import was accepted"
  | exception Api_errors.Server_error (code, _)
    when code = Api_errors.vm_requires_gpu ->
      Alcotest.fail "a database failure was reported as VM_REQUIRES_GPU"
  | exception Db_exn.DBCache_NotFound _ ->
      ()

let test =
  [
    ("Room on an empty PGPU", `Quick, test_room_on_empty_pgpu)
  ; ("A full PGPU is refused", `Quick, test_full_pgpu_refused)
  ; ("A refusal moves on to the next PGPU", `Quick, test_refusal_moves_on)
  ; ( "A failure on one PGPU does not hide room on another"
    , `Quick
    , test_failure_does_not_hide_room
    )
  ; ( "With no room, the first PGPU's failure is raised"
    , `Quick
    , test_all_failing_raises_the_first
    )
  ; ("A size-0 type is refused by name", `Quick, test_unread_type_is_named)
  ; ( "A size-0 type no PGPU lists asks for a GPU"
    , `Quick
    , test_unlisted_unread_type_needs_a_gpu
    )
  ; ( "A size-0 type is named even when another PGPU fails"
    , `Quick
    , test_unread_type_named_over_failure
    )
  ; ( "A database failure is not reported as no GPU"
    , `Quick
    , test_database_failure_propagates
    )
  ]
