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

(* Planted fault: the arm for [`not_checked] or [`delegated] stores it, or
   keeps another reason *)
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

(* The arms that run the cards *)

let make_live ~__context host =
  Db.Host_metrics.set_live ~__context
    ~self:(Db.Host.get_metrics ~__context ~self:host)
    ~value:true

(* A host that has reported its GPU partitioning status and is live *)
let another_host ~__context =
  let host = Test_common.make_host ~__context () in
  (* The same versions as the local host's: a pool whose hosts differ is being
     updated, and the setter is then refused *)
  Db.Host.set_software_version ~__context ~self:host
    ~value:
      (Db.Host.get_software_version ~__context
         ~self:(Helpers.get_localhost ~__context)
      ) ;
  Db.Host.set_gpu_partitioning_status ~__context ~self:host ~value:`inactive ;
  make_live ~__context host ;
  host

(* A database with a GPU group and the local host, which has reported and is
   live *)
let fan_out_setup ?features () =
  let __context = Test_common.make_test_database ?features () in
  let host = Helpers.get_localhost ~__context in
  Db.Host.set_gpu_partitioning_status ~__context ~self:host ~value:`inactive ;
  make_live ~__context host ;
  (__context, host, Test_common.make_gpu_group ~__context ())

let card_on ~__context ~host ~group ?own () =
  let pgpu = Test_common.make_pgpu ~__context ~host ~gPU_group:group () in
  Option.iter
    (fun value -> Db.PGPU.set_partition_mode_intent ~__context ~self:pgpu ~value)
    own ;
  pgpu

(* Runs the setter with each call to a host answered by [answer] for its card,
   after [during] ran for it, and records the calls in the order they came in *)
let set_group_intent ?(answer = fun _ -> Ok ()) ?(during = fun _ _ -> ())
    ~__context ~self value =
  let calls = ref [] in
  let m = Mutex.create () in
  let rpc call =
    match (call.Rpc.name, call.Rpc.params) with
    | "host.reapply_partition_mode_intent", [_session_id; host; card] -> (
        let host = API.ref_host_of_rpc host in
        let card = API.ref_PGPU_of_rpc card in
        Xapi_stdext_threads.Threadext.Mutex.execute m (fun () ->
            calls := (host, card) :: !calls
        ) ;
        during host card ;
        match answer card with
        | Ok () ->
            Rpc.{success= true; contents= Rpc.String ""; is_notification= false}
        | Error (code, params) ->
            Rpc.
              {
                success= false
              ; contents=
                  Rpc.Enum (List.map (fun p -> Rpc.String p) (code :: params))
              ; is_notification= false
              }
      )
    | _ ->
        Xapi_stdext_threads.Threadext.Mutex.execute m (fun () ->
            Mock_rpc.rpc __context call
        )
  in
  Context.set_test_rpc __context rpc ;
  let outcome =
    match Xapi_gpu_group.set_partition_mode_intent ~__context ~self ~value with
    | () ->
        Ok ()
    | exception Api_errors.Server_error (code, params) ->
        Error (code, params)
  in
  (outcome, List.rev !calls)

let strings refs = List.map Ref.string_of refs

let check_calls name expected calls =
  Alcotest.(check (slist string String.compare))
    name (strings expected)
    (strings (List.map snd calls))

let check_stored name ~__context ~self expected =
  Alcotest.(check string) name expected (stored_intent ~__context ~self)

(* Planted fault: the setter stores and does not run the cards *)
let the_group_setter_with_enabled_converges_each_following_card_on_its_host () =
  let __context, host, self = fan_out_setup () in
  let first = card_on ~__context ~host ~group:self () in
  let second = card_on ~__context ~host ~group:self () in
  let outcome, calls = set_group_intent ~__context ~self `enabled in
  Alcotest.(check (result unit (pair string (list string))))
    "no error" (Ok ()) outcome ;
  check_calls "the cards run" [first; second] calls ;
  Alcotest.(check (list string))
    "each on its own host"
    [Ref.string_of host; Ref.string_of host]
    (strings (List.map fst calls)) ;
  check_stored "the stored request" ~__context ~self "enabled"

(* Planted fault: the setter calls every host of the pool *)
let the_group_setter_calls_only_hosts_that_hold_a_following_card () =
  let __context, host, self = fan_out_setup () in
  let other = another_host ~__context in
  let following = card_on ~__context ~host ~group:self () in
  let (_ : API.ref_PGPU) =
    card_on ~__context ~host:other
      ~group:(Test_common.make_gpu_group ~__context ())
      ()
  in
  let _, calls = set_group_intent ~__context ~self `enabled in
  check_calls "only the card of the group" [following] calls

(* Planted fault: the setter runs every card of the group *)
let a_card_with_its_own_intent_is_not_called_by_the_group_setter () =
  let __context, host, self = fan_out_setup () in
  let following = card_on ~__context ~host ~group:self () in
  let (_ : API.ref_PGPU) =
    card_on ~__context ~host ~group:self ~own:`disabled ()
  in
  let _, calls = set_group_intent ~__context ~self `enabled in
  check_calls "only the card that follows" [following] calls

(* Planted fault: [following_cards_by_host] keeps a card that cannot be
   divided, so that the setter runs it and the scan raises for it *)
let a_card_that_cannot_be_divided_is_not_called_by_the_group_setter () =
  let __context, host, self = fan_out_setup () in
  let following = card_on ~__context ~host ~group:self () in
  let (_ : API.ref_PGPU) =
    Test_common.make_pgpu ~__context ~host ~gPU_group:self
      ~partition_mode:`not_supported ()
  in
  let _, calls = set_group_intent ~__context ~self `enabled in
  check_calls "only the card that can be divided" [following] calls

(* Planted fault: the hosts are called one after the other. Each call waits for
   the other host's call to have begun, which a sequence never lets happen *)
let the_group_setter_calls_hosts_in_parallel () =
  let __context, host, self = fan_out_setup () in
  let other = another_host ~__context in
  let (_ : API.ref_PGPU) = card_on ~__context ~host ~group:self () in
  let (_ : API.ref_PGPU) = card_on ~__context ~host:other ~group:self () in
  let begun = ref 0 in
  let m = Mutex.create () in
  let saw_both = ref 0 in
  let during _ _ =
    Xapi_stdext_threads.Threadext.Mutex.execute m (fun () -> incr begun) ;
    let rec wait tries =
      if !begun >= 2 then
        Xapi_stdext_threads.Threadext.Mutex.execute m (fun () -> incr saw_both)
      else if tries > 0 then (
        Thread.delay 0.01 ;
        wait (tries - 1)
      )
    in
    wait 200
  in
  let outcome, calls = set_group_intent ~during ~__context ~self `enabled in
  Alcotest.(check (result unit (pair string (list string))))
    "no error" (Ok ()) outcome ;
  Alcotest.(check int) "both hosts called" 2 (List.length calls) ;
  Alcotest.(check int) "each of the two calls saw the other begun" 2 !saw_both

let owed_busy card =
  Error (Api_errors.other_operation_in_progress, ["PGPU"; Ref.string_of card])

(* Planted fault: a busy answer drops the card or the group's value *)
let a_busy_answer_for_a_following_card_is_named_and_the_request_stays_stored ()
    =
  let __context, host, self = fan_out_setup () in
  let card = card_on ~__context ~host ~group:self () in
  let outcome, calls =
    set_group_intent ~answer:owed_busy ~__context ~self `enabled
  in
  check_calls "the card was sent" [card] calls ;
  Alcotest.(check (result unit (pair string (list string))))
    "the answer names the card"
    (Error (Api_errors.other_operation_in_progress, ["PGPU"; Ref.string_of card])
    )
    outcome ;
  check_stored "the request stays stored" ~__context ~self "enabled"

(* Planted fault: the host's other cards are called after a busy one *)
let a_busy_card_stops_its_hosts_other_cards_and_is_named () =
  let __context, host, self = fan_out_setup () in
  let (_ : API.ref_PGPU list) =
    List.init 3 (fun _ -> card_on ~__context ~host ~group:self ())
  in
  let outcome, calls =
    set_group_intent ~answer:owed_busy ~__context ~self `enabled
  in
  Alcotest.(check int) "only the first card was sent" 1 (List.length calls) ;
  match (outcome, calls) with
  | Error (code, [_; named]), [(_, sent)] ->
      Alcotest.(check (pair string string))
        "the busy card is named"
        (Api_errors.other_operation_in_progress, Ref.string_of sent)
        (code, named)
  | _ ->
      Alcotest.fail "no busy answer"

(* Planted fault: the update check runs after the value is stored *)
let the_group_setter_with_enabled_is_refused_during_an_update_before_storing ()
    =
  let __context, host, self = fan_out_setup () in
  let (_ : API.ref_PGPU) = card_on ~__context ~host ~group:self () in
  Db.Pool.add_to_other_config ~__context
    ~self:(Helpers.get_pool ~__context)
    ~key:Xapi_globs.rolling_upgrade_in_progress ~value:"true" ;
  let outcome, calls = set_group_intent ~__context ~self `enabled in
  Alcotest.(check (result unit (pair string (list string))))
    "refused"
    (Error (Api_errors.not_supported_during_upgrade, []))
    outcome ;
  check_calls "no card run" [] calls ;
  check_stored "nothing stored" ~__context ~self "inherited"

(* Planted fault: the licence is not asked for [`enabled] *)
let the_group_setter_with_enabled_is_refused_without_the_gpu_feature () =
  let __context, host, self = fan_out_setup ~features:[] () in
  let (_ : API.ref_PGPU) = card_on ~__context ~host ~group:self () in
  let outcome, calls = set_group_intent ~__context ~self `enabled in
  Alcotest.(check (result unit (pair string (list string))))
    "refused"
    (Error (Api_errors.feature_restricted, []))
    outcome ;
  check_calls "no card run" [] calls ;
  check_stored "nothing stored" ~__context ~self "inherited"

(* Planted fault: the hosts' reports are not asked for [`enabled] *)
let the_group_setter_with_enabled_is_refused_while_a_host_has_not_reported () =
  let __context, host, self = fan_out_setup () in
  let (_ : API.ref_PGPU) = card_on ~__context ~host ~group:self () in
  Db.Host.set_gpu_partitioning_status ~__context ~self:host ~value:`not_reported ;
  let outcome, calls = set_group_intent ~__context ~self `enabled in
  Alcotest.(check string)
    "refused" Api_errors.gpu_partitioning_status_not_reported
    (match outcome with Ok () -> "stored" | Error (code, _) -> code) ;
  check_calls "no card run" [] calls ;
  check_stored "nothing stored" ~__context ~self "inherited"

(* Planted fault: the licence and the reports are asked for every value *)
let the_group_setter_with_disabled_needs_no_licence () =
  let __context, host, self = fan_out_setup ~features:[] () in
  Db.Host.set_gpu_partitioning_status ~__context ~self:host ~value:`not_reported ;
  let card = card_on ~__context ~host ~group:self () in
  let outcome, calls = set_group_intent ~__context ~self `disabled in
  Alcotest.(check (result unit (pair string (list string))))
    "no error" (Ok ()) outcome ;
  check_calls "the card is run" [card] calls ;
  check_stored "the stored request" ~__context ~self "disabled"

let refused code card = Error (code, ["the card " ^ Ref.string_of card])

(* Planted fault: a failed card's error is replaced, or the value is not kept *)
let a_failed_card_answers_its_own_error_and_the_group_keeps_its_value () =
  let __context, host, self = fan_out_setup () in
  let card = card_on ~__context ~host ~group:self () in
  let outcome, _ =
    set_group_intent
      ~answer:(refused Api_errors.gpu_partition_request_refused)
      ~__context ~self `enabled
  in
  Alcotest.(check (result unit (pair string (list string))))
    "the card's own error"
    (Error
       ( Api_errors.gpu_partition_request_refused
       , ["the card " ^ Ref.string_of card]
       )
    )
    outcome ;
  check_stored "the request stays stored" ~__context ~self "enabled"

(* Planted fault: the other failed cards are not named *)
let several_failed_cards_are_named_in_the_first_errors_message () =
  let __context, host, self = fan_out_setup () in
  let (_ : API.ref_PGPU list) =
    List.init 2 (fun _ -> card_on ~__context ~host ~group:self ())
  in
  let outcome, calls =
    set_group_intent
      ~answer:(refused Api_errors.gpu_partition_request_refused)
      ~__context ~self `enabled
  in
  match (outcome, calls) with
  | Error (code, [message]), [(_, first); (_, second)] ->
      Alcotest.(check (pair string string))
        "the first card's error, naming the other"
        ( Api_errors.gpu_partition_request_refused
        , Printf.sprintf
            "the card %s; 1 other GPU also failed: %s (see the host log)"
            (Ref.string_of first)
            (Db.PGPU.get_uuid ~__context ~self:second)
        )
        (code, message)
  | _ ->
      Alcotest.fail "not two calls and one error"

(* Planted fault: a host that is not live is called *)
let a_host_that_is_not_live_is_skipped () =
  let __context, host, self = fan_out_setup () in
  let other = another_host ~__context in
  Db.Host_metrics.set_live ~__context
    ~self:(Db.Host.get_metrics ~__context ~self:other)
    ~value:false ;
  let live_card = card_on ~__context ~host ~group:self () in
  let (_ : API.ref_PGPU) = card_on ~__context ~host:other ~group:self () in
  let outcome, calls = set_group_intent ~__context ~self `enabled in
  Alcotest.(check (result unit (pair string (list string))))
    "no error" (Ok ()) outcome ;
  check_calls "only the live host's card" [live_card] calls ;
  check_stored "the stored request" ~__context ~self "enabled"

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
  ; ( "the group setter is refused during an update before storing"
    , `Quick
    , the_group_setter_is_refused_during_an_update_before_storing
    )
  ; ( "the group setter with enabled converges each following card on its host"
    , `Quick
    , the_group_setter_with_enabled_converges_each_following_card_on_its_host
    )
  ; ( "the group setter calls only hosts that hold a following card"
    , `Quick
    , the_group_setter_calls_only_hosts_that_hold_a_following_card
    )
  ; ( "a card with its own intent is not called by the group setter"
    , `Quick
    , a_card_with_its_own_intent_is_not_called_by_the_group_setter
    )
  ; ( "a card that cannot be divided is not called by the group setter"
    , `Quick
    , a_card_that_cannot_be_divided_is_not_called_by_the_group_setter
    )
  ; ( "the group setter calls hosts in parallel"
    , `Quick
    , the_group_setter_calls_hosts_in_parallel
    )
  ; ( "a busy answer for a following card is named and the request stays stored"
    , `Quick
    , a_busy_answer_for_a_following_card_is_named_and_the_request_stays_stored
    )
  ; ( "a busy card stops its host's other cards and is named"
    , `Quick
    , a_busy_card_stops_its_hosts_other_cards_and_is_named
    )
  ; ( "the group setter with enabled is refused during an update before storing"
    , `Quick
    , the_group_setter_with_enabled_is_refused_during_an_update_before_storing
    )
  ; ( "the group setter with enabled is refused without the GPU feature"
    , `Quick
    , the_group_setter_with_enabled_is_refused_without_the_gpu_feature
    )
  ; ( "the group setter with enabled is refused while a host has not reported"
    , `Quick
    , the_group_setter_with_enabled_is_refused_while_a_host_has_not_reported
    )
  ; ( "the group setter with disabled needs no licence"
    , `Quick
    , the_group_setter_with_disabled_needs_no_licence
    )
  ; ( "a failed card answers its own error and the group keeps its value"
    , `Quick
    , a_failed_card_answers_its_own_error_and_the_group_keeps_its_value
    )
  ; ( "several failed cards are named in the first error's message"
    , `Quick
    , several_failed_cards_are_named_in_the_first_errors_message
    )
  ; ( "a host that is not live is skipped"
    , `Quick
    , a_host_that_is_not_live_is_skipped
    )
  ]
