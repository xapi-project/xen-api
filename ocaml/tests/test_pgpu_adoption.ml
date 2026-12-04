(*
 * Copyright (C) 2026 Cloud Software Group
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

module Adoption = Gpu.Gpu_partition_adoption

let intent_to_string = Record_util.partition_mode_intent_to_string

(* nvidia-smi mig -cgi 35,47,47 -C on an RTX PRO 6000 Blackwell *)
let g3 ?(vfs = Some 48) () =
  let gi profile name start size ci =
    Adoption.
      {
        profile
      ; name
      ; placement= {start; size}
      ; compute_instances= [{start= 0; size= ci}]
      }
  in
  Adoption.Divided
    {
      disable_pending= false
    ; vfs
    ; gpu_instances=
        [
          gi 35 "MIG 2g.48gb+gfx" 0 6 2
        ; gi 47 "MIG 1g.24gb+gfx" 6 3 1
        ; gi 47 "MIG 1g.24gb+gfx" 9 3 1
        ]
    ; profiles=
        Some [{id= 35; slice_count= Some 2}; {id= 47; slice_count= Some 1}]
    }

let mig_off = Adoption.Undivided {mode= Disabled}

(* A GPU in a group, with the messages sent for it *)
let setup ?(group = `inherited) ?(own = `inherited) ?(partition = false) () =
  let __context = Test_common.make_test_database () in
  let host =
    match Db.Host.get_all ~__context with
    | host :: _ ->
        host
    | [] ->
        Alcotest.fail "the test database has no host"
  in
  let gPU_group =
    Test_common.make_gpu_group ~__context ~partition_mode_intent:group ()
  in
  let self =
    Test_common.make_pgpu ~__context ~host ~gPU_group ~partition_mode_intent:own
      ()
  in
  if partition then
    ignore (Test_common.make_gpu_partition ~__context ~pGPU:self () : _ Ref.t) ;
  let sent = ref [] in
  let send ~msg:(name, priority) ~cls ~obj_uuid ~body =
    sent := (name, priority, cls, obj_uuid, body) :: !sent
  in
  (__context, host, self, sent, send)

let own ~__context self =
  intent_to_string (Db.PGPU.get_partition_mode_intent ~__context ~self)

let check_own ~__context self expected =
  Alcotest.(check string)
    "own partition_mode_intent" expected (own ~__context self)

let check_sent sent expected =
  Alcotest.(check int) "messages" expected (List.length !sent)

let adopts_once () =
  let __context, host, self, sent, send = setup ~group:`adopted () in
  let start = Xapi_pgpu_adoption.start ~__context ~self ~may_adopt:true in
  Alcotest.(check bool) "adopts" true (Xapi_pgpu_adoption.adopts start) ;
  Xapi_pgpu_adoption.finish ~send ~__context start (g3 ()) ;
  check_own ~__context self "enabled" ;
  ( match !sent with
  | [(name, priority, cls, obj_uuid, body)] ->
      Alcotest.(check string) "name" "GPU_PARTITIONS_ADOPTED" name ;
      Alcotest.(check int64) "priority" 5L priority ;
      Alcotest.(check bool) "on the GPU's host" true (cls = `Host) ;
      Alcotest.(check string)
        "host"
        (Db.Host.get_uuid ~__context ~self:host)
        obj_uuid ;
      Alcotest.(check bool)
        "names the GPU" true
        (Astring.String.is_infix ~affix:(Db.PGPU.get_uuid ~__context ~self) body) ;
      Alcotest.(check bool)
        "names the layout" true
        (Astring.String.is_infix ~affix:"MIG 2g.48gb+gfx at 0:6" body)
  | _ ->
      Alcotest.fail "expected one message"
  ) ;
  (* the GPU's own value now overrides its group *)
  let again = Xapi_pgpu_adoption.start ~__context ~self ~may_adopt:true in
  Alcotest.(check bool)
    "a second read adopts" false
    (Xapi_pgpu_adoption.adopts again) ;
  Xapi_pgpu_adoption.finish ~send ~__context again mig_off ;
  check_own ~__context self "enabled" ;
  check_sent sent 1

let mig_off_adopts_disabled () =
  let __context, _, self, sent, send = setup ~group:`adopted () in
  let start = Xapi_pgpu_adoption.start ~__context ~self ~may_adopt:true in
  Xapi_pgpu_adoption.finish ~send ~__context start mig_off ;
  check_own ~__context self "disabled" ;
  check_sent sent 1

let unrepresentable_warns () =
  let __context, _, self, sent, send = setup ~group:`adopted () in
  let start = Xapi_pgpu_adoption.start ~__context ~self ~may_adopt:true in
  Xapi_pgpu_adoption.finish ~send ~__context start (g3 ~vfs:(Some 0) ()) ;
  check_own ~__context self "enabled" ;
  match !sent with
  | [(_, priority, _, _, body)] ->
      Alcotest.(check int64) "a warning" 3L priority ;
      Alcotest.(check bool)
        "says why" true
        (Astring.String.is_infix ~affix:"cannot be kept as they are" body)
  | _ ->
      Alcotest.fail "expected one message"

(* Resolved at the start: recording the GPU's partitions during the read
   makes it resolve to enabled, and must not stop its adoption *)
let partitions_recorded_during_the_read () =
  let __context, _, self, sent, send = setup ~group:`adopted () in
  let start = Xapi_pgpu_adoption.start ~__context ~self ~may_adopt:true in
  ignore (Test_common.make_gpu_partition ~__context ~pGPU:self () : _ Ref.t) ;
  Xapi_pgpu_adoption.finish ~send ~__context start (g3 ()) ;
  check_own ~__context self "enabled" ;
  check_sent sent 1

let own_value_set_during_the_read () =
  let __context, _, self, sent, send = setup ~group:`adopted () in
  let start = Xapi_pgpu_adoption.start ~__context ~self ~may_adopt:true in
  Db.PGPU.set_partition_mode_intent ~__context ~self ~value:`disabled ;
  Xapi_pgpu_adoption.finish ~send ~__context start (g3 ()) ;
  check_own ~__context self "disabled" ;
  check_sent sent 0

let does_not_adopt name ?group ?own ?partition expected_own =
  Alcotest.test_case name `Quick @@ fun () ->
  let __context, _, self, sent, send = setup ?group ?own ?partition () in
  let start = Xapi_pgpu_adoption.start ~__context ~self ~may_adopt:true in
  Alcotest.(check bool) "adopts" false (Xapi_pgpu_adoption.adopts start) ;
  Xapi_pgpu_adoption.finish ~send ~__context start (g3 ()) ;
  check_own ~__context self expected_own ;
  check_sent sent 0

(* The GPU group setter stores the values this version accepts, and refuses
   the others with the group unchanged *)
let setter value expected () =
  let __context = Test_common.make_test_database () in
  let self = Test_common.make_gpu_group ~__context () in
  let outcome =
    match Xapi_gpu_group.set_partition_mode_intent ~__context ~self ~value with
    | () ->
        "stored"
    | exception Api_errors.Server_error (code, _) ->
        code
  in
  Alcotest.(check (pair string string))
    "outcome; the group's value" expected
    ( outcome
    , intent_to_string (Db.GPU_group.get_partition_mode_intent ~__context ~self)
    )

let refused = Api_errors.value_not_supported

let members_that_follow_the_group () =
  let __context = Test_common.make_test_database () in
  let group = Test_common.make_gpu_group ~__context () in
  let member partition_mode_intent =
    Test_common.make_pgpu ~__context ~gPU_group:group ~partition_mode_intent ()
  in
  let follows = member `inherited in
  let (_ : API.ref_PGPU) = member `enabled in
  let (_ : API.ref_PGPU) = member `disabled in
  let (_ : API.ref_PGPU) =
    Test_common.make_pgpu ~__context
      ~gPU_group:(Test_common.make_gpu_group ~__context ())
      ()
  in
  Alcotest.(check (list string))
    "the members that follow the group"
    [Ref.string_of follows]
    (List.map Ref.string_of
       (Xapi_pgpu_adoption.members_following ~__context ~group)
    )

(* Requests merge until an evaluation takes them, and a take leaves none *)
let requests_merge_until_taken () =
  let a = Ref.make () and b = Ref.make () in
  let show = function
    | None ->
        "none"
    | Some Xapi_host.All_gpus ->
        "all"
    | Some (Gpus l) ->
        string_of_int (List.length l)
  in
  ignore (Xapi_host.take_adoption ()) ;
  Xapi_host.request_adoption (Gpus [a]) ;
  Xapi_host.request_adoption (Gpus [b; a]) ;
  let two = show (Xapi_host.take_adoption ()) in
  let none = show (Xapi_host.take_adoption ()) in
  Xapi_host.request_adoption (Gpus [a]) ;
  Xapi_host.request_adoption All_gpus ;
  Xapi_host.request_adoption (Gpus [b]) ;
  let all = show (Xapi_host.take_adoption ()) in
  Alcotest.(check (list string))
    "two GPUs, then none, then all" ["2"; "none"; "all"] [two; none; all]

let test =
  [
    ( "setter stores inherited"
    , `Quick
    , setter `inherited ("stored", "inherited")
    )
  ; ("setter stores adopted", `Quick, setter `adopted ("stored", "adopted"))
  ; ("setter refuses enabled", `Quick, setter `enabled (refused, "inherited"))
  ; ("setter refuses disabled", `Quick, setter `disabled (refused, "inherited"))
  ; ( "setter refuses not_checked"
    , `Quick
    , setter `not_checked (refused, "inherited")
    )
  ; ("setter refuses external", `Quick, setter `_external (refused, "inherited"))
  ; ("members that follow the group", `Quick, members_that_follow_the_group)
  ; ("requests merge until taken", `Quick, requests_merge_until_taken)
  ; ("adopts once", `Quick, adopts_once)
  ; ("MIG off adopts as disabled", `Quick, mig_off_adopts_disabled)
  ; ("a layout that cannot be kept warns", `Quick, unrepresentable_warns)
  ; ( "partitions recorded during the read"
    , `Quick
    , partitions_recorded_during_the_read
    )
  ; ("own value set during the read", `Quick, own_value_set_during_the_read)
  ; does_not_adopt "not after an upgrade" "inherited"
  ; does_not_adopt "not a GPU whose group is enabled" ~group:`enabled
      "inherited"
  ; does_not_adopt "not a GPU with its own value" ~group:`adopted ~own:`disabled
      "disabled"
  ; does_not_adopt "not a GPU that holds a partition" ~group:`adopted
      ~partition:true "inherited"
  ]
