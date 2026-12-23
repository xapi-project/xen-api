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

let compare_calls msg expected actual =
  let call_testable =
    let string_of_call = function
      | host, `set_multipathing b ->
          Printf.sprintf "%s, set_multipathing %b" (Ref.string_of host) b
      | host, `set_iscsi_iqn str ->
          Printf.sprintf "%s, set_iscsi_iqn %s" (Ref.string_of host) str
      | _ ->
          ""
    in
    Alcotest_comparators.from_to_string string_of_call
  in
  Alcotest.(check (slist call_testable compare)) msg expected actual

let host_with_settings ~iscsi_iqn ~multipathing =
  let __context, _ = Test_event_common.event_setup_common () in
  let host = Test_common.make_host ~__context () in
  Db.Host.set_iscsi_iqn ~__context ~self:host ~value:iscsi_iqn ;
  Db.Host.set_multipathing ~__context ~self:host ~value:multipathing ;
  (__context, host)

(* The setters called when [other_config] is written, for a host whose fields
   are iscsi_iqn = "iqn" and multipathing = false *)
let test_apply_other_config other_config expected () =
  let __context, host =
    host_with_settings ~iscsi_iqn:"iqn" ~multipathing:false
  in
  let calls = ref [] in
  let record call = calls := (host, call) :: !calls in
  Xapi_host_helpers.Configuration.apply_other_config ~__context ~self:host
    ~set_iscsi_iqn:(fun iqn -> record (`set_iscsi_iqn iqn))
    ~set_multipathing:(fun value -> record (`set_multipathing value))
    other_config ;
  compare_calls "apply_other_config"
    (List.map (fun call -> (host, call)) expected)
    !calls

let apply_both ~set_iscsi_iqn =
  let __context, host =
    host_with_settings ~iscsi_iqn:"iqn" ~multipathing:false
  in
  let applied = ref false in
  Xapi_host_helpers.Configuration.apply_other_config ~__context ~self:host
    ~set_iscsi_iqn
    ~set_multipathing:(fun value -> applied := value)
    [("iscsi_iqn", "new"); ("multipathing", "true")] ;
  !applied

(* An offline host applies its settings later: this is not an error *)
let test_offline () =
  let offline _ = raise Api_errors.(Server_error (host_offline, [])) in
  Alcotest.(check bool)
    "the other setting is applied" true
    (apply_both ~set_iscsi_iqn:offline)

(* The client must know that the host refused the change *)
let test_refused () =
  let error = Api_errors.(Server_error (internal_error, ["refused"])) in
  Alcotest.check_raises "the error is raised" error (fun () ->
      let (_ : bool) = apply_both ~set_iscsi_iqn:(fun _ -> raise error) in
      ()
  )

(* The key removed by xe before a refused change gets its previous value back *)
let test_restore () =
  let __context, host =
    host_with_settings ~iscsi_iqn:"iqn" ~multipathing:true
  in
  let restore ~previous ~key =
    Db.Host.set_other_config ~__context ~self:host ~value:previous ;
    Xapi_host_helpers.Configuration.restore_other_config ~__context ~self:host
      ~key ;
    Db.Host.get_other_config ~__context ~self:host
  in
  let check name expected actual =
    Alcotest.(check (list (pair string string))) name expected actual
  in
  check "missing iscsi_iqn"
    [("iscsi_iqn", "iqn")]
    (restore ~previous:[] ~key:"iscsi_iqn") ;
  check "missing multipathing"
    [("multipathing", "true")]
    (restore ~previous:[] ~key:"multipathing") ;
  check "key present"
    [("iscsi_iqn", "other")]
    (restore ~previous:[("iscsi_iqn", "other")] ~key:"iscsi_iqn") ;
  check "unrelated key" [] (restore ~previous:[] ~key:"folder")

let test =
  List.map
    (fun (name, other_config, expected) ->
      (name, `Quick, test_apply_other_config other_config expected)
    )
    [
      ("no change", [("iscsi_iqn", "iqn"); ("multipathing", "false")], [])
    ; ("keys missing", [("other", "value")], [])
    ; ("iscsi_iqn", [("iscsi_iqn", "new")], [`set_iscsi_iqn "new"])
    ; ("empty iscsi_iqn", [("iscsi_iqn", "")], [])
    ; ("multipathing", [("multipathing", "true")], [`set_multipathing true])
    ; ("invalid multipathing", [("multipathing", "yes")], [])
    ; ( "both"
      , [("iscsi_iqn", "new"); ("multipathing", "true")]
      , [`set_iscsi_iqn "new"; `set_multipathing true]
      )
    ]
  @ [
      ("host offline", `Quick, test_offline)
    ; ("change refused", `Quick, test_refused)
    ; ("restore", `Quick, test_restore)
    ]
