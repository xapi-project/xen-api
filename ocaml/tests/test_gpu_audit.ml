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

(* Xapi_gpu_audit: the gate, the subject read before the body, and the
   outcome of a body that returns or raises. The spans go to the capture sink;
   Test_gpu_audit_span checks the tracing sink.

   The comment above a case names a fault that turns it red. *)

module A = Xapi_gpu_audit

let attr () = Alcotest.(pair string string)

(* An observer labelled for the audit purpose: [enabled] and [purpose] as the
   test says *)
let observer ~__context ?(enabled = true) purpose =
  ignore (Test_common.make_observer ~__context ~enabled ~purpose ())

let audited ~__context = observer ~__context ["audit"]

let card ~__context =
  let pci = Test_common.make_pci ~__context ~pci_id:"0000:41:00.0" () in
  Test_common.make_pgpu ~__context ~pCI:pci ()

let partition ~__context ?(vendor_slot_id = 3L) card =
  Test_common.make_gpu_partition ~__context ~pGPU:card ~profile:"2g"
    ~vendor_slot_id ~placement_start:4L ~placement_size:2L ()

let value_of key (record : A.For_test.record) =
  List.assoc_opt key record.attributes

let check_value msg key expected record =
  Alcotest.(check (option string)) msg expected (value_of key record)

let capture f =
  match A.For_test.capture f with
  | Ok value, records ->
      (value, records)
  | Error e, _ ->
      Alcotest.failf "the body raised %s" (Printexc.to_string e)

let one = function
  | [record] ->
      record
  | records ->
      Alcotest.failf "%d spans, expected one" (List.length records)

let none msg records = Alcotest.(check int) msg 0 (List.length records)

let run_body ~__context ?result subject f =
  A.with_span ~__context A.Partition_destroy subject ?result f

let empty_subject ~__context =
  A.of_create ~__context ~card:Ref.null ~profile:"1g" ~placement_start:(-1L)

(* -- the gate: the audit label ---------------------------------------- *)

(* Fault: the span is recorded without asking whether any observer wants it *)
let test_no_observer_no_span () =
  let __context = Test_common.make_test_database () in
  let ran, records =
    capture (fun () ->
        run_body ~__context (empty_subject ~__context) (fun () -> "ran")
    )
  in
  Alcotest.(check string) "the body still runs" "ran" ran ;
  none "no observer: no span" records

(* Fault: the gate ignores the purpose, or counts a disabled observer *)
let test_label_switched_off () =
  let cases =
    [
      ( "labelled for performance only"
      , fun ~__context -> observer ~__context ["performance"]
      )
    ; ( "labelled for audit, but disabled"
      , fun ~__context -> observer ~__context ~enabled:false ["audit"]
      )
    ; ( "disabled and labelled for every purpose"
      , fun ~__context -> observer ~__context ~enabled:false []
      )
    ]
  in
  List.iter
    (fun (msg, make) ->
      let __context = Test_common.make_test_database () in
      make ~__context ;
      Alcotest.(check bool) (msg ^ ": gate") false (A.audit_enabled ~__context) ;
      let (), records =
        capture (fun () -> run_body ~__context (empty_subject ~__context) ignore)
      in
      none (msg ^ ": no span") records
    )
    cases

(* Fault: an empty purpose list is read as "no purpose" rather than "all" *)
let test_label_switched_on () =
  let cases =
    [
      ("labelled for audit", ["audit"])
    ; ("labelled for every purpose", [])
    ; ("labelled for audit and performance", ["performance"; "audit"])
    ]
  in
  List.iter
    (fun (msg, purpose) ->
      let __context = Test_common.make_test_database () in
      observer ~__context purpose ;
      let (), records =
        capture (fun () -> run_body ~__context (empty_subject ~__context) ignore)
      in
      let record = one records in
      Alcotest.(check string)
        (msg ^ ": the span's name")
        "gpu_partition.destroy" (A.span_name record.event) ;
      check_value (msg ^ ": the label") "xs.purpose" (Some "audit") record
    )
    cases

(* -- the subject: read at the start ----------------------------------- *)

(* The release event: the body erases the row, as a destroy does. Fault: the
   subject is read when the span ends, and names nothing *)
let test_subject_read_before_the_body () =
  let __context = Test_common.make_test_database () in
  audited ~__context ;
  let card = card ~__context in
  let row = partition ~__context card in
  let uuid = Db.GPU_partition.get_uuid ~__context ~self:row in
  let card_uuid = Db.PGPU.get_uuid ~__context ~self:card in
  let (), records =
    capture (fun () ->
        run_body ~__context (A.of_partition ~__context row) (fun () ->
            Db.GPU_partition.destroy ~__context ~self:row
        )
    )
  in
  let record = one records in
  Alcotest.(check bool) "the row is gone" false (Db.is_valid_ref __context row) ;
  check_value "the durable identifier" "xs.gpu_partition.uuid" (Some uuid)
    record ;
  check_value "the identifier observed on the card"
    "xs.gpu_partition.vendor_slot_id" (Some "3") record ;
  check_value "the card" "xs.pgpu.uuid" (Some card_uuid) record ;
  check_value "the card's PCI address" "xs.pgpu.pci_id" (Some "0000:41:00.0")
    record ;
  check_value "the profile" "xs.gpu_partition.profile" (Some "2g") record ;
  check_value "the placement" "xs.gpu_partition.placement" (Some "4:2") record ;
  check_value "the state before" "xs.gpu_partition.state" (Some "present")
    record ;
  (* the same subject, read after the release, is what the wrapper prevents *)
  Alcotest.(check (list (attr ())))
    "read after the release, the subject names nothing" []
    (A.attributes_of_subject (A.of_partition ~__context row))

(* Fault: a subject that cannot be read raises, and the audit changes how the
   call ends *)
let test_subject_of_a_missing_row () =
  let __context = Test_common.make_test_database () in
  audited ~__context ;
  let result, records =
    capture (fun () ->
        run_body ~__context (A.of_partition ~__context Ref.null) (fun () -> 7)
    )
  in
  Alcotest.(check int) "the body's result" 7 result ;
  let record = one records in
  check_value "no uuid" "xs.gpu_partition.uuid" None record ;
  check_value "still labelled" "xs.purpose" (Some "audit") record

(* Fault: the requested value is not recorded, or the mode is read after the
   body *)
let test_subject_of_a_mode_change () =
  let __context = Test_common.make_test_database () in
  audited ~__context ;
  let card = card ~__context in
  Db.PGPU.set_partition_mode ~__context ~self:card ~value:`disabled ;
  Db.PGPU.set_partition_mode_intent ~__context ~self:card ~value:`inherited ;
  let (), records =
    capture (fun () ->
        A.with_span ~__context A.Partition_mode_change
          (A.of_mode_change ~__context ~card ~requested:`enabled) (fun () ->
            Db.PGPU.set_partition_mode ~__context ~self:card ~value:`enabled ;
            Db.PGPU.set_partition_mode_intent ~__context ~self:card
              ~value:`enabled
        )
    )
  in
  let record = one records in
  check_value "the mode before" "xs.pgpu.partition_mode" (Some "disabled")
    record ;
  check_value "the request before" "xs.pgpu.partition_mode_intent"
    (Some "inherited") record ;
  check_value "the request" "xs.pgpu.partition_mode_intent.requested"
    (Some "enabled") record ;
  check_value "the card's PCI address" "xs.pgpu.pci_id" (Some "0000:41:00.0")
    record

(* Fault: the subject is read with the audit label switched off *)
let test_subject_not_read_when_off () =
  let __context = Test_common.make_test_database () in
  let card = card ~__context in
  let subject = A.of_mode_change ~__context ~card ~requested:`enabled in
  let (), records =
    capture (fun () ->
        A.with_span ~__context A.Partition_mode_change subject ignore
    )
  in
  none "no span" records ;
  Alcotest.(check bool)
    "the subject is not read" false
    (A.For_test.is_read subject) ;
  audited ~__context ;
  let (), records =
    capture (fun () ->
        A.with_span ~__context A.Partition_mode_change subject ignore
    )
  in
  ignore (one records) ;
  Alcotest.(check bool)
    "the label on: the subject is read" true
    (A.For_test.is_read subject)

let test_subject_of_a_create () =
  let __context = Test_common.make_test_database () in
  let card = card ~__context in
  let subject =
    A.of_create ~__context ~card ~profile:"1g" ~placement_start:(-1L)
  in
  let get key = List.assoc_opt key (A.attributes_of_subject subject) in
  Alcotest.(check (option string))
    "the profile" (Some "1g")
    (get "xs.gpu_partition.profile") ;
  Alcotest.(check (option string))
    "the requested placement" (Some "-1")
    (get "xs.gpu_partition.placement_start") ;
  Alcotest.(check (option string))
    "the card"
    (Some (Db.PGPU.get_uuid ~__context ~self:card))
    (get "xs.pgpu.uuid")

(* -- the outcome ------------------------------------------------------ *)

(* Fault: only successes are recorded, or the reason is dropped, or the
   wrapper swallows or replaces the error *)
let test_refusal_is_recorded () =
  let __context = Test_common.make_test_database () in
  audited ~__context ;
  let error =
    Api_errors.(
      Server_error
        (gpu_partition_request_refused, ["OpaqueRef:x"; "in_use"; "a VM runs"])
    )
  in
  let ended, records =
    A.For_test.capture (fun () ->
        run_body ~__context (empty_subject ~__context) (fun () -> raise error)
    )
  in
  ( match ended with
  | Error e ->
      Alcotest.(check bool) "the same error is raised" true (e = error)
  | Ok () ->
      Alcotest.fail "the error was swallowed"
  ) ;
  match (one records).outcome with
  | Api_error (code, params) ->
      Alcotest.(check string)
        "the code" Api_errors.gpu_partition_request_refused code ;
      Alcotest.(check (list string))
        "the reason"
        ["OpaqueRef:x"; "in_use"; "a VM runs"]
        params
  | Succeeded _ | Failed _ ->
      Alcotest.fail "the refusal was not recorded as one"

(* Fault: an exception that is not an API error leaves no record *)
let test_failure_is_recorded () =
  let __context = Test_common.make_test_database () in
  audited ~__context ;
  let ended, records =
    A.For_test.capture (fun () ->
        run_body ~__context (empty_subject ~__context) (fun () ->
            failwith "helper gone"
        )
    )
  in
  Alcotest.(check bool)
    "the failure is raised" true
    (ended = Error (Failure "helper gone")) ;
  match (one records).outcome with
  | Failed message ->
      Alcotest.(check bool)
        "the message" true
        (Astring.String.is_infix ~affix:"helper gone" message)
  | Succeeded _ | Api_error _ ->
      Alcotest.fail "the failure was not recorded as one"

(* Fault: the result's attributes are read before the body, or on failure *)
let test_success_carries_the_result () =
  let __context = Test_common.make_test_database () in
  audited ~__context ;
  let read = ref 0 in
  let result n =
    incr read ;
    [("xs.result", string_of_int n)]
  in
  let n, records =
    capture (fun () ->
        run_body ~__context ~result (empty_subject ~__context) (fun () -> 42)
    )
  in
  Alcotest.(check int) "the body's result" 42 n ;
  ( match (one records).outcome with
  | Succeeded attributes ->
      Alcotest.(check (list (attr ())))
        "the result's attributes"
        [("xs.result", "42")]
        attributes
  | Api_error _ | Failed _ ->
      Alcotest.fail "a success recorded as a failure"
  ) ;
  let _ =
    A.For_test.capture (fun () ->
        run_body ~__context ~result (empty_subject ~__context) (fun () ->
            failwith "no"
        )
    )
  in
  Alcotest.(check int) "the result is read once, on success only" 1 !read

(* Fault: a result reader that raises turns a success into a failure *)
let test_result_reader_cannot_fail_the_call () =
  let __context = Test_common.make_test_database () in
  audited ~__context ;
  let result _ = failwith "unreadable" in
  let n, records =
    capture (fun () ->
        run_body ~__context ~result (empty_subject ~__context) (fun () -> 1)
    )
  in
  Alcotest.(check int) "the call succeeds" 1 n ;
  match (one records).outcome with
  | Succeeded [] ->
      ()
  | Succeeded _ | Api_error _ | Failed _ ->
      Alcotest.fail "the success was not recorded as one"

let test_outcome_attributes () =
  let check msg expected outcome =
    Alcotest.(check (list (attr ())))
      msg expected
      (A.attributes_of_outcome outcome)
  in
  check "success"
    [("xs.audit.outcome", "succeeded"); ("k", "v")]
    (Succeeded [("k", "v")]) ;
  check "API error"
    [
      ("xs.audit.outcome", "failed")
    ; ("xs.audit.error.code", "CODE")
    ; ("xs.audit.error.params", "a; b")
    ]
    (Api_error ("CODE", ["a"; "b"])) ;
  check "other failure"
    [("xs.audit.outcome", "failed"); ("xs.audit.error.message", "m")]
    (Failed "m")

(* Every attribute key is one that the tracing library accepts *)
let test_keys_are_valid () =
  let __context = Test_common.make_test_database () in
  let card = card ~__context in
  let row = partition ~__context card in
  let subjects =
    [
      A.of_partition ~__context row
    ; A.of_create ~__context ~card ~profile:"1g" ~placement_start:0L
    ; A.of_mode_change ~__context ~card ~requested:`disabled
    ]
  in
  let outcomes = [A.Succeeded []; A.Api_error ("C", ["p"]); A.Failed "f"] in
  List.iter
    (fun attribute ->
      Alcotest.(check bool)
        (Printf.sprintf "%s is a valid attribute" (fst attribute))
        true
        (Tracing.validate_attribute attribute)
    )
    (List.concat_map A.attributes_of_subject subjects
    @ List.concat_map A.attributes_of_outcome outcomes
    )

(* Fault: a sink that raises fails the call, or stops the body *)
let test_a_failing_sink_does_not_change_the_call () =
  let __context = Test_common.make_test_database () in
  audited ~__context ;
  List.iter
    (fun at ->
      let ran = ref false in
      let n =
        A.For_test.with_failing_sink at (fun () ->
            run_body ~__context (empty_subject ~__context) (fun () ->
                ran := true ;
                5
            )
        )
      in
      Alcotest.(check (pair bool int))
        "the body ran and returned" (true, 5) (!ran, n) ;
      let error = Api_errors.(Server_error (gpu_partition_in_use_by_vm, [])) in
      Alcotest.check_raises "the body's error, unchanged" error (fun () ->
          A.For_test.with_failing_sink at (fun () ->
              run_body ~__context (empty_subject ~__context) (fun () ->
                  raise error
              )
          )
      )
    )
    [`Start; `Finish]

(* Fault: a long value is cut inside a multi-byte character *)
let test_a_long_value_stays_utf8 () =
  let __context = Test_common.make_test_database () in
  (* 'é' is two bytes, so byte 4095 is the second byte of one *)
  let profile = String.concat "" (List.init 3000 (fun _ -> "\xc3\xa9")) in
  let subject =
    A.of_create ~__context ~card:Ref.null ~profile ~placement_start:0L
  in
  match
    List.assoc_opt "xs.gpu_partition.profile" (A.attributes_of_subject subject)
  with
  | Some value ->
      Alcotest.(check bool) "valid UTF-8" true (String.is_valid_utf_8 value) ;
      Alcotest.(check bool) "within the limit" true (String.length value = 4094) ;
      Alcotest.(check bool)
        "a valid attribute" true
        (Tracing.validate_attribute ("xs.gpu_partition.profile", value))
  | None ->
      Alcotest.fail "the profile was not recorded"

(* -- the caller ------------------------------------------------------- *)

let make_task ~__context ~session label =
  let self = Ref.make () in
  Db.Task.create ~__context ~ref:self ~uuid:(Test_common.make_uuid ())
    ~name_label:label ~name_description:"" ~created:API.Date.epoch
    ~finished:API.Date.epoch ~status:`pending ~session
    ~resident_on:!Xapi_globs.localhost_ref ~progress:0. ~_type:"<none/>"
    ~result:"" ~error_info:[] ~allowed_operations:[] ~current_operations:[]
    ~subtask_of:Ref.null ~other_config:[] ~stunnelpid:(-1L) ~forwarded:true
    ~forwarded_to:Ref.null ~externalpid:(-1L) ~backtrace:"" ;
  self

(* A forwarded call runs on the host in a pool session, under the caller's
   task. Fault: the user is read from the context's session, which is the
   pool's *)
let test_the_caller_of_a_forwarded_call () =
  let __context = Test_common.make_test_database () in
  audited ~__context ;
  let caller =
    Test_common.make_session ~__context ~auth_user_name:"alice"
      ~auth_user_sid:"S-1-5-21-1" ()
  in
  let task = make_task ~__context ~session:caller "GPU_partition.destroy" in
  let pool = Test_common.make_session ~__context ~pool:true () in
  let forwarded = Context.from_forwarded_task ~session_id:pool task in
  let (), records =
    capture (fun () ->
        A.with_span ~__context:forwarded A.Partition_destroy
          (empty_subject ~__context) ignore
    )
  in
  let record = one records in
  check_value "the caller" "xs.xapi.session.user" (Some "alice") record ;
  check_value "the caller's sid" "xs.xapi.session.user_sid" (Some "S-1-5-21-1")
    record ;
  check_value "not a pool session" "xs.xapi.session.pool" (Some "false") record ;
  check_value "the task" "xs.xapi.task.uuid"
    (Some (Db.Task.get_uuid ~__context ~self:task))
    record

(* A task with no session: the context's session, said to be the pool's *)
let test_the_caller_of_a_task_without_a_session () =
  let __context = Test_common.make_test_database () in
  audited ~__context ;
  let task = make_task ~__context ~session:Ref.null "internal" in
  let pool = Test_common.make_session ~__context ~pool:true () in
  let forwarded = Context.from_forwarded_task ~session_id:pool task in
  let (), records =
    capture (fun () ->
        A.with_span ~__context:forwarded A.Partition_destroy
          (empty_subject ~__context) ignore
    )
  in
  check_value "a pool session" "xs.xapi.session.pool" (Some "true") (one records)

let test =
  [
    ("no observer: no span", `Quick, test_no_observer_no_span)
  ; ("audit label switched off: no span", `Quick, test_label_switched_off)
  ; ("audit label switched on: one span", `Quick, test_label_switched_on)
  ; ( "the subject is read before the body erases it"
    , `Quick
    , test_subject_read_before_the_body
    )
  ; ("a missing row is a subject", `Quick, test_subject_of_a_missing_row)
  ; ("the subject of a mode change", `Quick, test_subject_of_a_mode_change)
  ; ("the subject of a create", `Quick, test_subject_of_a_create)
  ; ("a refusal is recorded with its reason", `Quick, test_refusal_is_recorded)
  ; ("a failure is recorded", `Quick, test_failure_is_recorded)
  ; ("a success carries the result", `Quick, test_success_carries_the_result)
  ; ( "a result reader cannot fail the call"
    , `Quick
    , test_result_reader_cannot_fail_the_call
    )
  ; ("outcome attributes", `Quick, test_outcome_attributes)
  ; ("attribute keys are valid", `Quick, test_keys_are_valid)
  ; ( "a failing sink does not change the call"
    , `Quick
    , test_a_failing_sink_does_not_change_the_call
    )
  ; ("a long value stays UTF-8", `Quick, test_a_long_value_stays_utf8)
  ; ( "the subject is not read with the label off"
    , `Quick
    , test_subject_not_read_when_off
    )
  ; ( "the caller of a forwarded call"
    , `Quick
    , test_the_caller_of_a_forwarded_call
    )
  ; ( "the caller of a task without a session"
    , `Quick
    , test_the_caller_of_a_task_without_a_session
    )
  ]
