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

(* Xapi_gpu_audit through the tracing library: an enabled tracer provider, and
   the finished spans it keeps. Its own executable, as the provider is global *)

module A = Xapi_gpu_audit
open Tracing

let provider_uuid = Uuidx.(to_string (make ()))

let with_provider f =
  TracerProvider.create ~enabled:true ~attributes:[] ~endpoints:[]
    ~name_label:"audit-test" ~uuid:provider_uuid ;
  Fun.protect ~finally:(fun () -> TracerProvider.destroy ~uuid:provider_uuid) f

let finished name =
  let _, (spans, _) = Spans.dump () in
  List.filter (fun span -> String.equal (Span.get_name span) name) spans

let card ~__context =
  let pci = Test_common.make_pci ~__context ~pci_id:"0000:41:00.0" () in
  Test_common.make_pgpu ~__context ~pCI:pci ()

let attribute span key = List.assoc_opt key (Span.get_attributes span)

(* Fault: the tracing sink drops the outcome, or the error status, or starts
   no span; or the subject is read after the body *)
let test_refused_destroy_is_a_span () =
  with_provider @@ fun () ->
  let __context = Test_common.make_test_database () in
  ignore
    (Test_common.make_observer ~__context ~enabled:true ~purpose:["audit"] ()) ;
  let card = card ~__context in
  let row =
    Test_common.make_gpu_partition ~__context ~pGPU:card ~vendor_slot_id:5L ()
  in
  let uuid = Db.GPU_partition.get_uuid ~__context ~self:row in
  let error = Api_errors.(Server_error (gpu_partition_in_use_by_vm, ["vm"])) in
  ( try
      A.with_span ~__context A.Partition_destroy (A.of_partition ~__context row)
        (fun () ->
          Db.GPU_partition.destroy ~__context ~self:row ;
          raise error
      )
    with e when e = error -> ()
  ) ;
  let names_row span = attribute span "xs.gpu_partition.uuid" = Some uuid in
  match List.filter names_row (finished "gpu_partition.destroy") with
  | [span] ->
      let get = attribute span in
      Alcotest.(check (option string)) "label" (Some "audit") (get "xs.purpose") ;
      Alcotest.(check (option string))
        "vendor slot" (Some "5")
        (get "xs.gpu_partition.vendor_slot_id") ;
      Alcotest.(check (option string)) "error status" (Some "true") (get "error") ;
      Alcotest.(check (option string))
        "error.type is the API error's code"
        (Some Api_errors.gpu_partition_in_use_by_vm) (get "error.type") ;
      Alcotest.(check (option string))
        "the error's parameters" (Some "vm")
        (get "xs.xapi.error.params") ;
      Alcotest.(check int)
        "no span events" 0
        (List.length (Span.get_events span))
  | spans ->
      Alcotest.failf "%d finished spans name the row, expected one"
        (List.length spans)

(* Fault: a success is marked as an error, or loses the result's attributes *)
let test_successful_change_is_a_span () =
  with_provider @@ fun () ->
  let __context = Test_common.make_test_database () in
  ignore
    (Test_common.make_observer ~__context ~enabled:true ~purpose:["audit"] ()) ;
  let card = card ~__context in
  let card_uuid = Db.PGPU.get_uuid ~__context ~self:card in
  A.with_span ~__context A.Partition_mode_change
    (A.of_mode_change ~__context ~card ~requested:`enabled)
    ~result:(fun () -> [("xs.pgpu.partition_mode.after", "enabled")])
    ignore ;
  let names_card span = attribute span "xs.pgpu.uuid" = Some card_uuid in
  match List.filter names_card (finished "pgpu.partition_mode_change") with
  | [span] ->
      let get = attribute span in
      Alcotest.(check (option string))
        "the result, added at the end" (Some "enabled")
        (get "xs.pgpu.partition_mode.after") ;
      Alcotest.(check (list (option string)))
        "no error attributes" [None; None; None]
        [get "error"; get "error.type"; get "xs.xapi.error.params"]
  | spans ->
      Alcotest.failf "%d finished spans name the card, expected one"
        (List.length spans)

(* Fault: a span is started when no observer is labelled for audit *)
let test_no_label_no_span () =
  with_provider @@ fun () ->
  let __context = Test_common.make_test_database () in
  ignore
    (Test_common.make_observer ~__context ~enabled:true ~purpose:["performance"]
       ()
    ) ;
  let card = card ~__context in
  let before = List.length (finished "pgpu.partition_mode_change") in
  A.with_span ~__context A.Partition_mode_change
    (A.of_mode_change ~__context ~card ~requested:`enabled)
    ignore ;
  Alcotest.(check int)
    "no new span" before
    (List.length (finished "pgpu.partition_mode_change"))

let () =
  Suite_init.harness_init () ;
  Alcotest.run "Xapi_gpu_audit spans"
    [
      ( "tracing"
      , [
          ("a refused destroy is a span", `Quick, test_refused_destroy_is_a_span)
        ; ( "a successful change is a span"
          , `Quick
          , test_successful_change_is_a_span
          )
        ; ("no audit label: no span", `Quick, test_no_label_no_span)
        ]
      )
    ]
