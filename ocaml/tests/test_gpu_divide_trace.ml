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

(* The spans of a GPU's divide, recorded by an enabled tracer provider with
   no card and no switch: their names and nesting, and that a failure,
   raised or returned, is recorded. This is its own executable because it
   enables tracing and exports to files, which are global to the process *)

module C = Xapi_gpu_converge
module Probe = Gpu_partition_probe
module T = Gpu_divide_trace
module Span = Tracing.Span

let provider = Uuidx.(to_string (make ()))

let trace_dir =
  Filename.concat
    (Filename.get_temp_dir_name ())
    (Printf.sprintf "test-gpu-divide-trace-%d" (Unix.getpid ()))

let enable () =
  Tracing.TracerProvider.create ~enabled:true ~attributes:[]
    ~endpoints:["bugtool"] ~name_label:"test-gpu-divide-trace" ~uuid:provider ;
  ignore (Tracing.Spans.since ())

let disable () = Tracing.TracerProvider.destroy ~uuid:provider

let with_tracing f =
  enable () ;
  Fun.protect ~finally:disable f

let span_id span =
  Span.get_context span
  |> Tracing.SpanContext.span_id_of_span_context
  |> Tracing.Span_id.to_string

(* The span of the context of the last divide *)
let context_span = ref None

(* A GPU in a fresh database, and the divide run on it *)
let divide converge =
  let __context = Test_common.make_test_database () in
  let uuid = Test_common.make_uuid () in
  let pgpu = Test_common.make_pgpu ~__context ~uuid () in
  let host = Ref.make () in
  (* The spans of setting up the database are not the divide's *)
  ignore (Tracing.Spans.since ()) ;
  context_span := Option.map span_id (Context.tracing_of __context) ;
  (uuid, T.with_divide ~__context ~host ~pgpu converge)

(* The finished spans of the divide: the database's own are left out *)
let finished () =
  let spans, _ = Tracing.Spans.since () in
  List.filter
    (fun s -> Astring.String.is_prefix ~affix:T.span_name (Span.get_name s))
    spans

let named name spans =
  List.filter (fun s -> String.equal (Span.get_name s) name) spans

let one name spans =
  match named name spans with
  | [span] ->
      span
  | found ->
      Alcotest.failf "expected one span %s, found %d" name (List.length found)

let attribute span key = List.assoc_opt key (Span.get_attributes span)

let check_attribute span key expected =
  Alcotest.(check (option string))
    (Span.get_name span ^ ": " ^ key)
    expected (attribute span key)

let parent_id span = Option.map span_id (Span.get_parent span)

let duration span =
  match Span.get_end_time span with
  | Some finish ->
      finish -. Span.get_begin_time span
  | None ->
      Alcotest.failf "span %s did not finish" (Span.get_name span)

let mode_set () = Probe.Mode_set None

let created (_ : (int * int) list) = Probe.Create_done

(* A converge that turns the mode on, creates two instances, then answers *)
let both ?(mode_on = mode_set) ?(create = created) answer (steps : T.steps) =
  ignore (steps.mode_on mode_on ()) ;
  ignore (steps.create_instances create [(47, 0); (47, 4)]) ;
  answer

(* The test's context keeps its own span open; none of the divide's is *)
let check_no_open_spans () =
  let active, _ = Tracing.Spans.dump () in
  let open_divide_spans =
    Tracing.TraceMap.fold
      (fun _ spans acc ->
        Tracing.SpanMap.fold
          (fun _ span acc ->
            if Astring.String.is_prefix ~affix:T.span_name (Span.get_name span)
            then
              acc + 1
            else
              acc
          )
          spans acc
      )
      active 0
  in
  Alcotest.(check int) "no divide span is left unfinished" 0 open_divide_spans

let test_structure () =
  with_tracing @@ fun () ->
  let uuid, answer = divide (both C.Done) in
  Alcotest.(check bool) "the answer passes through" true (answer = C.Done) ;
  let spans = finished () in
  let parent = one T.span_name spans in
  let mode = one T.mode_on_span_name spans in
  let create = one T.create_instances_span_name spans in
  Alcotest.(check int) "three spans" 3 (List.length spans) ;
  Alcotest.(check (option string))
    "the parent is under the context's span" !context_span (parent_id parent) ;
  Alcotest.(check (option string))
    "mode under the parent"
    (Some (span_id parent))
    (parent_id mode) ;
  Alcotest.(check (option string))
    "create under the parent"
    (Some (span_id parent))
    (parent_id create) ;
  Alcotest.(check bool)
    "the children fit in the parent" true
    (duration mode +. duration create <= duration parent) ;
  check_attribute parent "xs.pgpu.uuid" (Some uuid) ;
  check_attribute parent "xs.gpu.divide.steps" (Some "2") ;
  check_attribute parent "xs.gpu.divide.outcome" (Some "done") ;
  check_attribute create "xs.gpu.divide.instances" (Some "47:0,47:4") ;
  List.iter
    (fun span ->
      check_attribute span "error" None ;
      check_attribute span "error.type" None
    )
    spans ;
  check_no_open_spans ()

(* A failure that is returned, not raised: the parent and the step that
   failed record it, and the step that worked does not *)
let test_failure_as_value () =
  with_tracing @@ fun () ->
  let _, answer =
    divide
      (both
         ~create:(fun _ -> Probe.Create_unknown "no answer")
         (C.Failed (C.Rows_not_restored "row-0"))
      )
  in
  Alcotest.(check bool)
    "the answer passes through" true
    (answer = C.Failed (C.Rows_not_restored "row-0")) ;
  let spans = finished () in
  let parent = one T.span_name spans in
  check_attribute parent "error" (Some "true") ;
  check_attribute parent "error.type" (Some "rows_not_restored") ;
  check_attribute parent "xs.gpu.divide.outcome" (Some "failed") ;
  check_attribute parent "exception.type" (Some "Api_errors.Server_error") ;
  let create = one T.create_instances_span_name spans in
  check_attribute create "error" (Some "true") ;
  check_attribute create "error.type" (Some "outcome_unknown") ;
  check_attribute create "exception.message" (Some "no answer") ;
  check_attribute (one T.mode_on_span_name spans) "error" None ;
  check_no_open_spans ()

let test_mode_refused () =
  with_tracing @@ fun () ->
  let refusal = Probe.Helper_refused "not now" in
  let _ =
    divide (fun steps ->
        ignore (steps.mode_on (fun () -> Probe.Mode_refused refusal) ()) ;
        C.Failed (C.Step_declined refusal)
    )
  in
  let spans = finished () in
  let parent = one T.span_name spans in
  check_attribute parent "error.type" (Some "step_declined") ;
  check_attribute parent "xs.gpu.divide.steps" (Some "1") ;
  check_attribute (one T.mode_on_span_name spans) "error.type" (Some "refused") ;
  Alcotest.(check int)
    "no create span" 0
    (List.length (named T.create_instances_span_name spans))

(* A raised failure finishes every span it leaves, and is raised again *)
let test_exception () =
  with_tracing @@ fun () ->
  ( match divide (both ~create:(fun _ -> failwith "boom") C.Done) with
  | _ ->
      Alcotest.fail "the exception was not raised again"
  | exception Failure message ->
      Alcotest.(check string) "the same exception" "boom" message
  ) ;
  let spans = finished () in
  List.iter
    (fun name -> check_attribute (one name spans) "error.type" (Some "Failure"))
    [T.span_name; T.create_instances_span_name] ;
  check_attribute (one T.mode_on_span_name spans) "error" None ;
  check_no_open_spans ()

(* Enabling the VFs changes the card: a converge that only does that is not
   one with nothing to do *)
let test_vf_enable_counted () =
  with_tracing @@ fun () ->
  let _ =
    divide (fun steps ->
        ignore (steps.vf_enable (fun () -> Ok ()) ()) ;
        C.Done
    )
  in
  let spans = finished () in
  Alcotest.(check int) "only the parent" 1 (List.length spans) ;
  check_attribute (one T.span_name spans) "xs.gpu.divide.steps" (Some "1")

let test_owed_without_steps () =
  with_tracing @@ fun () ->
  let _ = divide (fun _ -> C.Owed C.Occupied) in
  let spans = finished () in
  let parent = one T.span_name spans in
  Alcotest.(check int) "only the parent" 1 (List.length spans) ;
  check_attribute parent "xs.gpu.divide.steps" (Some "0") ;
  check_attribute parent "xs.gpu.divide.outcome" (Some "owed") ;
  check_attribute parent "xs.gpu.divide.owed" (Some "occupied") ;
  check_attribute parent "error" None

(* A GPU whose row cannot be read is named by its reference, and its divide
   runs as it would with tracing off *)
let test_gpu_without_row () =
  with_tracing @@ fun () ->
  let __context = Test_common.make_test_database () in
  let pgpu = Ref.make () in
  ignore (Tracing.Spans.since ()) ;
  let answer =
    T.with_divide ~__context ~host:(Ref.make ()) ~pgpu (both C.Done)
  in
  Alcotest.(check bool) "the answer passes through" true (answer = C.Done) ;
  check_attribute
    (one T.span_name (finished ()))
    "xs.pgpu.uuid"
    (Some (Ref.string_of pgpu))

let test_tracing_off () =
  ignore (Tracing.Spans.since ()) ;
  let ran = ref [] in
  let _, answer =
    divide
      (both
         ~mode_on:(fun () ->
           ran := "mode" :: !ran ;
           Probe.Mode_set None
         )
         ~create:(fun _ ->
           ran := "create" :: !ran ;
           Probe.Create_done
         )
         C.Done
      )
  in
  Alcotest.(check bool) "the answer" true (answer = C.Done) ;
  Alcotest.(check (list string))
    "the steps ran" ["mode"; "create"] (List.rev !ran) ;
  Alcotest.(check int) "no span" 0 (List.length (finished ()))

(* The spans as the file exporter writes them are what the budget command
   reads, under the names the budgets file gives *)
let test_budget_reads_export () =
  let budgets =
    match
      Perf_budgets.Budget.of_string
        (In_channel.with_open_bin "../perf-budgets/budgets.json"
           In_channel.input_all
        )
    with
    | Ok budgets ->
        budgets
    | Error message ->
        Alcotest.fail message
  in
  let budget =
    match
      List.filter_map
        (fun (b : Perf_budgets.Budget.t) ->
          match b.shape with
          | Absolute a when String.equal a.span T.span_name ->
              Some a
          | Absolute _ | Differential _ | Cadence _ ->
              None
        )
        budgets
    with
    | [a] ->
        a
    | _ ->
        Alcotest.failf "no single budget times %s" T.span_name
  in
  Alcotest.(check (list string))
    "the budget's children are the spans' children"
    [T.mode_on_span_name; T.create_instances_span_name]
    budget.children ;
  Tracing_export.Destination.File.set_trace_log_dir trace_dir ;
  Tracing_export.Destination.File.set_compress_tracing_files false ;
  let exported =
    with_tracing @@ fun () ->
    (* Each divide starts by setting aside the spans finished before it, so
       each is exported before the next *)
    List.iter
      (fun converge ->
        ignore (divide converge) ;
        Tracing_export.Destination.flush_spans ()
      )
      [
        both C.Done
      ; both
          ~create:(fun _ -> Probe.Create_unknown "no answer")
          (C.Failed (C.Incomplete {message= "x"; read= true}))
      ; (fun _ -> C.Owed C.Occupied)
      ] ;
    Sys.readdir trace_dir
    |> Array.to_list
    |> List.map (fun f ->
        In_channel.with_open_bin
          (Filename.concat trace_dir f)
          In_channel.input_all
    )
    |> String.concat "\n"
  in
  Xapi_stdext_unix.Unixext.rm_rec trace_dir ;
  let spans =
    match Perf_budgets.Span.parse exported with
    | Ok spans ->
        spans
    | Error message ->
        Alcotest.fail message
  in
  let r = Perf_budgets.absolute budget spans in
  Alcotest.(check int)
    ("a pass:\n" ^ String.concat "\n" r.lines)
    0
    (Perf_budgets.exit_code r.verdict) ;
  let contains fragment =
    List.exists (fun l -> Astring.String.is_infix ~affix:fragment l) r.lines
  in
  List.iter
    (fun fragment ->
      if not (contains fragment) then
        Alcotest.failf "no line holds %S in:\n%s" fragment
          (String.concat "\n" r.lines)
    )
    [
      T.span_name ^ ": n=2 "
    ; "failed 1"
    ; "nothing to do 1"
    ; "child " ^ T.mode_on_span_name ^ ": n=2 "
    ; "child " ^ T.create_instances_span_name ^ ": n=2 "
    ]

let () =
  Suite_init.harness_init () ;
  Alcotest.run "GPU divide spans"
    [
      ( "spans"
      , List.map
          (fun (name, f) -> Alcotest.test_case name `Quick f)
          [
            ("one parent and two children", test_structure)
          ; ("a failure returned as a value", test_failure_as_value)
          ; ("a refused mode step", test_mode_refused)
          ; ("a raised failure", test_exception)
          ; ("owed with no step", test_owed_without_steps)
          ; ("VF enabling is a step", test_vf_enable_counted)
          ; ("a GPU without a row", test_gpu_without_row)
          ; ("tracing off", test_tracing_off)
          ; ("the budget reads the exported spans", test_budget_reads_export)
          ]
      )
    ]
