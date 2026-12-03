(*
 * Copyright (C) 2006-2024 Citrix Systems Inc.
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

module Delay = Xapi_stdext_threads.Threadext.Delay

let mutex_execute_within = Xapi_stdext_threads.Threadext.mutex_execute_within

let delay_wait_check ~min ~max delay timeout expected =
  let cnt = Mtime_clock.counter () in
  let res = Delay.wait delay timeout in
  let elapsed = (Mtime_clock.count cnt |> Mtime.Span.to_float_ns) *. 1e-9 in
  Alcotest.(check bool) "expected result" expected res ;
  if elapsed < min || elapsed > max then
    let msg = Printf.sprintf "%f not in range %f-%f" elapsed min max in
    Alcotest.(check bool) msg true false

(*
Single simple signal stored
- signal
- wait on same thread should succeed quickly
*)
let simple () =
  let d = Delay.make () in
  Delay.signal d ;
  delay_wait_check ~min:0. ~max:0.05 d 1.0 false

(*
No signal
- wait on same thread should timeout more or less on delay
*)
let no_signal () =
  let d = Delay.make () in
  delay_wait_check ~min:0.2 ~max:0.25 d 0.2 true

(*
Signal twice, collapsed
- signal
- signal
- wait on same thread should succeed quickly
- wait on same thread should timeout
*)
let collapsed () =
  let d = Delay.make () in
  Delay.signal d ;
  Delay.signal d ;
  delay_wait_check ~min:0. ~max:0.05 d 0.2 false ;
  delay_wait_check ~min:0.2 ~max:0.25 d 0.2 true

(*
Signal from another thread
- signal on another thread after a while
- wait on same thread should succeed more or less on other thread sleep
*)
let other_thread () =
  let d = Delay.make () in
  let th = Thread.create (fun d -> Thread.delay 0.2 ; Delay.signal d) d in
  delay_wait_check ~min:0.2 ~max:0.25 d 1.0 false ;
  Thread.join th

let tests =
  [
    ("simple", `Quick, simple)
  ; ("no_signal", `Quick, no_signal)
  ; ("collapsed", `Quick, collapsed)
  ; ("other_thread", `Quick, other_thread)
  ]

(* the function runs while the call holds the mutex: a second take fails *)
let mutex_free_runs_and_is_released () =
  let m = Mutex.create () in
  let ran =
    mutex_execute_within ~timeout:Mtime.Span.zero m (fun () -> Mutex.try_lock m)
  in
  Alcotest.(check (pair (option bool) bool))
    "ran holding it, then released" (Some false, true)
    (ran, Mutex.try_lock m)

let mutex_held_runs_nothing () =
  let m = Mutex.create () in
  Mutex.lock m ;
  let ran = mutex_execute_within ~timeout:Mtime.Span.(20 * ms) m Fun.id in
  Alcotest.(check (option unit)) "not run" None ran

(* another thread holds the mutex for 50 ms: the call waits, then runs *)
let mutex_freed_in_time_runs () =
  let m = Mutex.create () in
  let held = Delay.make () in
  let holder () =
    Mutex.lock m ; Delay.signal held ; Thread.delay 0.05 ; Mutex.unlock m
  in
  let th = Thread.create holder () in
  Alcotest.(check bool) "the holder took it" false (Delay.wait held 1.0) ;
  let ran = mutex_execute_within ~timeout:Mtime.Span.(1 * s) m (Fun.const 1) in
  Thread.join th ;
  Alcotest.(check (option int)) "ran once freed" (Some 1) ran

let mutex_tests =
  [
    ("a free mutex", `Quick, mutex_free_runs_and_is_released)
  ; ("a mutex held too long", `Quick, mutex_held_runs_nothing)
  ; ("a mutex freed within the timeout", `Quick, mutex_freed_in_time_runs)
  ]

let test_create_ambient_storage () =
  let open Xapi_stdext_threads.Threadext in
  let _ : Thread.t =
    Thread.create
      (fun () ->
        let storage = ThreadRuntimeContext.create () in
        let storage_tid = storage.ocaml_tid in
        let ocaml_tid = Thread.self () |> Thread.id in
        Alcotest.(check int)
          "Ocaml thread id matches the thread id stored" ocaml_tid storage_tid
      )
      ()
  in
  ()

let test_thread_storage_update_and_get () =
  let open Xapi_stdext_threads.Threadext in
  let _ : Thread.t =
    Thread.create
      (fun () ->
        let context : ThreadRuntimeContext.t = ThreadRuntimeContext.create () in

        let expected_name = "thread_1" in
        ThreadRuntimeContext.update
          (fun t -> {t with thread_name= expected_name})
          context ;
        let storage = ThreadRuntimeContext.get () in
        Alcotest.(check string)
          "Check if correct value is set in storage" expected_name
          storage.thread_name
      )
      ()
  in
  ()

let test_storage_locality () =
  let open Xapi_stdext_threads.Threadext in
  let r1 = ref None in
  let r2 = ref None in

  let thread1_expected_name = "thread_1" in
  let thread2_expected_name = "thread_2" in

  let thread1 =
    Thread.create
      (fun () ->
        let context = ThreadRuntimeContext.create () in
        ThreadRuntimeContext.update
          (fun t -> {t with thread_name= thread1_expected_name})
          context ;
        Thread.delay 1. ;
        r1 := Some (ThreadRuntimeContext.get ())
      )
      ()
  in
  let thread2 =
    Thread.create
      (fun () ->
        let context = ThreadRuntimeContext.create () in
        ThreadRuntimeContext.update
          (fun t -> {t with thread_name= thread2_expected_name})
          context ;

        r2 := Some (ThreadRuntimeContext.get ())
      )
      ()
  in
  Thread.join thread1 ;
  Thread.join thread2 ;
  Alcotest.(check bool)
    "Check thread local storage is set for thread1" true (Option.is_some !r1) ;
  Alcotest.(check bool)
    "Check thread local storage is set for thread2" true (Option.is_some !r2) ;
  let thread1_name =
    let r1 = Option.get !r1 in
    r1.thread_name
  in
  let thread2_name =
    let r2 = Option.get !r2 in
    r2.thread_name
  in
  Alcotest.(check string) "Thread1 name" thread1_expected_name thread1_name ;
  Alcotest.(check string) "Thread2 name" thread2_expected_name thread2_name

let tls_tests =
  [
    ("create storage", `Quick, test_create_ambient_storage)
  ; ("storage update and get", `Quick, test_thread_storage_update_and_get)
  ; ("thread local storage", `Quick, test_storage_locality)
  ]

module Log_backoff = Xapi_stdext_threads.Threadext.Log_backoff

(* A log line on a clock of the test's own, at [minute] minutes. Returns a
   function that logs one line, and the lines written *)
let log_backoff minute =
  let now () =
    Mtime.of_uint64_ns (Int64.mul 60_000_000_000L (Int64.of_int !minute))
  in
  let written = ref [] in
  let t = Log_backoff.create_with_clock now in
  let log () =
    Log_backoff.log t
      ~write:(fun line -> written := line :: !written)
      "line %d" 1
  in
  (log, fun () -> List.rev !written)

let test_log_backoff_first_line_at_once () =
  let minute = ref 0 in
  let log, written = log_backoff minute in
  log () ;
  Alcotest.(check (list string)) "written" ["line 1"] (written ())

let test_log_backoff_line_within_the_hour_is_not_written () =
  let minute = ref 0 in
  let log, written = log_backoff minute in
  log () ;
  minute := 59 ;
  log () ;
  Alcotest.(check (list string)) "written" ["line 1"] (written ())

let test_log_backoff_line_after_the_hour_counts_the_skipped () =
  let minute = ref 0 in
  let log, written = log_backoff minute in
  log () ;
  minute := 30 ;
  log () ;
  minute := 59 ;
  log () ;
  minute := 60 ;
  log () ;
  Alcotest.(check (list string))
    "written"
    ["line 1"; "line 1 (similar lines not written since the last one: 2)"]
    (written ())

let test_log_backoff_hour_runs_from_the_last_written_line () =
  let minute = ref 0 in
  let log, written = log_backoff minute in
  log () ;
  minute := 60 ;
  log () ;
  minute := 119 ;
  log () ;
  Alcotest.(check int) "written" 2 (List.length (written ()))

let test_log_backoff_skipped_line_is_not_formatted () =
  let minute = ref 0 in
  let now () =
    Mtime.of_uint64_ns (Int64.mul 60_000_000_000L (Int64.of_int !minute))
  in
  let t = Log_backoff.create_with_clock now in
  let formats = ref 0 in
  let pp () () = incr formats ; "x" in
  let log () = Log_backoff.log t ~write:ignore "%a" pp () in
  log () ;
  log () ;
  Alcotest.(check int) "formatted" 1 !formats

let log_backoff_tests =
  [
    ( "first line is written at once"
    , `Quick
    , test_log_backoff_first_line_at_once
    )
  ; ( "a line within the hour is not written"
    , `Quick
    , test_log_backoff_line_within_the_hour_is_not_written
    )
  ; ( "the line after the hour counts the lines skipped"
    , `Quick
    , test_log_backoff_line_after_the_hour_counts_the_skipped
    )
  ; ( "the hour runs from the last line written"
    , `Quick
    , test_log_backoff_hour_runs_from_the_last_written_line
    )
  ; ( "a line that is not written is not formatted"
    , `Quick
    , test_log_backoff_skipped_line_is_not_formatted
    )
  ]

let () =
  Alcotest.run "Threadext"
    [
      ("Delay", tests)
    ; ("mutex_execute_within", mutex_tests)
    ; ("ThreadRuntimeContext", tls_tests)
    ; ("Log_backoff", log_backoff_tests)
    ]
