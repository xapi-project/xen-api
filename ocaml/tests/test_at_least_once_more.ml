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

module A = At_least_once_more
module Delay = Xapi_stdext_threads.Threadext.Delay

let with_lock = Xapi_stdext_threads.Threadext.Mutex.execute

(* Long enough for any run; a lost request fails a case, never hangs it *)
let bound = Mtime.Span.(5 * s)

(* An operation that counts its runs, then calls [also] *)
let counted ?(also = Fun.id) () =
  let runs = Atomic.make 0 in
  let lock = Mutex.create () in
  let x = A.make_waitable ~lock "test" (fun () -> Atomic.incr runs ; also ()) in
  (x, lock, runs)

(* What a waiter for request [n] is told *)
let told ?(timeout = bound) x n =
  match A.await ~timeout:(Some timeout) x n with
  | A.Finished (Ok ()) ->
      "ended"
  | Finished (Error (e, _)) ->
      Printexc.to_string e
  | Not_finished ->
      "not finished"

(* Makes a request, then calls [f] while the run that serves it is held after
   it has read the newest request number; returns how many runs were made once
   the request that [f] returns is served *)
let during_first_run f =
  let gate = Mutex.create () in
  let started = Delay.make () in
  let held () = Delay.signal started ; with_lock gate Fun.id in
  let x, _, runs = counted ~also:held () in
  let n =
    with_lock gate (fun () ->
        let (_ : int) = A.request x in
        let (_ : bool) = Delay.wait started (Clock.Timer.span_to_s bound) in
        f x
    )
  in
  told x n |> Alcotest.(check string) "served" "ended" ;
  Atomic.get runs

let test_requests_during_a_run () =
  during_first_run (fun x ->
      let (_ : int) = A.request x in
      A.request x
  )
  |> Alcotest.(check int) "runs" 2

let test_covers_only_earlier_requests () =
  during_first_run A.request |> Alcotest.(check int) "runs" 2

let test_not_run_twice () =
  let x, lock, runs = counted () in
  let both =
    with_lock lock (fun () ->
        let (_ : int) = A.request x in
        A.request x
    )
  in
  told x both |> Alcotest.(check string) "both served" "ended" ;
  told x (A.request x) |> Alcotest.(check string) "the next served" "ended" ;
  Alcotest.(check int) "runs" 2 (Atomic.get runs)

let test_raise_answers_every_waiter () =
  let x, lock, _ = counted ~also:(fun () -> failwith "raised") () in
  let first, second =
    with_lock lock (fun () ->
        let first = A.request x in
        (first, A.request x)
    )
  in
  let raised = {|Failure("raised")|} in
  Alcotest.(check (pair string string))
    "both" (raised, raised)
    (told x first, told x second)

let test_next_request_runs_after_a_raise () =
  let x, _, runs = counted ~also:(fun () -> failwith "raised") () in
  let raised = {|Failure("raised")|} in
  told x (A.request x) |> Alcotest.(check string) "the first request" raised ;
  told x (A.request x) |> Alcotest.(check string) "the next request" raised ;
  Alcotest.(check int) "runs" 2 (Atomic.get runs)

let test_busy_waiter_still_served () =
  let x, lock, runs = counted () in
  let n =
    with_lock lock (fun () ->
        let n = A.request x in
        told ~timeout:Mtime.Span.(20 * ms) x n
        |> Alcotest.(check string) "while the lock is held" "not finished" ;
        n
    )
  in
  told x n |> Alcotest.(check string) "served after" "ended" ;
  Alcotest.(check int) "runs" 1 (Atomic.get runs)

let test_run_cannot_wait_for_itself () =
  let waitable = ref None in
  let wait_for_itself () =
    Option.iter
      (fun x -> ignore (A.await ~timeout:None x 1 : A.waited))
      !waitable
  in
  let x, _, _ = counted ~also:wait_for_itself () in
  waitable := Some x ;
  told x (A.request x)
  |> Alcotest.(check string)
       "refused" {|Invalid_argument("test: a run cannot wait for itself")|}

(* Delayed requests need the scheduler's loop *)
let scheduler =
  lazy
    (ignore
       (Thread.create Xapi_stdext_threads_scheduler.Scheduler.loop () : Thread.t)
    )

(* Whether [ready] holds within [bound] *)
let eventually ready =
  let timer = Clock.Timer.start ~duration:bound in
  Xapi_stdext_threads.Threadext.retry
    ~stop:(fun () -> Clock.Timer.has_expired timer)
    (fun () ->
      Xapi_stdext_pervasives.Pervasiveext.ok_if_true (ready ()) ~error:()
    )
  |> Result.is_ok

let sleep span = Thread.delay (Clock.Timer.span_to_s span)

let test_delayed_request_runs_after_its_delay () =
  Lazy.force scheduler ;
  let x, _, runs = counted () in
  A.again_after x Mtime.Span.(200 * ms) ;
  sleep Mtime.Span.(100 * ms) ;
  Alcotest.(check int) "runs before the delay" 0 (Atomic.get runs) ;
  Alcotest.(check bool)
    "runs after it" true
    (eventually (fun () -> Atomic.get runs = 1))

let test_delayed_request_is_not_postponed () =
  Lazy.force scheduler ;
  let x, _, runs = counted () in
  A.again_after x Mtime.Span.(200 * ms) ;
  sleep Mtime.Span.(150 * ms) ;
  A.again_after x Mtime.Span.(200 * ms) ;
  sleep Mtime.Span.(150 * ms) ;
  Alcotest.(check int) "runs at 300 ms" 1 (Atomic.get runs)

let test_delayed_request_after_its_run_queues_the_next () =
  Lazy.force scheduler ;
  let x, _, runs = counted () in
  A.again_after x Mtime.Span.(50 * ms) ;
  Alcotest.(check bool)
    "first run" true
    (eventually (fun () -> Atomic.get runs = 1)) ;
  A.again_after x Mtime.Span.(50 * ms) ;
  Alcotest.(check bool)
    "second run" true
    (eventually (fun () -> Atomic.get runs = 2))

let test =
  [
    ( "requests during a run are served by one more run"
    , `Quick
    , test_requests_during_a_run
    )
  ; ( "a run covers only requests made before it started"
    , `Quick
    , test_covers_only_earlier_requests
    )
  ; ( "a request made before the run starts is not run twice"
    , `Quick
    , test_not_run_twice
    )
  ; ("a raise answers every waiter", `Quick, test_raise_answers_every_waiter)
  ; ( "after a raise, the next request still runs"
    , `Quick
    , test_next_request_runs_after_a_raise
    )
  ; ( "a waiter told not finished still has its request run"
    , `Quick
    , test_busy_waiter_still_served
    )
  ; ("a run cannot wait for itself", `Quick, test_run_cannot_wait_for_itself)
  ; ( "a delayed request runs once, after its delay"
    , `Quick
    , test_delayed_request_runs_after_its_delay
    )
  ; ( "a delayed request is not postponed by a later one"
    , `Quick
    , test_delayed_request_is_not_postponed
    )
  ; ( "a delayed request made after its run queues the next one"
    , `Quick
    , test_delayed_request_after_its_run_queues_the_next
    )
  ]
