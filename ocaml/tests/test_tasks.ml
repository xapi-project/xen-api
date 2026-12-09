(* Copyright (C) 2026 Vates.

   This program is free software; you can redistribute it and/or modify
   it under the terms of the GNU Lesser General Public License as published
   by the Free Software Foundation; version 2.1 only. with the special
   exception on linking described in file LICENSE.

   This program is distributed in the hope that it will be useful,
   but WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
   GNU Lesser General Public License for more details.
*)
module T = Test_common

(* Run [f] in a thread and wait at most [timeout] seconds. Fail if [f] does
   not return in time. We need this because we test waits that can block,
   and a blocked wait blocks all the tests. An exception in [f] is raised
   again here, so a failed check is reported. *)
let run_with_timeout ~timeout f =
  let result = ref None in
  let _ : Thread.t =
    Thread.create
      (fun () ->
        result :=
          Some
            (try Ok (f ()) with e -> Error (e, Printexc.get_raw_backtrace ()))
      )
      ()
  in
  let step = 0.1 in
  let rec loop remaining =
    match !result with
    | Some (Ok ()) ->
        ()
    | Some (Error (e, bt)) ->
        Printexc.raise_with_backtrace e bt
    | None when remaining <= 0. ->
        Alcotest.fail "timed out: the wait is blocked"
    | None ->
        Thread.delay step ;
        loop (remaining -. step)
  in
  loop timeout

let test_destroyed_before_seen () =
  (* As we are using a wait with timeout we need a scheduler *)
  Test_event_common.start_periodic_scheduler () ;
  let __context = T.make_test_database () in
  let rpc, session_id = Test_client.make_client_params ~__context in
  let task =
    Client.Client.Task.create ~rpc ~session_id ~label:"destroyed_before_wait"
      ~description:"testing destroyed before wait"
  in
  (* Task.destroy only destroys a task that is done *)
  Client.Client.Task.set_status ~rpc ~session_id ~self:task ~value:`success ;
  Client.Client.Task.destroy ~rpc ~session_id ~self:task ;
  Alcotest.(check bool)
    "task is destroyed" false
    (Db.is_valid_ref __context task) ;

  (* with_tasks_destroy has its own timeout, so without the fix it does not
     block. It returns false after 10s, then raises HANDLE_INVALID when it
     tries to cancel the destroyed task. We still use run_with_timeout in
     case Event.from blocks, for example if the scheduler is not started. *)
  run_with_timeout ~timeout:20. (fun () ->
      let finished =
        Tasks.with_tasks_destroy ~rpc ~session_id ~timeout:10. ~tasks:[task]
      in
      Alcotest.(check bool)
        "wait returns quickly for a destroyed task" true finished
  )

let test_callback_task_destroyed_before_seen () =
  Test_event_common.start_periodic_scheduler () ;
  let __context = T.make_test_database () in
  let rpc, session_id = Test_client.make_client_params ~__context in

  (* Task A is done before the wait but not destroyed *)
  let task_a =
    Client.Client.Task.create ~rpc ~session_id ~label:"task_a"
      ~description:"first task created"
  in
  Client.Client.Task.set_status ~rpc ~session_id ~self:task_a ~value:`success ;

  let calls = ref 0 in

  (* When A is done, create B, destroy it and wait for it *)
  let on_complete _count task =
    incr calls ;
    if task = task_a then (
      let task_b =
        Client.Client.Task.create ~rpc ~session_id ~label:"task_b"
          ~description:"task from callback"
      in
      Client.Client.Task.set_status ~rpc ~session_id ~self:task_b
        ~value:`success ;
      Client.Client.Task.destroy ~rpc ~session_id ~self:task_b ;
      [task_b]
    ) else
      []
  in
  run_with_timeout ~timeout:20. (fun () ->
      Tasks.wait_for_all_with_callback ~rpc ~session_id ~tasks:[task_a]
        ~callback:on_complete ;
      Alcotest.(check int) "callback is called for A and B" 2 !calls
  )

let test_callback_task_destroyed_after_seen () =
  Test_event_common.start_periodic_scheduler () ;
  let __context = T.make_test_database () in
  let rpc, session_id = Test_client.make_client_params ~__context in

  (* Task A is done before the wait but not destroyed *)
  let task_a =
    Client.Client.Task.create ~rpc ~session_id ~label:"task_a"
      ~description:"task A created"
  in
  Client.Client.Task.set_status ~rpc ~session_id ~self:task_a ~value:`success ;

  (* Task B is pending when the wait starts, so Event.from sees it. *)
  let task_b =
    Client.Client.Task.create ~rpc ~session_id ~label:"task_b"
      ~description:"task B created"
  in

  let calls = ref 0 in

  (* When A is done, set B to success and destroy it. The next Event.from only
     sends a del for B.  *)
  let on_complete _count task =
    incr calls ;
    if task = task_a then (
      Client.Client.Task.set_status ~rpc ~session_id ~self:task_b
        ~value:`success ;
      Client.Client.Task.destroy ~rpc ~session_id ~self:task_b ;
      []
    ) else
      []
  in
  run_with_timeout ~timeout:20. (fun () ->
      Tasks.wait_for_all_with_callback ~rpc ~session_id ~tasks:[task_a; task_b]
        ~callback:on_complete ;
      Alcotest.(check int) "callback is called for A and B" 2 !calls
  )

let test =
  [
    ("test_destroyed_before_seen", `Quick, test_destroyed_before_seen)
  ; ( "test_callback_task_destroyed_before_seen"
    , `Quick
    , test_callback_task_destroyed_before_seen
    )
  ; ( "test_callback_task_destroyed_after_seen"
    , `Quick
    , test_callback_task_destroyed_after_seen
    )
  ]
