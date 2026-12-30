(*
 * Copyright (C) 2026 Vates.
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

(* These tests replace stunnel with a script that exits when its connection
   is closed *)
let use_fake_stunnel () =
  let path = Filename.temp_file "fake-stunnel" ".sh" in
  Out_channel.with_open_text path (fun ch ->
      output_string ch "#!/bin/sh\nexec cat > /dev/null\n"
  ) ;
  Unix.chmod path 0o700 ;
  Unix.putenv "XE_STUNNEL" path ;
  at_exit (fun () -> Unix.unlink path)

let with_connect f =
  Stunnel.with_connect ~use_fork_exec_helper:false
    ~verify_cert:(Some Stunnel.pool) "unused" 443 f

let is_running pid =
  match Unix.kill pid 0 with
  | () ->
      true
  | exception Unix.(Unix_error (ESRCH, _, _)) ->
      false

let check_running msg expected pid =
  Alcotest.(check bool) msg expected (is_running pid)

let pid_of stunnel = Stunnel.(getpid stunnel.pid)

let test_end () =
  let pid =
    with_connect (fun stunnel ->
        let pid = pid_of stunnel in
        check_running "during the call" true pid ;
        pid
    )
  in
  check_running "after the call" false pid

let test_exception () =
  let pid = ref 0 in
  Alcotest.check_raises "the exception is not lost" Exit (fun () ->
      with_connect (fun stunnel ->
          pid := pid_of stunnel ;
          raise Exit
      )
  ) ;
  check_running "after the exception" false !pid

let test_disconnect () =
  let pid =
    with_connect (fun stunnel ->
        let pid = pid_of stunnel in
        Stunnel.disconnect stunnel ; pid
    )
  in
  check_running "after the call" false pid

let test_move_out () =
  let kept = with_connect Stunnel.move_out_exn in
  let pid = pid_of kept in
  check_running "after the call" true pid ;
  Stunnel.disconnect kept ;
  check_running "after disconnecting the new owner" false pid

let () =
  use_fake_stunnel () ;
  Alcotest.run "Stunnel.with_connect"
    [
      ( "stunnel process"
      , [
          ("ends with the function", `Quick, test_end)
        ; ("ends after an exception", `Quick, test_exception)
        ; ("can be ended by the function", `Quick, test_disconnect)
        ; ("can be kept", `Quick, test_move_out)
        ]
      )
    ]
