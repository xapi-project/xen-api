(*
 * Copyright (c) Cloud Software Group, Inc.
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

module T = Rrdp_iostat_tracker.Tapdisk_tracker

let tapdisk pid vdi : T.tapdisk = (pid, (0, ("sr", vdi)))

let decide ?(previous = []) ?(current = []) ?(mapped = []) ?(attempts = [])
    ?(initialised = true) ?(stale = false) () =
  T.decide ~previous ~current ~mapped_vdis:mapped ~attempts
    ~map_initialised:initialised ~map_stale:stale

let tapdisks = Alcotest.(list (pair int (pair int (pair string string))))

let attempts = Alcotest.(list (pair int int))

let check_rebuild msg expected (d : T.decision) =
  Alcotest.(check bool) msg expected (Option.is_some d.rebuild)

let test_steady () =
  let td = tapdisk 100 "a" in
  let d = decide ~previous:[td] ~current:[td] ~mapped:["a"] () in
  Alcotest.check tapdisks "nothing disappeared" [] d.disappeared ;
  check_rebuild "no rebuild" false d ;
  Alcotest.check attempts "nothing to track" [] d.attempts

(* CA-433970: the VM reboots, the old tapdisk goes and the new one comes
   between two runs of tap-ctl list *)
let test_replaced_within_one_run () =
  let d =
    decide
      ~previous:[tapdisk 100 "a"]
      ~current:[tapdisk 200 "a"]
      ~mapped:["a"] ()
  in
  Alcotest.check tapdisks "old tapdisk disappeared"
    [tapdisk 100 "a"]
    d.disappeared ;
  check_rebuild "map rebuilt at once" true d ;
  Alcotest.check attempts "first attempt for the new tapdisk"
    [(200, 1)]
    d.attempts

let test_replaced_over_two_runs () =
  let d1 = decide ~previous:[tapdisk 100 "a"] ~current:[] ~mapped:["a"] () in
  Alcotest.check tapdisks "old tapdisk disappeared"
    [tapdisk 100 "a"]
    d1.disappeared ;
  check_rebuild "nothing to map yet" false d1 ;
  let d2 = decide ~previous:[] ~current:[tapdisk 200 "a"] ~mapped:[] () in
  check_rebuild "new tapdisk: map rebuilt" true d2

(* The rebuild reads xenstore: the VBD backend of the new domain may not be
   there yet, so the VDI can stay unmapped after the first rebuild *)
let test_rebuild_retried () =
  let td = tapdisk 200 "a" in
  let d =
    decide ~previous:[td] ~current:[td] ~mapped:[] ~attempts:[(200, 1)] ()
  in
  check_rebuild "retried" true d ;
  Alcotest.check attempts "second attempt" [(200, 2)] d.attempts

let test_retries_bounded () =
  let td = tapdisk 200 "a" in
  let exhausted = [(200, T.max_attempts)] in
  let d = decide ~previous:[td] ~current:[td] ~attempts:exhausted () in
  check_rebuild "no more retries" false d ;
  Alcotest.check attempts "count kept" exhausted d.attempts ;
  let d =
    decide ~previous:[td] ~current:[td] ~attempts:exhausted ~stale:true ()
  in
  check_rebuild "stale map rebuilt" true d

let test_initialisation () =
  let td = tapdisk 200 "a" in
  let exhausted = [(200, T.max_attempts)] in
  let d =
    decide ~previous:[td] ~current:[td] ~attempts:exhausted ~initialised:false
      ()
  in
  check_rebuild "map initialised" true d

let test_mapped_tapdisk_forgotten () =
  let td = tapdisk 200 "a" in
  let d =
    decide ~previous:[td] ~current:[td] ~mapped:["a"] ~attempts:[(200, 2)] ()
  in
  check_rebuild "no rebuild" false d ;
  Alcotest.check attempts "mapped tapdisk no longer tracked" [] d.attempts

(* Runs the plugin loop: [runs] gives, for each run of tap-ctl list, the
   tapdisks and the VDIs a rebuild finds in xenstore. Returns, for each run,
   whether the map was rebuilt and the VDIs mapped afterwards. *)
let simulate runs =
  let previous = ref [] and mapped = ref [] and attempts = ref [] in
  List.map
    (fun (current, in_xenstore) ->
      let d =
        T.decide ~previous:!previous ~current ~mapped_vdis:!mapped
          ~attempts:!attempts ~map_initialised:true ~map_stale:false
      in
      let gone = List.map (fun (_, (_, (_, vdi))) -> vdi) d.disappeared in
      mapped := List.filter (fun v -> not (List.mem v gone)) !mapped ;
      if Option.is_some d.rebuild then mapped := in_xenstore ;
      attempts := d.attempts ;
      previous := current ;
      (Option.is_some d.rebuild, !mapped)
    )
    runs

let runs = Alcotest.(list (pair bool (list string)))

(* The sequence of job 4813100: started, rebooted with the new tapdisk
   appearing within the same run, then the VM keeps running *)
let test_reboot_keeps_vdi_mapped () =
  let before = [tapdisk 8976 "a"] and after = [tapdisk 10365 "a"] in
  let result =
    simulate
      [
        (before, ["a"])
      ; (before, ["a"])
      ; (after, ["a"])
      ; (after, ["a"])
      ; (after, ["a"])
      ]
  in
  Alcotest.check runs "mapped again on the run that saw the reboot"
    [
      (true, ["a"])
    ; (false, ["a"])
    ; (true, ["a"])
    ; (false, ["a"])
    ; (false, ["a"])
    ]
    result

let test_reboot_backend_late () =
  let after = [tapdisk 10365 "a"] in
  let result =
    simulate
      [
        ([tapdisk 8976 "a"], ["a"])
      ; (after, []) (* new VBD backend not in xenstore yet *)
      ; (after, ["a"])
      ; (after, ["a"])
      ]
  in
  Alcotest.check runs "mapped on the next run"
    [(true, ["a"]); (true, []); (true, ["a"]); (false, ["a"])]
    result

let test_never_mapped () =
  (* e.g. a VDI attached to dom0: no VM ever owns it *)
  let td = [tapdisk 300 "d"] in
  let result = simulate (List.init 10 (fun _ -> (td, []))) in
  let rebuilds = List.length (List.filter fst result) in
  Alcotest.(check int) "bounded number of rebuilds" T.max_attempts rebuilds

let () =
  Alcotest.run "Tapdisk_tracker"
    [
      ( "decide"
      , [
          ("steady state", `Quick, test_steady)
        ; ( "tapdisk replaced within one run"
          , `Quick
          , test_replaced_within_one_run
          )
        ; ("tapdisk replaced over two runs", `Quick, test_replaced_over_two_runs)
        ; ("rebuild retried", `Quick, test_rebuild_retried)
        ; ("retries bounded", `Quick, test_retries_bounded)
        ; ("initialisation", `Quick, test_initialisation)
        ; ("mapped tapdisk forgotten", `Quick, test_mapped_tapdisk_forgotten)
        ]
      )
    ; ( "simulation"
      , [
          ( "VM reboot keeps the VDI mapped"
          , `Quick
          , test_reboot_keeps_vdi_mapped
          )
        ; ("VBD backend written late", `Quick, test_reboot_backend_late)
        ; ("VDI never mapped", `Quick, test_never_mapped)
        ]
      )
    ]
