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

module C = Xapi_gpu_converge
module H = Test_gpu_partition_helper
module Probe = Gpu_partition_probe
module R = Xapi_gpu_partition_reconcile

let describe = function
  | C.Done ->
      "done"
  | C.Owed owed ->
      "owed: " ^ C.describe_owed owed
  | C.Failed (C.Not_read _) ->
      "failed: not read"
  | C.Failed (C.Refused refusal) ->
      "failed: refused " ^ Gpu.Gpu_partition_order.string_of_refusal refusal
  | C.Failed (C.Step_declined _) ->
      "failed: step declined"
  | C.Failed (C.Incomplete {read; _}) ->
      Printf.sprintf "failed: incomplete, read %b" read
  | C.Failed (C.Drain_unsettled message) ->
      "failed: drain unsettled: " ^ message
  | C.Failed (C.Drain_stuck message) ->
      "failed: drain stuck: " ^ message
  | C.Failed (C.Drain_partly message) ->
      "failed: drain partly: " ^ message
  | C.Failed (C.Rows_not_restored message) ->
      "failed: rows not restored: " ^ message
  | C.Failed (C.Vfs_not_enabled C.Vf_busy) ->
      "failed: VFs not enabled: busy"
  | C.Failed (C.Vfs_not_enabled (C.Vf_misconfigured _)) ->
      "failed: VFs not enabled: misconfigured"
  | C.Failed (C.Vfs_not_enabled (C.Vf_failed message)) ->
      "failed: VFs not enabled: " ^ message

let open_gate () =
  C.Gate.make ~wanted:(Ok ()) ~status:`active ~bound_to_nvidia:true

(* An observation, as a function so that its phantom types are not weak *)
let sees ?(vfs = Some 16) replies () = Ok (H.observed ~vfs replies)

let undivided = sees [H.none_carved]

let vfs_down = sees ~vfs:(Some 0) [H.none_carved]

let divided = sees [H.partitions]

let mode_on_ok () = Probe.Mode_set None

let create_ok (_ : (int * int) list) = Probe.Create_done

let offered () = Ok ()

let vf_enable_ok () = Ok ()

(* A kept row with its stored profile id and placement start *)
let kept ?(profile_id = Some 47) start : R.kept =
  {uuid= Printf.sprintf "row-%d" start; profile_id; start}

(* The converge with each effect standing in: the answer and what ran, in
   order. [observations] are what the successive observes give; [restores] are
   what the successive restores give, each noted as it runs, and with none
   given nothing is missing and no restore is noted *)
let converge ?(gate = open_gate) ?(occupied = false) ?(create_offered = offered)
    ?(mode_on = mode_on_ok) ?restores ?(create_instances = create_ok)
    ?(vf_enable = vf_enable_ok) observations =
  let calls = ref [] in
  let note call = calls := call :: !calls in
  let remaining = ref observations in
  let observe () =
    note "observe" ;
    match !remaining with
    | next :: rest ->
        remaining := rest ;
        next ()
    | [] ->
        Alcotest.fail "the GPU was observed more often than expected"
  in
  let missing = ref (Option.value ~default:[] restores) in
  let restore (_ : Probe.t) =
    match (restores, !missing) with
    | None, _ | Some _, [] ->
        []
    | Some _, next :: rest ->
        note "restore" ;
        missing := rest ;
        next
  in
  let create pairs =
    note
      ("create "
      ^ String.concat ","
          (List.map (fun (id, start) -> Printf.sprintf "%d:%d" id start) pairs)
      ) ;
    create_instances pairs
  in
  let answer =
    C.converge_card ~gate
      ~occupied:(fun () -> occupied)
      ~restore ~observe ~create_offered
      ~mode_on:(fun () -> note "mode on" ; mode_on ())
      ~create_instances:create
      ~vf_enable:(fun () -> note "vf enable" ; vf_enable ())
      ~record:(fun _ -> note "record")
  in
  (answer, List.rev !calls)

let case name ?gate ?occupied ?create_offered ?mode_on ?restores
    ?create_instances ?vf_enable observations ~answer ~calls =
  Alcotest.test_case name `Quick @@ fun () ->
  let got, ran =
    converge ?gate ?occupied ?create_offered ?mode_on ?restores
      ?create_instances ?vf_enable observations
  in
  Alcotest.(check string) "answer" answer (describe got) ;
  Alcotest.(check (list string)) "what ran" calls ran

let observe_record = ["observe"; "record"]

let turned_on = observe_record @ ["mode on"] @ observe_record

let converges =
  [
    case "a free GPU with VFs up and MIG off is turned on and read again"
      [undivided; divided] ~answer:"done" ~calls:turned_on
  ; case "a busy GPU that needs the step is owed, and nothing runs"
      ~occupied:true [undivided] ~answer:"owed: a VM uses the GPU"
      ~calls:observe_record
  ; case "a busy GPU with MIG on needs nothing" ~occupied:true [divided]
      ~answer:"done" ~calls:observe_record
  ; case "VFs down and MIG off: VFs enabled, then the mode turned on"
      [vfs_down; undivided; divided]
      ~answer:"done"
      ~calls:
        (observe_record
        @ ["vf enable"]
        @ observe_record
        @ ["mode on"]
        @ observe_record
        )
  ; case "a busy GPU with VFs down is owed after its VFs are enabled"
      ~occupied:true [vfs_down; undivided] ~answer:"owed: a VM uses the GPU"
      ~calls:(observe_record @ ["vf enable"] @ observe_record)
  ; case "a card that shows VFs up is not given them again" [undivided; divided]
      ~answer:"done" ~calls:turned_on
  ; case "VFs not taken in time stop the converge before the mode, busy"
      ~vf_enable:(fun () -> Error C.Vf_busy)
      [vfs_down] ~answer:"failed: VFs not enabled: busy"
      ~calls:(observe_record @ ["vf enable"])
  ; case "a card that does not report its VF count is not given the mode"
      ~vf_enable:(fun () -> Error (C.Vf_misconfigured "m"))
      [vfs_down] ~answer:"failed: VFs not enabled: misconfigured"
      ~calls:(observe_record @ ["vf enable"])
  ; case "an enabling that fails leaves the mode untouched"
      ~vf_enable:(fun () -> Error (C.Vf_failed "timed out"))
      [vfs_down] ~answer:"failed: VFs not enabled: timed out"
      ~calls:(observe_record @ ["vf enable"])
  ; case "VFs that show down again after the enabling are not enabled twice"
      [vfs_down; vfs_down]
      ~answer:"failed: VFs not enabled: the VFs are not enabled after the step"
      ~calls:(observe_record @ ["vf enable"] @ observe_record)
  ; case "a card that cannot be read after its VFs were enabled is not divided"
      [vfs_down; (fun () -> Error "no lock")]
      ~answer:"failed: not read"
      ~calls:(observe_record @ ["vf enable"] @ ["observe"])
  ; case "the plan never enables VFs on a card that shows instances"
      [sees ~vfs:(Some 0) [H.partitions]]
      ~answer:"failed: refused Partitions_without_vfs" ~calls:observe_record
  ; case
      "enabled again while the mode waits for a reset succeeds and stays owed"
      [sees [H.with_mig (H.mig_mode Disabled Enabled) H.none_carved]]
      ~answer:
        "owed: the mode changes at the GPU's next reset: the mode is already \
         set to turn on"
      ~calls:observe_record
  ; case "enabled while the mode waits to turn off is refused mode_pending"
      [sees [H.with_mig (H.mig_mode Enabled Disabled) H.partitions]]
      ~answer:"failed: refused Mode_pending" ~calls:observe_record
  ; case
      "enabled on a host with a driver below the floor stores it and succeeds"
      ~mode_on:(fun () -> Probe.(Mode_refused (Driver_too_old "595.50")))
      [undivided]
      ~answer:
        "owed: the host driver (595.50) is too old to change the GPU's mode: \
         upgrade the host driver to 595.80 or later; the card then converges \
         at the next event"
      ~calls:(observe_record @ ["mode on"])
  ; case
      "a mode step of unknown outcome whose re-read shows a pending reset \
       leaves the change owed"
      ~mode_on:(fun () -> Probe.Mode_unknown "t")
      [undivided; sees [H.with_mig (H.mig_mode Disabled Enabled) H.none_carved]]
      ~answer:
        "owed: the mode changes at the GPU's next reset: the mode is already \
         set to turn on"
      ~calls:turned_on
  ; case "a driver below the floor with no version reported omits it"
      ~mode_on:(fun () -> Probe.(Mode_refused (Driver_too_old "")))
      [undivided]
      ~answer:
        "owed: the host driver is too old to change the GPU's mode: upgrade \
         the host driver to 595.80 or later; the card then converges at the \
         next event"
      ~calls:(observe_record @ ["mode on"])
  ; case "a GPU that cannot be read is not turned on"
      [(fun () -> Error "no lock")]
      ~answer:"failed: not read" ~calls:["observe"]
  ; case "a mode command the helper refuses is a refusal, with no re-read"
      ~mode_on:(fun () -> Probe.(Mode_refused (Helper_refused "no")))
      [undivided] ~answer:"failed: step declined"
      ~calls:(observe_record @ ["mode on"])
  ; case "a mode command that needs a reset leaves the change owed"
      ~mode_on:(fun () -> Probe.Mode_pending "later")
      [undivided]
      ~answer:"owed: the mode changes at the GPU's next reset: later"
      ~calls:(observe_record @ ["mode on"])
  ; case "a mode command of unknown outcome that the re-read shows done is done"
      ~mode_on:(fun () -> Probe.Mode_unknown "timed out")
      [undivided; divided] ~answer:"done" ~calls:turned_on
  ; case
      "a mode command of unknown outcome that the re-read cannot show is not \
       read"
      ~mode_on:(fun () -> Probe.Mode_unknown "timed out")
      [undivided; (fun () -> Error "no lock")]
      ~answer:"failed: incomplete, read false"
      ~calls:(observe_record @ ["mode on"; "observe"])
  ; case
      "a mode command that reports success but leaves the GPU undivided fails"
      [undivided; undivided] ~answer:"failed: incomplete, read true"
      ~calls:turned_on
  ; case "a closed gate runs and reads nothing"
      ~gate:(fun () ->
        C.Gate.make ~wanted:(Ok ()) ~status:`inactive ~bound_to_nvidia:true
      )
      [] ~answer:"owed: the host's GPU partitioning is inactive" ~calls:[]
  ]

let read_restore = ["observe"; "record"; "restore"]

(* Planted fault: making the [None] arm of [instances_of] skip the row lets the
   mode step and a create run, so "the card is untouched" fails *)
let unseen_row_without_profile_id =
  Alcotest.test_case
    "an unseen row without a profile id refuses before the card changes" `Quick
  @@ fun () ->
  let got, ran =
    converge ~restores:[[kept 0; kept ~profile_id:None 2]] [undivided]
  in
  ( match got with
  | C.Failed (C.Step_declined (Probe.Row_without_profile_id message)) ->
      Alcotest.(check string)
        "message"
        "the kept partition row-2 at start 2 stores no profile id: clear it \
         with: xe gpu-partition-destroy uuid=row-2"
        message
  | C.Done | C.Owed _ | C.Failed _ ->
      Alcotest.failf "unexpected answer: %s" (describe got)
  ) ;
  Alcotest.(check (list string)) "the card is untouched" read_restore ran

let restoring =
  [
    case "a kept row missing from a free GPU is made again at its stored place"
      ~restores:
        [[kept ~profile_id:(Some 19) 4; kept ~profile_id:(Some 14) 0]; []]
      [undivided; divided] ~answer:"done"
      ~calls:(read_restore @ ["mode on"; "create 19:4,14:0"] @ read_restore)
  ; case "a kept row missing from a busy GPU is owed, and nothing runs"
      ~occupied:true
      ~restores:[[kept 0]]
      [undivided] ~answer:"owed: a VM uses the GPU" ~calls:read_restore
    (* Planted fault: the [Restore] arm of [exec] calls [mode_on] first: the
       calls gain a "mode on" and the test fails *)
  ; case "a divided GPU with a missing row makes it without the mode step"
      ~restores:[[kept 2]; []]
      [divided; divided] ~answer:"done"
      ~calls:(read_restore @ ["create 47:2"] @ read_restore)
  ; case "a divided GPU whose create command is not offered makes nothing"
      ~create_offered:(fun () -> Error Probe.No_write_verb)
      ~restores:[[kept 2]]
      [divided] ~answer:"failed: step declined" ~calls:read_restore
    (* Planted fault: the [Restore] arm of [exec] skips the check that the
       create command is offered: the create runs, the calls gain a
       "create 47:2", and the test fails *)
  ; case "a divided busy GPU that misses a kept row is owed, and nothing runs"
      ~occupied:true
      ~restores:[[kept 2]]
      [divided] ~answer:"owed: a VM uses the GPU" ~calls:read_restore
  ; case "a busy divided GPU that misses no kept row runs no step"
      ~occupied:true ~restores:[[]] [divided] ~answer:"done" ~calls:read_restore
    (* Planted fault: making the [Vfs_disabled] [Divided] arm build its plan
       from the VF step alone leaves the row for another pass, and the calls
       lack the create *)
  ; case
      "a divided GPU with its VFs down and a kept row gets its VFs, then the \
       row"
      ~restores:[[kept 2]; []]
      [sees ~vfs:(Some 0) [H.mig_on_none_carved]; divided]
      ~answer:"done"
      ~calls:(read_restore @ ["vf enable"; "create 47:2"] @ read_restore)
    (* Planted fault: answering every stop of a plan that starts with the VF
       step as a VF failure gives "failed: VFs not enabled: ..." *)
  ; case
      "a divided GPU with its VFs down and a kept row that the create declines \
       after the VF step is a declined step, not a VF failure"
      ~create_instances:(fun _ -> Probe.(Create_refused (Helper_refused "no")))
      ~restores:[[kept 2]; [kept 2]]
      [sees ~vfs:(Some 0) [H.mig_on_none_carved]; divided]
      ~answer:"failed: step declined"
      ~calls:(read_restore @ ["vf enable"; "create 47:2"] @ read_restore)
    (* Planted fault: the restore step of the Enable_vfs arm answers its
       refusal with [declined], without the read: the calls lack the second
       read *)
  ; case
      "a divided GPU with its VFs down whose create command is refused after \
       the VF step is read again before the answer"
      ~create_offered:(fun () -> Error (Probe.Driver_too_old "595.50"))
      ~restores:[[kept 2]; [kept 2]]
      [sees ~vfs:(Some 0) [H.mig_on_none_carved]; divided]
      ~answer:
        "owed: the host driver (595.50) is too old to change the GPU's mode: \
         upgrade the host driver to 595.80 or later; the card then converges \
         at the next event"
      ~calls:(read_restore @ ["vf enable"] @ read_restore)
    (* Planted fault: making the [Vfs_disabled] [Divided] arm always enable the
       VFs runs a step for a card that misses nothing, and the calls fail *)
  ; case "a divided GPU with its VFs down and no missing row needs nothing"
      ~restores:[[]]
      [sees ~vfs:(Some 0) [H.mig_on_none_carved]]
      ~answer:"done" ~calls:read_restore
    (* Planted fault: making the [Vfs_disabled] [Undivided] arm answer [Nothing]
       leaves the card as it is, and the calls lack "vf enable" *)
  ; case
      "a card with its VFs down and MIG off and a kept row gets its VFs, then \
       the mode and the row"
      ~restores:[[kept 0]; [kept 0]; []]
      [vfs_down; undivided; divided]
      ~answer:"done"
      ~calls:
        (read_restore
        @ ["vf enable"]
        @ read_restore
        @ ["mode on"; "create 47:0"]
        @ read_restore
        )
  ; unseen_row_without_profile_id
    (* Planted fault: mapping [No_vfs_on_card] to a declined step makes the
     answer "failed: step declined". A create that finds no VFs ran after
     the decision read them as up, so they went down: it fails as a VF step
     does, and the next pass reads the card again *)
  ; case "a create whose VFs went down fails as a VF step does"
      ~create_instances:(fun _ -> Probe.(Create_refused (No_vfs_on_card "x")))
      ~restores:[[kept 0]; [kept 0]]
      [undivided; divided] ~answer:"failed: VFs not enabled: x"
      ~calls:(read_restore @ ["mode on"; "create 47:0"] @ read_restore)
    (* Planted fault: dropping the create check before the mode step lets
       "mode on" run, and the card changes *)
  ; case "a create command that the helper does not offer is refused first"
      ~create_offered:(fun () -> Error Probe.No_write_verb)
      ~restores:[[kept 0]]
      [undivided] ~answer:"failed: step declined" ~calls:read_restore
    (* Planted fault: checking the create command for every mode step makes
       this refuse, though no row is to be made *)
  ; case "a mode step with no row to make does not ask for the create command"
      ~create_offered:(fun () -> Error Probe.No_write_verb)
      [undivided; divided] ~answer:"done" ~calls:turned_on
    (* Planted fault: mapping the re-read to [Incomplete] again loses the
       uuids *)
  ; case "a re-read with MIG on and a row still unseen names the row"
      ~create_instances:(fun _ -> Probe.Create_unknown "timed out")
      ~restores:[[kept 0]; [kept 0; kept 2]]
      [undivided; divided] ~answer:"failed: rows not restored: row-0, row-2"
      ~calls:(read_restore @ ["mode on"; "create 47:0"] @ read_restore)
    (* Planted fault: answering the refusal without the re-read leaves the
       mode unrecorded, and the calls lack the second read *)
  ; case "a create that the helper refuses after the mode is on is read again"
      ~create_instances:(fun _ -> Probe.(Create_refused (Helper_refused "no")))
      ~restores:[[kept 0]; [kept 0]]
      [undivided; divided] ~answer:"failed: step declined"
      ~calls:(read_restore @ ["mode on"; "create 47:0"] @ read_restore)
    (* Planted fault: taking the re-read's failure as no news answers "failed:
       step declined" *)
  ; case "a refused create whose re-read cannot be made is not read"
      ~create_instances:(fun _ -> Probe.(Create_refused (Helper_refused "no")))
      ~restores:[[kept 0]]
      [undivided; (fun () -> Error "no lock")]
      ~answer:"failed: incomplete, read false"
      ~calls:(read_restore @ ["mode on"; "create 47:0"; "observe"])
  ; case "a create on a driver below the floor leaves the change owed"
      ~create_instances:(fun _ ->
        Probe.(Create_refused (Driver_too_old "595.50"))
      )
      ~restores:[[kept 0]; [kept 0]]
      [undivided; divided]
      ~answer:
        "owed: the host driver (595.50) is too old to change the GPU's mode: \
         upgrade the host driver to 595.80 or later; the card then converges \
         at the next event"
      ~calls:(read_restore @ ["mode on"; "create 47:0"] @ read_restore)
  ; case "a create that is partly done is decided by the re-read: restored"
      ~create_instances:(fun _ -> Probe.Create_partly "one remains")
      ~restores:[[kept 0]; []]
      [undivided; divided] ~answer:"done"
      ~calls:(read_restore @ ["mode on"; "create 47:0"] @ read_restore)
  ; case "a create of unknown outcome is decided by the re-read: still missing"
      ~create_instances:(fun _ -> Probe.Create_unknown "timed out")
      ~restores:[[kept 0]; [kept 0]]
      [undivided; divided] ~answer:"failed: rows not restored: row-0"
      ~calls:(read_restore @ ["mode on"; "create 47:0"] @ read_restore)
  ; case "a create that reports success but leaves the row missing fails"
      ~restores:[[kept 0]; [kept 0]]
      [undivided; divided] ~answer:"failed: rows not restored: row-0"
      ~calls:(read_restore @ ["mode on"; "create 47:0"] @ read_restore)
  ; case "a create whose re-read cannot be made is not read"
      ~create_instances:(fun _ -> Probe.Create_unknown "timed out")
      ~restores:[[kept 0]]
      [undivided; (fun () -> Error "no lock")]
      ~answer:"failed: incomplete, read false"
      ~calls:(read_restore @ ["mode on"; "create 47:0"; "observe"])
  ; case "a mode step that needs a reset makes nothing"
      ~mode_on:(fun () -> Probe.Mode_pending "later")
      ~restores:[[kept 0]]
      [undivided]
      ~answer:"owed: the mode changes at the GPU's next reset: later"
      ~calls:(read_restore @ ["mode on"])
  ]

(* The turn-off with the drain standing in: the answer and whether the drain
   ran *)
let turn_off_case name ?(gate = open_gate) verdict ~answer ~drained =
  Alcotest.test_case name `Quick @@ fun () ->
  let ran = ref false in
  let got =
    C.turn_off_card ~gate ~drain:(fun () ->
        ran := true ;
        verdict
    )
  in
  Alcotest.(check string) "answer" answer (describe got) ;
  Alcotest.(check bool) "the drain ran" drained !ran

let turn_offs =
  [
    turn_off_case "a drained GPU is done on turn-off" Xapi_gpu_drain.Drained
      ~answer:"done" ~drained:true
  ; turn_off_case "an occupied GPU is owed on turn-off" Xapi_gpu_drain.Occupied
      ~answer:"owed: a VM uses the GPU" ~drained:true
  ; turn_off_case "a drain that a later pass may finish is unsettled"
      (Xapi_gpu_drain.Transient "busy") ~answer:"failed: drain unsettled: busy"
      ~drained:true
  ; turn_off_case "a drain that needs a person is stuck"
      (Xapi_gpu_drain.Stuck "instances")
      ~answer:"failed: drain stuck: instances" ~drained:true
  ; turn_off_case "a drain declined for an old driver is owed on turn-off"
      (Xapi_gpu_drain.Declined (Probe.Driver_too_old "1"))
      ~answer:("owed: " ^ C.describe_owed (C.Driver_too_old "1"))
      ~drained:true
  ; turn_off_case "a drain declined by the helper is a declined step"
      (Xapi_gpu_drain.Declined (Probe.Helper_refused "no"))
      ~answer:"failed: step declined" ~drained:true
  ; turn_off_case
      "a drain declined for a missing helper command is a declined step"
      (Xapi_gpu_drain.Declined Probe.No_write_verb)
      ~answer:"failed: step declined" ~drained:true
  ; turn_off_case "a partly done drain is a partly done failure"
      (Xapi_gpu_drain.Partly_done "its compute instance")
      ~answer:"failed: drain partly: its compute instance" ~drained:true
  ; turn_off_case "a drain whose mode turns off at a reset is owed"
      (Xapi_gpu_drain.Reset_pending "later")
      ~answer:"owed: the mode turns off at the GPU's next reset: later"
      ~drained:true
  ; turn_off_case "a closed gate runs no drain on turn-off"
      ~gate:(fun () ->
        C.Gate.make ~wanted:(Ok ()) ~status:`inactive ~bound_to_nvidia:true
      )
      Xapi_gpu_drain.Drained
      ~answer:"owed: the host's GPU partitioning is inactive" ~drained:false
  ]

let gate_case name ~wanted ~status ~bound_to_nvidia expected =
  Alcotest.test_case name `Quick @@ fun () ->
  let got =
    match C.Gate.make ~wanted ~status ~bound_to_nvidia with
    | Ok _ ->
        "open"
    | Error closed ->
        C.Gate.describe closed
  in
  Alcotest.(check string) "gate" expected got

let gates =
  [
    gate_case "the gate opens for an active host and a GPU bound to nvidia"
      ~wanted:(Ok ()) ~status:`active ~bound_to_nvidia:true "open"
  ; gate_case
      "the gate is closed while the pool switch or the force-off says so"
      ~wanted:(Error "off") ~status:`active ~bound_to_nvidia:true
      "GPU partitioning is not wanted on this host: off"
  ; gate_case "the gate is closed for a GPU not bound to the nvidia driver"
      ~wanted:(Ok ()) ~status:`active ~bound_to_nvidia:false
      "the GPU is not bound to the nvidia driver"
  ]

let resolve_case name ?(group = `inherited) ~has_rows value expected =
  Alcotest.test_case name `Quick @@ fun () ->
  Alcotest.(check string)
    "resolved" expected
    (API.partition_mode_intent_to_string
       (Xapi_partition_mode_intent.resolve
          ~has_rows:(fun () -> has_rows)
          ~group:(fun () -> group)
          value
       )
    )

(* Planted fault: [resolve] ignores the group, so that [`inherited] gives
   [`enabled] with rows and [`disabled] without *)
let following_the_group group ~has_rows expected =
  let name =
    Printf.sprintf "an inherited GPU %s follows its group's request: %s"
      ( if has_rows then
          "with rows"
        else
          "with no rows"
      )
      (API.partition_mode_intent_to_string group)
  in
  resolve_case name ~group ~has_rows `inherited expected

(* Planted fault: [resolve] reads the group before the GPU's own request *)
let own_wins_case own group ~has_rows expected =
  let name =
    Printf.sprintf "a GPU's own request %s wins over its group's %s"
      (API.partition_mode_intent_to_string own)
      (API.partition_mode_intent_to_string group)
  in
  resolve_case name ~group ~has_rows own expected

(* Planted fault: [resolve] reads the group for every request *)
let the_group_is_read_only_for_an_inherited_request () =
  let read = ref 0 in
  let group () = incr read ; `enabled in
  [`enabled; `disabled; `adopted; `not_checked; `delegated]
  |> List.iter (fun value ->
      ignore
        (Xapi_partition_mode_intent.resolve
           ~has_rows:(fun () -> false)
           ~group value
        )
  ) ;
  Alcotest.(check int) "times the group was read" 0 !read

(* Planted fault: the caller leaves out the group, reading it as
   [`inherited] *)
let resolves_enabled_follows_the_gpus_group () =
  let __context = Test_common.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let group =
    Test_common.make_gpu_group ~__context ~partition_mode_intent:`enabled ()
  in
  let pgpu = Test_common.make_pgpu ~__context ~host ~gPU_group:group () in
  Alcotest.(check bool)
    "an inherited GPU in an enabled group is divided" true
    (C.resolves_enabled ~__context ~pgpu)

(* Planted fault: [group_request] reads the group of a GPU that has none *)
let a_gpu_with_no_group_reads_inherited () =
  let __context = Test_common.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let pgpu = Test_common.make_pgpu ~__context ~host () in
  Alcotest.(check string)
    "the request of the group of a GPU that has none" "inherited"
    (API.partition_mode_intent_to_string
       (Xapi_partition_mode_intent.group_request ~__context ~self:pgpu)
    )

let resolves =
  [
    resolve_case "a GPU's own value wins" ~has_rows:false `disabled "disabled"
  ; resolve_case
      "an inherited value resolves to enabled while the GPU holds rows"
      ~has_rows:true `inherited "enabled"
  ; resolve_case "an inherited value with no rows resolves to disabled"
      ~has_rows:false `inherited "disabled"
  ; following_the_group `enabled ~has_rows:false "enabled"
  ; following_the_group `disabled ~has_rows:false "disabled"
  ; following_the_group `not_checked ~has_rows:false "not_checked"
  ; following_the_group `delegated ~has_rows:false "delegated"
  ; following_the_group `adopted ~has_rows:false "adopted"
  ; following_the_group `inherited ~has_rows:false "disabled"
  ; following_the_group `enabled ~has_rows:true "enabled"
  ; following_the_group `disabled ~has_rows:true "disabled"
  ; following_the_group `not_checked ~has_rows:true "not_checked"
  ; following_the_group `delegated ~has_rows:true "delegated"
  ; following_the_group `adopted ~has_rows:true "enabled"
  ; resolve_case
      "an inherited GPU with rows in an inherited group stays enabled"
      ~group:`inherited ~has_rows:true `inherited "enabled"
  ; own_wins_case `disabled `enabled ~has_rows:true "disabled"
  ; own_wins_case `enabled `disabled ~has_rows:false "enabled"
  ; own_wins_case `adopted `enabled ~has_rows:false "adopted"
  ; Alcotest.test_case "the group is read only for an inherited request" `Quick
      the_group_is_read_only_for_an_inherited_request
  ; Alcotest.test_case "resolves_enabled follows the GPU's group" `Quick
      resolves_enabled_follows_the_gpus_group
  ; Alcotest.test_case "a GPU with no group reads an inherited group request"
      `Quick a_gpu_with_no_group_reads_inherited
  ]

(* The host's call: the fence, then the store, under the hold *)
let host_setup () =
  let __context = Test_common.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let pgpu = Test_common.make_pgpu ~__context ~host () in
  (__context, host, pgpu)

let a_request_that_no_longer_names_itself_is_superseded () =
  let __context, host, pgpu = host_setup () in
  Db.PGPU.set_partition_last_write ~__context ~self:pgpu ~value:"newer" ;
  ( match
      Xapi_host.apply_partition_mode_intent ~__context ~host ~pgpu
        ~value:`enabled ~fence:"older"
    with
  | () ->
      Alcotest.fail "the older request was stored"
  | exception Api_errors.Server_error (code, [_; reason; _])
    when String.equal code Api_errors.gpu_partition_request_refused ->
      Alcotest.(check string) "reason" "superseded" reason
  ) ;
  Alcotest.(check (pair string int64))
    "nothing stored" ("inherited", 0L)
    ( API.partition_mode_intent_to_string
        (Db.PGPU.get_partition_mode_intent ~__context ~self:pgpu)
    , Db.PGPU.get_partition_requested ~__context ~self:pgpu
    )

let a_store_forwarded_before_a_coordinator_restart_is_refused () =
  let __context, host, pgpu = host_setup () in
  (* the coordinator's restart empties the fence *)
  match
    Xapi_host.apply_partition_mode_intent ~__context ~host ~pgpu ~value:`enabled
      ~fence:"sent before the restart"
  with
  | () ->
      Alcotest.fail "the request was stored"
  | exception Api_errors.Server_error (code, [_; reason; _])
    when String.equal code Api_errors.gpu_partition_request_refused ->
      Alcotest.(check string) "reason" "superseded" reason

let a_request_on_a_host_that_cannot_change_the_gpu_stays_owed () =
  let __context, host, pgpu = host_setup () in
  Db.PGPU.set_partition_last_write ~__context ~self:pgpu ~value:"this" ;
  Xapi_host.apply_partition_mode_intent ~__context ~host ~pgpu ~value:`enabled
    ~fence:"this" ;
  Alcotest.(check (triple string int64 int64))
    "stored, requested one more than applied" ("enabled", 1L, 0L)
    ( API.partition_mode_intent_to_string
        (Db.PGPU.get_partition_mode_intent ~__context ~self:pgpu)
    , Db.PGPU.get_partition_requested ~__context ~self:pgpu
    , Db.PGPU.get_partition_applied ~__context ~self:pgpu
    )

(* Planted fault: the arm for [`adopted] of the setters' check refuses it
   again, so that the call raises *)
let a_gpus_request_may_be_adopted () =
  let __context, host, pgpu = host_setup () in
  (* the converge of an adopted request reads the card, so the card has a PCI *)
  Db.PGPU.set_PCI ~__context ~self:pgpu
    ~value:(Test_common.make_pci ~__context ~host ~vendor_id:"10de" ()) ;
  Db.PGPU.set_partition_last_write ~__context ~self:pgpu ~value:"this" ;
  Xapi_host.apply_partition_mode_intent ~__context ~host ~pgpu ~value:`adopted
    ~fence:"this" ;
  Alcotest.(check string)
    "the stored request" "adopted"
    (API.partition_mode_intent_to_string
       (Db.PGPU.get_partition_mode_intent ~__context ~self:pgpu)
    )

(* Planted fault: the check of the rows is removed, or placed after the
   store, so that the request is stored before it is refused *)
let a_gpu_that_holds_rows_refuses_an_adopted_request () =
  let __context, host, pgpu = host_setup () in
  ignore (Test_common.make_gpu_partition ~__context ~pGPU:pgpu ()) ;
  Db.PGPU.set_partition_mode_intent ~__context ~self:pgpu ~value:`enabled ;
  Db.PGPU.set_partition_last_write ~__context ~self:pgpu ~value:"this" ;
  ( match
      Xapi_host.apply_partition_mode_intent ~__context ~host ~pgpu
        ~value:`adopted ~fence:"this"
    with
  | () ->
      Alcotest.fail "the request was stored"
  | exception Api_errors.Server_error (code, [_; value; reason])
    when String.equal code Api_errors.value_not_supported ->
      Alcotest.(check (pair string string))
        "the refused value and its reason"
        ( "adopted"
        , "the GPU holds partition rows already: its request may be enabled"
        )
        (value, reason)
  ) ;
  Alcotest.(check (pair string int64))
    "the request and its count are kept" ("enabled", 0L)
    ( API.partition_mode_intent_to_string
        (Db.PGPU.get_partition_mode_intent ~__context ~self:pgpu)
    , Db.PGPU.get_partition_requested ~__context ~self:pgpu
    )

(* What the host writes of an answer: the pair says a change is owed while
   its two numbers differ *)
let written answer =
  let __context, _, pgpu = host_setup () in
  Db.PGPU.set_partition_mode ~__context ~self:pgpu ~value:`disabled ;
  Db.PGPU.set_partition_requested ~__context ~self:pgpu ~value:3L ;
  Db.PGPU.set_partition_applied ~__context ~self:pgpu ~value:2L ;
  C.record_answer ~__context ~pgpu ~retry:ignore answer ;
  ( API.partition_mode_to_string
      (Db.PGPU.get_partition_mode ~__context ~self:pgpu)
  , Db.PGPU.get_partition_applied ~__context ~self:pgpu
  )

let writes name answer expected =
  Alcotest.test_case name `Quick @@ fun () ->
  Alcotest.(check (pair string int64)) "mode, applied" expected (written answer)

(* The pair stays owed: applied stays below requested *)
let writes_nothing name answer = writes name answer ("disabled", 2L)

let answers =
  [
    writes "done sets applied to requested" C.Done ("disabled", 3L)
  ; writes "a failed mode step writes possibly_enabled"
      (C.Failed (C.Incomplete {message= "m"; read= false}))
      ("possibly_enabled", 2L)
  ; writes "a mode that waits for a reset writes enable_on_reboot"
      (C.Owed (C.Reset_needed "m")) ("enable_on_reboot", 2L)
  ; writes_nothing "a busy GPU writes nothing, and the pair stays owed"
      (C.Owed C.Occupied)
  ; writes_nothing "a busy VF set-up writes nothing, and the pair stays owed"
      (C.Failed (C.Vfs_not_enabled C.Vf_busy))
  ; writes_nothing "a misconfigured card writes nothing"
      (C.Failed (C.Vfs_not_enabled (C.Vf_misconfigured "m")))
  ; writes_nothing "a failed enabling does not touch the mode"
      (C.Failed (C.Vfs_not_enabled (C.Vf_failed "m")))
  ; writes_nothing "a closed gate writes nothing"
      (C.Owed (C.Gate_closed C.Gate.Not_bound_to_nvidia))
  ; writes_nothing "a driver below the floor writes nothing"
      (C.Owed (C.Driver_too_old "595.50"))
  ; writes_nothing "a mode still off after the step writes nothing"
      (C.Failed (C.Incomplete {message= "m"; read= true}))
  ; writes_nothing "a GPU that was not read writes nothing"
      (C.Failed (C.Not_read "m"))
  ; writes_nothing "a refusal of the order writes nothing"
      (C.Failed (C.Refused Gpu.Gpu_partition_order.Not_divisible))
  ; writes_nothing "a declined step writes nothing"
      (C.Failed (C.Step_declined (Probe.Helper_refused "no")))
  ; writes_nothing "an unsettled drain writes nothing"
      (C.Failed (C.Drain_unsettled "m"))
  ; writes_nothing "a stuck drain writes nothing" (C.Failed (C.Drain_stuck "m"))
  ; writes_nothing "a partly done drain writes nothing"
      (C.Failed (C.Drain_partly "m"))
  ; writes_nothing "kept rows still missing with the mode on write nothing"
      (C.Failed (C.Rows_not_restored "m"))
  ; writes_nothing "a mode that turns off at a reset writes nothing"
      (C.Owed (C.Reset_needed_off "m"))
  ]

(* How many times the host's GPUs were asked to be read again for an answer *)
let retries_after answer expected name =
  Alcotest.test_case name `Quick @@ fun () ->
  let __context, _, pgpu = host_setup () in
  let asked = ref 0 in
  C.record_answer ~__context ~pgpu ~retry:(fun () -> incr asked) answer ;
  Alcotest.(check int) "reads asked for" expected !asked

let retries =
  [
    retries_after
      (C.Failed (C.Incomplete {message= "m"; read= false}))
      1 "a run whose outcome is unknown queues the host's re-read"
  ; retries_after
      (C.Failed (C.Incomplete {message= "m"; read= true}))
      1 "a run that left the mode off queues the host's re-read"
  ; retries_after (C.Failed (C.Rows_not_restored "m")) 1
      "kept rows still missing with the mode on queue the host's re-read"
  ; retries_after (C.Failed (C.Not_read "m")) 1
      "a run whose GPU cannot be read queues the host's re-read"
  ; retries_after (C.Failed (C.Refused Gpu.Gpu_partition_order.Not_divisible)) 0
      "a refused run queues no re-read"
  ; retries_after (C.Failed (C.Step_declined (Probe.Helper_refused "no"))) 0
      "a declined step queues no re-read"
  ; retries_after (C.Failed (C.Drain_unsettled "m")) 1
      "an unsettled drain queues the host's re-read"
  ; retries_after (C.Failed (C.Drain_stuck "m")) 0
      "a stuck drain queues no re-read"
  ; retries_after (C.Failed (C.Drain_partly "m")) 0
      "a partly done drain queues no re-read"
  ; retries_after (C.Owed (C.Reset_needed_off "m")) 0
      "a mode that turns off at a reset queues no re-read"
  ; retries_after (C.Failed (C.Vfs_not_enabled (C.Vf_failed "m"))) 1
      "a failed VF enabling queues the host's re-read"
  ; retries_after (C.Failed (C.Vfs_not_enabled C.Vf_busy)) 0
      "a busy VF set-up queues no re-read"
  ; retries_after (C.Failed (C.Vfs_not_enabled (C.Vf_misconfigured "m"))) 0
      "a misconfigured card queues no re-read"
  ; retries_after (C.Owed C.Occupied) 0 "an owed run queues no re-read"
  ; retries_after C.Done 0 "a good run queues no re-read"
  ]

(* What the setter's call answers for a failed drain *)
let raise_case name failure ~code ~reason =
  Alcotest.test_case name `Quick @@ fun () ->
  let __context, host, pgpu = host_setup () in
  match C.raise_failure ~card:pgpu ~host failure with
  | (_ : unit) ->
      Alcotest.fail "no error"
  | exception Api_errors.Server_error (got_code, [card; got; _]) ->
      Alcotest.(check (triple string string string))
        "code, card, reason"
        (code, Ref.string_of pgpu, reason)
        (got_code, card, got)
  | exception e ->
      Alcotest.failf "another exception: %s" (Printexc.to_string e)

(* What the setter's call answers for a VF set-up that was not taken in time:
   all four parameters *)
let busy_vf_setup_is_other_operation_in_progress () =
  let __context, host, pgpu = host_setup () in
  match C.raise_failure ~card:pgpu ~host (C.Vfs_not_enabled C.Vf_busy) with
  | (_ : unit) ->
      Alcotest.fail "no error"
  | exception Api_errors.Server_error (code, args) ->
      Alcotest.(check (pair string (list string)))
        "code, arguments"
        ( Api_errors.other_operation_in_progress
        , [
            "PGPU"
          ; Ref.string_of pgpu
          ; "apply_gpu_partitioning"
          ; Ref.string_of Ref.null
          ]
        )
        (code, args)
  | exception e ->
      Alcotest.failf "another exception: %s" (Printexc.to_string e)

let raises =
  [
    Alcotest.test_case
      "a VF set-up not taken in time is answered as another operation in \
       progress"
      `Quick busy_vf_setup_is_other_operation_in_progress
  ; raise_case "a card that does not report its VFs is refused"
      (C.Vfs_not_enabled (C.Vf_misconfigured "m"))
      ~reason:"nvidia_sriov_misconfigured"
      ~code:Api_errors.gpu_partition_request_refused
  ; raise_case "a VF enabling that fails is answered as incomplete"
      (C.Vfs_not_enabled (C.Vf_failed "m")) ~reason:"vf_enable_failed"
      ~code:Api_errors.gpu_partition_operation_incomplete
  ; raise_case "an unsettled drain is answered as incomplete"
      (C.Drain_unsettled "m") ~reason:"drain_unsettled"
      ~code:Api_errors.gpu_partition_operation_incomplete
  ; raise_case "a partly done drain is answered as incomplete"
      (C.Drain_partly "m") ~reason:"drain_partly_done"
      ~code:Api_errors.gpu_partition_operation_incomplete
  ; raise_case "kept rows still missing are answered as incomplete"
      (C.Rows_not_restored "m") ~reason:"partitions_not_restored"
      ~code:Api_errors.gpu_partition_operation_incomplete
  ; raise_case "a stuck drain is refused" (C.Drain_stuck "m")
      ~reason:"drain_stuck" ~code:Api_errors.gpu_partition_request_refused
  ; raise_case "a drain declined by the helper is refused"
      (C.Step_declined (Probe.Helper_refused "no"))
      ~reason:(Probe.refusal_reason (Probe.Helper_refused "no"))
      ~code:Api_errors.gpu_partition_request_refused
  ]

(* Applies a request on a host whose status is [status], counting the wake-ups
   of the evaluation that the apply caused *)
let wakes_after_apply ?expect_owed ~status value =
  let __context, host, pgpu = host_setup () in
  Db.Host.set_gpu_partitioning_status ~__context ~self:host ~value:status ;
  Db.PGPU.set_partition_last_write ~__context ~self:pgpu ~value:"this" ;
  let calls = ref 0 in
  Xapi_gpu_partition.set_evaluation_waker (fun () -> incr calls) ;
  Xapi_stdext_pervasives.Pervasiveext.finally
    (fun () ->
      Xapi_host.apply_partition_mode_intent ~__context ~host ~pgpu ~value
        ~fence:"this"
    )
    (fun () -> Xapi_gpu_partition.set_evaluation_waker ignore) ;
  Option.iter
    (fun owed ->
      Alcotest.(check bool)
        "the card is owed after the call" owed
        (Xapi_gpu_partition.card_owed ~__context pgpu)
    )
    expect_owed ;
  !calls

let host_wakes =
  [
    Alcotest.test_case
      "a card on a leaving host wakes the evaluation after its converge" `Quick
      (fun () ->
        Alcotest.(check int)
          "woken once" 1
          (wakes_after_apply ~status:`leaving `enabled)
    )
  ; Alcotest.test_case
      "a card on a leaving host wakes the evaluation after a disabled request"
      `Quick (fun () ->
        Alcotest.(check int)
          "woken once" 1
          (wakes_after_apply ~status:`leaving `disabled)
    )
  ; Alcotest.test_case "a card on an inactive host does not wake the evaluation"
      `Quick (fun () ->
        Alcotest.(check int)
          "not woken" 0
          (wakes_after_apply ~status:`inactive `disabled)
    )
  ; (* Planted fault: [settle_converge] calls the wake that also fires for an
       owed card; the request stays owed here, so it would wake once *)
    Alcotest.test_case
      "a setter call that leaves a GPU owed while its VM runs does not ask for \
       another evaluation"
      `Quick (fun () ->
        Alcotest.(check int)
          "not woken" 0
          (wakes_after_apply ~expect_owed:true ~status:`active `disabled)
    )
  ]

let host_disabled =
  [
    Alcotest.test_case
      "a disabled request on a host that cannot change the GPU is stored and \
       stays owed"
      `Quick (fun () ->
        let __context, host, pgpu = host_setup () in
        Db.PGPU.set_partition_last_write ~__context ~self:pgpu ~value:"this" ;
        Xapi_host.apply_partition_mode_intent ~__context ~host ~pgpu
          ~value:`disabled ~fence:"this" ;
        Alcotest.(check (triple string int64 int64))
          "stored, requested one more than applied" ("disabled", 1L, 0L)
          ( API.partition_mode_intent_to_string
              (Db.PGPU.get_partition_mode_intent ~__context ~self:pgpu)
          , Db.PGPU.get_partition_requested ~__context ~self:pgpu
          , Db.PGPU.get_partition_applied ~__context ~self:pgpu
          )
    )
  ]

let host =
  [
    Alcotest.test_case "a request that no longer names itself is superseded"
      `Quick a_request_that_no_longer_names_itself_is_superseded
  ; Alcotest.test_case
      "a store forwarded before a coordinator restart is refused" `Quick
      a_store_forwarded_before_a_coordinator_restart_is_refused
  ; Alcotest.test_case
      "a request on a host that cannot change the GPU is stored and stays owed"
      `Quick a_request_on_a_host_that_cannot_change_the_gpu_stays_owed
  ; Alcotest.test_case "a GPU's request may be adopted" `Quick
      a_gpus_request_may_be_adopted
  ; Alcotest.test_case
      "a GPU that holds partition rows refuses an adopted request, and keeps \
       its request"
      `Quick a_gpu_that_holds_rows_refuses_an_adopted_request
  ]

(* PGPU.scan's card runs: [converge] stands in for the converge of one GPU *)
let scan_setup () =
  let __context = Test_common.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  (__context, host)

let card ~__context ~host ?(driver_name = "nvidia") ?(rows = false) ?group
    ~pci_id () =
  let pCI =
    Test_common.make_pci ~__context ~host ~vendor_id:"10de" ~driver_name ~pci_id
      ()
  in
  let pgpu = Test_common.make_pgpu ~__context ~pCI ~host ?gPU_group:group () in
  if rows then ignore (Test_common.make_gpu_partition ~__context ~pGPU:pgpu ()) ;
  pgpu

let scan_cards ?(timeout = Mtime.Span.(5 * s)) ?(turned_off = ref []) ~__context
    ~host converge =
  let converged = ref [] in
  let converge ~held:_ ~pgpu =
    converged := pgpu :: !converged ;
    converge pgpu
  in
  let turn_off ~held:_ ~pgpu = turned_off := pgpu :: !turned_off in
  let answer =
    match
      Xapi_host.scan_cards ~__context ~host ~timeout ~converge ~turn_off
    with
    | () ->
        None
    | exception e ->
        Some e
  in
  (List.rev !converged, answer)

let refs = Alcotest.list (Alcotest_comparators.ref ())

let the_scan_converges_an_inherited_gpu_that_has_partition_rows () =
  let __context, host = scan_setup () in
  let pgpu = card ~__context ~host ~rows:true ~pci_id:"0000:01:00.0" () in
  let converged, answer = scan_cards ~__context ~host ignore in
  Alcotest.check refs "converged" [pgpu] converged ;
  Alcotest.(check bool) "no error" true (Option.is_none answer)

let the_scan_leaves_an_inherited_gpu_without_partition_rows_alone () =
  let __context, host = scan_setup () in
  let (_ : API.ref_PGPU) = card ~__context ~host ~pci_id:"0000:01:00.0" () in
  let converged, answer = scan_cards ~__context ~host ignore in
  Alcotest.check refs "converged" [] converged ;
  Alcotest.(check bool) "no error" true (Option.is_none answer)

let the_scan_takes_a_gpu_whose_own_request_is_disabled_back_to_undivided () =
  let __context, host = scan_setup () in
  let pgpu = card ~__context ~host ~pci_id:"0000:01:00.0" () in
  Db.PGPU.set_partition_mode_intent ~__context ~self:pgpu ~value:`disabled ;
  let turned_off = ref [] in
  let converged, answer = scan_cards ~turned_off ~__context ~host ignore in
  Alcotest.check refs "converged" [] converged ;
  Alcotest.check refs "turned off" [pgpu] !turned_off ;
  Alcotest.(check bool) "no error" true (Option.is_none answer)

let the_scan_leaves_an_inherited_gpu_that_resolved_to_disabled_alone () =
  let __context, host = scan_setup () in
  let (_ : API.ref_PGPU) = card ~__context ~host ~pci_id:"0000:01:00.0" () in
  let turned_off = ref [] in
  let _, answer = scan_cards ~turned_off ~__context ~host ignore in
  Alcotest.check refs "turned off" [] !turned_off ;
  Alcotest.(check bool) "no error" true (Option.is_none answer)

(* Planted fault: the arm for a resolved [`disabled] leaves the GPU alone
   whatever its group asked *)
let a_groups_disabled_takes_a_following_gpu_that_holds_rows_back_to_undivided ()
    =
  let __context, host = scan_setup () in
  let group =
    Test_common.make_gpu_group ~__context ~partition_mode_intent:`disabled ()
  in
  let pgpu =
    card ~__context ~host ~group ~rows:true ~pci_id:"0000:01:00.0" ()
  in
  let turned_off = ref [] in
  let converged, answer = scan_cards ~turned_off ~__context ~host ignore in
  Alcotest.check refs "converged" [] converged ;
  Alcotest.check refs "turned off" [pgpu] !turned_off ;
  Alcotest.(check bool) "no error" true (Option.is_none answer)

(* Planted fault: the group arm of [`disabled] calls [turn_off] directly, not
   through the update check *)
let a_groups_disabled_on_a_following_gpu_with_rows_is_left_owed_during_an_update
    () =
  let __context, host = scan_setup () in
  let group =
    Test_common.make_gpu_group ~__context ~partition_mode_intent:`disabled ()
  in
  let (_ : API.ref_PGPU) =
    card ~__context ~host ~group ~rows:true ~pci_id:"0000:01:00.0" ()
  in
  Db.Pool.add_to_other_config ~__context
    ~self:(Helpers.get_pool ~__context)
    ~key:Xapi_globs.rolling_upgrade_in_progress ~value:"true" ;
  let turned_off = ref [] in
  let converged, answer = scan_cards ~turned_off ~__context ~host ignore in
  Alcotest.check refs "converged" [] converged ;
  Alcotest.check refs "not turned off" [] !turned_off ;
  Alcotest.(check bool) "no error" true (Option.is_none answer)

(* Planted fault: the arm for a resolved [`disabled] takes the GPU back
   whatever its group asked *)
let a_group_that_asks_nothing_leaves_a_following_gpu_without_rows_alone () =
  let __context, host = scan_setup () in
  let group = Test_common.make_gpu_group ~__context () in
  let (_ : API.ref_PGPU) =
    card ~__context ~host ~group ~pci_id:"0000:01:00.0" ()
  in
  let turned_off = ref [] in
  let converged, answer = scan_cards ~turned_off ~__context ~host ignore in
  Alcotest.check refs "converged" [] converged ;
  Alcotest.check refs "turned off" [] !turned_off ;
  Alcotest.(check bool) "no error" true (Option.is_none answer)

(* Planted fault: [resolve] gives a group's [`enabled] as [`adopted] *)
let a_groups_enabled_reaches_a_following_gpu_with_rows_made_under_adoption () =
  let __context, host = scan_setup () in
  let group =
    Test_common.make_gpu_group ~__context ~partition_mode_intent:`adopted ()
  in
  let pgpu =
    card ~__context ~host ~group ~rows:true ~pci_id:"0000:01:00.0" ()
  in
  Db.GPU_group.set_partition_mode_intent ~__context ~self:group ~value:`enabled ;
  let converged, answer = scan_cards ~__context ~host ignore in
  Alcotest.check refs "converged" [pgpu] converged ;
  Alcotest.(check bool) "no error" true (Option.is_none answer)

let the_scan_skips_a_gpu_not_bound_to_nvidia () =
  let __context, host = scan_setup () in
  let (_ : API.ref_PGPU) =
    card ~__context ~host ~driver_name:"vfio-pci" ~rows:true
      ~pci_id:"0000:01:00.0" ()
  in
  let converged, answer = scan_cards ~__context ~host ignore in
  Alcotest.check refs "converged" [] converged ;
  Alcotest.(check bool) "no error" true (Option.is_none answer)

let a_card_run_failure error = Api_errors.(Server_error (error, ["reason"]))

let is_ref a b = Int.equal (Ref.compare a b) 0

(* The answer must be this server error, compared by code and parameters *)
let check_server_error msg ~code ~params answer =
  match answer with
  | Some (Api_errors.Server_error (got_code, got_params)) ->
      Alcotest.(check string) (msg ^ ": code") code got_code ;
      Alcotest.(check (list string)) (msg ^ ": parameters") params got_params
  | Some e ->
      Alcotest.failf "%s: another exception: %s" msg (Printexc.to_string e)
  | None ->
      Alcotest.failf "%s: no exception" msg

let the_scan_answers_its_card_runs_error () =
  let __context, host = scan_setup () in
  let (_ : API.ref_PGPU) =
    card ~__context ~host ~rows:true ~pci_id:"0000:01:00.0" ()
  in
  let failure = a_card_run_failure Api_errors.operation_not_allowed in
  let _, answer = scan_cards ~__context ~host (fun _ -> raise failure) in
  check_server_error "the card run's error"
    ~code:Api_errors.operation_not_allowed ~params:["reason"] answer

let every_card_runs_before_the_scan_raises_the_first_failure () =
  let __context, host = scan_setup () in
  let cards =
    List.map
      (fun pci_id -> card ~__context ~host ~rows:true ~pci_id ())
      ["0000:01:00.0"; "0000:02:00.0"; "0000:03:00.0"]
  in
  let failing = List.filteri (fun i _ -> i <> 1) cards in
  let is_failing pgpu = List.exists (is_ref pgpu) failing in
  let failure pgpu =
    Api_errors.(Server_error (operation_not_allowed, [Ref.string_of pgpu]))
  in
  let converge pgpu = if is_failing pgpu then raise (failure pgpu) in
  let converged, answer = scan_cards ~__context ~host converge in
  Alcotest.check refs "every card ran"
    (List.sort Ref.compare cards)
    (List.sort Ref.compare converged) ;
  let first = List.find is_failing converged in
  check_server_error "the first failure is raised"
    ~code:Api_errors.operation_not_allowed
    ~params:[Ref.string_of first]
    answer

(* Planted fault: the host's version check in [converge_by_intent] is deleted *)
let a_scan_on_a_host_behind_the_newest_version_runs_no_step () =
  let __context, host = scan_setup () in
  Db.Pool.set_gpu_partitioning ~__context
    ~self:(Helpers.get_pool ~__context)
    ~value:`enabled ;
  let other = Test_common.make_host ~__context () in
  List.iter
    (fun self ->
      Test_common.set_host_version ~__context ~host:self
        ~key:Xapi_globs._platform_version "1.0.0" ;
      Test_common.set_host_version ~__context ~host:self
        ~key:Xapi_globs._xapi_version "1.0"
    )
    [host; other] ;
  Test_common.set_host_version ~__context ~host:other
    ~key:Xapi_globs._xapi_version "99.0" ;
  let (_ : API.ref_PGPU) =
    card ~__context ~host ~rows:true ~pci_id:"0000:01:00.0" ()
  in
  let turned_off = ref [] in
  let converged, answer = scan_cards ~turned_off ~__context ~host ignore in
  Alcotest.check refs "converged" [] converged ;
  Alcotest.check refs "turned off" [] !turned_off ;
  Alcotest.(check bool) "no error" true (Option.is_none answer)

let partition_refusal pgpu =
  Api_errors.(
    Server_error
      (gpu_partition_request_refused, [Ref.string_of pgpu; "reason"; "message"])
  )

let two_failing_cards ~__context ~host failure =
  List.iter
    (fun pci_id ->
      let (_ : API.ref_PGPU) = card ~__context ~host ~rows:true ~pci_id () in
      ()
    )
    ["0000:01:00.0"; "0000:02:00.0"] ;
  scan_cards ~__context ~host (fun pgpu -> raise (failure pgpu))

(* Planted fault: the first failure is always given the other cards' names *)
let a_scan_with_one_failed_card_answers_its_own_error_unchanged () =
  let __context, host = scan_setup () in
  let pgpu = card ~__context ~host ~rows:true ~pci_id:"0000:01:00.0" () in
  let _, answer =
    scan_cards ~__context ~host (fun pgpu -> raise (partition_refusal pgpu))
  in
  check_server_error "the card run's error"
    ~code:Api_errors.gpu_partition_request_refused
    ~params:[Ref.string_of pgpu; "reason"; "message"]
    answer

(* Planted fault: the others are not named *)
let a_scan_with_several_failed_cards_names_the_others_in_its_message () =
  let __context, host = scan_setup () in
  let converged, answer =
    two_failing_cards ~__context ~host partition_refusal
  in
  match converged with
  | [first; second] ->
      check_server_error "the first failure, naming the other"
        ~code:Api_errors.gpu_partition_request_refused
        ~params:
          [
            Ref.string_of first
          ; "reason"
          ; Printf.sprintf
              "message; 1 other GPU also failed: %s (see the host log)"
              (Db.PGPU.get_uuid ~__context ~self:second)
          ]
        answer
  | _ ->
      Alcotest.fail "both cards must run"

(* Planted fault: the names are added to every error *)
let a_scans_failure_that_is_not_a_gpu_partition_error_is_raised_unchanged () =
  let __context, host = scan_setup () in
  let converged, answer =
    two_failing_cards ~__context ~host (fun pgpu ->
        Api_errors.(Server_error (internal_error, [Ref.string_of pgpu]))
    )
  in
  match converged with
  | first :: _ ->
      check_server_error "the first failure, unchanged"
        ~code:Api_errors.internal_error
        ~params:[Ref.string_of first]
        answer
  | [] ->
      Alcotest.fail "no card ran"

let the_scan_answers_other_operation_in_progress_naming_the_host_when_the_hold_stays_busy
    () =
  let __context, host = scan_setup () in
  let (_ : API.ref_PGPU) =
    card ~__context ~host ~rows:true ~pci_id:"0000:01:00.0" ()
  in
  let converged, answer =
    Xapi_stdext_threads.Threadext.Mutex.execute Xapi_host.gpu_partitioning_m
      (fun () ->
        scan_cards ~timeout:Mtime.Span.(20 * ms) ~__context ~host ignore
    )
  in
  Alcotest.check refs "nothing ran" [] converged ;
  check_server_error "busy, naming the host"
    ~code:Api_errors.other_operation_in_progress
    ~params:
      [
        "host"
      ; Ref.string_of host
      ; Xapi_gpu_partition.apply_operation_type
      ; Ref.string_of Ref.null
      ]
    answer

let the_scan_waits_for_a_busy_hold_no_longer_than_its_time_left () =
  let __context, host = scan_setup () in
  let (_ : API.ref_PGPU) =
    card ~__context ~host ~rows:true ~pci_id:"0000:01:00.0" ()
  in
  let limit = Clock.Timer.start ~duration:Mtime.Span.(5 * s) in
  let converged, answer =
    Xapi_stdext_threads.Threadext.Mutex.execute Xapi_host.gpu_partitioning_m
      (fun () ->
        scan_cards ~timeout:Mtime.Span.(20 * ms) ~__context ~host ignore
    )
  in
  Alcotest.check refs "nothing ran" [] converged ;
  check_server_error "busy, naming the host"
    ~code:Api_errors.other_operation_in_progress
    ~params:
      [
        "host"
      ; Ref.string_of host
      ; Xapi_gpu_partition.apply_operation_type
      ; Ref.string_of Ref.null
      ]
    answer ;
  Alcotest.(check bool)
    "the wait ended within 5 s" false
    (Clock.Timer.has_expired limit)

let scan =
  [
    Alcotest.test_case
      "the scan converges an inherited GPU that has partition rows" `Quick
      the_scan_converges_an_inherited_gpu_that_has_partition_rows
  ; Alcotest.test_case
      "the scan leaves an inherited GPU without partition rows alone" `Quick
      the_scan_leaves_an_inherited_gpu_without_partition_rows_alone
  ; Alcotest.test_case
      "scan takes a GPU whose own request is disabled back to undivided" `Quick
      the_scan_takes_a_gpu_whose_own_request_is_disabled_back_to_undivided
  ; Alcotest.test_case
      "scan leaves an inherited GPU that resolved to disabled alone" `Quick
      the_scan_leaves_an_inherited_gpu_that_resolved_to_disabled_alone
  ; Alcotest.test_case
      "a group's disabled takes a following GPU that holds rows back to \
       undivided when it is free"
      `Quick
      a_groups_disabled_takes_a_following_gpu_that_holds_rows_back_to_undivided
  ; Alcotest.test_case
      "a group's disabled on a following GPU with rows is left owed during an \
       update"
      `Quick
      a_groups_disabled_on_a_following_gpu_with_rows_is_left_owed_during_an_update
  ; Alcotest.test_case
      "a group that asks nothing leaves a following GPU without rows alone"
      `Quick a_group_that_asks_nothing_leaves_a_following_gpu_without_rows_alone
  ; Alcotest.test_case
      "a group's enabled reaches a following GPU whose rows were made under an \
       adopted group"
      `Quick
      a_groups_enabled_reaches_a_following_gpu_with_rows_made_under_adoption
  ; Alcotest.test_case "the scan skips a GPU not bound to nvidia" `Quick
      the_scan_skips_a_gpu_not_bound_to_nvidia
  ; Alcotest.test_case "the scan answers its card run's error" `Quick
      the_scan_answers_its_card_runs_error
  ; Alcotest.test_case
      "every card runs before the scan raises the first failure" `Quick
      every_card_runs_before_the_scan_raises_the_first_failure
  ; Alcotest.test_case "a scan on a host behind the newest version runs no step"
      `Quick a_scan_on_a_host_behind_the_newest_version_runs_no_step
  ; Alcotest.test_case
      "a scan with one failed card answers its own error unchanged" `Quick
      a_scan_with_one_failed_card_answers_its_own_error_unchanged
  ; Alcotest.test_case
      "a scan with several failed cards names the others in its message" `Quick
      a_scan_with_several_failed_cards_names_the_others_in_its_message
  ; Alcotest.test_case
      "a scan's failure that is not a GPU-partition error is raised unchanged"
      `Quick
      a_scans_failure_that_is_not_a_gpu_partition_error_is_raised_unchanged
  ; Alcotest.test_case
      "the scan answers OTHER_OPERATION_IN_PROGRESS naming the host when the \
       hold stays busy"
      `Quick
      the_scan_answers_other_operation_in_progress_naming_the_host_when_the_hold_stays_busy
  ; Alcotest.test_case
      "the scan waits for a busy hold no longer than its time left" `Quick
      the_scan_waits_for_a_busy_hold_no_longer_than_its_time_left
  ]

(* The host's run of the request already stored on a card, which a move of the
   card to a group asks for *)
let reapplied ?(hold = Xapi_host.with_gpu_partitioning_hold) ~__context ~host
    pgpu =
  Xapi_host.reapply_partition_mode_intent_within ~hold ~__context ~host ~pgpu
    ~converge:(fun ~held:_ ~pgpu:_ -> ())
    ~turn_off:(fun ~held:_ ~pgpu:_ -> ())

(* Planted fault: drop the cards_bound_to_nvidia test of
   reapply_partition_mode_intent_within, so that the card is run, and its count
   of requests goes up *)
let the_hosts_run_skips_a_card_not_bound_to_the_nvidia_driver () =
  let __context, host = scan_setup () in
  let pgpu =
    card ~__context ~host ~driver_name:"vfio-pci" ~pci_id:"0000:01:00.0" ()
  in
  reapplied ~__context ~host pgpu ;
  Alcotest.(check int64)
    "requested" 0L
    (Db.PGPU.get_partition_requested ~__context ~self:pgpu)

(* Planted fault: in reapply_partition_mode_intent_within, call
   store_partition_mode_intent with the value enabled instead of
   request_partition_run, so that the stored request changes *)
let the_hosts_run_requests_the_stored_request_again_and_writes_no_request () =
  let __context, host = scan_setup () in
  let pgpu = card ~__context ~host ~pci_id:"0000:01:00.0" () in
  reapplied ~__context ~host pgpu ;
  Alcotest.(check (pair string int64))
    "request kept, requested one more" ("inherited", 1L)
    ( API.partition_mode_intent_to_string
        (Db.PGPU.get_partition_mode_intent ~__context ~self:pgpu)
    , Db.PGPU.get_partition_requested ~__context ~self:pgpu
    )

(* Planted fault: in answer_hold, answer unit for a hold that was not taken *)
let a_busy_host_answers_other_operation_in_progress_for_the_card () =
  let __context, host = scan_setup () in
  let pgpu = card ~__context ~host ~pci_id:"0000:01:00.0" () in
  match reapplied ~hold:(fun _ -> `Busy) ~__context ~host pgpu with
  | () ->
      Alcotest.fail "the busy hold answered success"
  | exception Api_errors.Server_error (code, args) ->
      Alcotest.(check (pair string (list string)))
        "busy for the card"
        (Api_errors.other_operation_in_progress, ["PGPU"; Ref.string_of pgpu])
        (code, List.filteri (fun i _ -> i < 2) args)

let host_reapply =
  [
    Alcotest.test_case
      "the host's run skips a card not bound to the nvidia driver" `Quick
      the_hosts_run_skips_a_card_not_bound_to_the_nvidia_driver
  ; Alcotest.test_case
      "the host's run requests the card's stored request again and writes no \
       request"
      `Quick
      the_hosts_run_requests_the_stored_request_again_and_writes_no_request
  ; Alcotest.test_case
      "a busy host answers OTHER_OPERATION_IN_PROGRESS for the card" `Quick
      a_busy_host_answers_other_operation_in_progress_for_the_card
  ]

(* The scan's step for the cards, naming [pgpu] or, if it is null, every card.
   [converge] stands in for the converge of one card, whether the scan or the
   host's own run for a named card makes it. Returns the cards [converge] ran for, and
   what the step raised *)
let cards_step ~pgpu ~__context ~host converge =
  let converged = ref [] in
  let converge ~held:_ ~pgpu =
    converged := pgpu :: !converged ;
    converge pgpu
  in
  let turn_off ~held:_ ~pgpu:_ = Alcotest.fail "a card was turned off" in
  let answer =
    match
      Xapi_host.apply_gpu_partitioning_to_cards ~__context ~host
        ~timeout:Mtime.Span.(5 * s)
        ~pgpu ~converge ~turn_off
    with
    | () ->
        None
    | exception e ->
        Some e
  in
  (List.rev !converged, answer)

let requested ~__context pgpu =
  Db.PGPU.get_partition_requested ~__context ~self:pgpu

(* Planted fault: apply_gpu_partitioning_to_cards runs the named card's run
   whatever [pgpu] is, so that no card is converged *)
let a_scan_without_a_gpu_converges_every_gpu_of_the_host () =
  let __context, host = scan_setup () in
  let cards =
    List.map
      (fun pci_id -> card ~__context ~host ~rows:true ~pci_id ())
      ["0000:01:00.0"; "0000:02:00.0"]
  in
  let converged, answer = cards_step ~pgpu:Ref.null ~__context ~host ignore in
  Alcotest.check refs "converged"
    (List.sort Ref.compare cards)
    (List.sort Ref.compare converged) ;
  Alcotest.(check bool) "no error" true (Option.is_none answer)

(* Planted fault: apply_gpu_partitioning_to_cards calls scan_cards also when a
   card is named, so that the other card with rows is converged and the named
   card is not run *)
let a_scan_naming_a_gpu_converges_only_that_gpu () =
  let __context, host = scan_setup () in
  let named = card ~__context ~host ~rows:true ~pci_id:"0000:01:00.0" () in
  let other = card ~__context ~host ~rows:true ~pci_id:"0000:02:00.0" () in
  let converged, answer = cards_step ~pgpu:named ~__context ~host ignore in
  Alcotest.check refs "converged only the named card" [named] converged ;
  Alcotest.(check (pair int64 int64))
    "requested: named, other" (1L, 0L)
    (requested ~__context named, requested ~__context other) ;
  Alcotest.(check bool) "no error" true (Option.is_none answer)

(* Planted fault: drop the cards_bound_to_nvidia test of
   reapply_partition_mode_intent_within, so that the card is run and its count
   of requests goes up *)
let a_scan_naming_a_gpu_not_bound_to_the_nvidia_driver_runs_nothing () =
  let __context, host = scan_setup () in
  let named =
    card ~__context ~host ~driver_name:"vfio-pci" ~rows:true
      ~pci_id:"0000:01:00.0" ()
  in
  let converged, answer = cards_step ~pgpu:named ~__context ~host ignore in
  Alcotest.check refs "converged" [] converged ;
  Alcotest.(check int64) "requested" 0L (requested ~__context named) ;
  Alcotest.(check bool) "no error" true (Option.is_none answer)

(* Planted fault: apply_gpu_partitioning_to_cards wraps the exception of the
   named card's run in INTERNAL_ERROR, or drops it *)
let a_scan_naming_a_gpu_whose_run_fails_answers_that_runs_error () =
  let __context, host = scan_setup () in
  let named = card ~__context ~host ~rows:true ~pci_id:"0000:01:00.0" () in
  let failure =
    Api_errors.Server_error
      ( Api_errors.gpu_partition_helper_unavailable
      , [Ref.string_of host; Gpu_partition_helper.card_not_read]
      )
  in
  let converged, answer =
    cards_step ~pgpu:named ~__context ~host (fun _ -> raise failure)
  in
  Alcotest.check refs "ran the named card" [named] converged ;
  Alcotest.(check int64) "requested" 1L (requested ~__context named) ;
  match answer with
  | Some (Api_errors.Server_error (code, host_arg :: reason :: _)) ->
      Alcotest.(check (list string))
        "the run's own error"
        [
          Api_errors.gpu_partition_helper_unavailable
        ; Ref.string_of host
        ; Gpu_partition_helper.card_not_read
        ]
        [code; host_arg; reason]
  | Some e ->
      Alcotest.failf "another exception: %s" (Printexc.to_string e)
  | None ->
      Alcotest.fail "no exception"

let scan_named_card =
  [
    Alcotest.test_case "a scan without a GPU converges every GPU of the host"
      `Quick a_scan_without_a_gpu_converges_every_gpu_of_the_host
  ; Alcotest.test_case "a scan naming a GPU converges only that GPU" `Quick
      a_scan_naming_a_gpu_converges_only_that_gpu
  ; Alcotest.test_case
      "a scan naming a GPU not bound to the nvidia driver runs nothing and \
       succeeds"
      `Quick a_scan_naming_a_gpu_not_bound_to_the_nvidia_driver_runs_nothing
  ; Alcotest.test_case
      "a scan naming a GPU whose run fails answers that run's error" `Quick
      a_scan_naming_a_gpu_whose_run_fails_answers_that_runs_error
  ]

(* [converge_by_intent] for [pgpu] with stub steps: gives what it answered,
   and the steps it ran. [adopt] stands in for the read of the GPU *)
let by_intent ?(adopt = ignore) ~__context ~host ~pgpu value =
  let ran = ref [] in
  let step name answer () =
    ran := name :: !ran ;
    answer
  in
  let answer =
    Xapi_host.converge_by_intent ~__context ~host ~pgpu ~value
      ~owed:(fun _ -> "owed")
      ~adopt:(fun () ->
        ran := "adopt" :: !ran ;
        adopt ()
      )
      ~converge:(step "converge" "converged")
      ~turn_off:(step "turn_off" "turned off")
      ~nothing:"nothing"
  in
  (answer, List.rev !ran)

(* Planted fault: the arm for [`adopted] is left in the group that runs
   nothing, so that the step is not run *)
let an_adopted_request_runs_the_adoption_step_and_answers_nothing () =
  let __context, host, pgpu = host_setup () in
  Alcotest.(check (pair string (list string)))
    "the answer, and the steps run" ("nothing", ["adopt"])
    (by_intent ~__context ~host ~pgpu `adopted)

(* Planted fault: only an own [`adopted] request adopts: the group's reaches
   no GPU *)
let a_gpu_that_follows_an_adopted_group_and_shows_partitions_turns_enabled () =
  let __context, host, pgpu = host_setup () in
  let group =
    Test_common.make_gpu_group ~__context ~partition_mode_intent:`adopted ()
  in
  Db.PGPU.set_GPU_group ~__context ~self:pgpu ~value:group ;
  let observation =
    Test_gpu_partition_helper.(observed ~vfs:(Some 16) [partitions])
  in
  let adopt () =
    Gpu_partition_helper.adopt_reply ~__context ~self:pgpu
      observation.Gpu_partition_helper.reply
  in
  let answer = by_intent ~adopt ~__context ~host ~pgpu `inherited in
  Alcotest.(check (triple (pair string (list string)) string (list string)))
    "the answer and steps, the GPU's own request, and its rows"
    (("nothing", ["adopt"]), "enabled", ["MIG 1g.24gb"])
    ( answer
    , API.partition_mode_intent_to_string
        (Db.PGPU.get_partition_mode_intent ~__context ~self:pgpu)
    , Test_gpu_partition_helper.profiles_of ~__context pgpu
    )

(* Planted fault: the host's read of the GPU records its partitions, as it did
   before: the GPU then holds a row, resolves [enabled] through its group,
   and is converged, not adopted, so that its own request stays [inherited] *)
let a_gpu_that_follows_an_adopted_group_is_adopted_after_the_hosts_read () =
  let __context, host, pgpu = host_setup () in
  let group =
    Test_common.make_gpu_group ~__context ~partition_mode_intent:`adopted ()
  in
  Db.PGPU.set_GPU_group ~__context ~self:pgpu ~value:group ;
  let observation =
    Test_gpu_partition_helper.(observed ~vfs:(Some 16) [partitions])
  in
  let reply = observation.Gpu_partition_helper.reply in
  (* the evaluation reads every GPU of the host before it converges them *)
  Gpu_partition_helper.record_reply ~__context ~self:pgpu reply ;
  let adopt () = Gpu_partition_helper.adopt_reply ~__context ~self:pgpu reply in
  let answer = by_intent ~adopt ~__context ~host ~pgpu `inherited in
  Alcotest.(check (triple (pair string (list string)) string (list string)))
    "the answer and steps, the GPU's own request, and its rows"
    (("nothing", ["adopt"]), "enabled", ["MIG 1g.24gb"])
    ( answer
    , API.partition_mode_intent_to_string
        (Db.PGPU.get_partition_mode_intent ~__context ~self:pgpu)
    , Test_gpu_partition_helper.profiles_of ~__context pgpu
    )

(* A GPU of the host that follows a group asking [group_request], with its own
   request [own], and [adopt]: the adoption step on a read that shows one
   partition, as the evaluation runs it *)
let adoption_setup ~group_request ~own =
  let __context, host, pgpu = host_setup () in
  let group =
    Test_common.make_gpu_group ~__context ~partition_mode_intent:group_request
      ()
  in
  Db.PGPU.set_GPU_group ~__context ~self:pgpu ~value:group ;
  Db.PGPU.set_partition_mode_intent ~__context ~self:pgpu ~value:own ;
  let reply =
    Test_gpu_partition_helper.(observed ~vfs:(Some 16) [partitions])
      .Gpu_partition_helper.reply
  in
  let adopt () = Gpu_partition_helper.adopt_reply ~__context ~self:pgpu reply in
  (__context, host, pgpu, adopt)

(* [by_intent] with the GPU's stored request, as the callers pass it; the steps
   that ran *)
let discover ~__context ~host ~pgpu ~adopt =
  snd
    (by_intent ~adopt ~__context ~host ~pgpu
       (Db.PGPU.get_partition_mode_intent ~__context ~self:pgpu)
    )

let own_request ~__context pgpu =
  API.partition_mode_intent_to_string
    (Db.PGPU.get_partition_mode_intent ~__context ~self:pgpu)

(* Planted fault: [adopt_reply] leaves the GPU's own request as it was, so
   that every discovery adopts again *)
let a_second_discovery_adopts_nothing () =
  [`adopted; `inherited]
  |> List.iter @@ fun own ->
     let __context, host, pgpu, adopt =
       adoption_setup ~group_request:`adopted ~own
     in
     let first = discover ~__context ~host ~pgpu ~adopt in
     let second = discover ~__context ~host ~pgpu ~adopt in
     Alcotest.(check (triple (list string) (list string) (list string)))
       (Printf.sprintf
          "own request %s: the steps of each discovery, and the rows"
          (API.partition_mode_intent_to_string own)
       )
       (["adopt"], ["converge"], ["MIG 1g.24gb"])
       (first, second, Test_gpu_partition_helper.profiles_of ~__context pgpu)

(* Planted fault: [resolve] gives [`adopted] for a GPU that follows an adopted
   group whatever its rows *)
let an_adopted_gpu_set_back_to_inherited_is_not_armed_again () =
  let __context, host, pgpu, adopt =
    adoption_setup ~group_request:`adopted ~own:`adopted
  in
  let (_ : string list) = discover ~__context ~host ~pgpu ~adopt in
  Db.PGPU.set_partition_mode_intent ~__context ~self:pgpu ~value:`inherited ;
  Alcotest.(check (list string))
    "the steps of the next discovery" ["converge"]
    (discover ~__context ~host ~pgpu ~adopt)

(* Planted fault: [adopt_reply] leaves the own request [adopted] and records
   the rows, so that the GPU is armed again once its rows are gone *)
let an_adopted_gpu_whose_partitions_are_destroyed_is_not_armed_again () =
  let __context, host, pgpu, adopt =
    adoption_setup ~group_request:`adopted ~own:`inherited
  in
  let (_ : string list) = discover ~__context ~host ~pgpu ~adopt in
  Db.PGPU.get_partitions ~__context ~self:pgpu
  |> List.iter (fun self -> Db.GPU_partition.destroy ~__context ~self) ;
  Alcotest.(check (pair string (list string)))
    "the own request, and the steps of the next discovery"
    ("enabled", ["converge"])
    (own_request ~__context pgpu, discover ~__context ~host ~pgpu ~adopt)

(* Planted fault: [converge_by_intent] runs the adoption step for an own
   [`disabled] request *)
let an_adopted_gpu_set_to_disabled_is_taken_back_not_adopted () =
  let __context, host, pgpu, adopt =
    adoption_setup ~group_request:`adopted ~own:`adopted
  in
  let (_ : string list) = discover ~__context ~host ~pgpu ~adopt in
  Db.PGPU.set_partition_mode_intent ~__context ~self:pgpu ~value:`disabled ;
  Alcotest.(check (list string))
    "the steps of the next discovery" ["turn_off"]
    (discover ~__context ~host ~pgpu ~adopt)

(* The behaviour as it stands, which the clearing of an own [adopted] that was
   never taken up keeps: the GPU follows its group, which still asks for
   adoption. Planted fault: [resolve] gives [`disabled] for a GPU with no rows
   that follows an adopted group *)
let a_gpu_never_adopted_and_set_back_to_inherited_follows_its_adopted_group () =
  let __context, host, pgpu, _ =
    adoption_setup ~group_request:`adopted ~own:`adopted
  in
  let nothing_shown () =
    Gpu_partition_helper.adopt_reply ~__context ~self:pgpu
      Test_gpu_partition_helper.(observed ~vfs:(Some 16) [mig_on_none_carved])
        .Gpu_partition_helper.reply
  in
  let (_ : string list) =
    discover ~__context ~host ~pgpu ~adopt:nothing_shown
  in
  Db.PGPU.set_partition_mode_intent ~__context ~self:pgpu ~value:`inherited ;
  Alcotest.(check (list string))
    "the steps of the next discovery" ["adopt"]
    (discover ~__context ~host ~pgpu ~adopt:nothing_shown)

(* Planted fault: [converge_by_intent] forgets nothing that adoption told, so
   that adoption asked for again on the same layout is refused in silence *)
let a_gpu_asked_for_adoption_again_is_told_again_why_it_is_refused () =
  Test_gpu_partition_helper.collecting_messages @@ fun sent ->
  let __context, host, pgpu, _ =
    adoption_setup ~group_request:`inherited ~own:`adopted
  in
  let adopt () =
    Gpu_partition_helper.adopt_reply ~__context ~self:pgpu
      Test_gpu_partition_helper.(observed ~vfs:(Some 16) [overlapping])
        .Gpu_partition_helper.reply
  in
  let (_ : string list) = discover ~__context ~host ~pgpu ~adopt in
  Db.PGPU.set_partition_mode_intent ~__context ~self:pgpu ~value:`disabled ;
  let (_ : string list) = discover ~__context ~host ~pgpu ~adopt in
  Db.PGPU.set_partition_mode_intent ~__context ~self:pgpu ~value:`adopted ;
  let (_ : string list) = discover ~__context ~host ~pgpu ~adopt in
  Alcotest.(check (pair string int))
    "the own request, and the messages sent" ("adopted", 2)
    (own_request ~__context pgpu, List.length !sent)

(* Planted fault: the adoption's message is sent at every discovery of an
   adopted GPU, not only at the one that adopts it *)
let each_gpu_of_an_adopted_group_is_told_once_that_it_was_adopted () =
  Test_gpu_partition_helper.collecting_messages @@ fun sent ->
  let __context, host, first = host_setup () in
  let second = Test_common.make_pgpu ~__context ~host () in
  let group =
    Test_common.make_gpu_group ~__context ~partition_mode_intent:`adopted ()
  in
  let reply =
    Test_gpu_partition_helper.(observed ~vfs:(Some 16) [partitions])
      .Gpu_partition_helper.reply
  in
  let discover_all () =
    List.iter
      (fun pgpu ->
        let adopt () =
          Gpu_partition_helper.adopt_reply ~__context ~self:pgpu reply
        in
        let (_ : string list) = discover ~__context ~host ~pgpu ~adopt in
        ()
      )
      [first; second]
  in
  List.iter
    (fun pgpu -> Db.PGPU.set_GPU_group ~__context ~self:pgpu ~value:group)
    [first; second] ;
  discover_all () ;
  discover_all () ;
  let adopted =
    List.filter_map
      (fun (name, body) ->
        if String.equal name (fst Api_messages.gpu_partitions_adopted) then
          Some body
        else
          None
      )
      !sent
  in
  let told pgpu =
    let uuid = Db.PGPU.get_uuid ~__context ~self:pgpu in
    List.length
      (List.filter
         (Astring.String.is_prefix ~affix:("GPU " ^ uuid ^ " was adopted"))
         adopted
      )
  in
  Alcotest.(check (triple int int int))
    "the adoption messages in all, and for each GPU" (2, 1, 1)
    (List.length adopted, told first, told second)

let adopting =
  [
    Alcotest.test_case
      "the converge of an adopted request runs the adoption step and answers \
       nothing"
      `Quick an_adopted_request_runs_the_adoption_step_and_answers_nothing
  ; Alcotest.test_case
      "a GPU that follows an adopted group and shows partitions turns enabled"
      `Quick
      a_gpu_that_follows_an_adopted_group_and_shows_partitions_turns_enabled
  ; Alcotest.test_case
      "a GPU that follows an adopted group is adopted after the host's read"
      `Quick a_gpu_that_follows_an_adopted_group_is_adopted_after_the_hosts_read
  ; Alcotest.test_case "a second discovery adopts nothing" `Quick
      a_second_discovery_adopts_nothing
  ; Alcotest.test_case "an adopted GPU set back to inherited is not armed again"
      `Quick an_adopted_gpu_set_back_to_inherited_is_not_armed_again
  ; Alcotest.test_case
      "an adopted GPU whose partitions are destroyed is not armed again" `Quick
      an_adopted_gpu_whose_partitions_are_destroyed_is_not_armed_again
  ; Alcotest.test_case
      "an adopted GPU set to disabled is taken back, not adopted" `Quick
      an_adopted_gpu_set_to_disabled_is_taken_back_not_adopted
  ; Alcotest.test_case
      "a GPU never adopted and set back to inherited follows its adopted group"
      `Quick
      a_gpu_never_adopted_and_set_back_to_inherited_follows_its_adopted_group
  ; Alcotest.test_case
      "a GPU asked for adoption again is told again why it is refused" `Quick
      a_gpu_asked_for_adoption_again_is_told_again_why_it_is_refused
  ; Alcotest.test_case
      "each GPU of an adopted group is told once that it was adopted" `Quick
      each_gpu_of_an_adopted_group_is_told_once_that_it_was_adopted
  ]

let test =
  converges
  @ restoring
  @ turn_offs
  @ raises
  @ gates
  @ resolves
  @ answers
  @ retries
  @ host
  @ host_disabled
  @ host_wakes
  @ adopting
  @ scan
  @ host_reapply
  @ scan_named_card
