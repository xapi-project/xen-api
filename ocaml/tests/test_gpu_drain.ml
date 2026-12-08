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

module Drain = Xapi_gpu_drain
module H = Test_gpu_partition_helper
module Wire = Gpumon_interface.Partition_helper.V1_0

let kind = function
  | Drain.Drained ->
      "drained"
  | Drain.Occupied ->
      "occupied"
  | Drain.Transient _ ->
      "transient"
  | Drain.Stuck _ ->
      "stuck"
  | Drain.Declined _ ->
      "declined"
  | Drain.Partly_done _ ->
      "partly done"
  | Drain.Reset_pending _ ->
      "reset pending"

let second_instance =
  {H.gpu_instance with Wire.Geometry.gi_id= 2; placement= {start= 1; size= 1}}

let two_instances =
  H.(
    with_geometry Wire.Geometry.Profiles_status.Ok
      (Value [gpu_instance; second_instance])
      partitions
  )

(* An observation, as a function so that its phantom types are not weak *)
let sees ?(vfs = Some 16) ?exit replies () = Ok (H.observed ?exit ~vfs replies)

let mode_off_ok () = Gpu_partition_probe.Mode_set None

let destroy_ok (_ : Drain.instance) = Gpu_partition_probe.Reported

(* The drain with each effect standing in: the verdict and what ran, in order.
   [observations] are what the successive observes give *)
let drain ?(occupied = false) ?(destroy = destroy_ok) ?(mode_off = mode_off_ok)
    observations =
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
  let verdict =
    Drain.drain_card
      ~occupied:(fun () -> occupied)
      ~observe
      ~destroy:(fun instance -> note "destroy" ; destroy instance)
      ~mode_off:(fun () -> note "mode off" ; mode_off ())
      ~record:(fun _ -> note "record")
  in
  (verdict, List.rev !calls)

let check_drain name ?occupied ?destroy ?mode_off observations ~verdict ~calls =
  Alcotest.test_case name `Quick @@ fun () ->
  let got, ran = drain ?occupied ?destroy ?mode_off observations in
  Alcotest.(check string) "verdict" verdict (kind got) ;
  Alcotest.(check (list string)) "what ran" calls ran

(* The VF count differs between the two reads of the observation *)
let contradicts () =
  let counts = ref [Some 0; Some 16] in
  let num_vfs _ =
    match !counts with
    | count :: rest ->
        counts := rest ;
        Ok count
    | [] ->
        Ok None
  in
  Ok (H.observed ~num_vfs ~vfs:None [H.partitions])

let divided = sees [H.partitions]

let undivided = sees [H.none_carved]

let refuses_in_use = Gpu_partition_probe.(Refused (In_use "a VGPU"))

let mode_refused refusal () = Gpu_partition_probe.Mode_refused refusal

let verdict_text = function
  | Drain.Transient text
  | Drain.Stuck text
  | Drain.Partly_done text
  | Drain.Reset_pending text ->
      text
  | Drain.Declined refusal ->
      Gpu_partition_probe.refusal_message refusal
  | Drain.Drained | Drain.Occupied ->
      ""

let partly_done_names_it () =
  let got, _ =
    drain
      ~destroy:(fun _ -> Gpu_partition_probe.Incomplete "its compute instance")
      [divided; divided]
  in
  Alcotest.(check string)
    "text" "the destroy is partly done: its compute instance" (verdict_text got)

let drains =
  [
    check_drain "an occupied GPU is not observed and nothing is run"
      ~occupied:true [] ~verdict:"occupied" ~calls:[]
  ; check_drain
      "a GPU that is not divided is recorded and drained, nothing is run"
      [undivided] ~verdict:"drained" ~calls:["observe"; "record"]
  ; check_drain "a GPU without SR-IOV is drained and nothing is run"
      [sees ~vfs:None [H.none_carved]]
      ~verdict:"drained" ~calls:["observe"; "record"]
  ; check_drain "a GPU that cannot be divided is drained and nothing is run"
      [sees [H.not_applicable]]
      ~verdict:"drained" ~calls:["observe"; "record"]
  ; check_drain
      "a divided GPU has its instance destroyed, then its mode turned off, \
       then is observed and recorded"
      [divided; undivided] ~verdict:"drained"
      ~calls:["observe"; "record"; "destroy"; "mode off"; "observe"; "record"]
  ; check_drain
      "every recorded instance is destroyed before the mode is turned off"
      [sees [two_instances]; undivided]
      ~verdict:"drained"
      ~calls:
        [
          "observe"
        ; "record"
        ; "destroy"
        ; "destroy"
        ; "mode off"
        ; "observe"
        ; "record"
        ]
  ; check_drain "a divided GPU with no instances has only its mode turned off"
      [
        sees ~vfs:(Some 0) [H.mig_on_none_carved]
      ; sees ~vfs:(Some 0) [H.none_carved]
      ]
      ~verdict:"drained"
      ~calls:["observe"; "record"; "mode off"; "observe"; "record"]
  ; check_drain
      "a GPU that holds partitions without VFs is held, nothing is run"
      [sees ~vfs:(Some 0) [H.partitions]]
      ~verdict:"stuck" ~calls:["observe"; "record"]
  ; check_drain "a GPU whose mode cannot be read is held, nothing is run"
      [sees ~exit:1 [H.failed (Known Library_error)]]
      ~verdict:"stuck" ~calls:["observe"; "record"]
  ; check_drain "a GPU whose partitions cannot be read is waited for"
      [
        sees ~exit:75
          [
            H.with_probe ~reason:(Value (Known In_use)) (Known Unreadable)
              H.partitions
          ]
      ]
      ~verdict:"transient" ~calls:["observe"; "record"]
  ; check_drain "a GPU whose VF count changed while it was read is waited for"
      [contradicts] ~verdict:"transient" ~calls:["observe"; "record"]
  ; check_drain "a GPU that cannot be read is waited for"
      [(fun () -> Error "the GPU could not be read: unreadable")]
      ~verdict:"transient" ~calls:["observe"]
  ; check_drain
      "a pending mode change turns the mode off again, outside any plan"
      [
        sees [H.none_carved |> H.with_mig (H.mig_mode Disabled Enabled)]
      ; undivided
      ]
      ~verdict:"drained"
      ~calls:["observe"; "record"; "mode off"; "observe"; "record"]
  ; check_drain
      "a destroy refused for a GPU in use is waited for, mode untouched"
      ~destroy:(fun _ -> refuses_in_use)
      [divided; divided] ~verdict:"transient"
      ~calls:["observe"; "record"; "destroy"; "observe"; "record"]
  ; check_drain
      "a destroy that raised is drained when the GPU read again shows it \
       drained"
      ~destroy:(fun _ -> failwith "raised")
      [divided; undivided] ~verdict:"drained"
      ~calls:["observe"; "record"; "destroy"; "observe"; "record"]
  ; check_drain "a destroy refused for the GPU lock is waited for"
      ~destroy:(fun _ -> Gpu_partition_probe.(Refused (Lock_refused "busy")))
      [divided; divided] ~verdict:"transient"
      ~calls:["observe"; "record"; "destroy"; "observe"; "record"]
  ; check_drain "a destroy whose outcome is not known is waited for"
      ~destroy:(fun _ -> Gpu_partition_probe.Unknown_outcome "no answer")
      [divided; divided] ~verdict:"transient"
      ~calls:["observe"; "record"; "destroy"; "observe"; "record"]
  ; check_drain "a destroy that is partly done holds the GPU"
      ~destroy:(fun _ -> Gpu_partition_probe.Incomplete "its compute instance")
      [divided; divided] ~verdict:"partly done"
      ~calls:["observe"; "record"; "destroy"; "observe"; "record"]
  ; Alcotest.test_case "a partly done destroy names what was done" `Quick
      partly_done_names_it
  ; check_drain "the destroys stop at the first that fails"
      ~destroy:(fun _ -> refuses_in_use)
      [sees [two_instances]; sees [two_instances]]
      ~verdict:"transient"
      ~calls:["observe"; "record"; "destroy"; "observe"; "record"]
  ; check_drain "a destroy the helper cannot run holds the GPU"
      ~destroy:(fun _ -> Gpu_partition_probe.(Refused No_write_verb))
      [divided; divided] ~verdict:"declined"
      ~calls:["observe"; "record"; "destroy"; "observe"; "record"]
  ; check_drain "a mode change refused for the GPU lock is waited for"
      ~mode_off:(mode_refused (Gpu_partition_probe.Lock_refused "busy"))
      [divided; divided] ~verdict:"transient"
      ~calls:["observe"; "record"; "destroy"; "mode off"; "observe"; "record"]
  ; check_drain "a mode change refused by the helper holds the GPU"
      ~mode_off:(mode_refused (Gpu_partition_probe.Helper_refused "no"))
      [divided; divided] ~verdict:"declined"
      ~calls:["observe"; "record"; "destroy"; "mode off"; "observe"; "record"]
  ; check_drain "a mode change that finds GPU instances holds the GPU"
      ~mode_off:(fun () -> Gpu_partition_probe.Mode_instances_present "present")
      [divided; divided] ~verdict:"stuck"
      ~calls:["observe"; "record"; "destroy"; "mode off"; "observe"; "record"]
  ; check_drain "a destroy refused for a card that is not the planned one waits"
      ~destroy:(fun _ -> Gpu_partition_probe.(Refused (Expect_mismatch "other")))
      [divided; divided] ~verdict:"transient"
      ~calls:["observe"; "record"; "destroy"; "observe"; "record"]
  ; check_drain "a destroy refused for an old driver holds the GPU"
      ~destroy:(fun _ -> Gpu_partition_probe.(Refused (Driver_too_old "1")))
      [divided; divided] ~verdict:"declined"
      ~calls:["observe"; "record"; "destroy"; "observe"; "record"]
  ; check_drain "a mode that was already off is as good as a mode set off"
      ~mode_off:(fun () -> Gpu_partition_probe.Mode_already None)
      [divided; undivided] ~verdict:"drained"
      ~calls:["observe"; "record"; "destroy"; "mode off"; "observe"; "record"]
  ; check_drain
      "a mode command that raises is an unknown outcome, then observed and \
       recorded"
      ~mode_off:(fun () -> failwith "the helper crashed")
      [divided; divided] ~verdict:"transient"
      ~calls:["observe"; "record"; "destroy"; "mode off"; "observe"; "record"]
  ; check_drain "a destroy that raises is an unknown outcome, then observed"
      ~destroy:(fun _ -> failwith "the helper crashed")
      [divided; divided] ~verdict:"transient"
      ~calls:["observe"; "record"; "destroy"; "observe"; "record"]
  ; check_drain "an observation that raises after the steps is waited for"
      [divided; (fun () -> failwith "unreadable")]
      ~verdict:"transient"
      ~calls:["observe"; "record"; "destroy"; "mode off"; "observe"]
  ; check_drain "an observation that raises is waited for"
      [(fun () -> failwith "unreadable")]
      ~verdict:"transient" ~calls:["observe"]
  ; Alcotest.test_case "a destroy that runs out of memory is not caught" `Quick
      (fun () ->
        Alcotest.check_raises "the fatal exception goes on up" Out_of_memory
          (fun () ->
            ignore
              (drain ~destroy:(fun _ -> raise Out_of_memory) [divided; divided])
        )
    )
  ; check_drain "a mode change that takes effect later is waited for"
      ~mode_off:(fun () -> Gpu_partition_probe.Mode_pending "later")
      [divided; divided] ~verdict:"reset pending"
      ~calls:["observe"; "record"; "destroy"; "mode off"; "observe"; "record"]
  ; check_drain "a mode change whose outcome is not known is waited for"
      ~mode_off:(fun () -> Gpu_partition_probe.Mode_unknown "no answer")
      [divided; divided] ~verdict:"transient"
      ~calls:["observe"; "record"; "destroy"; "mode off"; "observe"; "record"]
  ; check_drain "a GPU that is still divided after both steps is waited for"
      [divided; divided] ~verdict:"transient"
      ~calls:["observe"; "record"; "destroy"; "mode off"; "observe"; "record"]
  ; check_drain "a GPU that cannot be read after the steps is waited for"
      [divided; (fun () -> Error "unreadable")]
      ~verdict:"transient"
      ~calls:["observe"; "record"; "destroy"; "mode off"; "observe"]
  ]

let card = Ref.of_string "pgpu-a"

let other_card = Ref.of_string "pgpu-b"

let cap = 3

let settles name verdicts expected =
  Alcotest.test_case name `Quick @@ fun () ->
  let attempts = Drain.new_attempts () in
  let name_of = function
    | Drain.Done ->
        "done"
    | Drain.Wait _ ->
        "wait"
    | Drain.Held _ ->
        "held"
  in
  List.map (fun v -> Drain.settle ~cap attempts ~card v |> name_of) verdicts
  |> Alcotest.(check (list string)) "outcomes" expected

let busy = Drain.Transient "busy"

let settling =
  [
    settles "transient passes wait until the cap, then the GPU is held"
      [busy; busy; busy] ["wait"; "wait"; "held"]
  ; settles "after the cap the count starts again" [busy; busy; busy; busy]
      ["wait"; "wait"; "held"; "wait"]
  ; settles "a drained pass resets the count"
      [busy; busy; Drain.Drained; busy; busy]
      ["wait"; "wait"; "done"; "wait"; "wait"]
  ; Alcotest.test_case "a new leave counts again from none" `Quick (fun () ->
        let attempts = Drain.new_attempts () in
        let pass () = Drain.settle ~cap attempts ~card busy in
        ignore (pass ()) ;
        ignore (pass ()) ;
        Drain.reset_attempts attempts ;
        match pass () with
        | Drain.Wait _ ->
            ()
        | Drain.Done | Drain.Held _ ->
            Alcotest.fail "the passes of the earlier leave were counted"
    )
  ; settles "an occupied GPU resets the count"
      [busy; busy; Drain.Occupied; busy; busy]
      ["wait"; "wait"; "held"; "wait"; "wait"]
  ; settles "a stuck GPU is held at once" [Drain.Stuck "broken"] ["held"]
  ; settles "an occupied GPU is held at once" [Drain.Occupied] ["held"]
  ; settles "a declined GPU is held at once"
      [Drain.Declined Gpu_partition_probe.No_write_verb]
      ["held"]
  ; settles "a partly done GPU is held at once" [Drain.Partly_done "x"] ["held"]
  ; settles "a GPU whose mode turns off at a reset waits like a transient one"
      [
        Drain.Reset_pending "r"; Drain.Reset_pending "r"; Drain.Reset_pending "r"
      ]
      ["wait"; "wait"; "held"]
  ; settles "a stuck pass resets the count"
      [busy; busy; Drain.Stuck "broken"; busy]
      ["wait"; "wait"; "held"; "wait"]
  ; Alcotest.test_case "each GPU has its own count" `Quick (fun () ->
        let attempts = Drain.new_attempts () in
        let pass card = Drain.settle ~cap attempts ~card busy in
        ignore (pass card) ;
        ignore (pass card) ;
        match pass other_card with
        | Drain.Wait _ ->
            ()
        | Drain.Done | Drain.Held _ ->
            Alcotest.fail "another GPU's passes were counted"
    )
  ]

let test_card_occupied ~name setup expected =
  Alcotest.test_case name `Quick @@ fun () ->
  let __context = Test_common.make_test_database () in
  let host = Test_common.make_host ~__context () in
  let card = Test_common.make_pgpu ~__context ~host () in
  setup ~__context ~card ;
  Alcotest.(check bool)
    "occupied" expected
    (Drain.card_occupied ~__context ~card)

let occupancy =
  [
    test_card_occupied ~name:"a GPU with no VGPU is not occupied"
      (fun ~__context:_ ~card:_ -> ())
      false
  ; test_card_occupied ~name:"a GPU with a resident VGPU is occupied"
      (fun ~__context ~card ->
        ignore (Test_common.make_vgpu ~__context ~resident_on:card ())
      )
      true
  ; test_card_occupied ~name:"a GPU with a VGPU scheduled on it is occupied"
      (fun ~__context ~card ->
        ignore
          (Test_common.make_vgpu ~__context ~scheduled_to_be_resident_on:card ())
      )
      true
  ; test_card_occupied ~name:"a VGPU on another GPU does not occupy it"
      (fun ~__context ~card:_ ->
        let other = Test_common.make_pgpu ~__context () in
        ignore (Test_common.make_vgpu ~__context ~resident_on:other ())
      )
      false
  ]

let occupied_through_row ~state ~shown_only () =
  let __context = Test_common.make_test_database () in
  let host = Test_common.make_host ~__context () in
  let card = Test_common.make_pgpu ~__context ~host () in
  let partition =
    Test_common.make_gpu_partition ~__context ~pGPU:card ~state ()
  in
  ignore (Test_common.make_vgpu ~__context ~resident_on_partition:partition ()) ;
  if shown_only then
    Drain.card_occupied_by_shown_rows ~__context ~card
  else
    Drain.card_occupied ~__context ~card

let rows_not_shown =
  [
    Alcotest.test_case
      "a VGPU bound only to a row that the read did not show does not occupy"
      `Quick (fun () ->
        Alcotest.(check bool)
          "occupied" false
          (occupied_through_row ~state:`pending ~shown_only:true ())
    )
  ; Alcotest.test_case "a VGPU bound to a row that the read shows occupies"
      `Quick (fun () ->
        Alcotest.(check bool)
          "occupied" true
          (occupied_through_row ~state:`present ~shown_only:true ())
    )
  ; Alcotest.test_case "a VGPU bound to a row that is being destroyed occupies"
      `Quick (fun () ->
        Alcotest.(check bool)
          "occupied" true
          (occupied_through_row ~state:`destroying ~shown_only:true ())
    )
  ; Alcotest.test_case
      "the check that counts every row still counts a row not shown" `Quick
      (fun () ->
        Alcotest.(check bool)
          "occupied" true
          (occupied_through_row ~state:`pending ~shown_only:false ())
    )
  ]

let test_record_pending_disable () =
  let __context = Test_common.make_test_database () in
  let host = Test_common.make_host ~__context () in
  let card = Test_common.make_pgpu ~__context ~host () in
  let reply =
    H.observed ~vfs:(Some 16)
      [H.mig_on_none_carved |> H.with_mig (H.mig_mode Enabled Disabled)]
  in
  Drain.record ~__context ~card reply.Gpu_partition_helper.reply ;
  Alcotest.(check string)
    "partition_mode, from the re-read and not from the verb's message"
    "disable_on_reboot"
    (API.partition_mode_to_string
       (Db.PGPU.get_partition_mode ~__context ~self:card)
    )

let test_partition_occupant () =
  let __context = Test_common.make_test_database () in
  let host = Test_common.make_host ~__context () in
  let card = Test_common.make_pgpu ~__context ~host () in
  let partition = Test_common.make_gpu_partition ~__context ~pGPU:card () in
  Alcotest.(check bool)
    "a partition with no VGPU does not occupy the card" false
    (Drain.card_occupied ~__context ~card) ;
  ignore (Test_common.make_vgpu ~__context ~resident_on_partition:partition ()) ;
  Alcotest.(check bool)
    "a VGPU bound to one of its partitions occupies the card" true
    (Drain.card_occupied ~__context ~card)

(* An occupied GPU of a leaving host is waited for: its VM may not be recorded
   on the new host yet *)
let leaving_host_waits_for_an_occupied_gpu () =
  let attempts = Drain.new_attempts () in
  let card = Ref.make () in
  let waits =
    Option.to_list
      (Drain.leave_wait Drain.Occupied
         (Drain.settle ~cap:3 attempts ~card Drain.Occupied)
      )
  in
  Alcotest.(check string)
    "next" "retry a VGPU uses it"
    ( match Drain.next ~left:[card] ~waits with
    | Drain.Retry_for why ->
        "retry " ^ why
    | Drain.Release ->
        "release"
    | Drain.Hold_left ->
        "hold"
    )

let next_case name ~left ~waits expected =
  Alcotest.test_case name `Quick (fun () ->
      let got =
        match Drain.next ~left ~waits with
        | Drain.Release ->
            "release"
        | Drain.Retry_for why ->
            "retry " ^ why
        | Drain.Hold_left ->
            "hold"
      in
      Alcotest.(check string) "next" expected got
  )

let nexts =
  [
    next_case "a leave with no GPU left is released" ~left:[] ~waits:["busy"]
      "release"
  ; next_case "a leave with GPUs left that wait is retried, with the reasons"
      ~left:[1] ~waits:["busy"; "late"] "retry busy; late"
  ; next_case "a leave with GPUs left and none waiting is held" ~left:[1]
      ~waits:[] "hold"
  ; Alcotest.test_case "an occupied GPU of a leaving host is waited for" `Quick
      leaving_host_waits_for_an_occupied_gpu
  ]

let recording =
  [
    Alcotest.test_case
      "a pending disable is recorded as disable_on_reboot from the re-read"
      `Quick test_record_pending_disable
  ]

let occupancy =
  occupancy
  @ [
      Alcotest.test_case "a partition's VGPU occupies its card" `Quick
        test_partition_occupant
    ]

let test = drains @ recording @ nexts @ settling @ occupancy @ rows_not_shown
