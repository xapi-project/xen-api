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

let open_gate () =
  C.Gate.make ~wanted:(Ok ()) ~status:`active ~bound_to_nvidia:true

(* An observation, as a function so that its phantom types are not weak *)
let sees ?(vfs = Some 16) replies () = Ok (H.observed ~vfs replies)

let undivided = sees [H.none_carved]

let divided = sees [H.partitions]

let mode_on_ok () = Probe.Mode_set None

(* The converge with each effect standing in: the answer and what ran, in
   order. [observations] are what the successive observes give *)
let converge ?(gate = open_gate) ?(occupied = false) ?(mode_on = mode_on_ok)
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
  let answer =
    C.converge_card ~gate
      ~occupied:(fun () -> occupied)
      ~observe
      ~mode_on:(fun () -> note "mode on" ; mode_on ())
      ~record:(fun _ -> note "record")
  in
  (answer, List.rev !calls)

let case name ?gate ?occupied ?mode_on observations ~answer ~calls =
  Alcotest.test_case name `Quick @@ fun () ->
  let got, ran = converge ?gate ?occupied ?mode_on observations in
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
  ; case "a GPU with MIG on needs nothing, busy or not" ~occupied:true [divided]
      ~answer:"done" ~calls:observe_record
  ; case "a GPU with VFs down is owed until the VFs are up"
      [sees ~vfs:(Some 0) [H.none_carved]]
      ~answer:"owed: the GPU's VFs are not enabled" ~calls:observe_record
  ; case "a GPU that shows partitions with no VFs is refused"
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
         upgrade the host driver to 595.80 or later; a later xe pgpu-scan or \
         the host's next start applies it"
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
  ; case
      "a mode command that raised is read again and recorded, not let through"
      ~mode_on:(fun () -> failwith "raised")
      [undivided; undivided] ~answer:"failed: incomplete, read true"
      ~calls:turned_on
  ; case "a driver below the floor with no version reported omits it"
      ~mode_on:(fun () -> Probe.(Mode_refused (Driver_too_old "")))
      [undivided]
      ~answer:
        "owed: the host driver is too old to change the GPU's mode: upgrade \
         the host driver to 595.80 or later; a later xe pgpu-scan or the \
         host's next start applies it"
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

let resolve_case name ~has_rows value expected =
  Alcotest.test_case name `Quick @@ fun () ->
  Alcotest.(check string)
    "resolved" expected
    (API.partition_mode_intent_to_string
       (C.resolve ~has_rows:(fun () -> has_rows) value)
    )

let resolves =
  [
    resolve_case "a GPU's own value wins" ~has_rows:false `disabled "disabled"
  ; resolve_case
      "an inherited value resolves to enabled while the GPU holds rows"
      ~has_rows:true `inherited "enabled"
  ; resolve_case "an inherited value with no rows resolves to disabled"
      ~has_rows:false `inherited "disabled"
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
  ; writes_nothing "a GPU with VFs down writes nothing" (C.Owed C.Vfs_not_up)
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
  ; retries_after (C.Failed (C.Not_read "m")) 1
      "a run whose GPU cannot be read queues the host's re-read"
  ; retries_after (C.Failed (C.Refused Gpu.Gpu_partition_order.Not_divisible)) 0
      "a refused run queues no re-read"
  ; retries_after (C.Failed (C.Step_declined (Probe.Helper_refused "no"))) 0
      "a declined step queues no re-read"
  ; retries_after (C.Owed C.Occupied) 0 "an owed run queues no re-read"
  ; retries_after C.Done 0 "a good run queues no re-read"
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
  ]

let test = converges @ gates @ resolves @ answers @ retries @ host
