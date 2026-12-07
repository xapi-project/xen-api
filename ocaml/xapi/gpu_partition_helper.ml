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

module D = Debug.Make (struct let name = __MODULE__ end)

let page_size = 65536

(* How long a read waits for the host GPU lock: past one VF enable or disable
   by NVIDIA's sriov-manage, which took 5.4-5.9 s on dom0 *)
let lock_timeout = Mtime.Span.(10 * s)

(* The helper's own deadline is its wait for the GPU lock, then 4 s for the
   read and 1 s for its exit; xapi waits a second longer, so that the helper
   answers first *)
let timeout = Mtime.Span.(add lock_timeout (6 * s))

(* A mode change may reset the card: the helper allows it 15 s after the lock
   is held (the lab measured 1.64 s for the library call on an Ampere card, and
   2.86 s with the reads around it), so xapi waits the lock, that, and the same
   second each way. The create command has the same budget. Used when the
   helper's version reply lists no maximum duration for the command *)
let mode_timeout = Mtime.Span.(add lock_timeout (17 * s))

(* A listed maximum duration longer than this is not believed *)
let longest_listed_ms = 60_000

(* xapi's wait for a command that changes the card for long: the lock wait, the
   helper's listed maximum, and 2 s, so that the helper answers first; the
   fixed wait when the maximum is not listed or is not believable *)
let call_timeout ~command = function
  | Some listed when listed > 0 && listed <= longest_listed_ms ->
      Mtime.Span.(add lock_timeout (add (listed * ms) (2 * s)))
  | (Some _ | None) as listed ->
      D.warn
        "the helper lists max_duration_ms %s for the %s command; using %.0f s"
        (Option.fold ~none:"none" ~some:string_of_int listed)
        command
        (Mtime.Span.to_float_ns mode_timeout /. 1e9) ;
      mode_timeout

let run_helper_within ~timeout args =
  match
    Helpers.call_script ~log_output:On_failure ~timeout
      !Xapi_globs.gpu_partition_helper
      args
  with
  | stdout ->
      Ok Gpu_partition_probe.{exit= Some 0; stdout}
  | exception Unix.Unix_error ((ENOENT | ENOTDIR), "access", _) ->
      Error Gpu_partition_probe.Helper_absent
  | exception Unix.Unix_error (_, "access", _) ->
      Error Helper_not_executable
  | exception Forkhelpers.Spawn_internal_error (_, stdout, WEXITED n) ->
      Ok {exit= Some n; stdout}
  | exception
      Forkhelpers.Spawn_internal_error (_, stdout, (WSIGNALED _ | WSTOPPED _))
    ->
      Ok {exit= None; stdout}
  | exception Forkhelpers.Subprocess_timeout ->
      Error Caller_timeout

let run_helper = run_helper_within ~timeout

(* Always passed; without a lock file the helper takes no lock *)
let no_lock_args = ["--lock-timeout=0"]

let read_card ~run ~lock_args bdf =
  let request = Gpu_partition_probe.request ~page_size bdf in
  Gpu_partition_probe.decode request
    (run (Gpu_partition_probe.helper_args request @ lock_args))

(* The helper takes the host GPU lock itself, shared. A lock object that the
   helper finds unsafe is repaired once; a lock that is not engaged runs no
   helper, as a helper given no lock file would read unlocked *)
let read_card_locked ~lock ~run bdf =
  let last = ref None in
  let read ~lock_args =
    let reply = read_card ~run ~lock_args bdf in
    last := Some reply ;
    match reply.Gpu_partition_probe.probe with
    | Unreadable {reason= Helper (Known Lock_timeout); _} ->
        Error `Lock_timeout
    | Unreadable {reason= Helper (Known Lock_unsafe); _} ->
        Error `Lock_unsafe
    | Partitions _ | None_carved _ | Unreadable _ | Not_applicable ->
        Ok reply
  in
  let card = Gpu_lock.Read (Xcp_pci.address_of_string bdf) in
  (* the delegate runs first, so that [last] holds the helper's last reply *)
  let outcome = Gpu_lock.delegate lock card ~timeout:lock_timeout read in
  match (outcome, !last) with
  | Ok reply, _ | Error (_ : Gpu_lock.refusal), Some reply ->
      reply
  | Error refusal, None ->
      raise (Gpu_lock.Refused refusal)

(* The helper takes the host GPU lock itself, exclusive, for the one verb that
   removes the partition. Before that, its version reply says whether it has
   the verb and the driver is new enough, which reads no card and takes no
   lock. A lock that cannot be got, or is not engaged, is a refusal: nothing
   ran *)
let destroy_instance_locked ~lock ~run bdf ~profile_id ~start =
  let open Gpu_partition_probe in
  match check_write_verb (run (version_args @ no_lock_args)) with
  | Error refusal ->
      Refused refusal
  | Ok () -> (
      let destroy ~lock_args =
        decode_destroy (run (destroy_args ~bdf ~profile_id ~start @ lock_args))
      in
      let card = Gpu_lock.Destroy_instance (Xcp_pci.address_of_string bdf) in
      match Gpu_lock.delegate lock card ~timeout:lock_timeout destroy with
      | Ok outcome ->
          outcome
      | Error refusal ->
          Refused (Lock_refused (Gpu_lock.describe refusal))
    )

(* As [destroy_instance_locked], for the command that sets the card's MIG
   mode. A lock that cannot be got, or is not engaged, is a refusal: nothing
   ran *)
let set_mig_mode_locked ~lock ~run bdf ~enable =
  let open Gpu_partition_probe in
  match
    check_verb_budget ~command:mode_command
      (run ~timeout (version_args @ no_lock_args))
  with
  | Error refusal ->
      Mode_refused refusal
  | Ok listed -> (
      let timeout = call_timeout ~command:mode_command listed in
      let set ~lock_args =
        decode_mode (run ~timeout (mode_args ~bdf ~enable @ lock_args))
      in
      let card = Gpu_lock.Set_mig_mode (Xcp_pci.address_of_string bdf) in
      match Gpu_lock.delegate lock card ~timeout:lock_timeout set with
      | Ok outcome ->
          outcome
      | Error refusal ->
          Mode_refused (Lock_refused (Gpu_lock.describe refusal))
    )

(* As [set_mig_mode_locked], for the command that creates the GPU instance of
   each (profile id, placement start) pair. A lock that cannot be got, or is
   not engaged, is a refusal: nothing ran *)
let create_instances_locked ~lock ~run bdf ~instances =
  let open Gpu_partition_probe in
  match
    check_verb_budget ~command:create_command
      (run ~timeout (version_args @ no_lock_args))
  with
  | Error refusal ->
      Create_refused refusal
  | Ok listed -> (
      let timeout = call_timeout ~command:create_command listed in
      let create ~lock_args =
        decode_create (run ~timeout (create_args ~bdf ~instances @ lock_args))
      in
      let card = Gpu_lock.Create_instances (Xcp_pci.address_of_string bdf) in
      match Gpu_lock.delegate lock card ~timeout:lock_timeout create with
      | Ok outcome ->
          outcome
      | Error refusal ->
          Create_refused (Lock_refused (Gpu_lock.describe refusal))
    )

(* Whether the helper lists the create command and the driver allows it, which
   its version reply says with the GPU's MIG mode off, reading no card and
   taking no lock *)
let check_create_offered ~run =
  Gpu_partition_probe.(
    check_verb ~command:create_command
      (run ~timeout (version_args @ no_lock_args))
  )

let card_not_read = "card_not_read"

let cards_bound_to_nvidia ~__context ~host =
  Xapi_pgpu.nvidia_cards ~__context ~host
  |> List.filter (fun (_, pci) -> pci.API.pCI_driver_name = "nvidia")

(* The request that the GPU follows now, with [inherited] given its meaning *)
let resolved_request ~__context ~self =
  Xapi_partition_mode_intent.resolve
    ~has_rows:(fun () ->
      Xapi_partition_mode_intent.holds_rows ~__context ~pgpu:self
    )
    ~group:(fun () -> Xapi_partition_mode_intent.group_request ~__context ~self)
    (Db.PGPU.get_partition_mode_intent ~__context ~self)

(* Whether a read's new partitions become rows: only on a GPU that follows
   [enabled], so that a GPU divided by hand gets no row until its
   administrator asks for one. A GPU that follows [adopted] gets its rows from
   its adoption step only, which sets its own request to [enabled] first: a
   read that recorded them would adopt a layout in part, or take a GPU that
   follows an adopted group out of adoption, as its first row resolves it to
   [enabled]. Every write that records a card's partitions asks this. A destroy
   that withholds a partition does not alert: the next read of the card does,
   once *)
let new_rows_of : _ -> Xapi_gpu_partition_reconcile.new_rows = function
  | `enabled ->
      `Record
  | `adopted | `disabled | `not_checked | `delegated ->
      `Withhold

let new_rows_for ~__context ~self =
  new_rows_of (resolved_request ~__context ~self)

(* The xe command that sets a GPU's request *)
let set_request_command ~uuid request =
  Printf.sprintf "xe pgpu-param-set uuid=%s partition-mode-intent=%s" uuid
    (API.partition_mode_intent_to_string request)

(* What the alert says to do, by the GPU's own request. A GPU that holds
   partition rows is not offered [adopted]: setting it is refused *)
let next_step_of ~uuid ~holds_rows : API.partition_mode_intent -> string =
  let command = set_request_command ~uuid in
  let or_adopted what =
    if holds_rows then
      ""
    else
      Printf.sprintf ". Or set it to adopted, which %s: %s" what
        (command `adopted)
  in
  function
  | `disabled ->
      Printf.sprintf
        "The GPU's request is disabled: its hand-made partitions are not \
         recorded, and it is taken back to undivided when it is free. To keep \
         them, set its request to enabled: %s%s"
        (command `enabled)
        (or_adopted "takes them over as they are")
  | `adopted ->
      Printf.sprintf
        "To record the hand-made partitions, set the GPU's request to enabled: \
         %s"
        (command `enabled)
  | `inherited | `enabled | `not_checked | `delegated ->
      Printf.sprintf
        "To record the hand-made partitions, set the GPU's request to enabled: \
         %s%s"
        (command `enabled)
        (or_adopted "takes over the partitions the GPU shows")

(* Sends an alert; tests replace it *)
let send_alert = ref Xapi_alert.add

(* The request and the partitions that each GPU's last alert told of. A read
   that withholds the same partitions under the same request sends nothing; a
   read that withholds none, or another request, forgets what was told. Taken
   by callers that hold the host's partitioning lock, and by its own mutex *)
let told : (API.ref_PGPU, API.partition_mode_intent * string list) Hashtbl.t =
  Hashtbl.create 16

let told_m = Mutex.create ()

let same_as_told ~request ~names = function
  | Some (told_request, told_names) ->
      String.equal
        (API.partition_mode_intent_to_string told_request)
        (API.partition_mode_intent_to_string request)
      && List.equal String.equal told_names names
  | None ->
      false

let tell_not_recorded ~__context ~self ~request withheld =
  let names =
    List.sort String.compare
      (List.map Xapi_gpu_partition_reconcile.string_of_instance withheld)
  in
  let to_tell =
    Xapi_stdext_threads.Threadext.Mutex.execute told_m (fun () ->
        match names with
        | [] ->
            Hashtbl.remove told self ; false
        | _ :: _ ->
            not (same_as_told ~request ~names (Hashtbl.find_opt told self))
    )
  in
  if to_tell then (
    let uuid = Db.PGPU.get_uuid ~__context ~self in
    (* There is no alert class for a GPU: the alert is on its host, and the
       body names the GPU *)
    let host = Db.PGPU.get_host ~__context ~self in
    !send_alert ~msg:Api_messages.gpu_partitions_not_recorded ~cls:`Host
      ~obj_uuid:(Db.Host.get_uuid ~__context ~self:host)
      ~body:
        (Printf.sprintf
           "GPU %s holds partitions that no GPU partition records: %s. %s" uuid
           (String.concat "; " names)
           (next_step_of ~uuid
              ~holds_rows:
                (Xapi_partition_mode_intent.holds_rows ~__context ~pgpu:self)
              request
           )
        ) ;
    (* Remembered only once the alert is sent: a send that failed is tried
       again at the next read *)
    Xapi_stdext_threads.Threadext.Mutex.execute told_m (fun () ->
        Hashtbl.replace told self (request, names)
    )
  )

(* Why each GPU's last adoption was refused, as its message told. A GPU whose
   read refuses adoption for the same reason sends nothing. A read that adopts,
   or has nothing to adopt, forgets it, and so does a read or a converge of the
   GPU under another request, so that asking for adoption again tells again.
   Taken by callers that hold the host's partitioning lock, and by [told_m] *)
let told_not_adopted : (API.ref_PGPU, string) Hashtbl.t = Hashtbl.create 16

let forget_not_adopted ~self =
  Xapi_stdext_threads.Threadext.Mutex.execute told_m (fun () ->
      Hashtbl.remove told_not_adopted self
  )

(* Makes the GPU owe a run of its request, unless it owes one already: the
   evaluation that read the GPU converges the GPUs that owe one after its
   reads *)
let ask_for_a_run ~__context ~self =
  let requested = Db.PGPU.get_partition_requested ~__context ~self in
  if
    Int64.compare requested (Db.PGPU.get_partition_applied ~__context ~self)
    <= 0
  then
    Db.PGPU.set_partition_requested ~__context ~self
      ~value:(Int64.succ requested)

let record_probe ~__context ~self probe =
  Xapi_pgpu.update_partition_mode ~__context ~self
    (Gpu_partition_probe.axes probe) ;
  try
    let request = Db.PGPU.get_partition_mode_intent ~__context ~self in
    let resolved = resolved_request ~__context ~self in
    let new_rows = new_rows_of resolved in
    (* A GPU that follows [adopted] and shows partitions to take over is left
       to its adoption step, which tells what it does: the GPU is made to owe
       a run, so that the evaluation that read it adopts it after its reads.
       An alert here would ask for the [enabled] that adoption sets *)
    let withheld =
      match resolved with
      | `enabled ->
          forget_not_adopted ~self ; []
      | `adopted ->
          if
            Xapi_gpu_partition_reconcile.unrecorded ~__context ~self probe <> []
          then
            ask_for_a_run ~__context ~self ;
          []
      | `disabled | `not_checked | `delegated ->
          forget_not_adopted ~self ;
          Xapi_gpu_partition_reconcile.unrecorded ~__context ~self probe
    in
    Xapi_gpu_partition_reconcile.apply_manual ~new_rows ~__context ~self probe ;
    tell_not_recorded ~__context ~self ~request withheld
  with e ->
    D.log_backtrace e ;
    D.warn "%s: GPU %s: recording its partitions failed: %s" __FUNCTION__
      (Ref.string_of self) (Printexc.to_string e)

(* The names of the profiles that the card's catalogue lists, and of those it
   can still make now. A catalogue is read with the MIG mode on or off, but
   only a divided card has instances to count: while the mode is off, nothing
   can be made yet. [None] when the reply holds no catalogue, so that a read
   that failed leaves the stored sets as they were *)
let profile_sets (reply : Gpu_partition_probe.reply) =
  let module Geometry = Gpumon_interface.Partition_helper.V1_0.Geometry in
  match Gpu_partition_probe.(ask Catalogue reply) with
  | None ->
      None
  | Some profiles -> (
      let names keep =
        List.filter keep profiles
        |> List.map (fun (p : Geometry.profile) -> p.name)
        |> List.sort_uniq String.compare
      in
      let remaining_now (p : Geometry.profile) =
        match p.remaining with
        | Value remaining ->
            remaining > 0
        | Null ->
            false
      in
      match reply.probe with
      | Partitions {mode; _} | None_carved {mode} ->
          let divided = Gpu.Partition_mode.((axis_of_mode mode).enabled) in
          Some
            ( names (fun _ -> true)
            , if divided then
                names remaining_now
              else
                []
            )
      | Unreadable _ | Not_applicable ->
          None
    )

(* Stores the card's two sets of profile names, writing only the one that
   changed, to spare the events of a set that a read leaves as it was *)
let record_profile_sets ~__context ~self reply =
  let store ~get ~set names =
    if
      not
        (List.equal String.equal
           (List.sort_uniq String.compare (get ~__context ~self))
           names
        )
    then
      set ~__context ~self ~value:names
  in
  try
    Option.iter
      (fun (supported, remaining) ->
        store ~get:Db.PGPU.get_supported_partition_profiles
          ~set:Db.PGPU.set_supported_partition_profiles supported ;
        store ~get:Db.PGPU.get_remaining_partition_profiles
          ~set:Db.PGPU.set_remaining_partition_profiles remaining
      )
      (profile_sets reply)
  with e ->
    D.log_backtrace e ;
    D.warn "%s: GPU %s: recording its profile sets failed: %s" __FUNCTION__
      (Ref.string_of self) (Printexc.to_string e)

(* What a good read of one GPU records: its mode, its rows and its sets *)
let record_reply ~__context ~self (reply : Gpu_partition_probe.reply) =
  record_probe ~__context ~self reply.probe ;
  record_profile_sets ~__context ~self reply

(* The vGPU types' profile ids that a read gives are recorded apart from its
   partitions, and a failure there costs only them *)
let record_type_profiles ~__context reply =
  try
    Xapi_gpu_partition_reconcile.apply_type_profiles ~__context
      (Gpu_partition_probe.ask Gpu_partition_probe.Type_profiles reply)
  with e ->
    D.log_backtrace e ;
    D.warn "%s: recording the vGPU types' profile ids failed: %s" __FUNCTION__
      (Printexc.to_string e)

(* A GPU whose read waited for the GPU lock in vain was not read: nothing is
   written for it, and the other GPUs are still read. After a host-wide
   failure, the GPUs not yet read get its reason without a read; not its mode,
   which was read on the GPU that failed. Returns the GPUs not read *)
let read_cards ~__context ~read_card cards =
  let read (host_wide, unread) (self, pci) =
    let bdf = pci.API.pCI_pci_id in
    let reply, answer =
      match host_wide with
      | Some reason ->
          (None, Gpu_partition_probe.Unreadable {mode= None; reason})
      | None -> (
        (* Any exception, even one before the helper runs, costs only this
           GPU; the warning names it *)
        try
          let reply = read_card bdf in
          (Some reply, reply.Gpu_partition_probe.probe)
        with e ->
          D.log_backtrace e ;
          D.warn "%s: GPU %s: %s" __FUNCTION__ bdf (Printexc.to_string e) ;
          (None, Unreadable {mode= None; reason= Xapi Helper_crashed})
      )
    in
    match (answer, host_wide) with
    | Unreadable {reason= Helper (Known Lock_timeout); _}, None ->
        D.info "%s: GPU %s: not read, the GPU lock stayed busy" __FUNCTION__ bdf ;
        (host_wide, self :: unread)
    | _ ->
        record_probe ~__context ~self answer ;
        Option.iter (record_profile_sets ~__context ~self) reply ;
        Option.iter (record_type_profiles ~__context) reply ;
        D.info "%s: GPU %s: partition_mode %s%s" __FUNCTION__ bdf
          (API.partition_mode_to_string
             (Db.PGPU.get_partition_mode ~__context ~self)
          )
          ( match (answer, host_wide) with
          | Unreadable {reason; _}, None ->
              ", unreadable: " ^ Gpu_partition_probe.string_of_reason reason
          | Unreadable {reason; _}, Some _ ->
              ", not read: " ^ Gpu_partition_probe.string_of_reason reason
          | (Partitions _ | None_carved _ | Not_applicable), (None | Some _) ->
              ""
          ) ;
        let host_wide =
          match answer with
          | Unreadable {reason; _} when Gpu_partition_probe.host_wide reason ->
              Some reason
          | Unreadable _ | Partitions _ | None_carved _ | Not_applicable ->
              host_wide
        in
        (host_wide, unread)
  in
  List.fold_left read (None, []) cards |> snd |> List.rev

(* Writes nothing before the reads, so that a leaving host's GPUs that reads
   proved clean stay so *)
let read_cards_of_host ~__context ~host ~read_card =
  read_cards ~__context ~read_card (cards_bound_to_nvidia ~__context ~host)

let read_cards_at_start ~__context ~host ~read_card =
  let cards = cards_bound_to_nvidia ~__context ~host in
  Db.Host.get_PGPUs ~__context ~self:host
  |> List.iter (fun self ->
      if not (List.mem_assoc self cards) then
        Xapi_pgpu.set_not_checked ~__context ~self
  ) ;
  read_cards ~__context ~read_card cards

type ('c, 'd) observation = {
    reply: Gpu_partition_probe.reply
  ; state:
      ( ('c, 'd) Gpu.Gpu_partition_order.observed
      , Gpu.Gpu_partition_order.refusal
      )
      result
}

(* The helper answers Partitions whenever it finds a partition *)
let partitions_of_probe :
    Gpu_partition_probe.t -> Gpu.Gpu_partition_order.partitions = function
  | Partitions _ ->
      Present
  | None_carved _ | Not_applicable ->
      Absent
  | Unreadable _ ->
      Unreadable

type adoption = Adopt | Nothing_to_adopt | Unrepresentable of string

(* What an administrator's hand-made partitions ask of an [adopted] GPU: a read
   that shows partitions is adopted, one that shows none has nothing to adopt,
   and one that could not be read is neither. A read whose partitions would not
   all become rows next to the GPU's [rows], or would not be made again as
   they are, cannot be expressed: adopting it would leave a layout that xapi
   then makes again otherwise, as its rows say *)
let adoption_of_probe ~rows : Gpu_partition_probe.t -> (adoption, string) result
    = function
  | Partitions {gpu_instances; _} as probe -> (
      let module Geometry = Gpumon_interface.Partition_helper.V1_0.Geometry in
      (* sorted, so that the same partitions give the same reason in whatever
         order a read lists them *)
      let names partitions =
        String.concat "; "
          (List.sort String.compare
             (List.map Xapi_gpu_partition_reconcile.string_of_instance
                partitions
             )
          )
      in
      let those keep = List.filter keep gpu_instances in
      (* xapi makes a partition again from its profile id, as a GPU instance
         with one compute instance over all of it: a partition whose id the
         read does not give, or that holds no compute instance or several,
         would not be made again as it is *)
      let refusals =
        [
          ( "partitions whose profile id the read does not give, which xapi \
             needs to make them again"
          , those (fun (gi : Geometry.gpu_instance) -> gi.profile_id < 0)
          )
        ; ( "partitions do not hold exactly one compute instance each, as xapi \
             makes them"
          , those (fun (gi : Geometry.gpu_instance) ->
                match gi.compute_instances with
                | [_] ->
                    false
                | [] | _ :: _ ->
                    true
            )
          )
        ; ( "partitions overlap a partition that is recorded or shown before \
             them"
          , (Xapi_gpu_partition_reconcile.plan_manual ~rows probe).withheld
          )
        ]
      in
      match
        List.find_opt (fun (_, partitions) -> partitions <> []) refusals
      with
      | Some (why, partitions) ->
          Ok (Unrepresentable (Printf.sprintf "%s: %s" why (names partitions)))
      | None ->
          Ok Adopt
    )
  | None_carved _ | Not_applicable ->
      Ok Nothing_to_adopt
  | Unreadable {reason; _} ->
      Error (Gpu_partition_probe.string_of_reason reason)

let observe_card ?num_vfs ~read_card card =
  let bdf = Xcp_pci.string_of_address card in
  let err path = Printf.sprintf "Can't read %s to observe GPU %s" path bdf in
  let num_vfs =
    Option.value num_vfs ~default:(fun pci -> Gpu_lock.num_vfs ~err pci)
  in
  let ( let* ) = Result.bind in
  let read_vfs () =
    num_vfs bdf
    |> Result.map_error (fun msg ->
        D.warn "%s: %s" __FUNCTION__ msg ;
        "the GPU could not be read: " ^ msg
    )
  in
  let* vfs = read_vfs () in
  let reply = read_card bdf in
  let probe = reply.Gpu_partition_probe.probe in
  (* The mode that Xapi_pgpu.update_partition_mode stores for this reply *)
  let mode =
    Gpu.Partition_mode.of_observations (Gpu_partition_probe.axes probe)
  in
  let* again = read_vfs () in
  let state =
    if not (Option.equal Int.equal again vfs) then (
      let count = Option.fold ~none:"none" ~some:string_of_int in
      D.warn "%s: GPU %s: the VF count changed from %s to %s while it was read"
        __FUNCTION__ bdf (count vfs) (count again) ;
      Error Gpu.Gpu_partition_order.Contradiction
    ) else
      Gpu.Gpu_partition_order.observe ~vfs ~mode (partitions_of_probe probe)
  in
  Ok {reply; state}

let run_steps (type c d e)
    ~(exec : (c, d) Gpu.Gpu_partition_order.step -> (unit, e) result)
    (ordered : (c, d) Gpu.Gpu_partition_order.ordered) =
  let rec run = function
    | [] ->
        Ok ()
    | step :: rest -> (
      match exec step with
      | Ok () ->
          run rest
      | Error failure ->
          Error (step, failure)
    )
  in
  run (ordered :> (c, d) Gpu.Gpu_partition_order.step list)

let tell_not_adopted ~__context ~self why =
  let to_tell =
    Xapi_stdext_threads.Threadext.Mutex.execute told_m (fun () ->
        not
          (Option.equal String.equal (Some why)
             (Hashtbl.find_opt told_not_adopted self)
          )
    )
  in
  if to_tell then (
    let uuid = Db.PGPU.get_uuid ~__context ~self in
    (* There is no alert class for a GPU: the message is on its host, and the
       body names the GPU *)
    let host = Db.PGPU.get_host ~__context ~self in
    !send_alert ~msg:Api_messages.gpu_partitions_not_adopted ~cls:`Host
      ~obj_uuid:(Db.Host.get_uuid ~__context ~self:host)
      ~body:
        (Printf.sprintf
           "GPU %s was not adopted: its %s. Nothing was recorded and its \
            partitions are left as they are; the GPU stays adopted, and a \
            later read that shows partitions that can all be recorded adopts \
            them. To stop adopting it, set its request to disabled: %s"
           uuid why
           (set_request_command ~uuid `disabled)
        ) ;
    (* Remembered only once the message is sent: a send that failed is tried
       again at the next read *)
    Xapi_stdext_threads.Threadext.Mutex.execute told_m (fun () ->
        Hashtbl.replace told_not_adopted self why
    )
  )

(* Tells, on the GPU's host, that the GPU was adopted and which partitions it
   holds now. Sent by the adoption that sets the GPU's own request to
   [enabled], which no later read undoes, so once for each adopted GPU. A
   failure to send is logged: the adoption stands *)
let tell_adopted ~__context ~self (reply : Gpu_partition_probe.reply) =
  try
    let uuid = Db.PGPU.get_uuid ~__context ~self in
    let partitions =
      match reply.probe with
      | Partitions {gpu_instances; _} ->
          List.sort String.compare
            (List.map Xapi_gpu_partition_reconcile.string_of_instance
               gpu_instances
            )
      | None_carved _ | Not_applicable | Unreadable _ ->
          []
    in
    let host = Db.PGPU.get_host ~__context ~self in
    !send_alert ~msg:Api_messages.gpu_partitions_adopted ~cls:`Host
      ~obj_uuid:(Db.Host.get_uuid ~__context ~self:host)
      ~body:
        (Printf.sprintf
           "GPU %s was adopted: XenServer now records and keeps the partitions \
            it was divided into by hand: %s. Its request is now enabled. \
            Remove any start-up script of your own that divides it, as \
            XenServer makes these partitions again itself"
           uuid
           (String.concat "; " partitions)
        )
  with e ->
    D.log_backtrace e ;
    D.warn "%s: GPU %s: the message for its adoption was not sent: %s"
      __FUNCTION__ (Ref.string_of self) (Printexc.to_string e)

(* Takes over what a good read of an [adopted] GPU shows. A GPU that shows
   partitions has its own request set to [enabled] first, and its partitions
   recorded after, because they are recorded as rows only under a request that
   divides, and GPU_PARTITIONS_ADOPTED tells it once they are. No run is owed
   afterwards: the GPU is divided and recorded in the same hold. A GPU that shows none, or that could not be read, stays
   [adopted], and a later converge reads it again. A GPU whose partitions
   cannot all be recorded stays [adopted] with none recorded, and a message
   says why, once. Callers hold gpu_partitioning_m *)
let adopt_reply ~__context ~self (reply : Gpu_partition_probe.reply) =
  let uuid = Db.PGPU.get_uuid ~__context ~self in
  let rows = Xapi_gpu_partition_reconcile.rows_of ~__context ~self in
  match adoption_of_probe ~rows reply.probe with
  | Ok Adopt ->
      D.info "%s: GPU %s: adopting the partitions it shows" __FUNCTION__ uuid ;
      forget_not_adopted ~self ;
      Db.PGPU.set_partition_mode_intent ~__context ~self ~value:`enabled ;
      record_reply ~__context ~self reply ;
      tell_adopted ~__context ~self reply
  | Ok Nothing_to_adopt ->
      D.debug "%s: GPU %s: shows no partitions: nothing to adopt" __FUNCTION__
        uuid ;
      forget_not_adopted ~self
  | Ok (Unrepresentable why) ->
      D.warn "%s: GPU %s: not adopted, its layout cannot be recorded: %s"
        __FUNCTION__ uuid why ;
      tell_not_adopted ~__context ~self why
  | Error why ->
      D.warn "%s: GPU %s: not adopted, it could not be read: %s" __FUNCTION__
        uuid why

(* [adopt_reply] for the result of one read of the GPU. A read whose state is
   refused (the mode changes at the next reset, or the reads disagree: see
   [Gpu_partition_order.observe]) is not adopted, because partitions recorded
   then could be lost; the GPU stays [adopted] with a warning, as for a read
   that failed *)
let adopt_read ~__context ~self = function
  | Ok {reply; state= Ok _} ->
      adopt_reply ~__context ~self reply
  | Ok {state= Error refusal; _} ->
      D.warn "%s: GPU %s: not adopted, its read was not usable: %s" __FUNCTION__
        (Db.PGPU.get_uuid ~__context ~self)
        (Gpu.Gpu_partition_order.message_of_refusal refusal)
  | Error why ->
      D.warn "%s: GPU %s: not adopted, it was not read: %s" __FUNCTION__
        (Db.PGPU.get_uuid ~__context ~self)
        why
