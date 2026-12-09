(*
 * Copyright (C) 2017 Citrix Systems Inc.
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

open Test_common

let add_host __context name =
  ignore
    (Xapi_host.create ~__context
       ~uuid:(Uuidx.to_string (Uuidx.make ()))
       ~name_label:name ~name_description:"" ~hostname:"host2"
       ~address:"127.0.0.1" ~external_auth_type:""
       ~external_auth_service_name:"" ~external_auth_configuration:[]
       ~license_params:[] ~edition:"" ~license_server:[]
       ~local_cache_sr:Ref.null ~chipset_info:[] ~ssl_legacy:false
       ~last_software_update:Clock.Date.epoch ~last_update_hash:""
       ~ssh_enabled:true ~ssh_enabled_timeout:0L ~ssh_expiry:Clock.Date.epoch
       ~console_idle_timeout:0L ~ssh_auto_mode:false ~secure_boot:false
       ~software_version:(Xapi_globs.software_version ())
       ~https_only:false ~max_cstate:"" ~ntp_mode:`Factory
       ~ntp_custom_servers:[] ~timezone:"UTC"
       ~numa_affinity_policy:`default_policy
       ~latest_synced_updates_applied:`unknown ~pending_guidances_full:[]
       ~pending_guidances_recommended:[] ~gpu_partitioning_status:`not_reported
       ~gpu_partitioning_reason:""
    )

(* Creates an unlicensed pool with the maximum number of hosts *)
let setup_test () =
  (* Create an unlicensed pool *)
  let __context = make_test_database () in
  let pool = Helpers.get_pool ~__context in
  Db.Pool.set_restrictions ~__context ~self:pool
    ~value:(Features.to_assoc_list []) ;
  (* Add hosts until we're at the maximum unlicensed pool size *)
  while
    Db.Host.get_all ~__context |> List.length < Xapi_globs.restricted_pool_size
  do
    add_host __context "host"
  done ;
  Alcotest.(check int)
    "initial number of hosts" Xapi_globs.restricted_pool_size
    (Db.Host.get_all ~__context |> List.length) ;
  __context

let test_host_join_restriction () =
  let __context = setup_test () in
  (* Check adding one more is a failure *)
  Alcotest.check_raises "Should fail"
    (Api_errors.Server_error
       ( Api_errors.license_restriction
       , [Features.name_of_feature Features.Pool_size]
       )
    )
    (fun () -> ignore (add_host __context "badhost")) ;
  (* License the pool *)
  let pool = Helpers.get_pool ~__context in
  Db.Pool.set_restrictions ~__context ~self:pool
    ~value:(Features.to_assoc_list [Features.Pool_size]) ;
  (* Adding hosts should now work *)
  add_host __context "goodhost" ;
  Alcotest.(check int)
    "one added OK"
    (Xapi_globs.restricted_pool_size + 1)
    (Db.Host.get_all ~__context |> List.length)

(* Each row: GPUs added in steps, the host's state written after each step. *)
let sync_gpu_partitioning (name, steps, reason) =
  let test () =
    let __context = make_test_database () in
    let host = Helpers.get_localhost ~__context in
    let add_gpu vendor_id =
      let pCI = make_pci ~__context ~host ~vendor_id () in
      ignore (make_pgpu ~__context ~pCI ~host () : API.ref_PGPU)
    in
    steps
    |> List.iter (fun gpus ->
        List.iter add_gpu gpus ;
        Xapi_host.sync_gpu_partitioning ~__context
    ) ;
    Alcotest.(check (pair string string))
      name ("inactive", reason)
      ( API.host_gpu_partitioning_status_to_string
          (Db.Host.get_gpu_partitioning_status ~__context ~self:host)
      , Db.Host.get_gpu_partitioning_reason ~__context ~self:host
      )
  in
  (name, `Quick, test)

let no_division_evidence =
  [`not_supported; `disabled; `unknown; `not_checked; `not_in_use]

let division_evidence =
  [`enable_on_reboot; `enabled; `disable_on_reboot; `possibly_enabled]

(* Each row: NVIDIA GPUs, one per value [before], on a host where partitioning
   is not in use; [after] is the value each reads after the start, if it
   changes *)
let partition_modes_at_start (name, after_boot, before, after) =
  let test () =
    let __context = make_test_database () in
    let host = Helpers.get_localhost ~__context in
    let gpus =
      List.map
        (fun partition_mode ->
          let pCI = make_pci ~__context ~host ~vendor_id:"10de" () in
          make_pgpu ~__context ~pCI ~host ~partition_mode ()
        )
        before
    in
    Xapi_host.write_gpu_partitioning_at_start ~__context ~after_boot ;
    Xapi_host.sync_gpu_partitioning ~__context ;
    let names = List.map API.partition_mode_to_string in
    Alcotest.(check (list string))
      name
      (names (List.map (fun mode -> Option.value after ~default:mode) before))
      (names
         (List.map
            (fun self -> Db.PGPU.get_partition_mode ~__context ~self)
            gpus
         )
      )
  in
  (name, `Quick, test)

let release_step = function
  | Xapi_host.Turn_key_off ->
      "turn key off"
  | Disengage ->
      "disengage"
  | Warn_key_on ->
      "warn key on"

(* Each row: the key (None: no lock object), whether xapi or xenopsd takes the
   lock, and the steps of the release in order. *)
let gpu_lock_release_steps (name, key, engaged, steps) =
  let test () =
    Alcotest.(check (list string))
      name
      (List.map release_step steps)
      (List.map release_step (Xapi_host.gpu_lock_release_steps ~key ~engaged))
  in
  (name, `Quick, test)

(* Runs [f] while xapi takes the GPU lock or not, as [engaged] says, and its
   engaged-file setting names a temporary file that exists or not; restores
   both, and returns whether xapi takes the lock after [f]. *)
let with_gpu_lock_engaged ~engaged ~exists f =
  let set engaged =
    Xapi_pgpu.set_gpu_lock_engaged ~timeout:Mtime.Span.zero engaged
    |> Result.iter_error Alcotest.fail
  in
  let file = Filename.temp_file "gpu-lock-engaged" "" in
  let default = !Xapi_globs.gpu_lock_engaged_file in
  if not exists then Sys.remove file ;
  set engaged ;
  Xapi_globs.gpu_lock_engaged_file := file ;
  Xapi_stdext_pervasives.Pervasiveext.finally
    (fun () -> f () |> Xapi_pgpu.gpu_lock_engaged)
    (fun () ->
      Xapi_globs.gpu_lock_engaged_file := default ;
      set false ;
      if exists then Sys.remove file
    )

(* Each row: the host's status after the start step alone, on a host with an
   NVIDIA GPU where the pool does not want partitioning, and xapi takes the GPU
   lock or not *)
let status_at_start (name, after_boot, engaged, expected) =
  let test () =
    let __context = make_test_database () in
    let host = Helpers.get_localhost ~__context in
    let pCI = make_pci ~__context ~host ~vendor_id:"10de" () in
    let (_ : API.ref_PGPU) = make_pgpu ~__context ~pCI ~host () in
    let (_ : bool) =
      with_gpu_lock_engaged ~engaged ~exists:false (fun () ->
          Xapi_host.write_gpu_partitioning_at_start ~__context ~after_boot
      )
    in
    Db.Host.get_gpu_partitioning_status ~__context ~self:host
    |> API.host_gpu_partitioning_status_to_string
    |> Alcotest.(check string) name expected
  in
  (name, `Quick, test)

(* Each row: whether xenopsd's engaged file exists when xapi starts. *)
let gpu_lock_engaged_at_start (name, exists) =
  let test () =
    with_gpu_lock_engaged ~engaged:(not exists) ~exists
      Xapi_host.set_gpu_lock_engaged_at_start
    |> Alcotest.(check bool) name exists
  in
  (name, `Quick, test)

(* The release acts on this machine's host GPU lock: a test that finds one
   fails rather than change it *)
let no_host_gpu_lock () =
  match Gpu_lock.Gate.read_key Xapi_pgpu.gpu_lock ~timeout:Mtime.Span.zero with
  | Ok None ->
      ()
  | Ok (Some (Gpu_lock.Pending | On | Off)) | Error (_ : Gpu_lock.refusal) ->
      Alcotest.fail "needs a machine without a host GPU lock object"

(* The pool's GPU partitioning setting and each host's call to apply it *)

let gpu_partitioning ~__context =
  Db.Pool.get_gpu_partitioning ~__context ~self:(Helpers.get_pool ~__context)
  |> API.pool_gpu_partitioning_to_string

let set_status ~__context value =
  List.iter
    (fun self -> Db.Host.set_gpu_partitioning_status ~__context ~self ~value)
    (Db.Host.get_all ~__context)

let mark_rolling_upgrade ~__context =
  Db.Pool.add_to_other_config ~__context
    ~self:(Helpers.get_pool ~__context)
    ~key:Xapi_globs.rolling_upgrade_in_progress ~value:"true"

(* Runs the pool's setter with each host's call answered by [apply]; returns
   the hosts called, as the calls came, and the setting each saw stored *)
let set_gpu_partitioning ?(apply = fun (_ : API.ref_host) -> ()) ~__context
    value =
  let calls = ref [] in
  let calls_m = Mutex.create () in
  let rpc call =
    match (call.Rpc.name, call.Rpc.params) with
    | "host.apply_gpu_partitioning", [_session_id; host_rpc] ->
        let host = API.ref_host_of_rpc host_rpc in
        let seen = gpu_partitioning ~__context in
        Xapi_stdext_threads.Threadext.Mutex.execute calls_m (fun () ->
            calls := (host, seen) :: !calls
        ) ;
        apply host ;
        Rpc.{success= true; contents= Rpc.String ""; is_notification= false}
    | _ ->
        Mock_rpc.rpc __context call
  in
  Context.set_test_rpc __context rpc ;
  Xapi_pool.set_gpu_partitioning ~__context
    ~self:(Helpers.get_pool ~__context)
    ~value ;
  List.rev !calls

let store ?apply ~__context value =
  let (_ : (API.ref_host * string) list) =
    set_gpu_partitioning ?apply ~__context value
  in
  ()

let refused name code f =
  match f () with
  | (_ : (API.ref_host * string) list) ->
      Alcotest.failf "%s: accepted" name
  | exception Api_errors.Server_error (actual, _) ->
      Alcotest.(check string) name code actual

(* Whether [ready] holds within about 5 s *)
let eventually ready =
  let timer = Clock.Timer.start ~duration:Mtime.Span.(5 * s) in
  Xapi_stdext_threads.Threadext.retry
    ~stop:(fun () -> Clock.Timer.has_expired timer)
    (fun () ->
      Xapi_stdext_pervasives.Pervasiveext.ok_if_true (ready ()) ~error:()
    )
  |> Result.is_ok

let test_set_enabled_stored () =
  let __context = make_test_database () in
  set_status ~__context `inactive ;
  let host = Helpers.get_localhost ~__context in
  let calls = set_gpu_partitioning ~__context `enabled in
  Alcotest.(check (list (pair string string)))
    "the host is called after the store"
    [(Ref.string_of host, "enabled")]
    (List.map (fun (h, seen) -> (Ref.string_of h, seen)) calls)

let test_set_enabled_refused_in_rolling_upgrade () =
  let __context = make_test_database () in
  set_status ~__context `inactive ;
  mark_rolling_upgrade ~__context ;
  refused "upgrade marked" Api_errors.not_supported_during_upgrade (fun () ->
      set_gpu_partitioning ~__context `enabled
  ) ;
  Alcotest.(check string)
    "unchanged" "default_policy"
    (gpu_partitioning ~__context)

(* No upgrade mark: a pool operator can remove it by hand *)
let test_set_enabled_refused_versions_differ () =
  let __context = make_test_database () in
  let host = make_host ~__context () in
  set_host_version ~__context ~host ~key:Xapi_globs._platform_version "99.0.0" ;
  set_status ~__context `inactive ;
  refused "versions differ" Api_errors.not_supported_during_upgrade (fun () ->
      set_gpu_partitioning ~__context `enabled
  )

let test_set_enabled_refused_not_reported () =
  let __context = make_test_database () in
  let host = Helpers.get_localhost ~__context in
  Alcotest.check_raises "the host is named"
    Api_errors.(
      Server_error (gpu_partitioning_status_not_reported, [Ref.string_of host])
    )
    (fun () -> store ~__context `enabled) ;
  Alcotest.(check string)
    "unchanged" "default_policy"
    (gpu_partitioning ~__context)

(* The license is checked first: the host has not reported and an upgrade is
   marked too *)
let test_set_enabled_refused_unlicensed () =
  let __context = make_test_database ~features:[] () in
  mark_rolling_upgrade ~__context ;
  refused "unlicensed" Api_errors.feature_restricted (fun () ->
      set_gpu_partitioning ~__context `enabled
  ) ;
  Alcotest.(check string)
    "unchanged" "default_policy"
    (gpu_partitioning ~__context)

(* The upgrade is checked before the hosts' reports: during an upgrade from a
   version that does not report GPU partitioning, the older hosts read
   not_reported *)
let test_set_enabled_refused_upgrade_before_not_reported () =
  let __context = make_test_database () in
  mark_rolling_upgrade ~__context ;
  refused "upgrade first" Api_errors.not_supported_during_upgrade (fun () ->
      set_gpu_partitioning ~__context `enabled
  )

let test_set_disabled_accepted_in_rolling_upgrade () =
  let __context = make_test_database () in
  mark_rolling_upgrade ~__context ;
  store ~__context `disabled ;
  Alcotest.(check string) "stored" "disabled" (gpu_partitioning ~__context)

(* The license is checked only for enabled: a pool whose license has lapsed
   can still switch GPU partitioning off *)
let test_set_disabled_accepted_unlicensed () =
  let __context = make_test_database ~features:[] () in
  store ~__context `disabled ;
  Alcotest.(check string) "stored" "disabled" (gpu_partitioning ~__context)

let test_set_default_policy_accepted_not_reported () =
  let __context = make_test_database () in
  set_status ~__context `inactive ;
  store ~__context `enabled ;
  Db.Host.set_gpu_partitioning_status ~__context
    ~self:(Helpers.get_localhost ~__context)
    ~value:`not_reported ;
  store ~__context `default_policy ;
  Alcotest.(check string) "stored" "default_policy" (gpu_partitioning ~__context)

(* A repeated call with the same value makes every host apply it again *)
let test_set_enabled_twice () =
  let __context = make_test_database () in
  set_status ~__context `inactive ;
  let first = set_gpu_partitioning ~__context `enabled in
  let second = set_gpu_partitioning ~__context `enabled in
  Alcotest.(check (pair int int))
    "every host called each time" (1, 1)
    (List.length first, List.length second)

(* The answer of a host whose evaluation is still running *)
let busy host =
  raise
    Api_errors.(
      Server_error (other_operation_in_progress, ["host"; Ref.string_of host])
    )

(* [fail] is the failing host's answer *)
let test_set_failed_host_named fail () =
  let __context = make_test_database () in
  let failing = make_host ~__context () in
  let apply host = if host = failing then fail host in
  Alcotest.check_raises "the failed host is named"
    Api_errors.(
      Server_error
        (set_gpu_partitioning_partially_failed, [Ref.string_of failing])
    )
    (fun () -> store ~apply ~__context `disabled) ;
  Alcotest.(check string) "stored" "disabled" (gpu_partitioning ~__context)

(* An offline host, or one of a version without the call, is not a failure:
   the first applies the stored value at its next start, the second has
   nothing to apply until it is upgraded *)
let test_set_host_skipped code () =
  let __context = make_test_database () in
  let later = make_host ~__context () in
  let apply host =
    if host = later then
      raise Api_errors.(Server_error (code, [Ref.string_of host]))
  in
  store ~apply ~__context `disabled ;
  Alcotest.(check string) "stored" "disabled" (gpu_partitioning ~__context)

(* Each host's call waits for the other's to start, which it does only if the
   pool calls its hosts in parallel *)
let test_set_hosts_in_parallel () =
  let __context = make_test_database () in
  let (_ : API.ref_host) = make_host ~__context () in
  let started = Atomic.make 0 in
  let apply (_ : API.ref_host) =
    Atomic.incr started ;
    if not (eventually (fun () -> Atomic.get started = 2)) then
      failwith "the other host's call has not started"
  in
  store ~apply ~__context `disabled

(* With an NVIDIA GPU, the reason the host's evaluation writes. The evaluation
   releases the GPU lock, so it runs as in the release cases: away from this
   machine's GPU lock and xenopsd *)
let nvidia_host_reason ~__context ?partition_mode evaluate =
  no_host_gpu_lock () ;
  let host = Helpers.get_localhost ~__context in
  let pCI = make_pci ~__context ~host ~vendor_id:"10de" () in
  let (_ : API.ref_PGPU) = make_pgpu ~__context ~pCI ~host ?partition_mode () in
  let (_ : bool) =
    with_gpu_lock_engaged ~engaged:false ~exists:false evaluate
  in
  Db.Host.get_gpu_partitioning_reason ~__context ~self:host

let sync_reason ~__context () =
  nvidia_host_reason ~__context (fun () ->
      Xapi_host.sync_gpu_partitioning ~__context
  )

(* One evaluation of a host with an NVIDIA GPU stored as [mode] (None: no GPU),
   on the test's own GPU lock whose key is [key] before, with xenopsd answering
   [answer] (None: the call fails). The pool wants partitioning unless [wanted]
   is false. The helper is a program that fails, so a GPU that is read comes
   out unknown. Returns the status, whether xapi takes the lock after,
   xenopsd's calls (xapi's setting at each), the key, and the GPU's mode, or
   "" with no GPU. [retry] is what the evaluation calls to ask for a retry *)
let evaluate_host ?(start_sync = `Synced) ?(wanted = true)
    ?(mode = Some `disabled) ?key ?(engaged = false) ?(exists = false)
    ?(retry = ignore) ?(outcome = ref Xapi_host.Done) ~answer () =
  let __context = make_test_database () in
  let self = Helpers.get_localhost ~__context in
  if wanted then
    Db.Pool.set_gpu_partitioning ~__context
      ~self:(Helpers.get_pool ~__context)
      ~value:`enabled ;
  let pgpu =
    Option.map
      (fun partition_mode ->
        let pCI =
          make_pci ~__context ~host:self ~vendor_id:"10de" ~driver_name:"nvidia"
            ()
        in
        make_pgpu ~__context ~pCI ~host:self ~partition_mode ()
      )
      mode
  in
  let lock =
    Gpu_lock.create
      ~dir:(Test_common.unused_path ())
      ~engaged:Xapi_pgpu.gpu_lock_engaged ()
  in
  let timeout = Mtime.Span.zero in
  let calls = ref [] in
  let xenopsd (_ : Rpc.call) =
    calls := Xapi_pgpu.gpu_lock_engaged () :: !calls ;
    match answer with
    | Some now ->
        Rpc.success (Rpc.Bool now)
    | None ->
        failwith "xenopsd unreachable"
  in
  let queues = !Xapi_xenops_queue.queue_override in
  let helper = !Xapi_globs.gpu_partition_helper in
  Xapi_xenops_queue.queue_override :=
    (!Xapi_globs.default_xenopsd, xenopsd) :: queues ;
  Xapi_globs.gpu_partition_helper := "/bin/false" ;
  Atomic.set Xapi_pgpu.start_sync (Some start_sync) ;
  let after =
    Fun.protect
      ~finally:(fun () ->
        Xapi_xenops_queue.queue_override := queues ;
        Xapi_globs.gpu_partition_helper := helper ;
        Atomic.set Xapi_pgpu.start_sync None
      )
      (fun () ->
        with_gpu_lock_engaged ~engaged ~exists (fun () ->
            Option.iter
              (fun key ->
                Gpu_lock.Gate.set_key lock ~timeout:Mtime.Span.(5 * s) key
                |> Result.iter_error (fun r ->
                    Alcotest.fail (Gpu_lock.describe r)
                )
              )
              key ;
            outcome :=
              Xapi_host.sync_gpu_partitioning_on ~lock ~retry ~__context ()
        )
      )
  in
  ( API.host_gpu_partitioning_status_to_string
      (Db.Host.get_gpu_partitioning_status ~__context ~self)
  , after
  , List.rev !calls
  , Result.get_ok (Gpu_lock.Gate.read_key lock ~timeout)
    |> Option.map (function
      | Gpu_lock.Pending ->
          "pending"
      | On ->
          "on"
      | Off ->
          "off"
      )
  , Option.fold ~none:""
      ~some:(fun self ->
        API.partition_mode_to_string
          (Db.PGPU.get_partition_mode ~__context ~self)
      )
      pgpu
  )

let wanted_host_case name expected evaluate =
  ( name
  , `Quick
  , fun () ->
      Alcotest.(
        check
          (pair (pair string bool)
             (pair (list bool) (pair (option string) string))
          )
      )
        name expected
        (let status, after, calls, key, mode = evaluate () in
         ((status, after), (calls, (key, mode)))
        )
  )

(* How an evaluation ends: [evaluate] gets the cell that receives the outcome *)
let outcome_case name expected evaluate =
  ( name
  , `Quick
  , fun () ->
      let outcome = ref Xapi_host.Done in
      let (_ : _) = evaluate outcome in
      Alcotest.(check bool) name true (expected !outcome)
  )

(* How many times [evaluate] asked for a retry, given the function to ask *)
let retry_case name expected evaluate =
  ( name
  , `Quick
  , fun () ->
      let retries = ref 0 in
      let (_ : _) = evaluate (fun () -> incr retries) in
      Alcotest.(check int) name expected !retries
  )

(* Each row: the stored mode of the host's GPU (None: no GPU), the lock's key,
   whether xapi takes the GPU lock before and xenopsd's engaged file exists,
   and xenopsd's answer to "stop taking it" (None: the call fails); then
   whether xapi takes the lock, whether xapi took it at each call to xenopsd,
   and the status written, for a host that the pool does not want
   partitioning on. *)
let release_or_leave
    (name, mode, key, before, exists, answer, engaged, asked, written) =
  evaluate_host ~wanted:false ~mode ?key ~engaged:before ~exists ~answer
  |> fun evaluate ->
  ( name
  , `Quick
  , fun () ->
      let status, after, calls, (_ : string option), (_ : string) =
        evaluate ()
      in
      Alcotest.(check (triple bool (list bool) string))
        name (engaged, asked, written) (after, calls, status)
  )

let test_apply_leg_evaluates () =
  let __context = make_test_database () in
  nvidia_host_reason ~__context (fun () ->
      Xapi_host.apply_gpu_partitioning ~__context
        ~host:(Helpers.get_localhost ~__context)
  )
  |> Alcotest.(check string) "reason" "pool_disabled"

(* The call evaluates as a xapi restart does, not as the first start after a
   boot: the GPU keeps its partition_mode *)
let test_apply_keeps_partition_mode () =
  let __context = make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let (_ : string) =
    nvidia_host_reason ~__context ~partition_mode:`enabled (fun () ->
        Xapi_host.apply_gpu_partitioning ~__context ~host
    )
  in
  Db.Host.get_PGPUs ~__context ~self:host
  |> List.map (fun self ->
      API.partition_mode_to_string (Db.PGPU.get_partition_mode ~__context ~self)
  )
  |> Alcotest.(check (list string)) "kept" ["enabled"]

(* The busy error of this host's GPU partitioning call *)
let busy_error ~self =
  Api_errors.(
    Server_error
      ( other_operation_in_progress
      , ["host"; Ref.string_of self; "apply_gpu_partitioning"; "OpaqueRef:NULL"]
      )
  )

(* Calls [f] while another evaluation holds the lock past [f]'s limit: [f]
   fails as busy and changes nothing, and the evaluation that it asked for
   runs once the lock is free *)
let busy_while_held ~__context f =
  let self = Helpers.get_localhost ~__context in
  let status () =
    Db.Host.get_gpu_partitioning_status ~__context ~self
    |> API.host_gpu_partitioning_status_to_string
  in
  Xapi_stdext_threads.Threadext.Mutex.execute Xapi_host.gpu_partitioning_m
    (fun () ->
      Alcotest.check_raises "busy" (busy_error ~self) f ;
      Alcotest.(check string) "unchanged while held" "not_reported" (status ())
  ) ;
  let (_ : bool) = eventually (fun () -> status () <> "not_reported") in
  Alcotest.(check string) "applied after" "inactive" (status ())

let test_apply_leg_lock_held () =
  let __context = make_test_database () in
  nvidia_host_reason ~__context (fun () ->
      busy_while_held ~__context (fun () ->
          let (_ : Xapi_host.gpu_partitioning_outcome) =
            Xapi_host.apply_gpu_partitioning_within ~__context
              ~timeout:(Some Mtime.Span.(20 * ms))
          in
          ()
      )
  )
  |> Alcotest.(check string) "reason" "pool_disabled"

(* The evaluation fails (its host is gone from the database) and is retried:
   the call answers the busy error, whose operation says that it failed *)
let test_apply_leg_evaluation_failed () =
  let __context = make_test_database () in
  let self = Helpers.get_localhost ~__context in
  Db.Host.destroy ~__context ~self ;
  Alcotest.check_raises "failed"
    Api_errors.(
      Server_error
        ( other_operation_in_progress
        , [
            "host"
          ; Ref.string_of self
          ; "apply_gpu_partitioning, failed: an unexpected error"
          ; "OpaqueRef:NULL"
          ]
        )
    )
    (fun () -> Xapi_host.apply_gpu_partitioning ~__context ~host:self)

(* PGPU.scan's answer to each way that an evaluation ends *)
let test_scan_answer_done () =
  let __context = make_test_database () in
  Xapi_host.scan_answer ~__context Xapi_host.Done

let held_gpu_uuid ~__context =
  let host = Helpers.get_localhost ~__context in
  let pCI = make_pci ~__context ~host ~vendor_id:"10de" () in
  let self = make_pgpu ~__context ~pCI ~host () in
  (self, Db.PGPU.get_uuid ~__context ~self)

(* The hold on the GPU partitioning lock, as GPU_partition.destroy takes it.
   Its bound is 30 s: a lock left taken makes the second hold wait that long
   and answer busy, so these fail rather than pass by being slow *)
let test_hold_released_after_a_run () =
  let ran = ref false in
  let first = Xapi_host.with_gpu_partitioning_hold (fun _ -> ran := true) in
  Alcotest.(check bool) "the first hold ran its function" true !ran ;
  Alcotest.(check bool) "the first hold answered Ran" true (first = `Ran) ;
  Alcotest.(check bool)
    "the lock is free again: a second hold runs" true
    (Xapi_host.with_gpu_partitioning_hold ignore = `Ran)

exception Hold_function_failed

let test_hold_released_after_an_exception () =
  Alcotest.check_raises "the function's exception is raised, not hidden"
    Hold_function_failed (fun () ->
      Xapi_host.with_gpu_partitioning_hold (fun _ -> raise Hold_function_failed)
      |> ignore
  ) ;
  Alcotest.(check bool)
    "the lock is free again: a second hold runs" true
    (Xapi_host.with_gpu_partitioning_hold ignore = `Ran)

(* [read_gpu] on one card of a host; the helper is a program that fails, and
   must not run in these cases *)
let read_one_gpu ~start_sync ~lock () =
  let __context = make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let pCI =
    make_pci ~__context ~host ~vendor_id:"10de" ~driver_name:"nvidia" ()
  in
  let card = make_pgpu ~__context ~pCI ~host () in
  let helper = !Xapi_globs.gpu_partition_helper in
  Xapi_globs.gpu_partition_helper := "/bin/false" ;
  Atomic.set Xapi_pgpu.start_sync start_sync ;
  Fun.protect
    ~finally:(fun () ->
      Xapi_globs.gpu_partition_helper := helper ;
      Atomic.set Xapi_pgpu.start_sync None
    )
    (fun () ->
      let answer = ref None in
      let ran =
        Xapi_host.with_gpu_partitioning_hold (fun held ->
            answer := Some (Xapi_host.read_gpu ~held ~__context ~lock ~card)
        )
      in
      match (ran, !answer) with
      | `Ran, Some read ->
          read
      | `Ran, None ->
          Alcotest.fail "the hold ran without making the read"
      | `Busy, (None | Some _) ->
          Alcotest.fail "the hold was busy and did not run the read"
    )

let unused_gpu_lock () =
  Gpu_lock.create
    ~dir:(Test_common.unused_path ())
    ~engaged:Xapi_pgpu.gpu_lock_engaged ()

let check_not_read msg = function
  | Error (_ : string) ->
      ()
  | Ok (_ : (unit, unit) Gpu_partition_helper.observation) ->
      Alcotest.fail (msg ^ ": the GPU was read")

let test_read_gpu_start_sync_held_back () =
  read_one_gpu ~start_sync:(Some `Held_back) ~lock:(unused_gpu_lock ()) ()
  |> check_not_read "this start's GPU sync was held back"

let test_read_gpu_start_sync_not_run () =
  read_one_gpu ~start_sync:None ~lock:(unused_gpu_lock ()) ()
  |> check_not_read "this start's GPU sync has not run"

let test_read_gpu_lock_not_engaged () =
  match
    read_one_gpu ~start_sync:(Some `Synced) ~lock:(unused_gpu_lock ()) ()
  with
  | Error message ->
      Alcotest.(check bool)
        "the error says the GPU lock is not engaged" true
        (String.starts_with ~prefix:"the GPU lock is not engaged: " message)
  | Ok (_ : (unit, unit) Gpu_partition_helper.observation) ->
      Alcotest.fail "a GPU was read with the lock not engaged"

let test_scan_answer_held_names_the_gpu () =
  let __context = make_test_database () in
  let self, uuid = held_gpu_uuid ~__context in
  Alcotest.check_raises "held"
    Api_errors.(
      Server_error
        ( operation_not_allowed
        , [
            Printf.sprintf
              "GPU partitioning is not applied yet: the GPUs %s may still be \
               divided. Stop the VMs that use them, then run the scan again."
              uuid
          ]
        )
    )
    (fun () -> Xapi_host.scan_answer ~__context (Xapi_host.Held [self]))

let test_scan_answer_held_no_gpu_read () =
  let __context = make_test_database () in
  Alcotest.check_raises "held"
    Api_errors.(
      Server_error
        ( operation_not_allowed
        , [
            "GPU partitioning is not applied yet: no GPU of this host could be \
             read. Run the scan again."
          ]
        )
    )
    (fun () -> Xapi_host.scan_answer ~__context (Xapi_host.Held []))

(* The cause is the evaluation's, as the busy error words it for the pool
   switch's call *)
let test_scan_answer_retried () =
  let __context = make_test_database () in
  let self = Helpers.get_localhost ~__context in
  Alcotest.check_raises "retried"
    Api_errors.(
      Server_error
        ( other_operation_in_progress
        , [
            "host"
          ; Ref.string_of self
          ; "apply_gpu_partitioning, failed: a cause"
          ; "OpaqueRef:NULL"
          ]
        )
    )
    (fun () -> Xapi_host.scan_answer ~__context (Xapi_host.Retried "a cause"))

(* An evaluation still waits for xenopsd at the call's limit: the busy error
   names no task, as that evaluation's task is not in the database. The
   running evaluation is one on the test's own GPU lock, whose key is off, so
   that it goes straight to the release *)
let test_apply_leg_evaluation_still_running () =
  let module Delay = Xapi_stdext_threads.Threadext.Delay in
  let __context = make_test_database () in
  let self = Helpers.get_localhost ~__context in
  let release = Delay.make () in
  let xenopsd (_ : Rpc.call) =
    let (_ : bool) = Delay.wait release 5. in
    Rpc.success (Rpc.Bool false)
  in
  let lock =
    Gpu_lock.create
      ~dir:(Test_common.unused_path ())
      ~engaged:Xapi_pgpu.gpu_lock_engaged ()
  in
  let raised = ref None in
  let status () = Db.Host.get_gpu_partitioning_status ~__context ~self in
  let call () =
    Gpu_lock.Gate.set_key lock ~timeout:Mtime.Span.(5 * s) Gpu_lock.Off
    |> Result.iter_error (fun r -> Alcotest.fail (Gpu_lock.describe r)) ;
    let running =
      Thread.create
        (fun () ->
          let (_ : Xapi_host.gpu_partitioning_outcome) =
            Xapi_host.sync_gpu_partitioning_on ~lock ~retry:ignore ~__context ()
          in
          ()
        )
        ()
    in
    Fun.protect
      ~finally:(fun () -> Delay.signal release ; Thread.join running)
      (fun () ->
        let (_ : bool) = eventually (fun () -> status () = `leaving) in
        try
          let (_ : Xapi_host.gpu_partitioning_outcome) =
            Xapi_host.apply_gpu_partitioning_within ~__context
              ~timeout:(Some Mtime.Span.(1 * s))
          in
          ()
        with e -> raised := Some e
      )
  in
  let queues = !Xapi_xenops_queue.queue_override in
  Xapi_xenops_queue.queue_override :=
    (!Xapi_globs.default_xenopsd, xenopsd) :: queues ;
  let (_ : bool) =
    Fun.protect
      ~finally:(fun () -> Xapi_xenops_queue.queue_override := queues)
      (fun () -> with_gpu_lock_engaged ~engaged:true ~exists:true call)
  in
  Alcotest.check_raises "busy" (busy_error ~self) (fun () ->
      Option.iter raise !raised
  )

(* Runs [f] with the force-off file setting naming a temporary path, where
   [make] creates the file or not; restores the setting *)
let with_forced_off_file ~make f =
  let file = Filename.temp_file "gpu-partitioning-forced-off" "" in
  let default = !Xapi_globs.gpu_partitioning_forced_off_file in
  Sys.remove file ;
  make file ;
  Xapi_globs.gpu_partitioning_forced_off_file := file ;
  Xapi_stdext_pervasives.Pervasiveext.finally
    (fun () -> f file)
    (fun () ->
      Xapi_globs.gpu_partitioning_forced_off_file := default ;
      Xapi_stdext_unix.Unixext.unlink_safe file
    )

let holding contents file =
  Xapi_stdext_unix.Unixext.write_string_to_file file contents

let test_sync_forced_off () =
  let __context = make_test_database () in
  with_forced_off_file ~make:(holding "forced_off") (fun _ ->
      sync_reason ~__context ()
  )
  |> Alcotest.(check string) "reason" "forced_off"

(* A bounded read: the evaluation does not block on a FIFO *)
let test_sync_forced_off_fifo () =
  let __context = make_test_database () in
  with_forced_off_file
    ~make:(fun file -> Unix.mkfifo file 0o600)
    (fun _ -> sync_reason ~__context ())
  |> Alcotest.(check string) "reason" "forced_off"

(* A bounded read: a file larger than the read's limit is not read *)
let test_sync_forced_off_too_large () =
  let __context = make_test_database () in
  with_forced_off_file
    ~make:(holding (String.make 65 'x'))
    (fun _ -> sync_reason ~__context ())
  |> Alcotest.(check string) "reason" "forced_off"

let test_emergency_disable () =
  let __context = make_test_database () in
  with_forced_off_file ~make:ignore (fun file ->
      let reason =
        nvidia_host_reason ~__context (fun () ->
            Xapi_host.emergency_disable_gpu_partitioning ~__context
        )
      in
      (reason, Xapi_stdext_unix.Unixext.string_of_file file)
  )
  |> Alcotest.(check (pair string string))
       "applied now, and kept"
       ("forced_off", "forced_off")

(* Another evaluation holds the lock past the limit: the file is kept, the
   call fails as busy, not as an internal error, and the setting is applied
   once the lock is free *)
let test_emergency_disable_lock_held () =
  let __context = make_test_database () in
  with_forced_off_file ~make:ignore (fun file ->
      let reason =
        nvidia_host_reason ~__context (fun () ->
            busy_while_held ~__context (fun () ->
                Xapi_host.set_gpu_partitioning_forced ~__context
                  ~timeout:Mtime.Span.(20 * ms)
                  Gpu.Host_partitioning.Forced
            )
        )
      in
      (reason, Xapi_stdext_unix.Unixext.string_of_file file)
  )
  |> Alcotest.(check (pair string string))
       "applied after, and kept"
       ("forced_off", "forced_off")

let test_emergency_reenable () =
  let __context = make_test_database () in
  with_forced_off_file ~make:(holding "forced_off") (fun file ->
      let reason =
        nvidia_host_reason ~__context (fun () ->
            Xapi_host.emergency_reenable_gpu_partitioning ~__context
        )
      in
      (reason, Xapi_stdext_unix.Unixext.string_of_file file)
  )
  |> Alcotest.(check (pair string string))
       "applied now, and kept"
       ("pool_disabled", "not_forced")

(* A card drained while the file forced partitioning off is owed no run, so the
   call that ends the force-off asks for every card, as the pool's switch and
   xapi's start do. The pool is disabled here (the reason is pool_disabled), so
   the evaluation does not take the flag and it is still set after the call;
   that the flag makes every card owed is covered by
   [a_request_for_every_card_requests_every_card_bound_to_the_nvidia_driver].
   Planted fault: [set_gpu_partitioning_forced] asks with [request_evaluation]
   in place of [request_every_card] *)
let test_emergency_reenable_requests_every_card () =
  let __context = make_test_database () in
  Atomic.set Xapi_host.every_card_requested false ;
  with_forced_off_file ~make:(holding "forced_off") (fun _ ->
      let (_ : string) =
        nvidia_host_reason ~__context (fun () ->
            Xapi_host.emergency_reenable_gpu_partitioning ~__context
        )
      in
      ()
  ) ;
  Alcotest.(check bool)
    "every card is requested" true
    (Atomic.exchange Xapi_host.every_card_requested false)

(* In emergency mode the call only writes the file *)
let test_emergency_disable_in_emergency_mode () =
  let __context = make_test_database () in
  let self = Helpers.get_localhost ~__context in
  with_forced_off_file ~make:ignore (fun file ->
      Xapi_globs.slave_emergency_mode := true ;
      Xapi_stdext_pervasives.Pervasiveext.finally
        (fun () -> Xapi_host.emergency_disable_gpu_partitioning ~__context)
        (fun () -> Xapi_globs.slave_emergency_mode := false) ;
      ( Xapi_stdext_unix.Unixext.string_of_file file
      , API.host_gpu_partitioning_status_to_string
          (Db.Host.get_gpu_partitioning_status ~__context ~self)
      )
  )
  |> Alcotest.(check (pair string string))
       "written, not evaluated"
       ("forced_off", "not_reported")

(* The status of a host with an NVIDIA GPU after one evaluation, with the start
   step run or not *)
let status_after_sync ~started =
  let __context = make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let pCI = make_pci ~__context ~host ~vendor_id:"10de" () in
  let (_ : API.ref_PGPU) = make_pgpu ~__context ~pCI ~host () in
  Atomic.set Xapi_host.gpu_partitioning_started started ;
  Fun.protect
    ~finally:(fun () -> Atomic.set Xapi_host.gpu_partitioning_started true)
    (fun () ->
      no_host_gpu_lock () ;
      let (_ : bool) =
        with_gpu_lock_engaged ~engaged:false ~exists:false (fun () ->
            Xapi_host.sync_gpu_partitioning ~__context
        )
      in
      API.host_gpu_partitioning_status_to_string
        (Db.Host.get_gpu_partitioning_status ~__context ~self:host)
    )

let test_evaluation_before_start_step () =
  Alcotest.(check string)
    "an evaluation before the start step changes nothing" "not_reported"
    (status_after_sync ~started:false)

let test_evaluation_after_start_step () =
  Alcotest.(check string)
    "an evaluation after the start step writes the status" "inactive"
    (status_after_sync ~started:true)

let test_start_step_opens_the_gate () =
  let __context = make_test_database () in
  Atomic.set Xapi_host.gpu_partitioning_started false ;
  Xapi_host.write_gpu_partitioning_at_start ~__context ~after_boot:false ;
  Alcotest.(check bool)
    "the step ends with the gate open" true
    (Atomic.get Xapi_host.gpu_partitioning_started)

let () = Atomic.set Xapi_host.gpu_partitioning_started true

(* Before xapi's start step has run, the call only writes the file *)
let test_emergency_disable_before_start_step () =
  let __context = make_test_database () in
  let self = !Xapi_globs.localhost_ref in
  with_forced_off_file ~make:ignore (fun file ->
      Atomic.set Xapi_host.gpu_partitioning_started false ;
      Xapi_stdext_pervasives.Pervasiveext.finally
        (fun () -> Xapi_host.emergency_disable_gpu_partitioning ~__context)
        (fun () -> Atomic.set Xapi_host.gpu_partitioning_started true) ;
      ( Xapi_stdext_unix.Unixext.string_of_file file
      , API.host_gpu_partitioning_status_to_string
          (Db.Host.get_gpu_partitioning_status ~__context ~self)
      )
  )
  |> Alcotest.(check (pair string string))
       "written, not evaluated"
       ("forced_off", "not_reported")

let gpu_partitioning_tests =
  [
    ( "set: enabled is stored, then the host is called"
    , `Quick
    , test_set_enabled_stored
    )
  ; ( "set: enabled is refused while a rolling pool upgrade is marked"
    , `Quick
    , test_set_enabled_refused_in_rolling_upgrade
    )
  ; ( "set: no upgrade mark, versions differ: enabled is refused"
    , `Quick
    , test_set_enabled_refused_versions_differ
    )
  ; ( "set: enabled is refused while a host has not reported"
    , `Quick
    , test_set_enabled_refused_not_reported
    )
  ; ( "set: enabled is refused on an unlicensed pool, before the other checks"
    , `Quick
    , test_set_enabled_refused_unlicensed
    )
  ; ( "set: enabled is refused while an upgrade is marked, before the \
       not-reported check"
    , `Quick
    , test_set_enabled_refused_upgrade_before_not_reported
    )
  ; ( "set: disabled is accepted during a rolling pool upgrade"
    , `Quick
    , test_set_disabled_accepted_in_rolling_upgrade
    )
  ; ( "set: disabled is accepted on an unlicensed pool"
    , `Quick
    , test_set_disabled_accepted_unlicensed
    )
  ; ( "set: default_policy is accepted while a host has not reported"
    , `Quick
    , test_set_default_policy_accepted_not_reported
    )
  ; ( "set: enabled twice, every host applies it each time"
    , `Quick
    , test_set_enabled_twice
    )
  ; ( "set: a host that fails is named, and the value stays stored"
    , `Quick
    , test_set_failed_host_named (fun _ -> failwith "unreachable")
    )
  ; ( "set: a busy host is named, not left to its next start"
    , `Quick
    , test_set_failed_host_named busy
    )
  ; ( "set: an offline host is left to its next start"
    , `Quick
    , test_set_host_skipped Api_errors.host_offline
    )
  ; ( "set: a host of a version without the call is not a failure"
    , `Quick
    , test_set_host_skipped Api_errors.message_method_unknown
    )
  ; ("set: the hosts are called in parallel", `Quick, test_set_hosts_in_parallel)
  ; wanted_host_case
      "enter: a wanted host takes the lock in both daemons, its key goes on, \
       it shows active and its GPUs are read"
      (("active", true), ([true], (Some "on", "unknown")))
      (evaluate_host ~answer:(Some true))
  ; wanted_host_case
      "enter: xenopsd unreachable leaves the host entering, with the key \
       pending and xapi's setting as before"
      (("entering", false), ([true], (Some "pending", "disabled")))
      (evaluate_host ~answer:None)
  ; wanted_host_case "enter: a host whose lock is fully on only reads its GPUs"
      (("active", true), ([], (Some "on", "unknown")))
      (evaluate_host ~key:Gpu_lock.On ~engaged:true ~exists:true ~answer:None)
  ; wanted_host_case
      "enter: a GPU is not read while the start's GPU sync was held back"
      (("active", true), ([true], (Some "on", "disabled")))
      (evaluate_host ~start_sync:`Held_back ~answer:(Some true))
  ; retry_case "enter: a climb that fails asks for a retry" 1 (fun retry ->
        evaluate_host ~retry ~answer:None ()
    )
  ; retry_case "enter: a climb that succeeds asks for no retry" 0 (fun retry ->
        evaluate_host ~retry ~answer:(Some true) ()
    )
  ; retry_case "leave: a release that stops asks for a retry" 1 (fun retry ->
        evaluate_host ~wanted:false ~mode:None ~key:Gpu_lock.On ~engaged:true
          ~exists:true ~retry ~answer:(Some true) ()
    )
  ; retry_case "leave: a host whose GPU may be divided asks for no retry" 0
      (fun retry ->
        evaluate_host ~wanted:false ~mode:(Some `enabled) ~key:Gpu_lock.On
          ~engaged:true ~exists:true ~retry ~answer:(Some false) ()
    )
  ; ( "an evaluation that raises asks for a retry and ends"
    , `Quick
    , fun () ->
        let __context = make_test_database () in
        Db.Host.destroy ~__context ~self:(Helpers.get_localhost ~__context) ;
        let lock =
          Gpu_lock.create
            ~dir:(Test_common.unused_path ())
            ~engaged:Xapi_pgpu.gpu_lock_engaged ()
        in
        let retries = ref 0 in
        let (_ : Xapi_host.gpu_partitioning_outcome) =
          Xapi_host.sync_gpu_partitioning_on ~lock
            ~retry:(fun () -> incr retries)
            ~__context ()
        in
        Alcotest.(check int) "retries" 1 !retries
    )
  ; outcome_case "outcome: an entry that reads every GPU is done"
      (( = ) Xapi_host.Done) (fun outcome ->
        evaluate_host ~outcome ~answer:(Some true) ()
    )
  ; outcome_case
      "outcome: a failed climb is retried, with a cause that holds no \
       exception text"
      (function
        | Xapi_host.Retried cause ->
            Astring.String.is_prefix ~affix:"the GPU lock was not engaged" cause
            && not (Astring.String.is_infix ~affix:"Failure" cause)
        | Done | Held _ ->
            false
        )
      (fun outcome -> evaluate_host ~outcome ~answer:None ())
  ; outcome_case "outcome: a leave held by a divided GPU carries the GPU"
      (function
        | Xapi_host.Held [_] -> true | Done | Held _ | Retried _ -> false
        )
      (fun outcome ->
        evaluate_host ~wanted:false ~mode:(Some `enabled) ~key:Gpu_lock.On
          ~engaged:true ~exists:true ~outcome ~answer:(Some false) ()
      )
  ; outcome_case
      "outcome: an evaluation that raises is retried, with a cause that holds \
       no exception text" (( = ) (Xapi_host.Retried "an unexpected error"))
      (fun outcome ->
        let __context = make_test_database () in
        Db.Host.destroy ~__context ~self:(Helpers.get_localhost ~__context) ;
        let lock =
          Gpu_lock.create
            ~dir:(Test_common.unused_path ())
            ~engaged:Xapi_pgpu.gpu_lock_engaged ()
        in
        outcome :=
          Xapi_host.sync_gpu_partitioning_on ~lock ~retry:ignore ~__context ()
    )
  ; ( "apply: a failed evaluation answers OTHER_OPERATION_IN_PROGRESS, naming \
       the failure"
    , `Quick
    , test_apply_leg_evaluation_failed
    )
  ; ("apply: the host's evaluation runs", `Quick, test_apply_leg_evaluates)
  ; ( "apply: the GPU keeps its partition_mode, as at a xapi restart"
    , `Quick
    , test_apply_keeps_partition_mode
    )
  ; ( "apply: the lock held past the limit, it fails as busy and is applied \
       after"
    , `Quick
    , test_apply_leg_lock_held
    )
  ; ( "apply: an evaluation still running at the limit, it fails as busy and \
       names no task"
    , `Quick
    , test_apply_leg_evaluation_still_running
    )
  ; ( "hold: the lock is released after the function ran"
    , `Quick
    , test_hold_released_after_a_run
    )
  ; ( "hold: the lock is released after the function raised"
    , `Quick
    , test_hold_released_after_an_exception
    )
  ; ( "read GPU: refused while the start's GPU sync was held back"
    , `Quick
    , test_read_gpu_start_sync_held_back
    )
  ; ( "read GPU: refused while the start's GPU sync has not run"
    , `Quick
    , test_read_gpu_start_sync_not_run
    )
  ; ( "read GPU: refused while the GPU lock is not engaged"
    , `Quick
    , test_read_gpu_lock_not_engaged
    )
  ; ("scan answer: done is success", `Quick, test_scan_answer_done)
  ; ( "scan answer: a leave held by a GPU names it"
    , `Quick
    , test_scan_answer_held_names_the_gpu
    )
  ; ( "scan answer: a leave held with no GPU read says so"
    , `Quick
    , test_scan_answer_held_no_gpu_read
    )
  ; ( "scan answer: a retried evaluation is OTHER_OPERATION_IN_PROGRESS"
    , `Quick
    , test_scan_answer_retried
    )
  ; ( "force-off: the file forces an NVIDIA GPU off"
    , `Quick
    , test_sync_forced_off
    )
  ; ( "force-off: a FIFO at the path reads as forced off"
    , `Quick
    , test_sync_forced_off_fifo
    )
  ; ( "force-off: a file over the size limit reads as forced off"
    , `Quick
    , test_sync_forced_off_too_large
    )
  ; ( "force-off: emergency disable writes the file and applies it"
    , `Quick
    , test_emergency_disable
    )
  ; ( "force-off: emergency reenable writes the file and applies it"
    , `Quick
    , test_emergency_reenable
    )
  ; ( "force-off: emergency reenable asks every card to be owed its request"
    , `Quick
    , test_emergency_reenable_requests_every_card
    )
  ; ( "force-off: the lock held past the limit, the call fails as busy, and \
       the file is kept and applied after"
    , `Quick
    , test_emergency_disable_lock_held
    )
  ; ( "force-off: in emergency mode the file is written and nothing else is \
       called"
    , `Quick
    , test_emergency_disable_in_emergency_mode
    )
  ; ( "start: an evaluation before the start step changes nothing"
    , `Quick
    , test_evaluation_before_start_step
    )
  ; ( "start: an evaluation after the start step writes the status"
    , `Quick
    , test_evaluation_after_start_step
    )
  ; ("start: the step opens the gate", `Quick, test_start_step_opens_the_gate)
  ; ( "force-off: before xapi's start step has run, the file is written and \
       nothing else is called"
    , `Quick
    , test_emergency_disable_before_start_step
    )
  ]

(* The evaluation's converge of the cards that owe a request. The host has
   NVIDIA GPUs whose lock is fully on, so the evaluation only reads them (the
   helper program fails, which leaves the mode unknown), and the converges are
   the tests' own: [converge] and [turn_off] stand in for the host's, and answer
   what the test says *)
let owed_card ~__context ?(pci_id = "0000:01:00.0") ?(requested = 2L)
    ?(applied = 1L) ?(intent = `enabled) () =
  let host = Helpers.get_localhost ~__context in
  let pCI =
    make_pci ~__context ~host ~vendor_id:"10de" ~driver_name:"nvidia" ~pci_id ()
  in
  let pgpu = make_pgpu ~__context ~pCI ~host ~partition_mode:`disabled () in
  Db.PGPU.set_partition_mode_intent ~__context ~self:pgpu ~value:intent ;
  Db.PGPU.set_partition_requested ~__context ~self:pgpu ~value:requested ;
  Db.PGPU.set_partition_applied ~__context ~self:pgpu ~value:applied ;
  pgpu

let owed_setup () =
  (* The flag is global: an earlier test may have left it set *)
  Atomic.set Xapi_host.every_card_requested false ;
  let __context = make_test_database () in
  Db.Pool.set_gpu_partitioning ~__context
    ~self:(Helpers.get_pool ~__context)
    ~value:`enabled ;
  __context

let evaluate_owed ?(start_sync = `Synced) ?(retry = ignore) ?read
    ?finish_destroys ~__context ~converge ~turn_off () =
  let lock =
    Gpu_lock.create
      ~dir:(Test_common.unused_path ())
      ~engaged:Xapi_pgpu.gpu_lock_engaged ()
  in
  let helper = !Xapi_globs.gpu_partition_helper in
  Xapi_globs.gpu_partition_helper := "/bin/false" ;
  Atomic.set Xapi_pgpu.start_sync (Some start_sync) ;
  let (_ : bool) =
    Fun.protect
      ~finally:(fun () ->
        Xapi_globs.gpu_partition_helper := helper ;
        Atomic.set Xapi_pgpu.start_sync None
      )
      (fun () ->
        with_gpu_lock_engaged ~engaged:true ~exists:true (fun () ->
            Gpu_lock.Gate.set_key lock ~timeout:Mtime.Span.(5 * s) Gpu_lock.On
            |> Result.iter_error (fun r -> Alcotest.fail (Gpu_lock.describe r)) ;
            Xapi_host.sync_gpu_partitioning_on ?read ~converge ~turn_off
              ?finish_destroys ~lock ~retry ~__context ()
            |> ignore
        )
      )
  in
  ()

let counted answer =
  let calls = ref 0 in
  ((fun ~held:_ ~pgpu:_ -> incr calls ; answer), calls)

let not_called name ~held:_ ~pgpu:_ = Alcotest.failf "%s was called" name

let applied ~__context pgpu =
  Db.PGPU.get_partition_applied ~__context ~self:pgpu

let the_evaluation_converges_a_card_whose_request_is_owed () =
  let __context = owed_setup () in
  let pgpu = owed_card ~__context () in
  let converge, calls = counted Xapi_gpu_converge.Done in
  evaluate_owed ~__context ~converge ~turn_off:(not_called "turn_off") () ;
  Alcotest.(check int) "converged once" 1 !calls ;
  Alcotest.(check int64) "applied caught up" 2L (applied ~__context pgpu)

let the_evaluation_leaves_a_card_whose_request_is_applied_alone () =
  let __context = owed_setup () in
  let pgpu = owed_card ~__context ~requested:2L ~applied:2L () in
  let converge, calls = counted Xapi_gpu_converge.Done in
  evaluate_owed ~__context ~converge ~turn_off:(not_called "turn_off") () ;
  Alcotest.(check int) "not converged" 0 !calls ;
  Alcotest.(check int64) "applied as before" 2L (applied ~__context pgpu)

(* The evaluation's finish of the destroys that are asked for. [finish_destroys]
   stands in for the host's, and answers what the test says *)
let counted_finish answer =
  let calls = ref 0 in
  ((fun ~held:_ -> incr calls ; answer), calls)

(* Planted fault: the evaluation does not run [finish_destroys] *)
let the_evaluation_finishes_the_destroys_that_are_asked_for () =
  let __context = owed_setup () in
  let (_ : API.ref_PGPU) = owed_card ~__context ~requested:2L ~applied:2L () in
  let finish_destroys, calls = counted_finish `Settled in
  let retries = ref 0 in
  evaluate_owed ~__context ~finish_destroys
    ~retry:(fun () -> incr retries)
    ~converge:(not_called "converge") ~turn_off:(not_called "turn_off") () ;
  Alcotest.(check int) "finished once" 1 !calls ;
  Alcotest.(check int) "no retry is asked" 0 !retries

(* Planted fault: the answer [`Retry] is dropped *)
let the_evaluation_asks_for_a_retry_when_a_destroy_is_refused () =
  let __context = owed_setup () in
  let (_ : API.ref_PGPU) = owed_card ~__context ~requested:2L ~applied:2L () in
  let finish_destroys, calls = counted_finish `Retry in
  let retries = ref 0 in
  evaluate_owed ~__context ~finish_destroys
    ~retry:(fun () -> incr retries)
    ~converge:(not_called "converge") ~turn_off:(not_called "turn_off") () ;
  Alcotest.(check int) "finished once" 1 !calls ;
  Alcotest.(check int) "one retry is asked" 1 !retries

(* The evaluation runs on its own thread while the test holds the card as a
   destroy does. Planted fault: the evaluation runs without taking the hold's
   lock *)
let the_evaluation_does_not_finish_destroys_while_a_destroy_holds_the_card () =
  let __context = owed_setup () in
  let (_ : API.ref_PGPU) = owed_card ~__context ~requested:2L ~applied:2L () in
  let finish_destroys, calls = counted_finish `Settled in
  let evaluation = ref None in
  let held =
    Xapi_host.with_gpu_partitioning_hold (fun _held ->
        evaluation :=
          Some
            (Thread.create
               (fun () ->
                 evaluate_owed ~__context ~finish_destroys
                   ~converge:(not_called "converge")
                   ~turn_off:(not_called "turn_off") ()
               )
               ()
            ) ;
        Thread.delay 1.0 ;
        Alcotest.(check int) "nothing is finished during the hold" 0 !calls
    )
  in
  Alcotest.(check bool)
    "the hold ran" true
    (match held with `Ran -> true | `Busy -> false) ;
  Option.iter Thread.join !evaluation ;
  Alcotest.(check int) "finished once after the hold" 1 !calls

let the_evaluation_turns_off_an_owed_card_whose_intent_is_disabled () =
  let __context = owed_setup () in
  let pgpu = owed_card ~__context ~intent:`disabled () in
  let turn_off, turned_off = counted Xapi_gpu_converge.Done in
  evaluate_owed ~__context ~converge:(not_called "converge") ~turn_off () ;
  Alcotest.(check int) "turned off once" 1 !turned_off ;
  Alcotest.(check int64) "applied caught up" 2L (applied ~__context pgpu)

(* Runs [n] evaluations, counting the retries that they ask *)
let failing_passes ~__context ~converge ~retries n =
  for _ = 1 to n do
    evaluate_owed ~__context ~converge ~turn_off:(not_called "turn_off")
      ~retry:(fun () -> incr retries)
      ()
  done

let a_card_that_keeps_failing_is_converged_at_most_cap_times_then_held () =
  let cap = Xapi_host.gpu_drain_attempt_cap in
  let __context = owed_setup () in
  let (_ : API.ref_PGPU) = owed_card ~__context () in
  let converge, calls = counted Xapi_gpu_converge.(Failed (Not_read "x")) in
  let retries = ref 0 in
  failing_passes ~__context ~converge ~retries cap ;
  Alcotest.(check int) "converged cap times" cap !calls ;
  Alcotest.(check int) "retried until the cap pass" (cap - 1) !retries ;
  failing_passes ~__context ~converge ~retries 1 ;
  Alcotest.(check int) "the next pass does not converge" cap !calls ;
  Alcotest.(check int) "and asks for no retry" (cap - 1) !retries

let a_new_request_on_a_held_card_counts_again_from_none () =
  let cap = Xapi_host.gpu_drain_attempt_cap in
  let __context = owed_setup () in
  let pgpu = owed_card ~__context () in
  let converge, calls = counted Xapi_gpu_converge.(Failed (Not_read "x")) in
  let retries = ref 0 in
  failing_passes ~__context ~converge ~retries (cap + 1) ;
  Alcotest.(check int) "held at the cap" cap !calls ;
  Db.PGPU.set_partition_requested ~__context ~self:pgpu ~value:3L ;
  failing_passes ~__context ~converge ~retries 1 ;
  Alcotest.(check int) "converged again" (cap + 1) !calls ;
  Alcotest.(check int) "and asked for a retry" cap !retries

(* A pass that asks for no retry (a [Refused] answer) resets the count: one
   fewer than the cap of [Not_read] passes, one of [Refused], and one fewer
   than the cap of [Not_read] passes again leave the card converged, asking a
   retry on each of those last passes. Planted fault: the
   [Owed_counts.remove] in [converge_owed_cards] is deleted; the last passes
   then reach the cap early and the card is held *)
let a_pass_that_asks_no_retry_resets_the_count () =
  let cap = Xapi_host.gpu_drain_attempt_cap in
  let __context = owed_setup () in
  let (_ : API.ref_PGPU) = owed_card ~__context () in
  let answer = ref Xapi_gpu_converge.(Failed (Not_read "x")) in
  let calls = ref 0 in
  let converge ~held:_ ~pgpu:_ = incr calls ; !answer in
  let retries = ref 0 in
  failing_passes ~__context ~converge ~retries (cap - 1) ;
  (answer :=
     Xapi_gpu_converge.(Failed (Refused Gpu.Gpu_partition_order.No_sriov))
  ) ;
  failing_passes ~__context ~converge ~retries 1 ;
  Alcotest.(check int) "the pass that asks no retry ran" cap !calls ;
  Alcotest.(check int) "and asked none" (cap - 1) !retries ;
  (answer := Xapi_gpu_converge.(Failed (Not_read "x"))) ;
  failing_passes ~__context ~converge ~retries (cap - 1) ;
  Alcotest.(check int) "the last passes all converge" ((2 * cap) - 1) !calls ;
  Alcotest.(check int) "and each asks a retry" ((2 * cap) - 2) !retries

(* Planted fault: the evaluation's call of [converge_by_intent] gives
   [~nothing:(C.Owed C.Occupied)] in place of [C.Done], so the request is never
   marked applied and stays owed on every evaluation *)
let a_request_with_nothing_to_apply_is_not_owed () =
  let __context = owed_setup () in
  let pgpu = owed_card ~__context ~intent:`not_checked () in
  let retries = ref 0 in
  let evaluate () =
    evaluate_owed ~__context ~converge:(not_called "converge")
      ~turn_off:(not_called "turn_off")
      ~retry:(fun () -> incr retries)
      ()
  in
  evaluate () ;
  Alcotest.(check int64) "applied caught up" 2L (applied ~__context pgpu) ;
  evaluate () ;
  Alcotest.(check int64) "and stays" 2L (applied ~__context pgpu) ;
  Alcotest.(check int) "no evaluation asked a retry" 0 !retries

(* Planted fault: the reapply passes [~nothing:ignore] in place of marking the
   request applied, so the request it just counted stays owed *)
let a_reapplied_request_with_nothing_to_apply_is_not_owed () =
  let __context = owed_setup () in
  let pgpu = owed_card ~__context ~intent:`not_checked () in
  Xapi_host.reapply_partition_mode_intent ~__context
    ~host:(Helpers.get_localhost ~__context)
    ~pgpu ;
  Alcotest.(check (pair int64 int64))
    "requested, applied" (3L, 3L)
    ( Db.PGPU.get_partition_requested ~__context ~self:pgpu
    , applied ~__context pgpu
    )

(* Planted fault: [converge_by_intent] reads [`inherited] as [`disabled]
   whatever the card's rows, so that the card is not converged *)
let inherited_on_a_card_with_rows_converges_it_divided () =
  let __context = owed_setup () in
  let pgpu = owed_card ~__context ~intent:`inherited () in
  let (_ : API.ref_GPU_partition) =
    make_gpu_partition ~__context ~pGPU:pgpu ()
  in
  let converge, calls = counted Xapi_gpu_converge.Done in
  evaluate_owed ~__context ~converge ~turn_off:(not_called "turn_off") () ;
  Alcotest.(check int) "converged once" 1 !calls ;
  Alcotest.(check int64) "applied caught up" 2L (applied ~__context pgpu)

(* Planted fault: [converge_by_intent] turns a card off when [`inherited]
   resolves to [`disabled], so that a hand-divided card is torn down *)
let inherited_on_a_card_with_no_rows_is_left_as_it_is () =
  let __context = owed_setup () in
  let pgpu = owed_card ~__context ~intent:`inherited () in
  evaluate_owed ~__context ~converge:(not_called "converge")
    ~turn_off:(not_called "turn_off") () ;
  Alcotest.(check int64) "applied caught up" 2L (applied ~__context pgpu)

(* Planted fault: the loop stops at the first card that raises; the card met
   second is then not applied. Whichever card is met first raises *)
let one_cards_exception_does_not_stop_the_next_card () =
  let __context = owed_setup () in
  let one = owed_card ~__context ~pci_id:"0000:01:00.0" () in
  let two = owed_card ~__context ~pci_id:"0000:02:00.0" () in
  let met = ref [] in
  let converge ~held:_ ~pgpu =
    met := pgpu :: !met ;
    if Option.is_none (List.nth_opt !met 1) then failwith "a card's crash" ;
    Xapi_gpu_converge.Done
  in
  evaluate_owed ~__context ~converge ~turn_off:(not_called "turn_off") () ;
  match List.rev !met with
  | [failing; _] ->
      let other =
        if Int.equal (Ref.compare failing one) 0 then
          two
        else
          one
      in
      Alcotest.(check int64)
        "the other card is applied" 2L (applied ~__context other) ;
      Alcotest.(check int64)
        "the failing card is still owed" 1L
        (applied ~__context failing)
  | _ ->
      Alcotest.fail "both cards must be met once"

let raising calls ~held:_ ~pgpu:_ = incr calls ; failwith "a card's crash"

(* Planted fault: the exception is dropped without a count or a retry *)
let a_card_whose_converge_raises_counts_as_a_failed_pass () =
  let __context = owed_setup () in
  let (_ : API.ref_PGPU) = owed_card ~__context () in
  let calls = ref 0 in
  let retries = ref 0 in
  failing_passes ~__context ~converge:(raising calls) ~retries 1 ;
  Alcotest.(check int) "converged once" 1 !calls ;
  Alcotest.(check int) "the pass asked for a retry" 1 !retries

(* Planted fault: the count does not stop the retries of a card that raises *)
let the_cap_stops_the_retries_of_a_card_whose_converge_raises () =
  let cap = Xapi_host.gpu_drain_attempt_cap in
  let __context = owed_setup () in
  let (_ : API.ref_PGPU) = owed_card ~__context () in
  let calls = ref 0 in
  let retries = ref 0 in
  failing_passes ~__context ~converge:(raising calls) ~retries cap ;
  Alcotest.(check int) "converged cap times" cap !calls ;
  Alcotest.(check int) "retried until the cap pass" (cap - 1) !retries ;
  failing_passes ~__context ~converge:(raising calls) ~retries 1 ;
  Alcotest.(check int) "the next pass does not converge" cap !calls ;
  Alcotest.(check int) "and asks for no retry" (cap - 1) !retries

let the_shared_loop_runs_every_card_and_answers_the_first_failure () =
  let __context = owed_setup () in
  let cards =
    List.map
      (fun pci_id ->
        let pgpu = owed_card ~__context ~pci_id () in
        let pci = Db.PGPU.get_PCI ~__context ~self:pgpu in
        (pgpu, Db.PCI.get_record ~__context ~self:pci)
      )
      ["0000:01:00.0"; "0000:02:00.0"; "0000:03:00.0"]
  in
  let ran = ref [] in
  let run pgpu =
    ran := pgpu :: !ran ;
    failwith (Ref.string_of pgpu)
  in
  let failures = Xapi_host.converge_cards ~__context ~cards ~run in
  Alcotest.(check int) "every card ran" 3 (List.length !ran) ;
  Alcotest.(check int) "every failure answered" 3 (List.length failures) ;
  match (failures, cards) with
  | (_, Failure message, _) :: _, (pgpu, _) :: _ ->
      Alcotest.(check string) "the first failure" (Ref.string_of pgpu) message
  | (_, e, _) :: _, _ ->
      Alcotest.failf "another exception: %s" (Printexc.to_string e)
  | [], _ ->
      Alcotest.fail "no failure answered"

(* Planted fault: the evaluation converges the cards though none was read *)
let an_evaluation_that_read_no_gpu_converges_no_card () =
  let __context = owed_setup () in
  let (_ : API.ref_PGPU) = owed_card ~__context () in
  let converge, converged = counted Xapi_gpu_converge.Done in
  let turn_off, turned_off = counted Xapi_gpu_converge.Done in
  evaluate_owed ~start_sync:`Held_back ~__context ~converge ~turn_off () ;
  Alcotest.(check int) "converged no card" 0 !converged ;
  Alcotest.(check int) "turned off no card" 0 !turned_off

(* The evaluation's read leaves a GPU unread, as when the GPU lock stays busy
   for it: the arm that asks for a retry, with nothing converged. Planted
   fault: the evaluation converges the cards in this arm *)
let an_evaluation_that_left_a_gpu_unread_converges_no_card () =
  let __context = owed_setup () in
  let pgpu = owed_card ~__context () in
  let read ~__context:_ ~host:_ ~read_card:_ = [pgpu] in
  let retries = ref 0 in
  let converge, converged = counted Xapi_gpu_converge.Done in
  let turn_off, turned_off = counted Xapi_gpu_converge.Done in
  evaluate_owed ~read ~__context ~converge ~turn_off
    ~retry:(fun () -> incr retries)
    () ;
  Alcotest.(check int) "converged no card" 0 !converged ;
  Alcotest.(check int) "turned off no card" 0 !turned_off ;
  Alcotest.(check int) "the evaluation asks for a retry" 1 !retries ;
  Alcotest.(check int64) "applied as before" 1L (applied ~__context pgpu)

(* A second host that is at a newer version than this one: this host is behind
   the pool's newest version *)
let make_this_host_behind ~__context =
  let this = Helpers.get_localhost ~__context in
  let other = make_host ~__context () in
  List.iter
    (fun host ->
      set_host_version ~__context ~host ~key:Xapi_globs._platform_version
        "1.0.0" ;
      set_host_version ~__context ~host ~key:Xapi_globs._xapi_version "1.0"
    )
    [this; other] ;
  set_host_version ~__context ~host:other ~key:Xapi_globs._xapi_version "99.0"

(* Planted fault: the check of the host's version in [converge_by_intent] is
   deleted; the card is then converged *)
let a_converge_on_a_host_behind_the_newest_version_reads_nothing_and_runs_no_step
    () =
  let __context = owed_setup () in
  make_this_host_behind ~__context ;
  let pgpu = owed_card ~__context ~intent:`enabled () in
  let retries = ref 0 in
  evaluate_owed ~__context ~converge:(not_called "converge")
    ~turn_off:(not_called "turn_off")
    ~retry:(fun () -> incr retries)
    () ;
  Alcotest.(check int64) "still owed" 1L (applied ~__context pgpu) ;
  Alcotest.(check int) "asks no retry" 0 !retries

(* Planted fault: the answer is [Failed], or the update check is deleted *)
let a_tear_down_on_the_newest_host_during_an_update_runs_no_step_and_asks_a_retry
    () =
  let __context = owed_setup () in
  mark_rolling_upgrade ~__context ;
  let pgpu = owed_card ~__context ~intent:`disabled () in
  let retries = ref 0 in
  evaluate_owed ~__context ~converge:(not_called "converge")
    ~turn_off:(not_called "turn_off")
    ~retry:(fun () -> incr retries)
    () ;
  Alcotest.(check int64) "still owed" 1L (applied ~__context pgpu) ;
  Alcotest.(check int) "asks a retry" 1 !retries

(* Planted fault: [asks_retry] answers true for the owed case, so that the cap
   holds the card after its passes *)
let a_tear_down_owed_during_an_update_is_not_held_by_the_attempt_cap () =
  let cap = Xapi_host.gpu_drain_attempt_cap in
  let __context = owed_setup () in
  mark_rolling_upgrade ~__context ;
  let (_ : API.ref_PGPU) = owed_card ~__context ~intent:`disabled () in
  let retries = ref 0 in
  for _ = 1 to cap + 1 do
    evaluate_owed ~__context ~converge:(not_called "converge")
      ~turn_off:(not_called "turn_off")
      ~retry:(fun () -> incr retries)
      ()
  done ;
  Alcotest.(check int) "every pass asks a retry" (cap + 1) !retries

(* Planted fault: the update check is applied to [enabled] requests too *)
let an_enabled_card_on_the_newest_host_converges_during_an_update () =
  let __context = owed_setup () in
  mark_rolling_upgrade ~__context ;
  let pgpu = owed_card ~__context ~intent:`enabled () in
  let converge, calls = counted Xapi_gpu_converge.Done in
  evaluate_owed ~__context ~converge ~turn_off:(not_called "turn_off") () ;
  Alcotest.(check int) "converged once" 1 !calls ;
  Alcotest.(check int64) "applied caught up" 2L (applied ~__context pgpu)

(* The cards that an evaluation converged, in the order met *)
let converged_cards () =
  let met = ref [] in
  ( (fun ~held:_ ~pgpu ->
      met := pgpu :: !met ;
      Xapi_gpu_converge.Done
    )
  , fun () -> List.rev !met
  )

let a_card_not_bound_to_nvidia ~__context =
  let host = Helpers.get_localhost ~__context in
  let pCI =
    make_pci ~__context ~host ~vendor_id:"10de" ~driver_name:"vfio-pci"
      ~pci_id:"0000:09:00.0" ()
  in
  let pgpu = make_pgpu ~__context ~pCI ~host () in
  Db.PGPU.set_partition_requested ~__context ~self:pgpu ~value:2L ;
  Db.PGPU.set_partition_applied ~__context ~self:pgpu ~value:2L ;
  pgpu

(* Planted fault: the cards that [take_request_for_every_card] counts are all
   of the host's, not those bound to the driver *)
let a_request_for_every_card_requests_every_card_bound_to_the_nvidia_driver () =
  let __context = owed_setup () in
  let one = owed_card ~__context ~pci_id:"0000:01:00.0" ~applied:2L () in
  let two = owed_card ~__context ~pci_id:"0000:02:00.0" ~applied:2L () in
  let other = a_card_not_bound_to_nvidia ~__context in
  Atomic.set Xapi_host.every_card_requested true ;
  let converge, met = converged_cards () in
  evaluate_owed ~__context ~converge ~turn_off:(not_called "turn_off") () ;
  Alcotest.(check (list int64))
    "the requests of the bound cards, and the other card's" [3L; 3L; 2L]
    (List.map
       (fun self -> Db.PGPU.get_partition_requested ~__context ~self)
       [one; two; other]
    ) ;
  Alcotest.(check int) "both bound cards converged" 2 (List.length (met ()))

(* Planted fault: the flag is not cleared when the evaluation takes it *)
let a_second_request_for_every_card_requests_every_card_again () =
  let __context = owed_setup () in
  let pgpu = owed_card ~__context ~applied:2L () in
  let converge, calls = counted Xapi_gpu_converge.Done in
  let evaluate () =
    Atomic.set Xapi_host.every_card_requested true ;
    evaluate_owed ~__context ~converge ~turn_off:(not_called "turn_off") ()
  in
  evaluate () ;
  evaluate () ;
  Alcotest.(check int) "converged each time" 2 !calls ;
  Alcotest.(check int64)
    "requested twice" 4L
    (Db.PGPU.get_partition_requested ~__context ~self:pgpu)

(* Planted fault: the request is taken before a successful read, so that an
   evaluation that could not read loses it *)
let the_request_for_every_card_survives_an_evaluation_that_could_not_read_the_gpus
    () =
  let __context = owed_setup () in
  let pgpu = owed_card ~__context ~applied:2L () in
  Atomic.set Xapi_host.every_card_requested true ;
  let read ~__context:_ ~host:_ ~read_card:_ = [pgpu] in
  evaluate_owed ~read ~__context ~converge:(not_called "converge")
    ~turn_off:(not_called "turn_off") () ;
  Alcotest.(check int64)
    "requested although unread" 3L
    (Db.PGPU.get_partition_requested ~__context ~self:pgpu) ;
  let converge, calls = counted Xapi_gpu_converge.Done in
  evaluate_owed ~__context ~converge ~turn_off:(not_called "turn_off") () ;
  Alcotest.(check int) "converged by the next evaluation" 1 !calls ;
  Alcotest.(check int64) "applied caught up" 3L (applied ~__context pgpu)

(* A host that cannot apply now, for example for a missing helper, keeps the
   request for the evaluation that can. Planted fault: the evaluation takes the
   flag in its switch-off arm, and counts the cards or clears the flag *)
let a_switch_off_requests_no_card_and_keeps_the_request_for_a_later_switch_on ()
    =
  let __context = make_test_database () in
  let host = Helpers.get_localhost ~__context in
  Atomic.set Xapi_host.every_card_requested true ;
  let (_ : string) =
    nvidia_host_reason ~__context (fun () ->
        Xapi_host.apply_gpu_partitioning ~__context ~host
    )
  in
  Alcotest.(check (list int64))
    "no card was requested" [0L]
    (List.map
       (fun self -> Db.PGPU.get_partition_requested ~__context ~self)
       (Db.Host.get_PGPUs ~__context ~self:host)
    ) ;
  Alcotest.(check bool)
    "the request waits for a later switch-on" true
    (Atomic.exchange Xapi_host.every_card_requested false)

(* Planted fault: [~nothing] gives an owed answer, so that the request is never
   marked applied *)
let a_card_with_nothing_to_apply_is_not_owed_after_a_switch_on () =
  let __context = owed_setup () in
  let pgpu = owed_card ~__context ~intent:`not_checked ~applied:2L () in
  Atomic.set Xapi_host.every_card_requested true ;
  evaluate_owed ~__context ~converge:(not_called "converge")
    ~turn_off:(not_called "turn_off") () ;
  Alcotest.(check int64) "applied caught up" 3L (applied ~__context pgpu)

(* Planted fault: [sync_gpu_partitioning] asks for an evaluation without the
   request for every card, as it did before the start made every card owed *)
let xapis_start_requests_every_card () =
  let __context = make_test_database () in
  Atomic.set Xapi_host.every_card_requested false ;
  Xapi_host.sync_gpu_partitioning ~__context ;
  Alcotest.(check bool)
    "every card is requested" true
    (Atomic.exchange Xapi_host.every_card_requested false)

(* Planted fault: [apply_gpu_partitioning] asks for an evaluation without the
   request for every card *)
let the_pools_switch_on_requests_every_card () =
  let __context = make_test_database () in
  let host = Helpers.get_localhost ~__context in
  Atomic.set Xapi_host.every_card_requested false ;
  let (_ : string) =
    nvidia_host_reason ~__context (fun () ->
        Xapi_host.apply_gpu_partitioning ~__context ~host
    )
  in
  Alcotest.(check bool)
    "every card is requested" true
    (Atomic.exchange Xapi_host.every_card_requested false)

(* Planted fault: the version check is after the start-sync refusal, so the
   card is answered as failed, and counted toward the cap *)
let a_converge_on_a_host_held_back_at_its_start_is_owed_not_failed () =
  let __context = owed_setup () in
  make_this_host_behind ~__context ;
  let pgpu = owed_card ~__context ~intent:`enabled () in
  let retries = ref 0 in
  evaluate_owed ~start_sync:`Held_back ~__context
    ~converge:(not_called "converge") ~turn_off:(not_called "turn_off")
    ~retry:(fun () -> incr retries)
    () ;
  Alcotest.(check int64) "still owed" 1L (applied ~__context pgpu) ;
  Alcotest.(check int) "asks no retry" 0 !retries

(* The card is held during an update, as a behind host holds it, and converges
   at the start of the host once it is at the newest version. Planted fault:
   the start's request is not made, so that the card stays owed *)
let an_upgraded_hosts_start_converges_a_card_held_during_the_update () =
  let __context = owed_setup () in
  make_this_host_behind ~__context ;
  let pgpu = owed_card ~__context ~applied:2L () in
  Atomic.set Xapi_host.every_card_requested true ;
  evaluate_owed ~__context ~converge:(not_called "converge")
    ~turn_off:(not_called "turn_off") () ;
  Alcotest.(check int64) "owed while behind" 2L (applied ~__context pgpu) ;
  let this = Helpers.get_localhost ~__context in
  set_host_version ~__context ~host:this ~key:Xapi_globs._xapi_version "99.0" ;
  Atomic.set Xapi_host.every_card_requested true ;
  let converge, calls = counted Xapi_gpu_converge.Done in
  evaluate_owed ~__context ~converge ~turn_off:(not_called "turn_off") () ;
  Alcotest.(check int) "converged at the newest version" 1 !calls ;
  Alcotest.(check int64) "applied caught up" 4L (applied ~__context pgpu)

(* The alerts that [f] sends: the message name and the body of each *)
let alerts_sent f =
  let sent = ref [] in
  let saved = !Xapi_host.send_alert in
  (Xapi_host.send_alert :=
     fun ~msg:(name, (_ : int64)) ~cls ~obj_uuid ~body ->
       if cls <> `Host then Alcotest.fail "the alert is not on the host" ;
       sent := (name, obj_uuid, body) :: !sent
  ) ;
  Fun.protect ~finally:(fun () -> Xapi_host.send_alert := saved) f ;
  List.rev !sent

let passes ~__context ~converge n =
  for _ = 1 to n do
    evaluate_owed ~__context ~converge ~turn_off:(not_called "turn_off") ()
  done

let the_message = "GPU_PARTITIONING_NOT_CONVERGED"

(* Planted fault: the card is told on every pass that finds it held *)
let a_card_held_at_the_attempt_cap_is_told_in_one_host_message () =
  let cap = Xapi_host.gpu_drain_attempt_cap in
  let __context = owed_setup () in
  let pgpu = owed_card ~__context () in
  let converge, (_ : int ref) =
    counted Xapi_gpu_converge.(Failed (Not_read "x"))
  in
  let sent = alerts_sent (fun () -> passes ~__context ~converge cap) in
  match sent with
  | [(name, obj_uuid, body)] ->
      Alcotest.(check string) "the message" the_message name ;
      Alcotest.(check string)
        "on this host"
        (Db.Host.get_uuid ~__context ~self:(Helpers.get_localhost ~__context))
        obj_uuid ;
      Alcotest.(check bool)
        "it names the GPU and the helper's error" true
        (Astring.String.is_infix
           ~affix:(Db.PGPU.get_uuid ~__context ~self:pgpu)
           body
        && Astring.String.is_infix
             ~affix:Api_errors.gpu_partition_helper_unavailable body
        )
  | _ ->
      Alcotest.failf "expected one message, got %d" (List.length sent)

(* Planted fault: the message is sent for each card *)
let two_cards_held_in_one_pass_are_told_in_one_message () =
  let cap = Xapi_host.gpu_drain_attempt_cap in
  let __context = owed_setup () in
  let one = owed_card ~__context ~pci_id:"0000:01:00.0" () in
  let two = owed_card ~__context ~pci_id:"0000:02:00.0" () in
  let converge, (_ : int ref) =
    counted Xapi_gpu_converge.(Failed (Not_read "x"))
  in
  let sent = alerts_sent (fun () -> passes ~__context ~converge cap) in
  match sent with
  | [(_, _, body)] ->
      List.iter
        (fun pgpu ->
          Alcotest.(check bool)
            "the message names the GPU" true
            (Astring.String.is_infix
               ~affix:(Db.PGPU.get_uuid ~__context ~self:pgpu)
               body
            )
        )
        [one; two]
  | _ ->
      Alcotest.failf "expected one message, got %d" (List.length sent)

(* Planted fault: the card is told at its first failed pass *)
let a_card_being_retried_is_not_told () =
  let cap = Xapi_host.gpu_drain_attempt_cap in
  let __context = owed_setup () in
  let (_ : API.ref_PGPU) = owed_card ~__context () in
  let converge, (_ : int ref) =
    counted Xapi_gpu_converge.(Failed (Not_read "x"))
  in
  let sent = alerts_sent (fun () -> passes ~__context ~converge (cap - 1)) in
  Alcotest.(check int) "no message" 0 (List.length sent)

(* Planted fault: [asks_retry] answers false for a busy VF set-up, so that the
   card is never held and never told *)
let a_card_whose_vf_setup_stays_busy_is_told_once_held () =
  let cap = Xapi_host.gpu_drain_attempt_cap in
  let __context = owed_setup () in
  let (_ : API.ref_PGPU) = owed_card ~__context () in
  let converge, (_ : int ref) =
    counted Xapi_gpu_converge.(Failed (Vfs_not_enabled Vf_busy))
  in
  let sent = alerts_sent (fun () -> passes ~__context ~converge (cap + 1)) in
  Alcotest.(check int) "told once" 1 (List.length sent)

(* Planted fault: the told card is forgotten when the count is kept *)
let a_held_card_is_told_once_per_request () =
  let cap = Xapi_host.gpu_drain_attempt_cap in
  let __context = owed_setup () in
  let pgpu = owed_card ~__context () in
  let converge, (_ : int ref) =
    counted Xapi_gpu_converge.(Failed (Not_read "x"))
  in
  let sent = alerts_sent (fun () -> passes ~__context ~converge (cap + 3)) in
  Alcotest.(check int) "told once" 1 (List.length sent) ;
  Db.PGPU.set_partition_requested ~__context ~self:pgpu ~value:3L ;
  let sent = alerts_sent (fun () -> passes ~__context ~converge cap) in
  Alcotest.(check int) "told again for the new request" 1 (List.length sent)

(* A card whose request is owed while a VM with a vGPU uses it: the evaluation
   finds the card occupied. The VM then halts, and the wake that the halt
   causes runs the evaluation again, which now finds the card free. Gives the
   card's applied count after the first evaluation and after the halt *)
let applied_before_and_after_the_vm_stops ~__context ~pgpu =
  let vm = make_vm ~__context () in
  let gPU_group = make_gpu_group ~__context () in
  let _type = make_vgpu_type ~__context ~implementation:`nvidia () in
  let (_ : API.ref_VGPU) = make_vgpu ~__context ~vM:vm ~gPU_group ~_type () in
  let occupied = ref true in
  let converge ~held:_ ~pgpu:_ =
    if !occupied then
      Xapi_gpu_converge.(Owed Occupied)
    else
      Xapi_gpu_converge.Done
  in
  let evaluate () =
    evaluate_owed ~__context ~converge ~turn_off:(not_called "turn_off") ()
  in
  evaluate () ;
  let before = applied ~__context pgpu in
  Xapi_gpu_partition.set_evaluation_waker evaluate ;
  Fun.protect
    ~finally:(fun () -> Xapi_gpu_partition.set_evaluation_waker ignore)
    (fun () ->
      occupied := false ;
      Xapi_vm_lifecycle.force_state_reset ~__context ~self:vm ~value:`Halted
    ) ;
  (before, applied ~__context pgpu)

(* Planted fault: the call in the release block is removed, or wakes only a
   leaving host; the card then stays owed after the VM stops *)
let a_card_deferred_for_a_vm_converges_at_the_wake_after_the_vm_stops () =
  let __context = owed_setup () in
  let pgpu = owed_card ~__context () in
  Alcotest.(check (pair int64 int64))
    "applied while the VM runs, and after it stops" (1L, 2L)
    (applied_before_and_after_the_vm_stops ~__context ~pgpu)

(* Planted fault: the same as above, and the card with partition rows is
   read as one with nothing to make. The scope is pinned to whole-card: under
   the targeted scope the create and the restore are made beside the VMs, so no
   VM of the card defers them. The converge here is a stand-in that is owed
   while [occupied] is set, so the case documents the whole-card world and does
   not exercise the scope itself *)
let under_the_whole_card_scope_a_kept_row_missing_from_a_gpu_a_vm_uses_is_made_after_the_vm_stops
    () =
  let __context = owed_setup () in
  let pgpu = owed_card ~__context ~intent:`inherited () in
  let (_ : API.ref_GPU_partition) =
    make_gpu_partition ~__context ~pGPU:pgpu ()
  in
  Test_gpu_partition_helper.with_write_scope Xapi_globs.Whole_card (fun () ->
      Alcotest.(check (pair int64 int64))
        "applied while the VM runs, and after it stops" (1L, 2L)
        (applied_before_and_after_the_vm_stops ~__context ~pgpu)
  )

let owed_request_tests =
  List.map
    (fun (name, test) -> (name, `Quick, test))
    [
      ( "a card deferred for a VM converges at the wake after the VM stops"
      , a_card_deferred_for_a_vm_converges_at_the_wake_after_the_vm_stops
      )
    ; ( "under the whole-card scope a kept row missing from a GPU that a VM \
         uses is made after the VM stops"
      , under_the_whole_card_scope_a_kept_row_missing_from_a_gpu_a_vm_uses_is_made_after_the_vm_stops
      )
    ; ( "the evaluation converges a card whose request is owed"
      , the_evaluation_converges_a_card_whose_request_is_owed
      )
    ; ( "the evaluation leaves a card whose request is applied alone"
      , the_evaluation_leaves_a_card_whose_request_is_applied_alone
      )
    ; ( "the evaluation turns off an owed card whose intent is disabled"
      , the_evaluation_turns_off_an_owed_card_whose_intent_is_disabled
      )
    ; ( "the evaluation finishes the destroys that are asked for"
      , the_evaluation_finishes_the_destroys_that_are_asked_for
      )
    ; ( "the evaluation asks for a retry when a destroy is refused"
      , the_evaluation_asks_for_a_retry_when_a_destroy_is_refused
      )
    ; ( "the evaluation does not finish destroys while a destroy holds the card"
      , the_evaluation_does_not_finish_destroys_while_a_destroy_holds_the_card
      )
    ; ( "a card that keeps failing is converged at most cap times, then held"
      , a_card_that_keeps_failing_is_converged_at_most_cap_times_then_held
      )
    ; ( "a new request on a held card counts again from none"
      , a_new_request_on_a_held_card_counts_again_from_none
      )
    ; ( "a pass that asks no retry resets the count"
      , a_pass_that_asks_no_retry_resets_the_count
      )
    ; ( "a request with nothing to apply is not owed"
      , a_request_with_nothing_to_apply_is_not_owed
      )
    ; ( "a reapplied request with nothing to apply is not owed"
      , a_reapplied_request_with_nothing_to_apply_is_not_owed
      )
    ; ( "inherited on a card with rows converges it divided"
      , inherited_on_a_card_with_rows_converges_it_divided
      )
    ; ( "inherited on a card with no rows is left as it is"
      , inherited_on_a_card_with_no_rows_is_left_as_it_is
      )
    ; ( "one card's exception does not stop the next card"
      , one_cards_exception_does_not_stop_the_next_card
      )
    ; ( "a card whose converge raises counts as a failed pass"
      , a_card_whose_converge_raises_counts_as_a_failed_pass
      )
    ; ( "the cap stops the retries of a card whose converge raises"
      , the_cap_stops_the_retries_of_a_card_whose_converge_raises
      )
    ; ( "the shared loop runs every card and answers the first failure"
      , the_shared_loop_runs_every_card_and_answers_the_first_failure
      )
    ; ( "an evaluation that read no GPU converges no card"
      , an_evaluation_that_read_no_gpu_converges_no_card
      )
    ; ( "an evaluation that left a GPU unread converges no card"
      , an_evaluation_that_left_a_gpu_unread_converges_no_card
      )
    ; ( "a converge on a host behind the newest version reads nothing and runs \
         no step"
      , a_converge_on_a_host_behind_the_newest_version_reads_nothing_and_runs_no_step
      )
    ; ( "a tear-down on the newest host during an update runs no step and asks \
         a retry"
      , a_tear_down_on_the_newest_host_during_an_update_runs_no_step_and_asks_a_retry
      )
    ; ( "a tear-down owed during an update is not held by the attempt cap"
      , a_tear_down_owed_during_an_update_is_not_held_by_the_attempt_cap
      )
    ; ( "an enabled card on the newest host converges during an update"
      , an_enabled_card_on_the_newest_host_converges_during_an_update
      )
    ; ( "a request for every card requests every card bound to the nvidia driver"
      , a_request_for_every_card_requests_every_card_bound_to_the_nvidia_driver
      )
    ; ( "a repeated switch-on requests every card again"
      , a_second_request_for_every_card_requests_every_card_again
      )
    ; ("xapi's start requests every card", xapis_start_requests_every_card)
    ; ( "the pool's switch-on requests every card"
      , the_pools_switch_on_requests_every_card
      )
    ; ( "a converge on a host held back at its start is owed, not failed"
      , a_converge_on_a_host_held_back_at_its_start_is_owed_not_failed
      )
    ; ( "a switch-off requests no card and keeps the request for a later \
         switch-on"
      , a_switch_off_requests_no_card_and_keeps_the_request_for_a_later_switch_on
      )
    ; ( "the request for every card survives an evaluation that could not read \
         the GPUs"
      , the_request_for_every_card_survives_an_evaluation_that_could_not_read_the_gpus
      )
    ; ( "a card with nothing to apply is not owed after a switch-on"
      , a_card_with_nothing_to_apply_is_not_owed_after_a_switch_on
      )
    ; ( "an upgraded host's start converges a card held during the update"
      , an_upgraded_hosts_start_converges_a_card_held_during_the_update
      )
    ; ( "a card held at the attempt cap is told in one host message"
      , a_card_held_at_the_attempt_cap_is_told_in_one_host_message
      )
    ; ( "two cards held in one pass are told in one message"
      , two_cards_held_in_one_pass_are_told_in_one_message
      )
    ; ("a card being retried is not told", a_card_being_retried_is_not_told)
    ; ( "a card whose VF set-up stays busy is told once it is held"
      , a_card_whose_vf_setup_stays_busy_is_told_once_held
      )
    ; ( "a held card is told once per request"
      , a_held_card_is_told_once_per_request
      )
    ]

let test =
  ("test_host_join_restriction", `Quick, test_host_join_restriction)
  :: List.map sync_gpu_partitioning
       [
         ("sync: another vendor's GPU", [["8086"]], "no_partitionable_gpu")
       ; ("sync: an NVIDIA GPU", [["10de"]], "pool_disabled")
       ; ( "sync: an NVIDIA GPU added after a first sync"
         , [["8086"]; ["10de"]]
         , "pool_disabled"
         )
       ]
  @ List.map status_at_start
      [
        ( "start: after a boot, a host not wanted shows inactive"
        , true
        , false
        , "inactive"
        )
      ; ( "start: after a boot, a host not wanted whose lock a daemon takes \
           shows leaving"
        , true
        , true
        , "leaving"
        )
      ]
  @ List.map partition_modes_at_start
      [
        ( "sync: xapi restart, every GPU keeps its partition_mode"
        , false
        , no_division_evidence @ division_evidence
        , None
        )
      ; ( "sync: first start after a boot, GPUs showing no division read \
           not_in_use"
        , true
        , no_division_evidence
        , Some `not_in_use
        )
      ; ( "sync: first start after a boot, GPUs that may be divided read \
           possibly_enabled"
        , true
        , division_evidence
        , Some `possibly_enabled
        )
      ]
  @ List.map gpu_lock_release_steps
      Xapi_host.
        [
          ("release: no lock object, nothing locks", None, false, [])
        ; ("release: no lock object, a daemon locks", None, true, [Disengage])
        ; ("release: key off, nothing locks", Some Gpu_lock.Off, false, [])
        ; ( "release: key off, a daemon locks"
          , Some Gpu_lock.Off
          , true
          , [Disengage]
          )
        ; ( "release: a stale pending key"
          , Some Gpu_lock.Pending
          , false
          , [Turn_key_off]
          )
        ; ( "release: key pending, a daemon locks"
          , Some Gpu_lock.Pending
          , true
          , [Turn_key_off; Disengage]
          )
        ; ( "release: key on, a daemon locks"
          , Some Gpu_lock.On
          , true
          , [Turn_key_off; Disengage]
          )
        ; ( "release: key on, nothing locks"
          , Some Gpu_lock.On
          , false
          , [Warn_key_on]
          )
        ]
  @ List.map release_or_leave
      [
        ( "release: xenopsd agrees, so neither daemon takes the lock"
        , None
        , Some Gpu_lock.On
        , true
        , true
        , Some false
        , false
        , [false]
        , "inactive"
        )
      ; ( "release: xenopsd still busy, so xapi keeps taking the lock and the \
           host shows leaving"
        , None
        , Some Gpu_lock.On
        , true
        , true
        , Some true
        , true
        , [false]
        , "leaving"
        )
      ; ( "release: xenopsd busy, so xapi's change is undone and the host \
           shows leaving"
        , None
        , Some Gpu_lock.Off
        , false
        , true
        , Some true
        , false
        , [false]
        , "leaving"
        )
      ; ( "release: the call to xenopsd fails, so xapi keeps taking the lock \
           and the host shows leaving"
        , None
        , Some Gpu_lock.On
        , true
        , true
        , None
        , true
        , [false]
        , "leaving"
        )
      ; ( "release: nothing engaged, so xenopsd is not asked"
        , None
        , None
        , false
        , false
        , Some false
        , false
        , []
        , "inactive"
        )
      ; ( "release: only xenopsd's file, so xenopsd is asked"
        , None
        , Some Gpu_lock.Off
        , false
        , true
        , Some false
        , false
        , [false]
        , "inactive"
        )
      ; ( "release: only xapi engaged, so both stop"
        , None
        , Some Gpu_lock.Off
        , true
        , false
        , Some false
        , false
        , [false]
        , "inactive"
        )
      ; ( "leave: a host whose GPU may be divided keeps its locks"
        , Some `enabled
        , Some Gpu_lock.On
        , true
        , true
        , Some false
        , true
        , []
        , "leaving"
        )
      ; ( "leave: a half climb is brought on, and a GPU that may be divided \
           keeps the locks"
        , Some `enabled
        , Some Gpu_lock.Pending
        , true
        , true
        , Some true
        , true
        , [true]
        , "leaving"
        )
      ; ( "leave: a key off finishes the release without reading a GPU"
        , Some `enabled
        , Some Gpu_lock.Off
        , true
        , true
        , Some false
        , false
        , [false]
        , "inactive"
        )
      ]
  @ List.map gpu_lock_engaged_at_start
      [
        ("start: the engaged file exists, so xapi takes the lock", true)
      ; ("start: no engaged file, so xapi does not take the lock", false)
      ]
  @ gpu_partitioning_tests
  @ owed_request_tests
