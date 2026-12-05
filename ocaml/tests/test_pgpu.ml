(*
 * Copyright (C) 2013 Citrix Systems Inc.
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

module T = Test_common
module VGPU_T = Test_vgpu_common

(*--- Helper functions ---*)

let on_host_with_k2 (f : Context.t -> API.ref_PGPU -> 'a) =
  let __context = T.make_test_database () in
  let p = VGPU_T.(make_pgpu ~__context default_k2) in
  f __context p

let assert_raises_api_error msg expected_error f =
  match f () with
  | exception Api_errors.(Server_error (actual_error, _)) ->
      Alcotest.(check string) msg expected_error actual_error
  | _ ->
      Alcotest.fail msg

(*--- Xapi_pgpu.assert_can_run_VGPU tests ---*)

let test_can_run_VGPU_succeeds_empty_pgpu () =
  on_host_with_k2 (fun __context p ->
      let vgpu = VGPU_T.(make_vgpu ~__context k260q) in
      Xapi_pgpu.assert_can_run_VGPU ~__context ~self:p ~vgpu
  )

let test_can_run_VGPU_succeeds_enabled_types () =
  on_host_with_k2 (fun __context p ->
      let vgpus =
        VGPU_T.(List.map (make_vgpu ~__context) [k200; k240q; k260q])
      in
      ignore
        (List.map
           (fun vgpu -> Xapi_pgpu.assert_can_run_VGPU ~__context ~self:p ~vgpu)
           vgpus
        )
  )

let test_can_run_VGPU_succeeds_same_type () =
  on_host_with_k2 (fun __context p ->
      let (_ : API.ref_VGPU) =
        VGPU_T.(make_vgpu ~__context ~resident_on:p k260q)
      in
      let vgpu = VGPU_T.(make_vgpu ~__context k260q) in
      Xapi_pgpu.assert_can_run_VGPU ~__context ~self:p ~vgpu
  )

let test_can_run_VGPU_fails_unsupported_types () =
  on_host_with_k2 (fun __context p ->
      let vgpus = VGPU_T.(List.map (make_vgpu ~__context) [k100; k140q]) in
      ignore
        (List.map
           (fun vgpu ->
             assert_raises_api_error "test_can_run_VGPU_fails_unsupported_types"
               Api_errors.vgpu_type_not_supported (fun () ->
                 Xapi_pgpu.assert_can_run_VGPU ~__context ~self:p ~vgpu
             )
           )
           vgpus
        )
  )

let test_can_run_VGPU_fails_disabled_type () =
  on_host_with_k2 (fun __context p ->
      let vgpu = VGPU_T.(make_vgpu ~__context k200) in
      let vgpu_type = Db.VGPU.get_type ~__context ~self:vgpu in
      Db.PGPU.remove_enabled_VGPU_types ~__context ~self:p ~value:vgpu_type ;
      assert_raises_api_error "test_can_run_VGPU_fails_disabled_type"
        Api_errors.vgpu_type_not_enabled (fun () ->
          Xapi_pgpu.assert_can_run_VGPU ~__context ~self:p ~vgpu
      )
  )

let test_can_run_VGPU_fails_different_type () =
  on_host_with_k2 (fun __context p ->
      let (_ : API.ref_VGPU) =
        VGPU_T.(make_vgpu ~__context ~resident_on:p k260q)
      in
      let vgpu = VGPU_T.(make_vgpu ~__context k240q) in
      assert_raises_api_error "test_can_run_VGPU_fails_different_type"
        Api_errors.vgpu_type_not_compatible_with_running_type (fun () ->
          Xapi_pgpu.assert_can_run_VGPU ~__context ~self:p ~vgpu
      )
  )

let test_can_run_VGPU_fails_no_capacity () =
  on_host_with_k2 (fun __context p ->
      (* Fill up the pGPU with 2 x K260Q *)
      let (_ : API.ref_VGPU list) =
        VGPU_T.(List.map (make_vgpu ~__context ~resident_on:p) [k260q; k260q])
      in
      (* Should fail to put another one on *)
      let vgpu = VGPU_T.(make_vgpu ~__context k260q) in
      assert_raises_api_error "test_can_run_VGPU_fails_no_capacity"
        Api_errors.pgpu_insufficient_capacity_for_vgpu (fun () ->
          Xapi_pgpu.assert_can_run_VGPU ~__context ~self:p ~vgpu
      )
  )

(*--- Xapi_pgpu.get_remaining_capacity tests ---*)

let check_capacity_is ~__context expected_capacity pgpu vgpu_type =
  let vgpu_type = Xapi_vgpu_type.find_or_create ~__context vgpu_type in
  Alcotest.(check int64)
    "check_capacity_is" expected_capacity
    (Xapi_pgpu.get_remaining_capacity ~__context ~self:pgpu ~vgpu_type)

let expected_capacities = VGPU_T.[(k200, 8L); (k240q, 4L); (k260q, 2L)]

let test_remaining_capacity_unsupported_types () =
  on_host_with_k2 (fun __context p ->
      ignore (List.map (check_capacity_is ~__context 0L p) VGPU_T.[k100; k140q])
  )

let test_remaining_capacity_supported_types () =
  on_host_with_k2 (fun __context p ->
      ignore
        (List.map
           (fun (v, c) -> check_capacity_is ~__context c p v)
           expected_capacities
        )
  )

let test_remaining_capacity_decreases () =
  on_host_with_k2 (fun __context _ ->
      let rec check_remaining_capacity_and_fill p c vgpu_type =
        check_capacity_is ~__context c p vgpu_type ;
        if c > 0L then (
          ignore VGPU_T.(make_vgpu ~__context ~resident_on:p vgpu_type) ;
          check_remaining_capacity_and_fill p (Int64.sub c 1L) vgpu_type
        )
      in
      ignore
        (List.map
           (fun (vgpu_type, capacity) ->
             let p = VGPU_T.(make_pgpu ~__context default_k2) in
             check_remaining_capacity_and_fill p capacity vgpu_type
           )
           expected_capacities
        )
  )

(*--- Xapi_pgpu.set_GPU_group ---*)

let test_set_GPU_group_succeeds_empty_pgpu () =
  on_host_with_k2 (fun __context p ->
      let group_ref = T.make_gpu_group ~__context () in
      Xapi_pgpu.set_GPU_group ~__context ~self:p ~value:group_ref
  )

let test_set_GPU_group_succeeds_orphan_vgpu () =
  (* This is OK since vGPUs can be created on empty GPU groups *)
  on_host_with_k2 (fun __context p ->
      let group, group' =
        (T.make_gpu_group ~__context (), T.make_gpu_group ~__context ())
      in
      Xapi_pgpu.set_GPU_group ~__context ~self:p ~value:group ;
      let (_ : API.ref_VGPU) = T.make_vgpu ~__context ~gPU_group:group () in
      Xapi_pgpu.set_GPU_group ~__context ~self:p ~value:group'
  )

let test_set_GPU_group_fails_resident_vgpu () =
  on_host_with_k2 (fun __context p ->
      let group, group' =
        (T.make_gpu_group ~__context (), T.make_gpu_group ~__context ())
      in
      Xapi_pgpu.set_GPU_group ~__context ~self:p ~value:group ;
      ignore VGPU_T.(make_vgpu ~__context ~resident_on:p k200) ;
      assert_raises_api_error "test_set_GPU_group_fails_resident_vgpu"
        Api_errors.pgpu_in_use_by_vm (fun () ->
          Xapi_pgpu.set_GPU_group ~__context ~self:p ~value:group'
      )
  )

let test_can_run_vgpu =
  [
    ( "test_can_run_VGPU_succeeds_empty_pgpu"
    , `Quick
    , test_can_run_VGPU_succeeds_empty_pgpu
    )
  ; ( "test_can_run_VGPU_succeeds_enabled_types"
    , `Quick
    , test_can_run_VGPU_succeeds_enabled_types
    )
  ; ( "test_can_run_VGPU_succeeds_same_type"
    , `Quick
    , test_can_run_VGPU_succeeds_same_type
    )
  ; ( "test_can_run_VGPU_fails_unsupported_types"
    , `Quick
    , test_can_run_VGPU_fails_unsupported_types
    )
  ; ( "test_can_run_VGPU_fails_disabled_type"
    , `Quick
    , test_can_run_VGPU_fails_disabled_type
    )
  ; ( "test_can_run_VGPU_fails_different_type"
    , `Quick
    , test_can_run_VGPU_fails_different_type
    )
  ; ( "test_can_run_VGPU_fails_no_capacity"
    , `Quick
    , test_can_run_VGPU_fails_no_capacity
    )
  ]

let test_remaining_capacity =
  [
    ( "test_remaining_capacity_unsupported_types"
    , `Quick
    , test_remaining_capacity_unsupported_types
    )
  ; ( "test_remaining_capacity_supported_types"
    , `Quick
    , test_remaining_capacity_supported_types
    )
  ; ( "test_remaining_capacity_decreases"
    , `Quick
    , test_remaining_capacity_decreases
    )
  ]

let test_set_GPU_group =
  [
    ( "test_set_GPU_group_succeeds_empty_pgpu"
    , `Quick
    , test_set_GPU_group_succeeds_empty_pgpu
    )
  ; ( "test_set_GPU_group_succeeds_orphan_vgpu"
    , `Quick
    , test_set_GPU_group_succeeds_orphan_vgpu
    )
  ; ( "test_set_GPU_group_fails_resident_vgpu"
    , `Quick
    , test_set_GPU_group_fails_resident_vgpu
    )
  ]

(*--- Xapi_pgpu.update_partition_mode tests ---*)

(* Each row: the value before, the axes read, the value written *)
let test_partition_mode =
  let open Gpu.Partition_mode in
  List.map
    (fun (name, before, axes, expected) ->
      ( name
      , `Quick
      , fun () ->
          let __context = T.make_test_database () in
          let self = T.make_pgpu ~__context ~partition_mode:before () in
          Xapi_pgpu.update_partition_mode ~__context ~self axes ;
          Alcotest.(check string)
            name
            (API.partition_mode_to_string expected)
            (API.partition_mode_to_string
               (Db.PGPU.get_partition_mode ~__context ~self)
            )
      )
    )
    [
      ("no axes: not_supported", `unknown, [], `not_supported)
    ; ("never divided, unread: unknown", `not_supported, [None], `unknown)
    ; ("one axis, undivided: disabled", `unknown, [Some Disabled], `disabled)
    ; ( "one of two axes partitioned: enabled"
      , `disabled
      , [Some Enabled; Some Disabled]
      , `enabled
      )
    ; ( "divided, one of two axes unread: possibly_enabled"
      , `enabled
      , [Some Enabled; None]
      , `possibly_enabled
      )
    ; ( "one axis, pending: enable_on_reboot"
      , `possibly_enabled
      , [Some Enable_on_reboot]
      , `enable_on_reboot
      )
    ; ( "pending division, unread: possibly_enabled"
      , `enable_on_reboot
      , [None]
      , `possibly_enabled
      )
    ]

(*--- Xapi_pgpu.sync_held_back and sync_gpus ---*)

(* The coordinator (this host) and a second host, both at one version; returns
   both *)
let pool_of_two ~gpu_partitioning =
  let __context = T.make_test_database () in
  let master = Helpers.get_localhost ~__context in
  let other = T.make_host ~__context () in
  List.iter
    (fun host ->
      T.set_host_version ~__context ~host ~key:Xapi_globs._platform_version
        "1.0.0" ;
      T.set_host_version ~__context ~host ~key:Xapi_globs._xapi_version "1.0"
    )
    [master; other] ;
  Db.Pool.set_gpu_partitioning ~__context
    ~self:(Helpers.get_pool ~__context)
    ~value:gpu_partitioning ;
  (__context, master, other)

let ahead ~__context host =
  T.set_host_version ~__context ~host ~key:Xapi_globs._xapi_version "99.0"

let held_back name expected ~__context host =
  Alcotest.(check bool) name expected (Xapi_pgpu.sync_held_back ~__context ~host)

let test_held_back_disabled_behind_host_syncs () =
  let __context, master, other = pool_of_two ~gpu_partitioning:`disabled in
  ahead ~__context other ;
  held_back "behind, setting disabled" false ~__context master

let test_held_back_newest_host_syncs () =
  let __context, _, other = pool_of_two ~gpu_partitioning:`enabled in
  ahead ~__context other ;
  held_back "newest host" false ~__context other

let test_held_back_behind_host () =
  let __context, master, other = pool_of_two ~gpu_partitioning:`enabled in
  ahead ~__context other ;
  held_back "behind host" true ~__context master

(* default_policy means disabled in this version *)
let test_held_back_default_policy_behind_host_syncs () =
  let __context, master, other =
    pool_of_two ~gpu_partitioning:`default_policy
  in
  ahead ~__context other ;
  held_back "behind, setting default_policy" false ~__context master

let test_held_back_same_versions () =
  let __context, master, other = pool_of_two ~gpu_partitioning:`enabled in
  held_back "coordinator" false ~__context master ;
  held_back "other host" false ~__context other

(* Edits the pool's row in the database, as a coordinator of another version
   holds it *)
let edit_pool_row ~__context edit =
  let open Xapi_database.Db_cache_types in
  let pool = Ref.string_of (Helpers.get_pool ~__context) in
  let edit_pool = Table.update 0L pool Row.empty edit in
  Xapi_database.Db_ref.update_database
    (Context.database_of __context)
    (Database.update (TableSet.update 0L "pool" Table.empty edit_pool))

(* A coordinator of a version without the setting: it is read as not
   enabled *)
let test_held_back_no_field () =
  let __context, master, other = pool_of_two ~gpu_partitioning:`enabled in
  ahead ~__context other ;
  edit_pool_row ~__context
    (Xapi_database.Db_cache_types.Row.remove 0L "gpu_partitioning") ;
  held_back "coordinator without the setting" false ~__context master

(* A value of a later version: it is read as not enabled *)
let test_held_back_unknown_value () =
  let __context, master, other = pool_of_two ~gpu_partitioning:`enabled in
  ahead ~__context other ;
  edit_pool_row ~__context
    (Xapi_database.Db_cache_types.Row.add 0L "gpu_partitioning"
       (Schema.Value.String "a_later_value")
    ) ;
  held_back "a value this version does not know" false ~__context master

let local_pgpus ~__context =
  Db.Host.get_PGPUs ~__context ~self:(Helpers.get_localhost ~__context)
  |> List.map Ref.string_of
  |> List.sort String.compare

let sync_result = function `Synced -> "synced" | `Held_back -> "held back"

(* Held back, the sync does not run: it would remove the GPU records that the
   test's machine does not have *)
let test_sync_gpus_behind_host_held_back () =
  let __context, master, other = pool_of_two ~gpu_partitioning:`enabled in
  ahead ~__context other ;
  let pCI = T.make_pci ~__context ~host:master ~vendor_id:"10de" () in
  let (_ : API.ref_PGPU) = T.make_pgpu ~__context ~pCI ~host:master () in
  let before = local_pgpus ~__context in
  let result = Xapi_pgpu.sync_gpus ~__context () in
  Alcotest.(check (pair string (list string)))
    "held back, rows unchanged" ("held back", before)
    (sync_result result, local_pgpus ~__context)

(* The sync's mutex is released after a held-back sync *)
let test_sync_gpus_held_back_twice () =
  let __context, _, other = pool_of_two ~gpu_partitioning:`enabled in
  ahead ~__context other ;
  let first = Xapi_pgpu.sync_gpus ~__context () in
  let second = Xapi_pgpu.sync_gpus ~__context () in
  Alcotest.(check (pair string string))
    "both held back" ("held back", "held back")
    (sync_result first, sync_result second)

(* Not held back, the sync runs. With no GPU rows it reads nothing of the
   test's machine *)
let test_sync_gpus_one_version_synced () =
  let __context, _, _ = pool_of_two ~gpu_partitioning:`enabled in
  Context.set_test_rpc __context (Mock_rpc.rpc __context) ;
  Xapi_pgpu.sync_gpus ~__context ()
  |> sync_result
  |> Alcotest.(check string) "synced" "synced"

(* What [f] leaves in Xapi_pgpu.start_sync, read as text, when [before] was
   stored first; the value is cleared before and after *)
let start_sync_after ?(before = None) f =
  let stored () = Atomic.get Xapi_pgpu.start_sync |> Option.map sync_result in
  Atomic.set Xapi_pgpu.start_sync before ;
  Fun.protect
    ~finally:(fun () -> Atomic.set Xapi_pgpu.start_sync None)
    (fun () ->
      let (_ : 'a) = f () in
      stored ()
    )

let test_sync_gpus_start_stores_held_back () =
  let __context, _, other = pool_of_two ~gpu_partitioning:`enabled in
  ahead ~__context other ;
  start_sync_after (fun () -> Xapi_pgpu.sync_gpus ~__context ())
  |> Alcotest.(check (option string)) "stored" (Some "held back")

let test_sync_gpus_start_stores_synced () =
  let __context, _, _ = pool_of_two ~gpu_partitioning:`enabled in
  Context.set_test_rpc __context (Mock_rpc.rpc __context) ;
  start_sync_after (fun () -> Xapi_pgpu.sync_gpus ~__context ())
  |> Alcotest.(check (option string)) "stored" (Some "synced")

(*--- Xapi_pgpu.scan ---*)

(* Gives each sync of the scan [rpc] while [f] runs *)
let with_scan_rpc rpc f =
  Xapi_pgpu.scan_test_rpc := Some rpc ;
  Fun.protect ~finally:(fun () -> Xapi_pgpu.scan_test_rpc := None) f

(* Answers the GPU group updates that a sync makes when the host has GPU
   rows; [during] runs first, while the sync holds its lock *)
let sync_rpc ~during __context call =
  during () ;
  match call.Rpc.name with
  | "GPU_group.update_enabled_VGPU_types"
  | "GPU_group.update_supported_VGPU_types" ->
      Rpc.{success= true; contents= Rpc.String ""; is_notification= false}
  | _ ->
      Mock_rpc.rpc __context call

(* A GPU of a vendor with no vGPU types of its own: passthrough only *)
let make_gpu ~__context ~host ~dom0_access =
  let pCI = T.make_pci ~__context ~host ~class_id:"0300" ~vendor_id:"1234" () in
  T.make_pgpu ~__context ~pCI ~host ~dom0_access ()

(* A scan that must not apply GPU partitioning: [apply] fails if it is called *)
let scan ~__context ~host =
  let apply ~__context:_ ~timeout:_ ~pgpu:_ =
    Alcotest.fail "apply was called"
  in
  Xapi_pgpu.scan ~apply ~__context ~host ~with_gpu_partitioning:`no
    ~pgpu:Ref.null

let test_scan_behind_host_refused () =
  let __context, master, other = pool_of_two ~gpu_partitioning:`enabled in
  ahead ~__context other ;
  Alcotest.check_raises "refused"
    Api_errors.(Server_error (not_supported_during_upgrade, []))
    (fun () -> scan ~__context ~host:master)

(* Another sync holds the lock longer than the call waits; the sync that
   covers the call still runs once the lock is free *)
let test_scan_lock_held () =
  let __context, master, _ = pool_of_two ~gpu_partitioning:`disabled in
  with_scan_rpc (Mock_rpc.rpc __context) @@ fun () ->
  Xapi_stdext_threads.Threadext.Mutex.execute Xapi_pgpu.update_gpus_m (fun () ->
      Alcotest.check_raises "busy"
        Api_errors.(
          Server_error
            (other_operation_in_progress, ["host"; Ref.string_of master])
        )
        (fun () ->
          Xapi_pgpu.scan_within ~__context ~timeout:(Some Mtime.Span.(20 * ms))
        )
  ) ;
  Xapi_pgpu.scan_within ~__context ~timeout:None

(* A call reads the result of the sync that covers it: the host falls behind
   while the first sync runs, so the next call's sync is held back *)
let test_scan_reads_its_sync () =
  let __context, master, other = pool_of_two ~gpu_partitioning:`enabled in
  let during () = ahead ~__context other in
  let (_ : API.ref_PGPU) =
    make_gpu ~__context ~host:master ~dom0_access:`enabled
  in
  with_scan_rpc (sync_rpc ~during __context) @@ fun () ->
  scan ~__context ~host:master ;
  Alcotest.check_raises "held back"
    Api_errors.(Server_error (not_supported_during_upgrade, []))
    (fun () -> scan ~__context ~host:master)

(* At the first start after a boot, the start reads dom0 access from the boot
   configuration; a scan keeps the stored value, here a change pending until
   the next boot *)
let test_scan_keeps_dom0_access () =
  let __context, master, _ = pool_of_two ~gpu_partitioning:`disabled in
  with_scan_rpc (sync_rpc ~during:ignore __context) @@ fun () ->
  let self = make_gpu ~__context ~host:master ~dom0_access:`disable_on_reboot in
  let on_system_boot = !Xapi_globs.on_system_boot in
  Xapi_globs.on_system_boot := true ;
  Fun.protect
    ~finally:(fun () -> Xapi_globs.on_system_boot := on_system_boot)
    (fun () -> scan ~__context ~host:master) ;
  Db.PGPU.get_dom0_access ~__context ~self
  |> API.pci_dom0_access_to_string
  |> Alcotest.(check string) "kept" "disable_on_reboot"

(* A scan whose sync refreshes the records lets the GPUs be read, also where
   the start's sync was held back *)
let test_scan_ends_the_read_hold () =
  let __context, master, _ = pool_of_two ~gpu_partitioning:`disabled in
  with_scan_rpc (Mock_rpc.rpc __context) @@ fun () ->
  start_sync_after ~before:(Some `Held_back) (fun () ->
      scan ~__context ~host:master
  )
  |> Alcotest.(check (option string)) "stored" (Some "synced")

(* A refused scan changes nothing the start stored *)
let test_scan_refused_stores_nothing () =
  let __context, master, other = pool_of_two ~gpu_partitioning:`enabled in
  ahead ~__context other ;
  start_sync_after (fun () ->
      Alcotest.check_raises "refused"
        Api_errors.(Server_error (not_supported_during_upgrade, []))
        (fun () -> scan ~__context ~host:master)
  )
  |> Alcotest.(check (option string)) "stored" None

(* A scan with [with_gpu_partitioning] whose [apply] is [apply] *)
let scan_with ?(pgpu = Ref.null) ~apply ~with_gpu_partitioning ~__context ~host
    () =
  Xapi_pgpu.scan ~apply ~__context ~host ~with_gpu_partitioning ~pgpu

(* The sync is done when [apply] is called *)
let test_scan_yes_applies_after_sync () =
  let __context, master, _ = pool_of_two ~gpu_partitioning:`disabled in
  let seen = ref "not called" in
  let apply ~__context:_ ~timeout:_ ~pgpu:_ =
    seen :=
      Option.fold ~none:"nothing" ~some:sync_result
        (Atomic.get Xapi_pgpu.start_sync)
  in
  with_scan_rpc (Mock_rpc.rpc __context) @@ fun () ->
  start_sync_after ~before:(Some `Held_back) (fun () ->
      scan_with ~apply ~with_gpu_partitioning:`yes ~__context ~host:master ()
  )
  |> Alcotest.(check (option string)) "stored" (Some "synced") ;
  Alcotest.(check string) "stored when applied" "synced" !seen

let test_scan_no_applies_nothing () =
  let __context, master, _ = pool_of_two ~gpu_partitioning:`disabled in
  let calls = ref 0 in
  let apply ~__context:_ ~timeout:_ ~pgpu:_ = incr calls in
  with_scan_rpc (Mock_rpc.rpc __context) @@ fun () ->
  scan_with ~apply ~with_gpu_partitioning:`no ~__context ~host:master () ;
  Alcotest.(check int) "calls" 0 !calls

(* A host behind the pool's newest version stores nothing and applies nothing *)
let test_scan_held_back_yes_applies_nothing () =
  let __context, master, other = pool_of_two ~gpu_partitioning:`enabled in
  ahead ~__context other ;
  let calls = ref 0 in
  let apply ~__context:_ ~timeout:_ ~pgpu:_ = incr calls in
  Alcotest.check_raises "refused"
    Api_errors.(Server_error (not_supported_during_upgrade, []))
    (fun () ->
      scan_with ~apply ~with_gpu_partitioning:`yes ~__context ~host:master ()
    ) ;
  Alcotest.(check int) "calls" 0 !calls

(* The sync and the application share one limit: the application gets what
   the sync left of it *)
let test_scan_yes_gets_the_time_left () =
  let __context, master, _ = pool_of_two ~gpu_partitioning:`disabled in
  let limit = Mtime.Span.(10 * s) in
  let given = ref limit in
  let apply ~__context:_ ~timeout ~pgpu:_ = given := timeout in
  let during () = Thread.delay 0.05 in
  let before = !Xapi_globs.gpu_partitioning_apply_timeout in
  Xapi_globs.gpu_partitioning_apply_timeout := limit ;
  Fun.protect
    ~finally:(fun () -> Xapi_globs.gpu_partitioning_apply_timeout := before)
    (fun () ->
      with_scan_rpc (sync_rpc ~during __context) @@ fun () ->
      let (_ : API.ref_PGPU) =
        make_gpu ~__context ~host:master ~dom0_access:`enabled
      in
      scan_with ~apply ~with_gpu_partitioning:`yes ~__context ~host:master ()
    ) ;
  Alcotest.(check bool)
    "less than the limit" true
    (Mtime.Span.is_shorter !given ~than:limit)

(* What [apply] raises reaches the caller, after the sync *)
let test_scan_apply_error_reaches_the_caller () =
  let __context, master, _ = pool_of_two ~gpu_partitioning:`disabled in
  let error = Api_errors.(Server_error (operation_not_allowed, ["reason"])) in
  let apply ~__context:_ ~timeout:_ ~pgpu:_ = raise error in
  with_scan_rpc (Mock_rpc.rpc __context) @@ fun () ->
  start_sync_after (fun () ->
      Alcotest.check_raises "raised" error (fun () ->
          scan_with ~apply ~with_gpu_partitioning:`yes ~__context ~host:master
            ()
      )
  )
  |> Alcotest.(check (option string)) "synced anyway" (Some "synced")

(* What a scan's application is given for the GPU, and when *)
let applied_to ~pgpu ~with_gpu_partitioning ~__context ~host =
  let given = ref None in
  let apply ~__context:_ ~timeout:_ ~pgpu =
    given :=
      Some
        ( pgpu
        , Option.fold ~none:"nothing" ~some:sync_result
            (Atomic.get Xapi_pgpu.start_sync)
        )
  in
  let stored =
    start_sync_after ~before:(Some `Held_back) (fun () ->
        scan_with ?pgpu ~apply ~with_gpu_partitioning ~__context ~host ()
    )
  in
  (!given, stored)

let gpu_and_sync = Alcotest.(option (pair (Alcotest_comparators.ref ()) string))

(* The datamodel supplies the null default for a client that sends no GPU; this
   covers the host-side meaning of null only: the application is given the null
   reference, so that every GPU of the host is covered.
   Planted fault: scan passes a non-null reference, or none, to [apply] when
   the call names no GPU *)
let test_an_old_clients_scan_without_the_parameter_is_unchanged () =
  let __context, master, _ = pool_of_two ~gpu_partitioning:`disabled in
  with_scan_rpc (Mock_rpc.rpc __context) @@ fun () ->
  let given, _ =
    applied_to ~pgpu:None ~with_gpu_partitioning:`yes ~__context ~host:master
  in
  Alcotest.check gpu_and_sync "given" (Some (Ref.null, "synced")) given

(* The GPU narrows the application only: the host's sync has run when the
   application is given the GPU. The fixture's sync leaves the GPU records as
   they are, so this shows that the sync ran, not what it did to each record.
   Planted fault: scan skips the sync, or applies before it, when a GPU is
   named *)
let test_scan_naming_a_gpu_runs_the_sync_before_the_application () =
  let __context, master, _ = pool_of_two ~gpu_partitioning:`disabled in
  with_scan_rpc (sync_rpc ~during:ignore __context) @@ fun () ->
  let named = make_gpu ~__context ~host:master ~dom0_access:`enabled in
  let given, stored =
    applied_to ~pgpu:(Some named) ~with_gpu_partitioning:`yes ~__context
      ~host:master
  in
  Alcotest.check gpu_and_sync "given" (Some (named, "synced")) given ;
  Alcotest.(check (option string)) "stored" (Some "synced") stored

(* Planted fault: scan applies when [with_gpu_partitioning] is no and a GPU is
   named, or skips the sync *)
let test_scan_naming_a_gpu_with_no_applies_nothing () =
  let __context, master, _ = pool_of_two ~gpu_partitioning:`disabled in
  with_scan_rpc (sync_rpc ~during:ignore __context) @@ fun () ->
  let named = make_gpu ~__context ~host:master ~dom0_access:`enabled in
  let given, stored =
    applied_to ~pgpu:(Some named) ~with_gpu_partitioning:`no ~__context
      ~host:master
  in
  Alcotest.check gpu_and_sync "given" None given ;
  Alcotest.(check (option string)) "stored" (Some "synced") stored

(* Planted fault: assert_pgpu_is_of_host accepts a GPU of another host, so that
   the scan runs on the wrong host's record *)
let test_scan_naming_a_gpu_of_another_host_is_refused () =
  let __context, master, other = pool_of_two ~gpu_partitioning:`disabled in
  let foreign = make_gpu ~__context ~host:other ~dom0_access:`enabled in
  Alcotest.check_raises "refused"
    Api_errors.(
      Server_error
        (invalid_value, ["pgpu"; Db.PGPU.get_uuid ~__context ~self:foreign])
    )
    (fun () ->
      Xapi_pgpu.assert_pgpu_is_of_host ~__context ~host:master ~pgpu:foreign
    )

(* Pool operators may run it; the role below them may not *)
let test_scan_roles () =
  let names = List.map (fun p -> p.Db_actions.role_name_label) in
  Alcotest.(check (pair bool bool))
    "pool-operator, vm-power-admin" (true, false)
    ( List.mem "pgpu.scan" (names Rbac_static.permissions_of_role_pool_operator)
    , List.mem "pgpu.scan" (names Rbac_static.permissions_of_role_vm_power_admin)
    )

(* A held-back sync keeps the row of a GPU that has left the PCI scan, whose
   PCI record the start has removed *)
let test_has_nvidia_gpu_pci_gone () =
  let __context = T.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let pCI = T.make_pci ~__context ~host ~vendor_id:"10de" () in
  let (_ : API.ref_PGPU) = T.make_pgpu ~__context ~pCI ~host () in
  Db.PCI.destroy ~__context ~self:pCI ;
  Xapi_pgpu.has_nvidia_gpu ~__context ~host
  |> Alcotest.(check bool) "not counted" false

let test_nvidia_cards_pci_gone () =
  let __context = T.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let make_nvidia_gpu () =
    let pCI = T.make_pci ~__context ~host ~vendor_id:"10de" () in
    (pCI, T.make_pgpu ~__context ~pCI ~host ())
  in
  let kept_pci, kept = make_nvidia_gpu () in
  let gone_pci, (_ : API.ref_PGPU) = make_nvidia_gpu () in
  Db.PCI.destroy ~__context ~self:gone_pci ;
  Xapi_pgpu.nvidia_cards ~__context ~host
  |> List.map (fun (self, pci) -> (Ref.string_of self, pci.API.pCI_uuid))
  |> Alcotest.(check (list (pair string string)))
       "only the GPU with a PCI record"
       [(Ref.string_of kept, Db.PCI.get_uuid ~__context ~self:kept_pci)]

(* Runs this host's GPU sync at the first start after a boot, or at another
   start, with [read] as the read of the boot configuration; then restores
   both *)
let at_start ~__context ~after_boot ~read =
  let on_system_boot = !Xapi_globs.on_system_boot in
  let read_pci_hidden = !Xapi_pgpu.read_pci_hidden in
  Xapi_globs.on_system_boot := after_boot ;
  Xapi_pgpu.read_pci_hidden := read ;
  Fun.protect
    ~finally:(fun () ->
      Xapi_globs.on_system_boot := on_system_boot ;
      Xapi_pgpu.read_pci_hidden := read_pci_hidden
    )
    (fun () -> Xapi_pgpu.sync_gpus ~__context ())

(* A read of the boot configuration that says every device is hidden, and
   records the PCI devices it read *)
let recording_read () =
  let read = ref [] in
  let record ~__context:_ pci =
    read := Ref.string_of pci :: !read ;
    true
  in
  (record, read)

let fails_to_read ~__context:_ _ =
  failwith "the boot configuration is unreadable"

let dom0_access ~__context self =
  API.pci_dom0_access_to_string (Db.PGPU.get_dom0_access ~__context ~self)

(* Held back at the first start after a boot, with [read] as the read of the
   boot configuration: the GPU's stored dom0 access is [expected] *)
let held_back_after_boot ~read ~expected () =
  let __context, master, other = pool_of_two ~gpu_partitioning:`enabled in
  ahead ~__context other ;
  let self = make_gpu ~__context ~host:master ~dom0_access:`disable_on_reboot in
  let result = at_start ~__context ~after_boot:true ~read in
  Alcotest.(check (pair string string))
    "held back, the stored value" ("held back", expected)
    (sync_result result, dom0_access ~__context self)

(* Held back at the first start after a boot, the start stores the dom0 access
   that the boot applied: here a change that waited for it *)
let test_sync_gpus_held_back_after_boot_reads =
  held_back_after_boot ~read:(fun ~__context:_ _ -> true) ~expected:"disabled"

(* Held back at the first start after a boot, the start stores the dom0 access
   that the boot applied: here the boot left the GPU to dom0 *)
let test_sync_gpus_held_back_after_boot_left_to_dom0 =
  held_back_after_boot ~read:(fun ~__context:_ _ -> false) ~expected:"enabled"

let test_sync_gpus_held_back_after_boot_pci_gone () =
  let __context, master, other = pool_of_two ~gpu_partitioning:`enabled in
  ahead ~__context other ;
  let self = make_gpu ~__context ~host:master ~dom0_access:`enabled in
  Db.PCI.destroy ~__context ~self:(Db.PGPU.get_PCI ~__context ~self) ;
  let read, pcis_read = recording_read () in
  let result = at_start ~__context ~after_boot:true ~read in
  Alcotest.(check (pair string (list string)))
    "held back, the devices read" ("held back", [])
    (sync_result result, !pcis_read)

(* A read that fails is logged and the start goes on *)
let test_sync_gpus_held_back_after_boot_read_fails =
  held_back_after_boot ~read:fails_to_read ~expected:"disable_on_reboot"

(* The first read fails, whichever GPU it is for; the other GPU is still
   read *)
let test_sync_gpus_held_back_after_boot_one_read_fails () =
  let __context, master, other = pool_of_two ~gpu_partitioning:`enabled in
  ahead ~__context other ;
  let gpus =
    List.init 2 (fun _ ->
        make_gpu ~__context ~host:master ~dom0_access:`disable_on_reboot
    )
  in
  let reads = ref 0 in
  let read ~__context pci =
    incr reads ;
    if !reads = 1 then
      fails_to_read ~__context pci
    else
      true
  in
  let (_ : Xapi_pgpu.sync_result) =
    at_start ~__context ~after_boot:true ~read
  in
  Alcotest.(check (list string))
    "the stored values"
    ["disable_on_reboot"; "disabled"]
    (List.map (dom0_access ~__context) gpus |> List.sort String.compare)

let test_sync_gpus_held_back_not_after_boot () =
  let __context, master, other = pool_of_two ~gpu_partitioning:`enabled in
  ahead ~__context other ;
  let (_ : API.ref_PGPU) =
    make_gpu ~__context ~host:master ~dom0_access:`disable_on_reboot
  in
  let read, pcis_read = recording_read () in
  let result = at_start ~__context ~after_boot:false ~read in
  Alcotest.(check (pair string (list string)))
    "held back, the devices read" ("held back", [])
    (sync_result result, !pcis_read)

(* Not held back, the first start after a boot stores the dom0 access that the
   boot applied: here a change that waited for it *)
let test_sync_gpus_synced_after_boot_reads () =
  let __context, master, _ = pool_of_two ~gpu_partitioning:`disabled in
  Context.set_test_rpc __context (sync_rpc ~during:ignore __context) ;
  let self = make_gpu ~__context ~host:master ~dom0_access:`disable_on_reboot in
  let result =
    at_start ~__context ~after_boot:true ~read:(fun ~__context:_ _ -> true)
  in
  Alcotest.(check (pair string string))
    "synced, the stored value" ("synced", "disabled")
    (sync_result result, dom0_access ~__context self)

let test_sync_gpus_held_back_after_boot_other_host () =
  let __context, _, other = pool_of_two ~gpu_partitioning:`enabled in
  ahead ~__context other ;
  let self = make_gpu ~__context ~host:other ~dom0_access:`disable_on_reboot in
  let read, pcis_read = recording_read () in
  let result = at_start ~__context ~after_boot:true ~read in
  Alcotest.(check (triple string (list string) string))
    "held back, the devices read, the other host's stored value"
    ("held back", [], "disable_on_reboot")
    (sync_result result, !pcis_read, dom0_access ~__context self)

let test_sync_held_back =
  [
    ( "held back: setting disabled, a behind host syncs as before"
    , `Quick
    , test_held_back_disabled_behind_host_syncs
    )
  ; ( "held back: setting enabled, the newest host syncs"
    , `Quick
    , test_held_back_newest_host_syncs
    )
  ; ( "held back: setting enabled, a behind host is held back"
    , `Quick
    , test_held_back_behind_host
    )
  ; ( "held back: setting default_policy, a behind host syncs as before"
    , `Quick
    , test_held_back_default_policy_behind_host_syncs
    )
  ; ( "held back: setting enabled, one version, no host is held back"
    , `Quick
    , test_held_back_same_versions
    )
  ; ( "held back: the coordinator's version has no setting, a behind host syncs"
    , `Quick
    , test_held_back_no_field
    )
  ; ( "held back: a stored value this version does not know, a behind host syncs"
    , `Quick
    , test_held_back_unknown_value
    )
  ; ( "sync_gpus: a behind host is held back and its rows are unchanged"
    , `Quick
    , test_sync_gpus_behind_host_held_back
    )
  ; ( "sync_gpus: a second sync after a held-back one is not blocked"
    , `Quick
    , test_sync_gpus_held_back_twice
    )
  ; ( "sync_gpus: hosts at one version, the sync runs"
    , `Quick
    , test_sync_gpus_one_version_synced
    )
  ; ( "sync_gpus: a held-back start stores that it was held back"
    , `Quick
    , test_sync_gpus_start_stores_held_back
    )
  ; ( "sync_gpus: a synced start stores that it synced"
    , `Quick
    , test_sync_gpus_start_stores_synced
    )
  ; ( "sync_gpus: held back after a boot, dom0 access is read"
    , `Quick
    , test_sync_gpus_held_back_after_boot_reads
    )
  ; ( "sync_gpus: held back after a boot, a GPU left to dom0 is stored enabled"
    , `Quick
    , test_sync_gpus_held_back_after_boot_left_to_dom0
    )
  ; ( "sync_gpus: held back after a boot, a GPU without a PCI record is not read"
    , `Quick
    , test_sync_gpus_held_back_after_boot_pci_gone
    )
  ; ( "sync_gpus: held back after a boot, a failed read keeps the stored value"
    , `Quick
    , test_sync_gpus_held_back_after_boot_read_fails
    )
  ; ( "sync_gpus: held back after a boot, a failed read does not stop the others"
    , `Quick
    , test_sync_gpus_held_back_after_boot_one_read_fails
    )
  ; ( "sync_gpus: held back, not after a boot, dom0 access is not read"
    , `Quick
    , test_sync_gpus_held_back_not_after_boot
    )
  ; ( "sync_gpus: synced at the first start after a boot, dom0 access is read"
    , `Quick
    , test_sync_gpus_synced_after_boot_reads
    )
  ; ( "sync_gpus: held back after a boot, another host's GPU is not read"
    , `Quick
    , test_sync_gpus_held_back_after_boot_other_host
    )
  ; ( "has_nvidia_gpu: a GPU whose PCI record is gone is not counted"
    , `Quick
    , test_has_nvidia_gpu_pci_gone
    )
  ; ( "nvidia_cards: a GPU whose PCI record is gone is left out"
    , `Quick
    , test_nvidia_cards_pci_gone
    )
  ; ("scan: a behind host refuses it", `Quick, test_scan_behind_host_refused)
  ; ("scan: the lock not free in time, busy", `Quick, test_scan_lock_held)
  ; ( "scan: a call reads its own sync's result"
    , `Quick
    , test_scan_reads_its_sync
    )
  ; ( "scan: after a boot, dom0 access is kept as stored"
    , `Quick
    , test_scan_keeps_dom0_access
    )
  ; ( "scan: a sync that refreshes the records lets the GPUs be read"
    , `Quick
    , test_scan_ends_the_read_hold
    )
  ; ( "scan: a refused scan stores nothing"
    , `Quick
    , test_scan_refused_stores_nothing
    )
  ; ( "scan: with GPU partitioning, it applies after the sync"
    , `Quick
    , test_scan_yes_applies_after_sync
    )
  ; ( "scan: without GPU partitioning, it applies nothing"
    , `Quick
    , test_scan_no_applies_nothing
    )
  ; ( "scan: a behind host refuses it and applies nothing"
    , `Quick
    , test_scan_held_back_yes_applies_nothing
    )
  ; ( "scan: the application gets the time that the sync left"
    , `Quick
    , test_scan_yes_gets_the_time_left
    )
  ; ( "scan: what the application raises reaches the caller"
    , `Quick
    , test_scan_apply_error_reaches_the_caller
    )
  ; ( "an old client's scan without the parameter is unchanged"
    , `Quick
    , test_an_old_clients_scan_without_the_parameter_is_unchanged
    )
  ; ( "a scan naming a GPU runs the sync before the application"
    , `Quick
    , test_scan_naming_a_gpu_runs_the_sync_before_the_application
    )
  ; ( "a scan naming a GPU with with_gpu_partitioning no only synchronises"
    , `Quick
    , test_scan_naming_a_gpu_with_no_applies_nothing
    )
  ; ( "a scan naming a GPU of another host is refused before anything runs"
    , `Quick
    , test_scan_naming_a_gpu_of_another_host_is_refused
    )
  ; ("scan: pool operators only", `Quick, test_scan_roles)
  ]

(*--- Xapi_pgpu.set_partition_mode_intent tests ---*)

let report_all ~__context =
  List.iter
    (fun self ->
      Db.Host.set_gpu_partitioning_status ~__context ~self ~value:`inactive
    )
    (Db.Host.get_all ~__context)

(* A database whose one GPU, on the local host, can be divided; every host has
   reported *)
let intent_setup ?features ?(partition_mode = `disabled) () =
  let __context = T.make_test_database ?features () in
  report_all ~__context ;
  let host = Helpers.get_localhost ~__context in
  let pgpu = T.make_pgpu ~__context ~host ~partition_mode () in
  (__context, host, pgpu)

(* Runs the setter with the call to the host answered by recording its
   arguments, as the call named them *)
let set_intent ~__context ~pgpu value =
  let calls = ref [] in
  let rpc call =
    match (call.Rpc.name, call.Rpc.params) with
    | ( "host.apply_partition_mode_intent"
      , [_session_id; host; pgpu; value; fence] ) ->
        calls :=
          ( API.ref_host_of_rpc host
          , API.ref_PGPU_of_rpc pgpu
          , API.partition_mode_intent_of_rpc value
          , Rpc.string_of_rpc fence
          )
          :: !calls ;
        Rpc.{success= true; contents= Rpc.String ""; is_notification= false}
    | _ ->
        Mock_rpc.rpc __context call
  in
  Context.set_test_rpc __context rpc ;
  let outcome =
    match Xapi_pgpu.set_partition_mode_intent ~__context ~self:pgpu ~value with
    | () ->
        Ok ()
    | exception Api_errors.Server_error (code, args) ->
        Error (code, args)
  in
  (outcome, List.rev !calls)

let check_refused name code (outcome, calls) =
  Alcotest.(check (result unit string))
    name (Error code)
    (Result.map_error fst outcome) ;
  Alcotest.(check (list string))
    (name ^ ": no call to the host")
    []
    (List.map (fun (_, _, _, fence) -> fence) calls)

let test_intent_enabled_calls_the_host () =
  let __context, host, pgpu = intent_setup () in
  match set_intent ~__context ~pgpu `enabled with
  | Ok (), [(called, card, value, _fence)] ->
      Alcotest.(check (triple string string string))
        "the host, the card and the value"
        (Ref.string_of host, Ref.string_of pgpu, "enabled")
        ( Ref.string_of called
        , Ref.string_of card
        , API.partition_mode_intent_to_string value
        )
  | Ok (), calls ->
      Alcotest.failf "%d calls to the host" (List.length calls)
  | Error (code, _), _ ->
      Alcotest.failf "refused with %s" code

let test_intent_fence_is_stored_and_sent () =
  let __context, _, pgpu = intent_setup () in
  let _, calls = set_intent ~__context ~pgpu `enabled in
  Alcotest.(check (list string))
    "the stored fence is the one sent"
    [Db.PGPU.get_partition_last_write ~__context ~self:pgpu]
    (List.map (fun (_, _, _, fence) -> fence) calls)

let test_intent_each_call_has_its_own_fence () =
  let __context, _, pgpu = intent_setup () in
  let fence () =
    let _ = set_intent ~__context ~pgpu `enabled in
    Db.PGPU.get_partition_last_write ~__context ~self:pgpu
  in
  let first = fence () in
  let second = fence () in
  Alcotest.(check bool)
    "the second call replaced the first's fence" true
    ((not (String.equal first "")) && not (String.equal first second))

let test_intent_disabled_calls_the_host () =
  let __context, host, pgpu = intent_setup () in
  match set_intent ~__context ~pgpu `disabled with
  | Ok (), [(called, card, value, _fence)] ->
      Alcotest.(check (triple string string string))
        "the host, the card and the value"
        (Ref.string_of host, Ref.string_of pgpu, "disabled")
        ( Ref.string_of called
        , Ref.string_of card
        , API.partition_mode_intent_to_string value
        )
  | Ok (), calls ->
      Alcotest.failf "%d calls to the host" (List.length calls)
  | Error (code, _), _ ->
      Alcotest.failf "refused with %s" code

let test_intent_disabled_on_a_card_that_cannot_be_divided_is_stored () =
  let __context, _, pgpu = intent_setup ~partition_mode:`not_supported () in
  match set_intent ~__context ~pgpu `disabled with
  | Ok (), [(_, card, value, fence)] ->
      Alcotest.(check (triple string string string))
        "the card, the value and the stored fence"
        ( Ref.string_of pgpu
        , "disabled"
        , Db.PGPU.get_partition_last_write ~__context ~self:pgpu
        )
        (Ref.string_of card, API.partition_mode_intent_to_string value, fence)
  | Ok (), calls ->
      Alcotest.failf "%d calls to the host" (List.length calls)
  | Error (code, _), _ ->
      Alcotest.failf "refused with %s" code

(* Each value that this release does not accept is its own case *)
let intent_value_refused value =
  let name =
    Printf.sprintf "set_partition_mode_intent: %s is refused"
      (API.partition_mode_intent_to_string value)
  in
  let test () =
    let __context, _, pgpu = intent_setup () in
    check_refused name Api_errors.value_not_supported
      (set_intent ~__context ~pgpu value) ;
    Alcotest.(check string)
      "no fence written" ""
      (Db.PGPU.get_partition_last_write ~__context ~self:pgpu)
  in
  (name, `Quick, test)

let test_intent_not_supported_card_refused () =
  let __context, _, pgpu = intent_setup ~partition_mode:`not_supported () in
  let outcome, calls = set_intent ~__context ~pgpu `enabled in
  check_refused "enabled on a not_supported card"
    Api_errors.gpu_partition_request_refused (outcome, calls) ;
  Alcotest.(check (result unit (pair string (list string))))
    "the reason and the text that the host gives for the same GPU"
    (Error
       ( Api_errors.gpu_partition_request_refused
       , [Ref.string_of pgpu; "not_divisible"; "the GPU cannot be divided"]
       )
    )
    outcome ;
  Alcotest.(check string)
    "no fence written" ""
    (Db.PGPU.get_partition_last_write ~__context ~self:pgpu)

let test_intent_refused_in_rolling_upgrade () =
  let __context, _, pgpu = intent_setup () in
  Db.Pool.add_to_other_config ~__context
    ~self:(Helpers.get_pool ~__context)
    ~key:Xapi_globs.rolling_upgrade_in_progress ~value:"true" ;
  check_refused "upgrade marked" Api_errors.not_supported_during_upgrade
    (set_intent ~__context ~pgpu `enabled)

let test_intent_refused_unlicensed () =
  let __context, _, pgpu = intent_setup ~features:[] () in
  check_refused "unlicensed" Api_errors.feature_restricted
    (set_intent ~__context ~pgpu `enabled)

let test_intent_refused_when_a_host_has_not_reported () =
  let __context, host, pgpu = intent_setup () in
  Db.Host.set_gpu_partitioning_status ~__context ~self:host ~value:`not_reported ;
  check_refused "a host has not reported"
    Api_errors.gpu_partitioning_status_not_reported
    (set_intent ~__context ~pgpu `enabled)

(* Planted fault: [assert_request_may_be_stored] runs
   [assert_gpu_partitioning_can_be_turned_on] for every value, so that a request
   that leaves the GPU undivided is refused while a host has not reported *)
let test_intent_disabled_needs_no_report_of_every_host () =
  let __context, host, pgpu = intent_setup () in
  Db.Host.set_gpu_partitioning_status ~__context ~self:host ~value:`not_reported ;
  match set_intent ~__context ~pgpu `disabled with
  | Ok (), [(_, _, value, _)] ->
      Alcotest.(check string)
        "the value sent to the host" "disabled"
        (API.partition_mode_intent_to_string value)
  | Ok (), calls ->
      Alcotest.failf "%d calls to the host" (List.length calls)
  | Error (code, _), _ ->
      Alcotest.failf "refused with %s" code

(* A card that holds a partition row of its own *)
let intent_setup_with_a_row ?features ?partition_mode () =
  let __context, host, pgpu = intent_setup ?features ?partition_mode () in
  let (_ : API.ref_GPU_partition) =
    T.make_gpu_partition ~__context ~pGPU:pgpu ()
  in
  (__context, host, pgpu)

(* Planted fault: the not-divisible check looks at the value [`enabled] alone
   and not at what the value turns the card into *)
let test_intent_inherited_on_a_card_with_rows_that_cannot_be_divided_is_refused
    () =
  let __context, _, pgpu =
    intent_setup_with_a_row ~partition_mode:`not_supported ()
  in
  check_refused "inherited on a card with rows that cannot be divided"
    Api_errors.gpu_partition_request_refused
    (set_intent ~__context ~pgpu `inherited)

(* Planted fault: the arm of [assert_partition_mode_intent_accepted] for
   [`inherited] refuses it, as this release did before *)
let test_intent_inherited_without_rows_is_accepted_and_changes_nothing () =
  let __context, host, pgpu = intent_setup () in
  ( match set_intent ~__context ~pgpu `inherited with
  | Ok (), [(called, card, value, fence)] ->
      Alcotest.(check (list string))
        "the host, the card, the value and the fence of the call"
        [
          Ref.string_of host
        ; Ref.string_of pgpu
        ; "inherited"
        ; Db.PGPU.get_partition_last_write ~__context ~self:pgpu
        ]
        [
          Ref.string_of called
        ; Ref.string_of card
        ; API.partition_mode_intent_to_string value
        ; fence
        ]
  | Ok (), calls ->
      Alcotest.failf "%d calls to the host" (List.length calls)
  | Error (code, _), _ ->
      Alcotest.failf "refused with %s" code
  ) ;
  Alcotest.(check (pair int string))
    "the coordinator made no row, and left the partition mode" (0, "disabled")
    ( List.length (Db.PGPU.get_partitions ~__context ~self:pgpu)
    , API.partition_mode_to_string
        (Db.PGPU.get_partition_mode ~__context ~self:pgpu)
    )

(* Planted fault: [turns_on] gives false for [`inherited] whatever the rows, so
   that the licence is not asked of a card that the request leaves divided *)
let test_intent_inherited_with_rows_is_refused_without_the_gpu_feature () =
  let __context, _, pgpu = intent_setup_with_a_row ~features:[] () in
  check_refused "inherited on a card with rows, unlicensed"
    Api_errors.feature_restricted
    (set_intent ~__context ~pgpu `inherited)

(* Planted fault: [assert_request_may_be_stored] asks the licence of every
   value, [`disabled] and an [`inherited] request that resolves to disabled
   included *)
let test_intent_inherited_without_rows_needs_no_licence () =
  let __context, _, pgpu = intent_setup ~features:[] () in
  match set_intent ~__context ~pgpu `inherited with
  | Ok (), [(_, _, value, _)] ->
      Alcotest.(check string)
        "the value sent to the host" "inherited"
        (API.partition_mode_intent_to_string value)
  | Ok (), calls ->
      Alcotest.failf "%d calls to the host" (List.length calls)
  | Error (code, _), _ ->
      Alcotest.failf "refused with %s" code

(* Planted fault: [turns_on] ignores the card's rows, so that [`inherited]
   never asks for the hosts' reports *)
let test_intent_inherited_with_rows_is_refused_while_a_host_has_not_reported ()
    =
  let __context, host, pgpu = intent_setup_with_a_row () in
  Db.Host.set_gpu_partitioning_status ~__context ~self:host ~value:`not_reported ;
  check_refused "inherited on a card with rows, a host has not reported"
    Api_errors.gpu_partitioning_status_not_reported
    (set_intent ~__context ~pgpu `inherited)

(* Planted fault: [assert_request_may_be_stored] asks
   [assert_card_can_be_divided] for every value that is not [`disabled], as the
   setter did before *)
let test_intent_inherited_on_a_card_that_cannot_be_divided_is_accepted () =
  let __context, _, pgpu = intent_setup ~partition_mode:`not_supported () in
  match set_intent ~__context ~pgpu `inherited with
  | Ok (), [(_, card, value, _)] ->
      Alcotest.(check (pair string string))
        "the card and the value sent to the host"
        (Ref.string_of pgpu, "inherited")
        (Ref.string_of card, API.partition_mode_intent_to_string value)
  | Ok (), calls ->
      Alcotest.failf "%d calls to the host" (List.length calls)
  | Error (code, _), _ ->
      Alcotest.failf "refused with %s" code

(* Planted fault: the setter sends the host [`disabled] for an [`inherited]
   request on a card with no rows, so that the host turns it off *)
let test_intent_inherited_on_a_divided_card_with_no_rows_leaves_mig_on () =
  let __context, _, pgpu = intent_setup ~partition_mode:`enabled () in
  ( match set_intent ~__context ~pgpu `inherited with
  | Ok (), [(_, _, value, _)] ->
      Alcotest.(check string)
        "the value sent to the host" "inherited"
        (API.partition_mode_intent_to_string value)
  | Ok (), calls ->
      Alcotest.failf "%d calls to the host" (List.length calls)
  | Error (code, _), _ ->
      Alcotest.failf "refused with %s" code
  ) ;
  Alcotest.(check string)
    "the card is still divided" "enabled"
    (API.partition_mode_to_string
       (Db.PGPU.get_partition_mode ~__context ~self:pgpu)
    )

(* Planted fault: [turns_on] gives true for [`disabled], as the setter checked
   it before *)
let test_intent_disabled_needs_no_licence () =
  let __context, _, pgpu = intent_setup ~features:[] () in
  match set_intent ~__context ~pgpu `disabled with
  | Ok (), [(_, _, value, _)] ->
      Alcotest.(check string)
        "the value sent to the host" "disabled"
        (API.partition_mode_intent_to_string value)
  | Ok (), calls ->
      Alcotest.failf "%d calls to the host" (List.length calls)
  | Error (code, _), _ ->
      Alcotest.failf "refused with %s" code

(* Planted fault: the arm for [`adopted] accepts it, or keeps the old reason
   text *)
let test_intent_adopted_is_refused_saying_adoption_is_not_in_this_release () =
  let __context, _, pgpu = intent_setup () in
  let outcome, calls = set_intent ~__context ~pgpu `adopted in
  check_refused "adopted" Api_errors.value_not_supported (outcome, calls) ;
  Alcotest.(check (result unit (pair string (list string))))
    "the value and the reason"
    (Error
       ( Api_errors.value_not_supported
       , [
           "partition_mode_intent"
         ; "adopted"
         ; "this release does not adopt a GPU yet"
         ]
       )
    )
    outcome ;
  Alcotest.(check string)
    "no fence written" ""
    (Db.PGPU.get_partition_last_write ~__context ~self:pgpu)

(* Planted fault: the setter returns without calling the host when the value
   equals the card's stored request, so that the second call does nothing *)
let test_intent_a_repeated_inherited_requests_the_cards_run_again () =
  let __context, _, pgpu = intent_setup () in
  let one_call () =
    match set_intent ~__context ~pgpu `inherited with
    | Ok (), [(_, _, _, fence)] ->
        fence
    | Ok (), calls ->
        Alcotest.failf "%d calls to the host" (List.length calls)
    | Error (code, _), _ ->
        Alcotest.failf "refused with %s" code
  in
  let first = one_call () in
  let second = one_call () in
  Alcotest.(check bool)
    "the second call reached the host with its own fence" true
    ((not (String.equal first "")) && not (String.equal first second))

(* Planted fault: the update check is made only when the request turns
   partitioning on, so that [`disabled] is stored during a rolling upgrade *)
let test_intent_disabled_is_refused_during_a_rolling_upgrade () =
  let __context, _, pgpu = intent_setup () in
  Db.Pool.add_to_other_config ~__context
    ~self:(Helpers.get_pool ~__context)
    ~key:Xapi_globs.rolling_upgrade_in_progress ~value:"true" ;
  check_refused "upgrade marked, disabled"
    Api_errors.not_supported_during_upgrade
    (set_intent ~__context ~pgpu `disabled)

(* Pool operators may run it; the role below them may not *)
let test_intent_roles () =
  let names = List.map (fun p -> p.Db_actions.role_name_label) in
  Alcotest.(check (pair bool bool))
    "pool-operator, vm-power-admin" (true, false)
    ( List.mem "pgpu.set_partition_mode_intent"
        (names Rbac_static.permissions_of_role_pool_operator)
    , List.mem "pgpu.set_partition_mode_intent"
        (names Rbac_static.permissions_of_role_vm_power_admin)
    )

let test_set_partition_mode_intent =
  [
    ( "set_partition_mode_intent: enabled calls the card's host"
    , `Quick
    , test_intent_enabled_calls_the_host
    )
  ; ( "set_partition_mode_intent: the stored fence is the one sent"
    , `Quick
    , test_intent_fence_is_stored_and_sent
    )
  ; ( "set_partition_mode_intent: each call has its own fence"
    , `Quick
    , test_intent_each_call_has_its_own_fence
    )
  ; ( "set_partition_mode_intent: disabled is accepted by the setter"
    , `Quick
    , test_intent_disabled_calls_the_host
    )
  ; ( "set_partition_mode_intent: disabled on a GPU that cannot be divided is \
       stored without error"
    , `Quick
    , test_intent_disabled_on_a_card_that_cannot_be_divided_is_stored
    )
  ]
  @ List.map intent_value_refused [`not_checked; `delegated]
  @ [
      ( "set_partition_mode_intent: enabled on a GPU that cannot be divided is \
         refused"
      , `Quick
      , test_intent_not_supported_card_refused
      )
    ; ( "set_partition_mode_intent: inherited on a GPU with partitions that \
         cannot be divided is refused"
      , `Quick
      , test_intent_inherited_on_a_card_with_rows_that_cannot_be_divided_is_refused
      )
    ; ( "set_partition_mode_intent: refused during a rolling upgrade"
      , `Quick
      , test_intent_refused_in_rolling_upgrade
      )
    ; ( "set_partition_mode_intent: refused without a license"
      , `Quick
      , test_intent_refused_unlicensed
      )
    ; ( "set_partition_mode_intent: refused while a host has not reported"
      , `Quick
      , test_intent_refused_when_a_host_has_not_reported
      )
    ; ( "set_partition_mode_intent: disabled needs no report of every host"
      , `Quick
      , test_intent_disabled_needs_no_report_of_every_host
      )
    ; ( "the per-card setter accepts inherited on a card with no rows and \
         changes nothing"
      , `Quick
      , test_intent_inherited_without_rows_is_accepted_and_changes_nothing
      )
    ; ( "inherited on a card with rows is refused without the GPU feature"
      , `Quick
      , test_intent_inherited_with_rows_is_refused_without_the_gpu_feature
      )
    ; ( "inherited on a card with no rows needs no licence"
      , `Quick
      , test_intent_inherited_without_rows_needs_no_licence
      )
    ; ( "inherited on a card with rows is refused while a host has not reported"
      , `Quick
      , test_intent_inherited_with_rows_is_refused_while_a_host_has_not_reported
      )
    ; ( "inherited on a card that cannot be divided and has no rows is accepted"
      , `Quick
      , test_intent_inherited_on_a_card_that_cannot_be_divided_is_accepted
      )
    ; ( "inherited on a divided card with no rows leaves MIG on"
      , `Quick
      , test_intent_inherited_on_a_divided_card_with_no_rows_leaves_mig_on
      )
    ; ( "disabled needs no licence"
      , `Quick
      , test_intent_disabled_needs_no_licence
      )
    ; ( "the per-card setter still refuses adopted, saying adoption is not in \
         this release"
      , `Quick
      , test_intent_adopted_is_refused_saying_adoption_is_not_in_this_release
      )
    ; ( "a repeated inherited requests the card's run again"
      , `Quick
      , test_intent_a_repeated_inherited_requests_the_cards_run_again
      )
    ; ( "set_partition_mode_intent: disabled is refused during a rolling upgrade"
      , `Quick
      , test_intent_disabled_is_refused_during_a_rolling_upgrade
      )
    ; ( "set_partition_mode_intent: pool operators only"
      , `Quick
      , test_intent_roles
      )
    ]

(*--- The VF set-up mutexes ---*)

let zero = Mtime.Span.zero

let card_a = Xcp_pci.address_of_string "0000:3b:00.0"

let card_a_second_device = Xcp_pci.address_of_string "0000:3b:01.0"

let card_b = Xcp_pci.address_of_string "0000:86:00.0"

let card_c = Xcp_pci.address_of_string "0000:01:00.0"

let card_in_domain_one = Xcp_pci.address_of_string "0001:00:00.0"

let card_late = Xcp_pci.address_of_string "0000:ff:00.0"

let host_mutex = Xapi_pgpu.nvidia_vf_setup_mutex

let card_mutex = Xapi_pgpu.card_vf_setup_mutex

let engage engaged =
  Xapi_pgpu.set_gpu_lock_engaged ~timeout:zero engaged
  |> Result.iter_error Alcotest.fail

(* Runs [f] with the flag at [engaged], and leaves it false *)
let with_flag engaged f =
  engage engaged ;
  Fun.protect ~finally:(fun () -> engage false) f

let holding mutex f =
  Mutex.lock mutex ;
  Fun.protect ~finally:(fun () -> Mutex.unlock mutex) f

let is_free mutex = Mutex.try_lock mutex && (Mutex.unlock mutex ; true)

(* Whether [b] is the mutex [a]: [b] cannot be taken while [a] is held. The
   tests are single-threaded, so nobody else holds [b]. Compares by behaviour,
   not by address *)
let same_mutex_as a b = holding a (fun () -> not (is_free b))

let same_mutex =
  Alcotest.testable (fun fmt _ -> Fmt.string fmt "a mutex") same_mutex_as

(* A take that only records the mutex, after [before] ran on the first take *)
let recording ?(before = ignore) taken =
  let first = ref true in
  fun mutex run ->
    if !first then (
      first := false ;
      before ()
    ) ;
    taken := mutex :: !taken ;
    Ok (run ())

let taken_for card ?before () =
  let taken = ref [] and ran = ref 0 in
  let (_ : (unit, unit) result) =
    Xapi_pgpu.with_vf_setup_mutex_using ~take:(recording ?before taken) card
      (fun () -> incr ran
    )
  in
  (List.rev !taken, !ran)

let test_gated_takes_the_card_mutex () =
  with_flag true (fun () ->
      Alcotest.(check (pair (list same_mutex) int))
        "the card's mutex, once"
        ([card_mutex card_a], 1)
        (taken_for card_a ())
  )

let test_ungated_keeps_the_single_mutex () =
  Alcotest.(check (pair (list same_mutex) int))
    "the host's mutex, once" ([host_mutex], 1) (taken_for card_a ()) ;
  Alcotest.(check (list same_mutex))
    "the same for another card" [host_mutex]
    (fst (taken_for card_b ()))

let test_each_card_has_its_own_mutex () =
  with_flag true (fun () ->
      Alcotest.(check bool)
        "two cards, two mutexes" false
        (same_mutex_as (card_mutex card_a) (card_mutex card_b)) ;
      Alcotest.check same_mutex "a card keeps its mutex" (card_mutex card_a)
        (card_mutex card_a)
  )

let test_start_that_read_the_flag_before_engage () =
  Fun.protect
    ~finally:(fun () -> engage false)
    (fun () ->
      Alcotest.(check (pair (list same_mutex) int))
        "the host's mutex, let go, then the card's; the step ran once"
        ([host_mutex; card_mutex card_a], 1)
        (taken_for card_a ~before:(fun () -> engage true) ())
    )

let test_start_that_read_the_flag_before_disengage () =
  with_flag true (fun () ->
      Alcotest.(check (pair (list same_mutex) int))
        "the card's mutex, let go, then the host's; the step ran once"
        ([card_mutex card_a; host_mutex], 1)
        (taken_for card_a ~before:(fun () -> engage false) ())
  )

let test_engage_takes_no_card_mutex () =
  ignore (card_mutex card_a) ;
  holding (card_mutex card_a) (fun () ->
      Alcotest.(check (result bool string))
        "engaged while a card's mutex is held" (Ok false)
        (Xapi_pgpu.set_gpu_lock_engaged ~timeout:zero true)
  ) ;
  engage false

let test_engage_refused_while_the_host_mutex_is_held () =
  holding host_mutex (fun () ->
      Alcotest.(check bool)
        "refused" true
        (Result.is_error (Xapi_pgpu.set_gpu_lock_engaged ~timeout:zero true))
  ) ;
  Alcotest.(check bool) "still not engaged" false (Xapi_pgpu.gpu_lock_engaged ())

let test_unchanged_value_takes_no_card_mutex () =
  with_flag true (fun () ->
      holding (card_mutex card_a) (fun () ->
          Alcotest.(check (result bool string))
            "engaged again while a card's mutex is held" (Ok true)
            (Xapi_pgpu.set_gpu_lock_engaged ~timeout:zero true)
      )
  )

let test_disengage_waits_for_every_card () =
  with_flag true (fun () ->
      ignore (card_mutex card_a) ;
      holding (card_mutex card_b) (fun () ->
          Alcotest.(check bool)
            "refused while one card's VF set-up runs" true
            (Result.is_error
               (Xapi_pgpu.set_gpu_lock_engaged ~timeout:zero false)
            )
      )
  )

let test_refused_disengage_leaves_the_flag_engaged () =
  with_flag true (fun () ->
      holding (card_mutex card_b) (fun () ->
          ignore (Xapi_pgpu.set_gpu_lock_engaged ~timeout:zero false)
      ) ;
      Alcotest.(check bool) "engaged" true (Xapi_pgpu.gpu_lock_engaged ())
  )

let test_refused_disengage_lets_every_mutex_go () =
  with_flag true (fun () ->
      ignore (card_mutex card_a) ;
      holding (card_mutex card_b) (fun () ->
          ignore (Xapi_pgpu.set_gpu_lock_engaged ~timeout:zero false) ;
          Alcotest.(check (list bool))
            "the host's and card a's mutexes are free" [true; true]
            [is_free host_mutex; is_free (card_mutex card_a)]
      )
  )

let test_disengage_lets_every_mutex_go_with_the_flag () =
  with_flag true (fun () ->
      ignore (card_mutex card_a) ;
      engage false ;
      Alcotest.(check (list bool))
        "not engaged, and every mutex free" [false; true; true; true]
        [
          Xapi_pgpu.gpu_lock_engaged ()
        ; is_free host_mutex
        ; is_free (card_mutex card_a)
        ; is_free (card_mutex card_b)
        ]
  )

let every_card ?take f =
  let take =
    match take with
    | Some take ->
        take
    | None ->
        Xapi_pgpu.take_within (Clock.Timer.start ~duration:Mtime.Span.(1 * s))
  in
  Xapi_pgpu.with_every_card_vf_setup_mutex ~take f

let test_disengage_holds_every_card_until_the_flag_is_set () =
  let all = [card_a; card_b; card_c] in
  (* the mutexes are looked up first: the lookup takes the table's mutex,
     which the function holds while it runs *)
  let mutexes = List.map card_mutex all in
  Alcotest.(check (result (list bool) unit))
    "no card's mutex is free while the function runs"
    (Ok (List.map (fun _ -> false) all))
    (every_card (fun _ -> List.map is_free mutexes))

let test_disengage_takes_cards_in_address_order () =
  let cards =
    [card_in_domain_one; card_b; card_a_second_device; card_a; card_c]
  in
  List.iter (fun card -> ignore (card_mutex card)) cards ;
  let wanted =
    List.map card_mutex
      [card_c; card_a; card_a_second_device; card_b; card_in_domain_one]
  in
  let taken = ref [] in
  let take mutex run =
    taken := mutex :: !taken ;
    Ok (run ())
  in
  let (_ : (unit, unit) result) = every_card ~take (fun _ -> ()) in
  let ours m = List.exists (same_mutex_as m) wanted in
  Alcotest.(check (list same_mutex))
    "by domain, bus, device and function" wanted
    (List.filter ours (List.rev !taken))

let test_disengage_takes_a_card_that_asked_late () =
  ignore (card_mutex card_a) ;
  let taken = ref [] in
  let take =
    recording ~before:(fun () -> ignore (card_mutex card_late)) taken
  in
  let (_ : (unit, unit) result) = every_card ~take (fun _ -> ()) in
  Alcotest.(check bool)
    "the late card's mutex was taken before the function ran" true
    (List.exists (same_mutex_as (card_mutex card_late)) !taken)

let test_setter_refused_after_the_bound_on_the_host_mutex () =
  holding host_mutex (fun () ->
      let ran = ref false in
      Alcotest.(check (option unit))
        "not taken" None
        (Xapi_pgpu.with_vf_setup_mutex_within ~timeout:zero card_a (fun () ->
             ran := true
         )
        ) ;
      Alcotest.(check bool) "the step did not run" false !ran
  )

let test_setter_refused_after_the_bound_on_a_card_mutex () =
  with_flag true (fun () ->
      holding (card_mutex card_a) (fun () ->
          let ran = ref false in
          Alcotest.(check (option unit))
            "not taken" None
            (Xapi_pgpu.with_vf_setup_mutex_within ~timeout:zero card_a
               (fun () -> ran := true
             )
            ) ;
          Alcotest.(check bool) "the step did not run" false !ran
      )
  )

let test_setter_runs_when_the_mutex_is_free () =
  Alcotest.(check (option int))
    "taken" (Some 1)
    (Xapi_pgpu.with_vf_setup_mutex_within ~timeout:zero card_a (fun () -> 1))

(* One timer serves every mutex: a bound that ran out on the first mutex is not
   given again to the next, so a timer with no time left gets one try only *)
let test_setter_bound_is_not_restarted_for_the_next_mutex () =
  let timer = Clock.Timer.start ~duration:Mtime.Span.zero in
  let other = Mutex.create () in
  holding other (fun () ->
      Alcotest.(check (result unit unit))
        "not taken" (Error ())
        (Xapi_pgpu.take_within timer other ignore)
  )

let test_busy_setup_answers_busy_and_runs_nothing () =
  let __context = T.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let pf =
    T.make_pci ~__context ~host ~vendor_id:"10de" ~pci_id:"0000:3b:00.0" ()
  in
  holding host_mutex (fun () ->
      Alcotest.(check bool)
        "busy" true
        ( match
            Xapi_pgpu.nvidia_vf_setup_within ~timeout:zero ~__context ~pf
              ~enable:true
          with
        | `Busy ->
            true
        | `Ran ->
            false
        )
  )

(* The lock of a private directory, held by another holder as a running
   sriov-manage is, so that a take of it is refused as busy. The returned
   function releases the lock and removes the directories *)
let busy_gpu_lock () =
  let base =
    List.find Sys.file_exists ["/dev/shm"; Filename.get_temp_dir_name ()]
  in
  let dir =
    Filename.concat base
      (Printf.sprintf "pgpu-lock-%d-%d" (Unix.getpid ()) (Random.bits ()))
  in
  Unix.mkdir dir 0o700 ;
  let parent = Unix.realpath dir in
  let dir = parent ^ "/lock" in
  Unix.mkdir dir 0o700 ;
  let file = dir ^ "/host.lock" in
  Xapi_stdext_unix.Unixext.write_string_to_file ~perms:0o600 file "" ;
  let lock = Gpu_lock.create ~dir ~engaged:(fun () -> true) () in
  let take () =
    Gpu_lock.with_lock lock
      (Vf_enable (Xcp_pci.address_of_string "0000:3b:00.0"))
      ~timeout:Mtime.Span.(100 * ms)
      (fun ~keep_fds:_ ~bounds:_ -> ())
  in
  let holder = Unix.openfile file [Unix.O_RDONLY; Unix.O_CLOEXEC] 0 in
  assert (Xapi_stdext_unix.Unixext.flock_try holder ~exclusive:true) ;
  let release () =
    Unix.close holder ;
    (* the directories hold only the lock file this test made *)
    Sys.remove file ;
    Unix.rmdir dir ;
    Unix.rmdir parent
  in
  (take, release)

(* Planted fault: with_busy_vf_setup_answer lets the refusal through, which
   reaches the client as INTERNAL_ERROR *)
let test_start_refused_late_by_the_gpu_lock () =
  let __context = T.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let pf =
    T.make_pci ~__context ~host ~vendor_id:"10de" ~pci_id:"0000:3b:00.0" ()
  in
  let pgpu = T.make_pgpu ~__context ~pCI:pf ~host () in
  let take, release = busy_gpu_lock () in
  let answer =
    Fun.protect ~finally:release (fun () ->
        try
          Xapi_host.with_busy_vf_setup_answer ~__context ~pf take ;
          None
        with Api_errors.Server_error (code, args) -> Some (code, args)
    )
  in
  Alcotest.(check (option (pair string (list string))))
    "OTHER_OPERATION_IN_PROGRESS, not INTERNAL_ERROR"
    (Some
       ( Api_errors.other_operation_in_progress
       , [
           "PGPU"
         ; Ref.string_of pgpu
         ; Xapi_gpu_partition.apply_operation_type
         ; Ref.string_of Ref.null
         ]
       )
    )
    answer

(* How a call ends, for the cases where the answer must stay what it was *)
let ending f =
  try f () ; "returned" with
  | Gpu_lock.Refused _ ->
      "the lock's own refusal"
  | Api_errors.Server_error (code, _) ->
      code

let pci_with_pgpus ~__context ~host n =
  let pf =
    T.make_pci ~__context ~host ~vendor_id:"10de" ~pci_id:"0000:3b:00.0" ()
  in
  for _ = 1 to n do
    ignore (T.make_pgpu ~__context ~pCI:pf ~host ())
  done ;
  pf

let check_busy_refusal_of_pci_with_pgpus n =
  let __context = T.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let pf = pci_with_pgpus ~__context ~host n in
  let take, release = busy_gpu_lock () in
  Fun.protect ~finally:release (fun () ->
      Alcotest.(check string)
        "the refusal reaches the caller as the lock gave it"
        "the lock's own refusal"
        (ending (fun () ->
             Xapi_host.with_busy_vf_setup_answer ~__context ~pf take
         )
        )
  )

(* Planted fault: the mapping ignores the PGPU count and answers
   OTHER_OPERATION_IN_PROGRESS, naming a GPU that does not exist *)
let test_refusal_of_a_pci_without_pgpus_keeps_its_error () =
  check_busy_refusal_of_pci_with_pgpus 0

(* Planted fault: the mapping takes the first of the PGPUs and answers
   OTHER_OPERATION_IN_PROGRESS for it *)
let test_refusal_of_a_pci_with_two_pgpus_keeps_its_error () =
  check_busy_refusal_of_pci_with_pgpus 2

(* Planted fault: the mapping drops the [transient] test, so that every
   refusal of the lock is answered as busy *)
let test_refusal_that_is_not_busy_keeps_its_error () =
  let __context = T.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let pf = pci_with_pgpus ~__context ~host 1 in
  (* a lock whose directory cannot be made is refused as unusable *)
  let lock =
    Gpu_lock.create ~dir:"/dev/null/lock" ~engaged:(fun () -> true) ()
  in
  let take () =
    Gpu_lock.with_lock lock
      (Vf_enable (Xcp_pci.address_of_string "0000:3b:00.0"))
      ~timeout:Mtime.Span.(100 * ms)
      (fun ~keep_fds:_ ~bounds:_ -> ())
  in
  Alcotest.(check string)
    "the refusal reaches the caller as the lock gave it"
    "the lock's own refusal"
    (ending (fun () -> Xapi_host.with_busy_vf_setup_answer ~__context ~pf take))

let test_vf_setup_mutex =
  [
    ( "a gated host takes the card's VF mutex, not the host's"
    , `Quick
    , test_gated_takes_the_card_mutex
    )
  ; ( "an ungated host keeps the single mutex"
    , `Quick
    , test_ungated_keeps_the_single_mutex
    )
  ; ( "each card has its own VF mutex while gated"
    , `Quick
    , test_each_card_has_its_own_mutex
    )
  ; ( "a start that read the flag before engage takes the other mutex"
    , `Quick
    , test_start_that_read_the_flag_before_engage
    )
  ; ( "a start that read the flag before disengage takes the other mutex"
    , `Quick
    , test_start_that_read_the_flag_before_disengage
    )
  ; ("engage takes no card mutex", `Quick, test_engage_takes_no_card_mutex)
  ; ( "engage is refused after the bound while the host's mutex is held"
    , `Quick
    , test_engage_refused_while_the_host_mutex_is_held
    )
  ; ( "an unchanged flag value takes no card mutex"
    , `Quick
    , test_unchanged_value_takes_no_card_mutex
    )
  ; ( "disengage waits for every card's VF set-up"
    , `Quick
    , test_disengage_waits_for_every_card
    )
  ; ( "a refused disengage leaves the flag engaged"
    , `Quick
    , test_refused_disengage_leaves_the_flag_engaged
    )
  ; ( "a refused disengage lets every mutex it took go"
    , `Quick
    , test_refused_disengage_lets_every_mutex_go
    )
  ; ( "disengage lets every mutex go once the flag is set"
    , `Quick
    , test_disengage_lets_every_mutex_go_with_the_flag
    )
  ; ( "disengage holds every card mutex until the flag is set"
    , `Quick
    , test_disengage_holds_every_card_until_the_flag_is_set
    )
  ; ( "disengage takes the cards in PCI address order"
    , `Quick
    , test_disengage_takes_cards_in_address_order
    )
  ; ( "disengage takes a card that asked for its mutex meanwhile"
    , `Quick
    , test_disengage_takes_a_card_that_asked_late
    )
  ; ( "the setter's VF take is refused after the bound on the host's mutex"
    , `Quick
    , test_setter_refused_after_the_bound_on_the_host_mutex
    )
  ; ( "the setter's VF take is refused after the bound on a card's mutex"
    , `Quick
    , test_setter_refused_after_the_bound_on_a_card_mutex
    )
  ; ( "the setter's VF take runs when the mutex is free"
    , `Quick
    , test_setter_runs_when_the_mutex_is_free
    )
  ; ( "the setter's bound is not restarted for the next mutex"
    , `Quick
    , test_setter_bound_is_not_restarted_for_the_next_mutex
    )
  ; ( "a VF set-up that does not get the mutex answers busy and runs nothing"
    , `Quick
    , test_busy_setup_answers_busy_and_runs_nothing
    )
  ; ( "a start refused late by the GPU lock answers \
       OTHER_OPERATION_IN_PROGRESS, not INTERNAL_ERROR"
    , `Quick
    , test_start_refused_late_by_the_gpu_lock
    )
  ; ( "a refusal of a PCI without one PGPU keeps its error: no PGPU"
    , `Quick
    , test_refusal_of_a_pci_without_pgpus_keeps_its_error
    )
  ; ( "a refusal of a PCI without one PGPU keeps its error: two PGPUs"
    , `Quick
    , test_refusal_of_a_pci_with_two_pgpus_keeps_its_error
    )
  ; ( "a refusal of the GPU lock that is not busy keeps its error"
    , `Quick
    , test_refusal_that_is_not_busy_keeps_its_error
    )
  ]

(*--- Xapi_pgpu.set_GPU_group: the move requests the card's run ---*)

let string_of_move_run =
  let open Xapi_pgpu in
  function
  | Run ->
      "run"
  | Skip Partitioning_off ->
      "partitioning off"
  | Skip New_card ->
      "new card"
  | Skip Pool_updating ->
      "pool updating"
  | Skip Restricted ->
      "restricted"
  | Skip Not_divisible ->
      "not divisible"
  | Skip Host_not_live ->
      "host not live"

(* The reads of the decision, each answering as given and noting that it was
   taken *)
let move_reads ?(partitioning_enabled = true) ?(had_a_group = true)
    ?(pool_updating = false) ?(gpu_feature = true) ?(divisible = true)
    ?(host_live = true) taken =
  let read name answer () =
    taken := name :: !taken ;
    answer
  in
  Xapi_pgpu.
    {
      partitioning_enabled= read "partitioning enabled" partitioning_enabled
    ; had_a_group= read "had a group" had_a_group
    ; pool_updating= read "pool updating" pool_updating
    ; gpu_feature= read "GPU feature" gpu_feature
    ; divisible= read "divisible" divisible
    ; host_live= read "host live" host_live
    }

let check_decision ~expected ~reads_taken reads taken =
  (* decided first: a tuple's fields are evaluated right to left, which would
     list the reads before any was taken *)
  let decided = Xapi_pgpu.decide_move_run reads in
  Alcotest.(check (pair string (list string)))
    "decision, and the reads taken to reach it"
    (string_of_move_run expected, reads_taken)
    (string_of_move_run decided, List.rev !taken)

(* Planted fault: drop the partitioning_enabled line of decide_move_run, so
   that a move runs the card whatever the pool switch says *)
let test_move_with_partitioning_off_runs_nothing () =
  let taken = ref [] in
  check_decision
    ~expected:Xapi_pgpu.(Skip Partitioning_off)
    ~reads_taken:["partitioning enabled"]
    (move_reads ~partitioning_enabled:false taken)
    taken

(* Planted fault: drop the had_a_group line, so that a card that has just been
   found by the GPU sync is run when it is put in its first group *)
let test_move_of_a_new_card_runs_nothing () =
  let taken = ref [] in
  check_decision
    ~expected:Xapi_pgpu.(Skip New_card)
    ~reads_taken:["partitioning enabled"; "had a group"]
    (move_reads ~had_a_group:false taken)
    taken

(* Planted fault: in decide_move_run, swap the pool_updating line with the
   partitioning_enabled line, so that the update is read before the switch *)
let test_the_pool_switch_is_read_before_the_update () =
  let taken = ref [] in
  check_decision
    ~expected:Xapi_pgpu.(Skip Partitioning_off)
    ~reads_taken:["partitioning enabled"]
    (move_reads ~partitioning_enabled:false ~pool_updating:true taken)
    taken

(* Planted fault: drop the divisible line, so that a card that cannot be
   divided is run *)
let test_move_of_a_card_that_cannot_be_divided_runs_nothing () =
  let taken = ref [] in
  check_decision
    ~expected:Xapi_pgpu.(Skip Not_divisible)
    ~reads_taken:
      [
        "partitioning enabled"
      ; "had a group"
      ; "pool updating"
      ; "GPU feature"
      ; "divisible"
      ]
    (move_reads ~divisible:false taken)
    taken

(* Planted fault: drop the host_live line, so that a card on a host that is
   down is run, and the move waits for a call that cannot be answered *)
let test_move_of_a_card_whose_host_is_not_live_runs_nothing () =
  let taken = ref [] in
  check_decision
    ~expected:Xapi_pgpu.(Skip Host_not_live)
    ~reads_taken:
      [
        "partitioning enabled"
      ; "had a group"
      ; "pool updating"
      ; "GPU feature"
      ; "divisible"
      ; "host live"
      ]
    (move_reads ~host_live:false taken)
    taken

let check_no_calls calls =
  match calls with
  | [] ->
      ()
  | _ :: _ ->
      Alcotest.fail "the move called the host"

(* A GPU in a group, on the local host, which is live; the pool switch is on.
   The second group is the one the GPU moves to *)
let move_setup ?features ?(enabled = true) () =
  let __context = T.make_test_database ?features () in
  let host = Helpers.get_localhost ~__context in
  Db.Pool.set_gpu_partitioning ~__context
    ~self:(Helpers.get_pool ~__context)
    ~value:
      ( if enabled then
          `enabled
        else
          `disabled
      ) ;
  Db.Host_metrics.set_live ~__context
    ~self:(Db.Host.get_metrics ~__context ~self:host)
    ~value:true ;
  let old_group = T.make_gpu_group ~__context () in
  let new_group = T.make_gpu_group ~__context () in
  let pgpu =
    let pCI = T.make_pci ~__context ~host ~functions:1L () in
    T.make_pgpu ~__context ~pCI ~host ~gPU_group:old_group
      ~partition_mode:`disabled ()
  in
  (__context, host, pgpu, old_group, new_group)

(* Runs the move with the call to the host answered by recording its
   arguments, then by [answer]: Ok, or the error code of a failed call *)
let move ?(answer = Ok ()) ~__context ~pgpu value =
  let calls = ref [] in
  let rpc call =
    match (call.Rpc.name, call.Rpc.params) with
    | "host.reapply_partition_mode_intent", [_session_id; host; card] -> (
        calls := (API.ref_host_of_rpc host, API.ref_PGPU_of_rpc card) :: !calls ;
        match answer with
        | Ok () ->
            Rpc.{success= true; contents= Rpc.String ""; is_notification= false}
        | Error code ->
            Rpc.
              {
                success= false
              ; contents= Rpc.Enum [Rpc.String code; Rpc.String "the card"]
              ; is_notification= false
              }
      )
    | _ ->
        Mock_rpc.rpc __context call
  in
  Context.set_test_rpc __context rpc ;
  let outcome =
    match Xapi_pgpu.set_GPU_group ~__context ~self:pgpu ~value with
    | () ->
        Ok ()
    | exception Api_errors.Server_error (code, _) ->
        Error code
  in
  (outcome, List.rev !calls)

let check_calls name ~host ~pgpu calls =
  Alcotest.(check (list (pair string string)))
    name
    [(Ref.string_of host, Ref.string_of pgpu)]
    (List.map (fun (h, p) -> (Ref.string_of h, Ref.string_of p)) calls)

let check_group name ~__context ~pgpu group =
  Alcotest.(check string)
    name (Ref.string_of group)
    (Ref.string_of (Db.PGPU.get_GPU_group ~__context ~self:pgpu))

(* Planted fault: drop the pool_updating line of decide_move_run *)
let test_move_during_a_pool_update_moves_the_card_and_runs_nothing () =
  let __context, _, pgpu, _, new_group = move_setup () in
  Db.Pool.add_to_other_config ~__context
    ~self:(Helpers.get_pool ~__context)
    ~key:Xapi_globs.rolling_upgrade_in_progress ~value:"true" ;
  let outcome, calls = move ~__context ~pgpu new_group in
  Alcotest.(check (result unit string)) "no error" (Ok ()) outcome ;
  check_no_calls calls ;
  check_group "moved" ~__context ~pgpu new_group

(* Planted fault: drop the gpu_feature line of decide_move_run *)
let test_move_without_the_gpu_feature_moves_the_card_and_runs_nothing () =
  let __context, _, pgpu, _, new_group = move_setup ~features:[] () in
  let outcome, calls = move ~__context ~pgpu new_group in
  Alcotest.(check (result unit string)) "no error" (Ok ()) outcome ;
  check_no_calls calls ;
  check_group "moved" ~__context ~pgpu new_group

(* Planted fault: in run_after_move, do not call the host *)
let test_move_to_another_group_requests_the_cards_run () =
  let __context, host, pgpu, _, new_group = move_setup () in
  let outcome, calls = move ~__context ~pgpu new_group in
  Alcotest.(check (result unit string)) "no error" (Ok ()) outcome ;
  check_calls "one call to the card's host" ~host ~pgpu calls ;
  check_group "moved" ~__context ~pgpu new_group

(* Planted fault: in set_GPU_group, run nothing when the new group is the one
   the card is in *)
let test_move_to_the_cards_own_group_requests_the_cards_run () =
  let __context, host, pgpu, old_group, _ = move_setup () in
  let outcome, calls = move ~__context ~pgpu old_group in
  Alcotest.(check (result unit string)) "no error" (Ok ()) outcome ;
  check_calls "one call to the card's host" ~host ~pgpu calls ;
  check_group "kept" ~__context ~pgpu old_group

(* Planted fault: in set_GPU_group, call run_after_move from inside
   move_to_group, so that the host's run starts under pgpu_m. The run's call
   starts another move of another card on another thread: it can finish only
   when pgpu_m is free *)
let test_a_moves_run_starts_after_pgpu_m_is_released () =
  let __context, host, pgpu, old_group, new_group = move_setup () in
  let other =
    let pCI = T.make_pci ~__context ~host ~functions:1L () in
    T.make_pgpu ~__context ~pCI ~host ~gPU_group:old_group
      ~partition_mode:`disabled ()
  in
  let nested = ref false and finished = ref false in
  let finished_during_the_run = ref false in
  let worker = ref None in
  let rpc call =
    match call.Rpc.name with
    | "host.reapply_partition_mode_intent" ->
        if not !nested then (
          nested := true ;
          worker :=
            Some
              (Thread.create
                 (fun () ->
                   Xapi_pgpu.set_GPU_group ~__context ~self:other
                     ~value:new_group ;
                   finished := true
                 )
                 ()
              ) ;
          let rec wait tries =
            if (not !finished) && tries > 0 then (
              Thread.delay 0.05 ;
              wait (tries - 1)
            )
          in
          wait 100 ;
          finished_during_the_run := !finished
        ) ;
        Rpc.{success= true; contents= Rpc.String ""; is_notification= false}
    | _ ->
        Mock_rpc.rpc __context call
  in
  Context.set_test_rpc __context rpc ;
  Xapi_pgpu.set_GPU_group ~__context ~self:pgpu ~value:new_group ;
  Option.iter Thread.join !worker ;
  Alcotest.(check bool)
    "another move finished while the run was going" true
    !finished_during_the_run

(* Planted fault: in move_to_group, drop the raise of pgpu_in_use_by_vm, so
   that the move goes on and the host is called *)
let test_a_move_refused_by_todays_checks_runs_nothing () =
  let __context, _, pgpu, old_group, new_group = move_setup () in
  ignore VGPU_T.(make_vgpu ~__context ~resident_on:pgpu k200) ;
  let outcome, calls = move ~__context ~pgpu new_group in
  Alcotest.(check (result unit string))
    "refused" (Error Api_errors.pgpu_in_use_by_vm) outcome ;
  check_no_calls calls ;
  check_group "not moved" ~__context ~pgpu old_group

(* Planted fault: in run_after_move, catch the error of the host's call and
   log it, so that the move answers success *)
let test_a_run_that_fails_keeps_the_new_group () =
  let __context, host, pgpu, _, new_group = move_setup () in
  let error = Api_errors.gpu_partition_operation_incomplete in
  let outcome, calls = move ~answer:(Error error) ~__context ~pgpu new_group in
  Alcotest.(check (result unit string)) "its own error" (Error error) outcome ;
  check_calls "one call to the card's host" ~host ~pgpu calls ;
  check_group "moved" ~__context ~pgpu new_group

let test_set_GPU_group_requests_the_run =
  [
    ( "a move with GPU partitioning off runs nothing"
    , `Quick
    , test_move_with_partitioning_off_runs_nothing
    )
  ; ( "a move of a new card by the GPU sync runs nothing"
    , `Quick
    , test_move_of_a_new_card_runs_nothing
    )
  ; ( "a move during a pool update moves the card and runs nothing"
    , `Quick
    , test_move_during_a_pool_update_moves_the_card_and_runs_nothing
    )
  ; ( "a move without the GPU feature moves the card and runs nothing"
    , `Quick
    , test_move_without_the_gpu_feature_moves_the_card_and_runs_nothing
    )
  ; ( "a move of a card that cannot be divided runs nothing"
    , `Quick
    , test_move_of_a_card_that_cannot_be_divided_runs_nothing
    )
  ; ( "a move of a card whose host is not live runs nothing"
    , `Quick
    , test_move_of_a_card_whose_host_is_not_live_runs_nothing
    )
  ; ( "a move to another group requests the card's run"
    , `Quick
    , test_move_to_another_group_requests_the_cards_run
    )
  ; ( "a move to the card's own group requests the card's run"
    , `Quick
    , test_move_to_the_cards_own_group_requests_the_cards_run
    )
  ; ( "the pool switch is read before the update"
    , `Quick
    , test_the_pool_switch_is_read_before_the_update
    )
  ; ( "a move's run starts after pgpu_m is released"
    , `Quick
    , test_a_moves_run_starts_after_pgpu_m_is_released
    )
  ; ( "a move refused by today's checks runs nothing"
    , `Quick
    , test_a_move_refused_by_todays_checks_runs_nothing
    )
  ; ( "a run that fails answers its own error and the card keeps its new group"
    , `Quick
    , test_a_run_that_fails_keeps_the_new_group
    )
  ]

let test =
  test_can_run_vgpu
  @ test_remaining_capacity
  @ test_set_GPU_group
  @ test_partition_mode
  @ test_sync_held_back
  @ test_set_partition_mode_intent
  @ test_vf_setup_mutex
  @ test_set_GPU_group_requests_the_run
