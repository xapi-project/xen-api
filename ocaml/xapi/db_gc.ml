(*
 * Copyright (C) 2006-2009 Citrix Systems Inc.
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
(**
 * @group Database Operations
*)

let with_lock = Xapi_stdext_threads.Threadext.Mutex.execute

module D = Debug.Make (struct let name = "db_gc" end)

open D

let db_GC_TIMER = 30.0

(* Compare this host's (the master's) version with that reported by all other hosts
   and mark the Pool with an other_config key if we are in a rolling upgrade mode. If
   we detect the beginning or end of a rolling upgrade, call out to an external script. *)
let detect_rolling_upgrade ~__context =
  try
    (* If my platform version is different to any host (including myself) then we're in a rolling upgrade mode *)
    (* NB: it is critical this code runs once in the master of a pool of one before the dbsync, since this
       		   is the only time at which the master's Version will be out of sync with its database record *)
    let actually_in_progress =
      Helpers.Checks.RPU.pool_has_different_host_platform_versions ~__context
    in
    (* Check the current state of the Pool as indicated by the Pool.other_config:rolling_upgrade_in_progress *)
    match Db.Pool.get_all ~__context with
    | [] ->
        debug
          "Ignoring absence of pool record in detect_rolling_upgrade: this is \
           expected on first boot"
    | pool :: _ ->
        let pool_says_in_progress =
          List.mem_assoc Xapi_globs.rolling_upgrade_in_progress
            (Db.Pool.get_other_config ~__context ~self:pool)
        in
        (* Resynchronise *)
        if actually_in_progress <> pool_says_in_progress then (
          let host_versions =
            List.map
              (fun host ->
                Helpers.Checks.RPU.get_software_versions ~__context
                  (Helpers.LocalObject host)
                |> Helpers.Checks.versions_string_of
              )
              (Db.Host.get_all ~__context)
          in
          debug "xapi platform version = %s; host platform versions = [ %s ]"
            (Xapi_version.platform_version ())
            (String.concat "; " host_versions) ;
          warn
            "Pool thinks rolling upgrade%s in progress but Host version \
             numbers indicate otherwise; correcting"
            ( if pool_says_in_progress then
                ""
              else
                " not"
            ) ;
          if actually_in_progress then
            Db.Pool.add_to_other_config ~__context ~self:pool
              ~key:Xapi_globs.rolling_upgrade_in_progress ~value:"true"
          else (
            Db.Pool.remove_from_other_config ~__context ~self:pool
              ~key:Xapi_globs.rolling_upgrade_in_progress ;
            List.iter
              (fun vm ->
                Xapi_vm_lifecycle.update_allowed_operations ~__context ~self:vm
              )
              (Db.VM.get_all ~__context)
          ) ;
          (* Call out to an external script to allow external actions to be performed *)
          let rolling_upgrade_script_hook =
            !Xapi_globs.rolling_upgrade_script_hook
          in
          if
            try
              Unix.access rolling_upgrade_script_hook [Unix.X_OK] ;
              true
            with _ -> false
          then (
            let args =
              if actually_in_progress then
                ["start"]
              else
                ["stop"]
            in
            debug "Executing rolling_upgrade script: %s %s"
              rolling_upgrade_script_hook (String.concat " " args) ;
            ignore
              (Forkhelpers.execute_command_get_output
                 rolling_upgrade_script_hook args
              )
          ) ;
          if not actually_in_progress then (
            debug "Resync to remove the old patches or updates." ;
            Xapi_pool_update.resync_host ~__context
              ~host:(Helpers.get_localhost ~__context)
          ) ;
          (* Call in to internal xapi upgrade code *)
          if actually_in_progress then
            Xapi_upgrade.start ()
          else
            Xapi_upgrade.stop ()
        )
  with exn ->
    warn "Ignoring error in detect_rolling_upgrade: %s"
      (ExnHelper.string_of_exn exn)

let single_pass () =
  Server_helpers.exec_with_new_task "DB GC" (fun __context ->
      Xapi_database.Db_lock.with_lock (fun () ->
          let time_one (name, f) =
            Xapi_database.Stats.time_this (Printf.sprintf "Db_gc: %s" name)
              (fun () -> f ~__context
            )
          in
          List.iter time_one Db_gc_util.gc_subtask_list
      ) ;
      with_lock Host_heartbeat.use_host_heartbeat_for_liveness_m (fun () ->
          if !Host_heartbeat.use_host_heartbeat_for_liveness then
            Host_heartbeat.check_host_liveness ~__context
      ) ;
      (* Note that we don't hold the DB lock, because we *)
      (* want to use the CLI from external script hooks: *)
      detect_rolling_upgrade ~__context
  )

let start_db_gc_thread () =
  Thread.create
    (fun () ->
      Debug.with_thread_named "db_gc"
        (fun () ->
          while true do
            try Thread.delay db_GC_TIMER ; single_pass ()
            with e ->
              debug "Exception in DB GC thread: %s" (ExnHelper.string_of_exn e)
          done
        )
        ()
    )
    ()
