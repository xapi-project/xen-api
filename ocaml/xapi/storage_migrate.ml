(*
 * Copyright (C) 2011 Citrix Systems Inc.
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

module D = Debug.Make (struct let name = "storage_migrate" end)

open D
module Listext = Xapi_stdext_std.Listext
open Xapi_stdext_pervasives.Pervasiveext
module Unixext = Xapi_stdext_unix.Unixext
open Storage_interface
open Storage_task
open Storage_migrate_helper

module type SMAPIv2_MIRROR = Storage_interface.MIRROR

let s_of_sr = Storage_interface.Sr.string_of

let backend_of_mirror_kind = function
  | State.Smapiv1_tapdisk ->
      (module Storage_smapiv1_migrate.MIRROR : SMAPIv2_MIRROR)
  | State.Smapiv1_backend | State.Smapiv3_backend ->
      (module Storage_smapiv3_migrate.MIRROR : SMAPIv2_MIRROR)

let mirror_kind_of_smapi_version sr =
  match Storage_mux_reg.smapi_version_of_sr sr with
  | SMAPIv1 ->
      State.Smapiv1_tapdisk
  | SMAPIv3 ->
      State.Smapiv3_backend
  | SMAPIv2 ->
      (* this should never happen *)
      failwith "unsupported SMAPI version smapiv2"

(** [choose_mirror_kind dbg sr vdi] decides who runs the mirror of [vdi]. It
    is called once, when the mirror starts, before anything is created on the
    destination; the answer is recorded in the mirror's state and read back
    by [recorded_mirror_kind]. *)
let choose_mirror_kind dbg sr vdi =
  let kind = mirror_kind_of_vdi ~dbg ~sr ~vdi in
  debug "%s dbg:%s sr:%s vdi:%s: %s mirror" __FUNCTION__ dbg (s_of_sr sr)
    (Storage_interface.Vdi.string_of vdi)
    (State.string_of_mirror_kind kind) ;
  kind

(** [recorded_mirror_kind mirror_id sr] is the mirror kind recorded when
    [mirror_id] started: by the sender, or, once the sender's record is gone
    or on the destination of an older sender, by the receiver. State with no
    record, persisted by a xapi that did not keep one, falls back to the SMAPI
    version of the source SR [sr], which is how such a xapi chose. *)
let recorded_mirror_kind ~mirror_id ~sr =
  let recorded =
    match State.find_active_local_mirror mirror_id with
    | Some {State.Send_state.mirror_kind= Some kind; _} ->
        Some kind
    | Some {mirror_kind= None; _} | None ->
        Option.bind (State.find_active_receive_mirror mirror_id) (fun r ->
            r.State.Receive_state.mirror_kind
        )
  in
  match recorded with
  | Some kind ->
      kind
  | None ->
      mirror_kind_of_smapi_version sr

(** [is_v1_backend_mirror alm] tells whether [alm] is a backend mirror on a
    SMAPIv1 SR. Its backend keeps the job until DATA.cancel stops it, and
    reports its final state after the source is deactivated; SMAPIv3 plugins
    do neither. *)
let is_v1_backend_mirror (alm : State.Send_state.t) =
  alm.mirror_kind = Some State.Smapiv1_backend

(** module [MigrateRemote] is similar to [MigrateLocal], but most of these functions
tend to be executed on the receiver side. *)
module MigrateRemote = struct
  (** [receive_finalize3 dbg mirror_id sr url verify_dest] takes an [sr] parameter
  which is the source sr, and multiplexes on the mirror kind recorded for
  [mirror_id] *)
  let receive_finalize3 ~dbg ~mirror_id ~sr ~url ~verify_dest =
    let (module Migrate_Backend) =
      backend_of_mirror_kind (recorded_mirror_kind ~mirror_id ~sr)
    in
    Migrate_Backend.receive_finalize3 () ~dbg ~mirror_id ~sr ~url ~verify_dest

  let receive_cancel2 ~dbg ~mirror_id ~sr ~url ~verify_dest =
    let (module Migrate_Backend) =
      backend_of_mirror_kind (recorded_mirror_kind ~mirror_id ~sr)
    in
    Migrate_Backend.receive_cancel2 () ~dbg ~mirror_id ~url ~verify_dest
end

(** This module [MigrateLocal] consists of the concrete implementations of the 
migration part of SMAPI. Functions inside this module are sender driven, which means
they tend to be executed on the sender side. although there is not a hard rule
on what is executed on the sender side, this provides some heuristics. *)
module MigrateLocal = struct
  (* Both ends are cleaned up even if the source job cannot be cancelled. *)
  let cancel_backend_mirror ~dbg ~id ~sr ~key (alm : State.Send_state.t) =
    ( try Local.DATA.cancel dbg sr alm.vdi alm.live_vm key
      with e ->
        error "%s: cannot cancel mirror %s, whose job may still run: %s"
          __FUNCTION__ id (Printexc.to_string e)
    ) ;
    Option.iter
      (fun (ri : State.Send_state.remote_info) ->
        log_and_ignore_exn (fun () ->
            MigrateRemote.receive_cancel2 ~dbg ~mirror_id:id ~sr ~url:ri.url
              ~verify_dest:ri.verify_dest
        )
      )
      alm.remote_info ;
    State.remove_local_mirror id

  let stop_internal ~dbg ~id =
    let sr, _ = State.of_mirror_id id in
    (* A SMAPIv3 backend mirror has no job to cancel: Data.cancel is not
       implemented by SMAPIv3 plugins. *)
    match State.find_active_local_mirror id with
    | Some ({State.Send_state.mirror_key= Some key; _} as alm)
      when is_v1_backend_mirror alm ->
        cancel_backend_mirror ~dbg ~id ~sr ~key alm
    | Some alm ->
        ( match alm.State.Send_state.remote_info with
        | Some remote_info -> (
            let sr, vdi = State.of_mirror_id id in
            ( match Storage_mux_reg.smapi_version_of_sr sr with
            | SMAPIv1 -> (
                let vdis = Local.SR.scan dbg sr in
                let local_vdi =
                  match List.find_opt (fun x -> x.vdi = vdi) vdis with
                  | None ->
                      failwith_fmt "Local VDI %s not found"
                        (Storage_interface.Vdi.string_of vdi)
                  | Some v ->
                      v
                in
                let local_vdi = add_to_sm_config local_vdi "mirror" "null" in
                let local_vdi = remove_from_sm_config local_vdi "base_mirror" in
                (* Disable mirroring on the local machine *)
                let snapshot = Local.VDI.snapshot dbg sr local_vdi in
                Local.VDI.destroy dbg sr snapshot.vdi ;
                (* Destroy the snapshot, if it still exists *)
                let snap =
                  List.find_opt
                    (fun x -> List.assoc_opt "base_mirror" x.sm_config = Some id)
                    vdis
                in
                match snap with
                | Some s ->
                    debug "Found snapshot VDI: %s"
                      (Storage_interface.Vdi.string_of s.vdi) ;
                    Local.VDI.destroy dbg sr s.vdi
                | None ->
                    debug "Snapshot VDI already cleaned up"
              )
            | SMAPIv2 | SMAPIv3 ->
                ()
            ) ;
            try
              MigrateRemote.receive_cancel2 ~dbg ~mirror_id:id ~sr
                ~url:remote_info.url ~verify_dest:remote_info.verify_dest
            with _ -> ()
          )
        | None ->
            ()
        ) ;
        State.remove_local_mirror id
    | None ->
        raise (Storage_interface.Storage_error (Does_not_exist ("mirror", id)))

  let stop ~dbg ~id =
    try stop_internal ~dbg ~id with
    | Storage_error (Backend_error (code, params))
    | Api_errors.Server_error (code, params) ->
        raise (Storage_error (Backend_error (code, params)))
    | e ->
        raise e

  let prepare ~dbg ~mirror_kind ~sr ~vdi ~image_format ~dest ~local_vdi
      ~mirror_id ~mirror_vm ~url ~verify_dest ~dest_base =
    try
      let (module Migrate_Backend) = backend_of_mirror_kind mirror_kind in
      let similars = similar_vdis ~dbg ~sr ~vdi in
      Migrate_Backend.receive_start3 () ~dbg ~sr:dest ~vdi_info:local_vdi
        ~image_format ~mirror_id ~similar:similars ~vm:mirror_vm ~url
        ~verify_dest ~dest_base
    with e ->
      error "%s Caught error %s while preparing for SXM" __FUNCTION__
        (Printexc.to_string e) ;
      raise
        (Storage_error (Migration_preparation_failure (Printexc.to_string e)))

  let start ~task_id ~dbg ~sr ~vdi ~image_format ~dp ~mirror_vm ~copy_vm
      ~live_vm ~url ~dest ~verify_dest ~dest_base =
    SXM.info
      "%s sr:%s vdi:%s image_format:%s dp:%s mirror_vm:%s copy_vm:%s url:%s \
       dest:%s verify_dest:%B"
      __FUNCTION__
      (Storage_interface.Sr.string_of sr)
      (Storage_interface.Vdi.string_of vdi)
      image_format dp
      (Storage_interface.Vm.string_of mirror_vm)
      (Storage_interface.Vm.string_of copy_vm)
      url
      (Storage_interface.Sr.string_of dest)
      verify_dest ;

    let (module Remote) = get_remote_backend url verify_dest in
    (* Find the local VDI *)
    let local_vdi, _ = find_vdi ~dbg ~sr ~vdi (module Local) in
    let mirror_id = State.mirror_id_of (sr, local_vdi.vdi) in
    debug "%s: Adding to active local mirrors before sending: id=%s"
      __FUNCTION__ mirror_id ;
    let mirror_kind = choose_mirror_kind dbg sr vdi in
    let alm =
      State.Send_state.
        {
          url
        ; dest_sr= dest
        ; remote_info= None
        ; local_dp= dp
        ; tapdev= None
        ; failed= false
        ; watchdog= None
        ; live_vm
        ; vdi
        ; mirror_key= None
        ; mirror_kind= Some mirror_kind
        }
    in

    State.add mirror_id (State.Send_op alm) ;
    debug "%s Added mirror %s to active local mirrors" __FUNCTION__ mirror_id ;
    (* A list of cleanup actions to perform if the operation should fail. *)
    let (module Migrate_Backend) = backend_of_mirror_kind mirror_kind in
    try
      let remote_mirror =
        prepare ~dbg ~mirror_kind ~sr ~vdi ~image_format ~dest ~local_vdi
          ~mirror_id ~mirror_vm ~url ~verify_dest ~dest_base
      in
      Migrate_Backend.send_start () ~dbg ~task_id ~dp ~sr ~vdi ~image_format
        ~mirror_vm ~mirror_id ~local_vdi ~copy_vm ~live_vm ~url ~remote_mirror
        ~dest_sr:dest ~verify_dest ;
      Some (Mirror_id mirror_id)
    with
    | Storage_error (Sr_not_attached sr_uuid) ->
        error " Caught exception %s:%s. Performing cleanup."
          Api_errors.sr_not_attached sr_uuid ;
        raise (Api_errors.Server_error (Api_errors.sr_not_attached, [sr_uuid]))
    | ( Storage_error (Migration_mirror_fd_failure reason)
      | Storage_error (Migration_mirror_snapshot_failure reason) ) as e ->
        error "%s: Caught %s: during SMAPIv1 storage migration mirror "
          __FUNCTION__ reason ;
        MigrateRemote.receive_cancel2 ~dbg ~mirror_id ~sr ~url ~verify_dest ;
        raise e
    | Storage_error (Migration_mirror_failure reason) as e ->
        error "%s: backend mirror %s failed: %s" __FUNCTION__ mirror_id reason ;
        (* A SMAPIv1 backend keeps a failed job until it is cancelled, which
           stop does along with the receive. *)
        ( match State.find_active_local_mirror mirror_id with
        | Some ({State.Send_state.mirror_key= Some _; _} as alm)
          when is_v1_backend_mirror alm ->
            log_and_ignore_exn (fun () -> stop ~dbg ~id:mirror_id)
        | _ ->
            log_and_ignore_exn (fun () ->
                MigrateRemote.receive_cancel2 ~dbg ~mirror_id ~sr ~url
                  ~verify_dest
            ) ;
            State.remove_local_mirror mirror_id
        ) ;
        raise e
    | Storage_error (Migration_mirror_copy_failure reason) as e ->
        error "%s: Caught %s: during storage migration copy" __FUNCTION__ reason ;
        stop ~dbg ~id:mirror_id ;
        raise e
    | e ->
        error "Caught %s during SXM: " (Api_errors.to_string e) ;
        stop ~dbg ~id:mirror_id ;
        raise e

  let stat ~dbg ~id =
    let recv_opt = State.find_active_receive_mirror id in
    let send_opt = State.find_active_local_mirror id in
    let copy_opt = State.find_active_copy id in
    let sr, _vdi = State.of_mirror_id id in
    let open State in
    let failed =
      match send_opt with
      | Some send_state ->
          let (module Migrate_Backend) =
            backend_of_mirror_kind (recorded_mirror_kind ~mirror_id:id ~sr)
          in
          let failed =
            Migrate_Backend.has_mirror_failed () ~dbg ~mirror_id:id ~sr
          in
          send_state.failed <- failed ;
          failed
      | None ->
          false
    in
    let state =
      (match recv_opt with Some _ -> [Mirror.Receiving] | None -> [])
      @ (match send_opt with Some _ -> [Mirror.Sending] | None -> [])
      @ match copy_opt with Some _ -> [Mirror.Copying] | None -> []
    in
    if state = [] then raise (Storage_error (Does_not_exist ("mirror", id))) ;
    let src, dst =
      match (recv_opt, send_opt, copy_opt) with
      | Some receive_state, _, _ ->
          ( receive_state.Receive_state.remote_vdi
          , receive_state.Receive_state.leaf_vdi
          )
      | _, Some send_state, _ ->
          let dst_vdi =
            match send_state.Send_state.remote_info with
            | Some remote_info ->
                remote_info.Send_state.vdi
            | None ->
                Storage_interface.Vdi.of_string ""
          in
          (snd (of_mirror_id id), dst_vdi)
      | _, _, Some copy_state ->
          (snd (of_copy_id id), copy_state.Copy_state.copy_vdi)
      | _ ->
          failwith "Invalid"
    in
    {Mirror.source_vdi= src; dest_vdi= dst; state; failed}

  let list ~dbg =
    let send_ops, recv_ops, copy_ops = State.map_of () in
    let get_ids map = List.map fst map in
    let ids =
      get_ids send_ops @ get_ids recv_ops @ get_ids copy_ops
      |> Listext.List.setify
    in
    List.map (fun id -> (id, stat ~dbg ~id)) ids

  let killall ~dbg =
    let send_ops, recv_ops, copy_ops = State.map_of () in
    List.iter
      (fun (id, send_state) ->
        debug "Send in progress: %s" id ;
        List.iter log_and_ignore_exn
          [
            (fun () -> stop ~dbg ~id)
          ; (fun () ->
              Local.DP.destroy dbg send_state.State.Send_state.local_dp true
            )
          ]
      )
      send_ops ;
    List.iter
      (fun (id, (copy_state : State.Copy_state.t)) ->
        debug "Copy in progress: %s" id ;
        List.iter log_and_ignore_exn
          [
            (fun () ->
              Local.DP.destroy dbg copy_state.State.Copy_state.leaf_dp true
            )
          ; (fun () ->
              Local.DP.destroy dbg copy_state.State.Copy_state.base_dp true
            )
          ] ;
        let (module Remote) =
          get_remote_backend copy_state.remote_url copy_state.verify_dest
        in
        List.iter log_and_ignore_exn
          [
            (fun () ->
              Remote.DP.destroy dbg copy_state.State.Copy_state.remote_dp true
            )
          ; (fun () ->
              Remote.VDI.destroy dbg copy_state.State.Copy_state.dest_sr
                copy_state.State.Copy_state.copy_vdi
            )
          ]
      )
      copy_ops ;
    List.iter
      (fun (mirror_id, (recv_state : State.Receive_state.t)) ->
        let sr, _vdi = State.of_mirror_id mirror_id in
        debug "Receive in progress: %s" mirror_id ;
        log_and_ignore_exn (fun () ->
            MigrateRemote.receive_cancel2 ~dbg ~mirror_id ~sr
              ~url:recv_state.url ~verify_dest:recv_state.verify_dest
        )
      )
      recv_ops ;
    State.clear ()
end

let pre_deactivate_hook ~dbg ~dp ~sr ~vdi =
  let mirror_id = State.mirror_id_of (sr, vdi) in
  let (module Migrate_Backend) =
    backend_of_mirror_kind (recorded_mirror_kind ~mirror_id ~sr)
  in
  Migrate_Backend.pre_deactivate_hook () ~dbg ~dp ~sr ~vdi

let post_deactivate_hook ~sr ~vdi ~dp:_ =
  let open State.Send_state in
  let id = State.mirror_id_of (sr, vdi) in
  State.find_active_local_mirror id
  |> Option.iter (fun r ->
      let verify_dest =
        Option.fold ~none:false ~some:(fun ri -> ri.verify_dest) r.remote_info
      in
      let (module Remote) = get_remote_backend r.url verify_dest in
      (* A SMAPIv1 backend finishes a live mirror when the source is
         deactivated and keeps the result, so a mirror that failed at the
         end is not finalised into an attachable VDI. A SMAPIv3 backend
         cannot report once the domain is paused, so its mirror is
         finalised as before. *)
      let final_failed =
        match r with
        | {State.Send_state.mirror_key= Some key; _} when is_v1_backend_mirror r
          -> (
          try
            (Local.DATA.stat "Mirror-cleanup" sr vdi r.live_vm key)
              .Storage_interface.Mirror.failed
          with e ->
            error "%s: cannot read the final state of mirror %s: %s"
              __FUNCTION__ id (Printexc.to_string e) ;
            true
        )
        | _ ->
            false
      in
      (* A destination VDI that is not finalised, e.g. not composed onto the
         copy of its base, misses the data copied before the mirror
         started. *)
      let result =
        if final_failed then
          Error "failed"
        else (
          debug "Calling receive_finalize3" ;
          match
            MigrateRemote.receive_finalize3 ~dbg:"Mirror-cleanup" ~mirror_id:id
              ~sr ~url:r.url ~verify_dest
          with
          | () ->
              Ok ()
          | exception e ->
              Error ("could not be finalised: " ^ Printexc.to_string e)
        )
      in
      ( match result with
      | Ok () ->
          debug "Finished calling receive_finalize3"
      | Error why ->
          (* The destination VDI is destroyed, so the destination cannot
             attach it and the migration fails instead of completing onto a
             partial copy. *)
          error "%s: mirror %s %s; cancelling it on the destination"
            __FUNCTION__ id why ;
          log_and_ignore_exn (fun () ->
              MigrateRemote.receive_cancel2 ~dbg:"Mirror-cleanup" ~mirror_id:id
                ~sr ~url:r.url ~verify_dest
          )
      ) ;
      State.remove_local_mirror id ;
      debug "Removed active local mirror: %s" id
  )

let nbd_handler req s ?(vm = "0") sr vdi dp =
  debug "%s: vm=%s sr=%s vdi=%s dp=%s" __FUNCTION__ vm sr vdi dp ;
  let sr, vdi = Storage_interface.(Sr.of_string sr, Vdi.of_string vdi) in
  req.Http.Request.close <- true ;
  let vm = Vm.of_string vm in
  let path =
    Storage_utils.transform_storage_exn (fun () ->
        Local.DATA.import_activate "nbd" dp sr vdi vm
    )
  in
  Http_svr.headers s (Http.http_200_ok () @ ["Transfer-encoding: nbd"]) ;
  let control_fd = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  finally
    (fun () ->
      Unix.connect control_fd (Unix.ADDR_UNIX path) ;
      let msg = dp in
      let len = String.length msg in
      let written = Unixext.send_fd_substring control_fd msg 0 len [] s in

      if written <> len then (
        error "Failed to transfer fd to %s" path ;
        Http_svr.headers s (Http.http_404_missing ~version:"1.0" ()) ;
        req.Http.Request.close <- true
      )
    )
    (fun () -> Unix.close control_fd)

(** nbd_proxy is a http handler but will turn the http connection into an nbd connection.
It proxies the connection between the sender and the generic nbd server, as returned
by [get_nbd_server dp sr vdi vm]. *)
let import_nbd_proxy req s vm sr vdi dp =
  debug "%s: vm=%s sr=%s vdi=%s dp=%s" __FUNCTION__ vm sr vdi dp ;
  let sr, vdi = Storage_interface.(Sr.of_string sr, Vdi.of_string vdi) in
  req.Http.Request.close <- true ;
  let vm = Vm.of_string vm in
  let path =
    Storage_utils.transform_storage_exn (fun () ->
        Local.DATA.get_nbd_server "nbd" dp sr vdi vm
    )
  in
  debug "%s got nbd server path %s" __FUNCTION__ path ;
  Http_svr.headers s (Http.http_200_ok () @ ["Transfer-encoding: nbd"]) ;
  let control_fd = Unixext.open_connection_unix_fd path in
  finally
    (fun () ->
      let s' = Unix.dup s in
      let control_fd' = Unix.dup control_fd in
      debug "%s: Connected; running proxy (between fds: %d and %d)" __FUNCTION__
        (Unixext.int_of_file_descr control_fd')
        (Unixext.int_of_file_descr s') ;
      Unixext.proxy s' control_fd' ;
      debug "%s: proxy exited" __FUNCTION__
    )
    (fun () -> Unix.close control_fd)

let with_dbg ~name ~dbg f =
  Debug_info.with_dbg ~with_thread:true ~module_name:__MODULE__ ~name ~dbg f

let with_task_and_thread ~dbg f =
  let task =
    Storage_task.add tasks dbg.Debug_info.log (fun task ->
        Storage_task.set_tracing task dbg.Debug_info.tracing ;
        try f task with
        | Storage_error (Backend_error (code, params))
        | Api_errors.Server_error (code, params) ->
            raise (Storage_error (Backend_error (code, params)))
        | Storage_error (Unimplemented msg) ->
            raise (Storage_error (Unimplemented msg))
        | e ->
            raise (Storage_error (Internal_error (Printexc.to_string e)))
    )
  in
  let _ =
    Thread.create
      (fun () ->
        Storage_task.run task ;
        signal (Storage_task.id_of_handle task)
      )
      ()
  in
  Storage_task.id_of_handle task

(* The following functions acts as wrappers of the migration part of SMAPIv2. Some of
   them are just direct calling of the functions inside the Migrate module. Leave it
   this way so that they all stay in one place rather than being spread around the
   file. *)

let copy ~dbg ~sr ~vdi ~vm ~url ~dest ~verify_dest =
  with_task_and_thread ~dbg (fun task ->
      Storage_smapiv1_migrate.Copy.copy_into_sr ~task ~dbg:dbg.Debug_info.log
        ~sr ~vdi ~vm ~url ~dest ~verify_dest
  )

(** [copy] with a caller-chosen base. The tapdisk copy finds its own base and
    ignores [dest_base]; the backend copy relies on it. *)
let copy2 ~dbg ~sr ~vdi ~vm ~url ~dest ~dest_base ~image_format ~verify_dest =
  with_task_and_thread ~dbg (fun task ->
      let dbg = dbg.Debug_info.log in
      match mirror_kind_of_vdi ~dbg ~sr ~vdi with
      | State.Smapiv1_backend | State.Smapiv3_backend ->
          Storage_smapiv3_migrate.Copy.copy_into_sr ~task ~dbg ~sr ~vdi ~vm ~url
            ~dest ~dest_base ~image_format ~verify_dest
      | State.Smapiv1_tapdisk ->
          Storage_smapiv1_migrate.Copy.copy_into_sr ~task ~dbg ~sr ~vdi ~vm ~url
            ~dest ~verify_dest
  )

let start ~dbg ~sr ~vdi ~image_format ~dp ~mirror_vm ~copy_vm ~live_vm ~url
    ~dest ~verify_dest ~dest_base =
  with_dbg ~name:__FUNCTION__ ~dbg @@ fun dbg ->
  with_task_and_thread ~dbg (fun task ->
      MigrateLocal.start
        ~task_id:(Storage_task.id_of_handle task)
        ~dbg:dbg.Debug_info.log ~sr ~vdi ~image_format ~dp ~mirror_vm ~copy_vm
        ~live_vm ~url ~dest ~verify_dest ~dest_base
  )

(* XXX: PR-1255: copy the xenopsd 'raise Exception' pattern *)
let stop = MigrateLocal.stop

let list = MigrateLocal.list

let killall ~dbg =
  with_dbg ~name:__FUNCTION__ ~dbg @@ fun di ->
  MigrateLocal.killall ~dbg:(Debug_info.to_string di)

let stat = MigrateLocal.stat

(* The remote end of this call, SR.update_snapshot_info_dest, is implemented in
 * the SMAPIv1 section of storage_migrate.ml. It needs to access the setters
 * for snapshot_of, snapshot_time and is_a_snapshot, which we don't want to add
 * to SMAPI. *)
let update_snapshot_info_src ~dbg ~sr ~vdi ~url ~dest ~dest_vdi ~snapshot_pairs
    ~verify_dest =
  let (module Remote) = get_remote_backend url verify_dest in
  let local_vdis = Local.SR.scan dbg sr in
  let find_vdi ~vdi ~vdi_info_list =
    try List.find (fun x -> x.vdi = vdi) vdi_info_list
    with Not_found ->
      raise (Storage_error (Vdi_does_not_exist (Vdi.string_of vdi)))
  in
  let snapshot_pairs_for_remote =
    List.map
      (fun (local_snapshot, remote_snapshot) ->
        (remote_snapshot, find_vdi ~vdi:local_snapshot ~vdi_info_list:local_vdis)
      )
      snapshot_pairs
  in
  Remote.SR.update_snapshot_info_dest dbg dest dest_vdi
    (find_vdi ~vdi ~vdi_info_list:local_vdis)
    snapshot_pairs_for_remote
