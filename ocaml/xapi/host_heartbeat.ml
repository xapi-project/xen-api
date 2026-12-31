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
open API

let with_lock = Xapi_stdext_threads.Threadext.Mutex.execute

module D = Debug.Make (struct let name = "host_heartbeat" end)

open D

(* Toggle this to false when using the HA system for liveness *)
let liveness_enabled = ref true

let liveness_m = Mutex.create ()

let set_liveness value =
  with_lock liveness_m (fun () -> liveness_enabled := value)

let enable_liveness () = set_liveness true

let disable_liveness () = set_liveness false

let host_heartbeat_table : (API.ref_host, Clock.Timer.t) Hashtbl.t =
  Hashtbl.create 16

let host_skew_table : (API.ref_host, float) Hashtbl.t = Hashtbl.create 16

let host_table_m = Mutex.create ()

type message = {
    host_time: float option  (** Time on the host that sends the heartbeat *)
  ; shutting_down: bool
}

let alive = {host_time= None; shutting_down= false}

let _time = "time"

let _shutting_down = "shutting-down"

let message_of_stuff stuff =
  {
    host_time= Option.bind (List.assoc_opt _time stuff) float_of_string_opt
  ; shutting_down= List.mem_assoc _shutting_down stuff
  }

let stuff_of_message {host_time; shutting_down} =
  let time = Option.map (fun time -> (_time, string_of_float time)) host_time in
  let shutting_down =
    if shutting_down then
      Some (_shutting_down, "true")
    else
      None
  in
  List.filter_map Fun.id [time; shutting_down]

let already_sent_clock_skew_warnings = Hashtbl.create 10

let detect_clock_skew ~__context host skew =
  (* Send one message if we exceed the max_clock_skew *)
  if
    skew > Xapi_globs.max_clock_skew
    && not (Hashtbl.mem already_sent_clock_skew_warnings host)
  then (
    error
      "Sending clock_skew_detected message since the skew with host %s (%s) is \
       greater than the limit (%.2f > %.2f)"
      (Ref.string_of host)
      (Db.Host.get_hostname ~__context ~self:host)
      skew Xapi_globs.max_clock_skew ;
    Hashtbl.replace already_sent_clock_skew_warnings host () ;
    let obj_uuid = Db.Host.get_uuid ~__context ~self:host in
    let host_name_label = Db.Host.get_name_label ~__context ~self:host in
    let pool = Helpers.get_pool ~__context in
    let pool_name_label = Db.Pool.get_name_label ~__context ~self:pool in
    Xapi_alert.add ~msg:Api_messages.host_clock_skew_detected ~cls:`Host
      ~obj_uuid
      ~body:
        (Printf.sprintf
           "The clock on server '%s' may not be synchronized with the other \
            servers in pool '%s'. This could lead to errors when performing VM \
            lifecycle operations, and will also affect the times recorded \
            against archived performance data gathered from this server."
           host_name_label pool_name_label
        )
  ) ;
  (* If we are under half the max skew then re-arm the message sender *)
  if skew < Xapi_globs.max_clock_skew /. 2. then
    Hashtbl.remove already_sent_clock_skew_warnings host

(* Master compares the database with the in-memory host heartbeat table and sets the live flag accordingly.
   Called with the liveness_m and liveness_enabled is true (ie non-HA mode) *)
let unlocked_update_live_flags ~__context =
  (* CA-16351: when performing the initial GC pass on first boot there won't be a localhost *)
  let localhost = try Helpers.get_localhost ~__context with _ -> Ref.null in
  let check_host host =
    if host <> localhost then
      try
        let hmetric = Db.Host.get_metrics ~__context ~self:host in
        let live = Db.Host_metrics.get_live ~__context ~self:hmetric in
        let timer =
          with_lock host_table_m (fun () ->
              match Hashtbl.find_opt host_heartbeat_table host with
              | Some x ->
                  x
              | None ->
                  let t =
                    Clock.Timer.start
                      ~duration:!Xapi_globs.host_assumed_dead_interval
                  in
                  Hashtbl.replace host_heartbeat_table host t ;
                  t
          )
        in
        if not (Clock.Timer.has_expired timer) then
          (* From the heartbeat PoV the host looks alive. We try to (i) minimise database sets; and (ii)
             	     avoid toggling the host back to live if it has been marked as shutting_down. *)
            with_lock Xapi_globs.hosts_which_are_shutting_down_m (fun () ->
              let shutting_down =
                List.exists
                  (fun x -> x = host)
                  !Xapi_globs.hosts_which_are_shutting_down
              in
              if (not live) && not shutting_down then (
                Db.Host_metrics.set_live ~__context ~self:hmetric ~value:true ;
                Xapi_host_helpers.update_allowed_operations ~__context
                  ~self:host
              )
          )
        else if live then (
          let host_name_label = Db.Host.get_name_label ~__context ~self:host in
          let host_uuid = Db.Host.get_uuid ~__context ~self:host in
          let elapsed = Clock.Timer.elapsed timer in
          debug
            "Assuming host '%s' (%s) is offline since the heartbeat hasn't \
             been updated for %s seconds; setting live to false"
            host_name_label host_uuid
            (Clock.Timer.span_to_s elapsed |> string_of_float) ;
          Db.Host_metrics.set_live ~__context ~self:hmetric ~value:false ;
          Xapi_host_helpers.update_allowed_operations ~__context ~self:host
        ) ;
        (* Check for clock skew *)
        detect_clock_skew ~__context host
          (with_lock host_table_m (fun () ->
               Option.value (Hashtbl.find_opt host_skew_table host) ~default:0.
           )
          )
      with exn ->
        debug "Ignoring exception inspecting metrics of host %s: %s"
          (Ref.string_of host)
          (ExnHelper.string_of_exn exn)
  in
  let all_hosts = Db.Host.get_all ~__context in
  List.iter check_host all_hosts

let update_live_flags ~__context =
  with_lock liveness_m (fun () ->
      if !liveness_enabled then unlocked_update_live_flags ~__context
  )

(* Act as if [host] stopped heartbeating long ago, so that it is marked not
   live now rather than after host_assumed_dead_interval. No-op under HA. *)
let expire ~__context host =
  with_lock liveness_m (fun () ->
      if !liveness_enabled then (
        with_lock host_table_m (fun () ->
            Hashtbl.replace host_heartbeat_table host
              (Clock.Timer.start ~duration:Mtime.Span.zero)
        ) ;
        unlocked_update_live_flags ~__context
      )
  )

(* A host has asked to tickle its heartbeat to keep it alive (if we're using that
   mechanism for host liveness). *)
let tickle ~__context host {host_time; shutting_down} =
  let liveness_enabled = with_lock liveness_m (fun () -> !liveness_enabled) in
  with_lock host_table_m (fun () ->
      (* When a host is going down it will send a negative heartbeat *)
      if shutting_down then (
        Hashtbl.remove host_skew_table host ;
        let reason = Xapi_hooks.reason__clean_shutdown in
        if liveness_enabled then
          Xapi_host_helpers.mark_host_as_dead ~__context ~host ~reason
      ) else (
        Hashtbl.replace host_heartbeat_table host
          (Clock.Timer.start ~duration:!Xapi_globs.host_assumed_dead_interval) ;
        let now = Unix.gettimeofday () in
        (* compute the clock skew for later analysis *)
        Option.iter
          (fun host_time ->
            Hashtbl.replace host_skew_table host (abs_float (now -. host_time))
          )
          host_time
      )
  )

let send ~__context ?(shutting_down = false) rpc session_id =
  let localhost = Helpers.get_localhost ~__context in
  let time =
    Unix.gettimeofday ()
    +.
    if Xapi_fist.insert_clock_skew () then
      Xapi_globs.max_clock_skew *. 2.
    else
      0.
  in
  let stuff = stuff_of_message {host_time= Some time; shutting_down} in
  let (_ : (string * string) list) =
    Client.Client.Host.tickle_heartbeat ~rpc ~session_id ~host:localhost ~stuff
  in
  ()

(* debug "Master responded with [ %s ]" (String.concat ";" (List.map (fun (a, b) -> a ^ "=" ^ b) response)); *)

let send_now ~__context =
  Helpers.call_emergency_mode_functions
    (Pool_role.get_master_address ())
    (send ~__context)

let announce_shutdown ~__context =
  Helpers.call_api_functions ~__context (fun rpc session_id ->
      send ~__context rpc ~shutting_down:true session_id
  )

(* Call [f] with a function sending API calls to the master, all on the same
   connection. A call fails if the master does not answer in time. *)
let with_connection_to_master address f =
  Stunnel.with_connect ~verify_cert:(Stunnel_client.pool ()) address
    !Constants.https_port
  @@ fun stunnel ->
  let fd = Safe_resources.Unixfd.(!(stunnel.Stunnel.fd)) in
  let timeout = !Xapi_globs.host_heartbeat_interval in
  Unix.setsockopt_float fd Unix.SO_RCVTIMEO timeout ;
  Unix.setsockopt_float fd Unix.SO_SNDTIMEO timeout ;
  let rpc call =
    let request =
      Xmlrpc_client.xmlrpc ~version:"1.1" ~keep_alive:true
        ~body:(Xmlrpc.string_of_call call)
        "/"
    in
    Xmlrpc_client.with_http request
      (fun (response, fd) ->
        let length = Option.get response.Http.Response.content_length in
        Xapi_stdext_unix.Unixext.really_read_string fd (Int64.to_int length)
        |> Xmlrpc.response_of_string
      )
      fd
  in
  Xapi_stdext_pervasives.Pervasiveext.finally
    (fun () -> f rpc)
    (fun () -> Stunnel.disconnect ~wait:false ~force:true stunnel)

(* Send heartbeats to the master until one fails *)
let send_heartbeats ~__context address =
  with_connection_to_master address (fun rpc ->
      let session_id =
        Client.Client.Session.slave_local_login ~rpc
          ~psecret:(Xapi_globs.pool_secret ())
      in
      while true do
        send ~__context rpc session_id ;
        Thread.delay !Xapi_globs.host_heartbeat_interval
      done
  )

let start_thread () =
  Debug.with_thread_named "heartbeat"
    (fun () ->
      Server_helpers.exec_with_new_task "Heartbeat" (fun __context ->
          let localhost = Helpers.get_localhost ~__context in
          let master = Helpers.get_master ~__context in
          let address = Db.Host.get_address ~__context ~self:master in
          if localhost = master then
            ()
          else
            while true do
              try send_heartbeats ~__context address with
              | Api_errors.Server_error (code, _)
                when code = Api_errors.session_authentication_failed ->
                  debug
                    "Master did not recognise our pool secret: we must be \
                     pointing at the wrong master. Restarting." ;
                  exit Xapi_globs.restart_return_code
              | e ->
                  debug "Caught %s - logging in again"
                    (ExnHelper.string_of_exn e) ;
                  Thread.delay !Xapi_globs.host_heartbeat_interval
            done
      )
    )
    ()
