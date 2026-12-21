(*
 * Copyright (C) 2026 Vates.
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

(** Periodic database garbage collection, host liveness from the heartbeats
    of pool members, and detection of rolling pool upgrades *)

val use_host_heartbeat_for_liveness : bool ref
(** Whether the master uses the heartbeats of pool members to decide whether
    they are live. False while HA is enabled, which has its own mechanism.
    Protected by [use_host_heartbeat_for_liveness_m]. *)

val use_host_heartbeat_for_liveness_m : Mutex.t

(** {2 On the master} *)

val tickle_heartbeat :
  __context:Context.t -> API.ref_host -> (string * string) list -> 'a list
(** [tickle_heartbeat ~__context host stuff] records a heartbeat received
    from [host], or marks it as dead if [stuff] says it is shutting down.
    Implements [Host.tickle_heartbeat], whose result is always empty. *)

val expire_host_heartbeat : __context:Context.t -> API.ref_host -> unit
(** [expire_host_heartbeat ~__context host] acts as if [host] stopped sending
    heartbeats long ago, so that it is marked not live now. *)

val detect_rolling_upgrade : __context:Context.t -> unit
(** Compares the software versions of the hosts and marks the pool as being
    in a rolling upgrade, or no longer, accordingly. *)

val single_pass : unit -> unit
(** Runs the database garbage collection once, then checks host liveness and
    detects rolling upgrades. *)

val start_db_gc_thread : unit -> Thread.t
(** Starts a thread running [single_pass] periodically. *)

(** {2 On pool members} *)

val send_one_heartbeat :
     __context:Context.t
  -> ?shutting_down:bool
  -> (Rpc.call -> Rpc.response)
  -> API.ref_session
  -> unit
(** [send_one_heartbeat ~__context ?shutting_down rpc session_id] sends a
    heartbeat to the master through [rpc]. With [~shutting_down:true], it
    tells the master that this host is going down. *)

val start_heartbeat_thread : unit -> unit
(** On a pool member, sends a heartbeat to the master periodically, forever;
    returns immediately on the master. *)
