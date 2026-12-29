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

(** Heartbeats that pool members send to the master, which uses them to know
    which hosts are live *)

(** {2 On the master} *)

val use_host_heartbeat_for_liveness : bool ref
(** Whether the heartbeats are used to know which hosts are live: false while HA,
    which has its own mechanism, is enabled. Protected by
    [use_host_heartbeat_for_liveness_m]. *)

val use_host_heartbeat_for_liveness_m : Mutex.t

val check_host_liveness : __context:Context.t -> unit
(** Marks hosts as live or not in the database, according to the heartbeats
    received. To be called with [use_host_heartbeat_for_liveness_m] held, and
    only if [use_host_heartbeat_for_liveness] is true. *)

val tickle_heartbeat :
  __context:Context.t -> API.ref_host -> (string * string) list -> 'a list
(** [tickle_heartbeat ~__context host stuff] records a heartbeat received from
    [host], or marks it as dead if [stuff] says that it is shutting down. Always
    returns an empty list. *)

val expire_host_heartbeat : __context:Context.t -> API.ref_host -> unit
(** [expire_host_heartbeat ~__context host] acts as if [host] had stopped
    sending heartbeats long ago, so that it is marked as not live now. *)

(** {2 On pool members} *)

val send_one_heartbeat :
     __context:Context.t
  -> ?shutting_down:bool
  -> (Rpc.call -> Rpc.response)
  -> API.ref_session
  -> unit
(** Sends a heartbeat to the master. With [~shutting_down:true], it tells the
    master that this host is going down. *)

val start_heartbeat_thread : unit -> unit
(** On a pool member, sends a heartbeat to the master periodically, forever.
    Returns immediately on the master. *)
