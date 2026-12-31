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

val enable_liveness : unit -> unit
(** Use the heartbeats to know which hosts are live. This is the default. *)

val disable_liveness : unit -> unit
(** Stop using the heartbeats to know which hosts are live, while HA, which has
    its own mechanism, is enabled. *)

val update_live_flags : __context:Context.t -> unit
(** Marks hosts as live or not in the database, according to the heartbeats
    received. Does nothing after [disable_liveness]. *)

type message

val alive : message
(** A message from a host that is alive, without its time *)

val message_of_stuff : (string * string) list -> message
(** The message in the [stuff] parameter of [Host.tickle_heartbeat] *)

val tickle : __context:Context.t -> API.ref_host -> message -> unit
(** Records a heartbeat received from the given host, or marks it as dead if it
    says that it is shutting down. *)

val expire : __context:Context.t -> API.ref_host -> unit
(** [expire ~__context host] acts as if [host] had stopped
    sending heartbeats long ago, so that it is marked as not live now. *)

(** {2 On pool members} *)

val send_now : __context:Context.t -> unit
(** Sends a heartbeat to the master, without waiting for the next periodic
    one. *)

val announce_shutdown : __context:Context.t -> unit
(** Tells the master that this host is going down. *)

val start_thread : unit -> unit
(** On a pool member, sends a heartbeat to the master periodically, forever.
    Returns immediately on the master. *)
