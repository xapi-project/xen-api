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

(** Operate a small cache of stunnels so we can re-use them for repeated calls.

    Caveats: stunnel donators should only donate stunnels which they
    knows are connected to the main HTTP request loop in the server --
    HTTP 1.1 should be used and the connection should be kept-alive.
*)

val set_max_stunnel : int -> unit
(** [set_max_stunnel] set the maximum number of unusued, but cached client stunnel connections.
  This should be a low number on pool members, to avoid hitting limits on the coordinator with large pools.
 *)

val with_connect :
     ?use_fork_exec_helper:bool
  -> ?write_to_log:(string -> unit)
  -> verify_cert:Stunnel.verification_config option
  -> host:string (** host *)
  -> port:int (** port *)
  -> (Stunnel.t -> 'b)
  -> 'b
(** Connects via stunnel (optionally via an external 'fork/exec helper') to
    a host and port. If there is a suitable stunnel in the cache then this
    will be used, otherwise we make a fresh one. *)

val add : Stunnel.t -> unit
(** Adds a reusable stunnel to the cache *)

val with_remove :
     host:string (** host *)
  -> port:int (** port *)
  -> (Stunnel.t -> 'b)
  -> 'b option
(** Given a host and port call a function with a cached stunnel, or return None. *)

val remove_all : host:string -> port:int -> unit
(** Remove from the cache all the stunnels connected to the given host and
    port, and kill them. *)

val flush : unit -> unit
(** Empty the cache of all stunnels *)

val gc : unit -> unit
(** GCs old stunnels *)

val max_age : float ref
(** maximum time a connection is kept in the stunnel cache, counted from the time it got initially added to the cache *)

val max_idle : float ref
(** maximum time a connection is kept in the stunnel cache, counted from the most recent time it got (re)added to the cache. *)
