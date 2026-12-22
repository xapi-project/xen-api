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

(** Forwarding of requests about RRDs to xcp-rrdd *)

(** {2 Handlers of HTTP requests} *)

val get_vm_rrd_forwarder : Http.Request.t -> Unix.file_descr -> 'a -> unit
(** Hands the request over to the local xcp-rrdd if it has the RRD of the VM.
    Otherwise, redirects the client to the host where the VM is running or,
    failing that, gets the archived RRD from the master. *)

val get_host_rrd_forwarder : Http.Request.t -> Unix.file_descr -> 'a -> unit

val get_sr_rrd_forwarder : Http.Request.t -> Unix.file_descr -> 'a -> unit

val get_rrd_updates_forwarder : Http.Request.t -> Unix.file_descr -> 'a -> unit

val put_rrd_forwarder : Http.Request.t -> Unix.file_descr -> 'a -> unit

(** {2 Calls to xcp-rrdd}

    Errors are logged and ignored. *)

val push_rrd : __context:Context.t -> vm_uuid:string -> unit
(** Makes the archived RRD of a VM available on the host where the VM is
    running. Does nothing if it is not running. *)

val migrate_rrd :
     __context:Context.t
  -> ?remote_address:string
  -> ?session_id:string
  -> vm_uuid:string
  -> host_uuid:string
  -> unit
  -> unit
(** Sends the RRD of a VM to the host [host_uuid], at [remote_address] if it
    is given, or else at the address of that host in the database. *)

module Deprecated : sig
  val load_rrd : __context:Context.t -> uuid:string -> unit end
