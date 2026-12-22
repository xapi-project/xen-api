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

(** HTTP access to the services of the host (xenopsd, SM, plugins), and
    forwarding of client connections to other daemons *)

val hand_over_connection :
  Http.Request.t -> Unix.file_descr -> string -> Http.Response.t option
(** [hand_over_connection req s path] transmits [req] and the client
    connection [s] to the service listening on the Unix socket [path], which
    writes its response to the client directly to [s]. Waits until the service
    is done with [s], and returns its response to xapi, if any. *)

(** {2 Handlers of the requests under /services} *)

val get_handler : Http.Request.t -> Unix.file_descr -> 'a -> unit

val put_handler : Http.Request.t -> Unix.file_descr -> 'a -> unit

val post_handler : Http.Request.t -> Unix.file_descr -> 'a -> unit

(**/**)

(* Exposed for testing *)

val fix_cookie : (string * string) list -> (string * string) list
