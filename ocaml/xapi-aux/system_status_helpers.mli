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

module Output : sig
  (** The output formats of xen-bugtool *)
  type t = Tar | TarBz2 | Zip

  val of_string : string -> t option

  val to_extension : t -> string

  val to_mime : t -> string
end

val host_identifier :
  other_hostnames:string list -> hostname:string -> uuid:string -> string
(** [host_identifier ~other_hostnames ~hostname ~uuid] is what identifies a
    host in the name of its system status report: [hostname], or [uuid] if
    [hostname] is one of [other_hostnames], the host names of the other hosts
    whose reports are requested together, or does not satisfy
    [Cli_protocol.is_valid_hostname]. Nothing prevents hosts from having the
    same host name, and the xe client would refuse a name containing an
    invalid one. *)

val make_filename :
  time:Clock.Date.t -> host:string -> output:Output.t -> string
(** [make_filename ~time ~host ~output] is the name under which the system
    status report of [host], requested at [time], is downloaded. The report
    itself is generated later than [time], when the host handles the request.
    [time] must be in UTC. It is written in the ISO 8601 basic format
    (20261110T163518Z), so that the name contains no colon: tar would take the
    part before it for the name of a remote host (tar -f host:file), and
    Windows does not allow it in file names. [host] must be given by
    [host_identifier]. *)
