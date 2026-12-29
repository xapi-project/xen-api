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

(** External commands run by an rrdd plugin.

    Plugins run the same commands at each collection cycle, every few
    seconds. To keep the logs readable, a command line is logged (at debug
    level, with the command's description) the first time it is run and then
    only when it changes. Whenever a command exits with a non-zero status, or
    is killed or stopped by a signal, this is logged with its command line.

    A command is created once, typically when the plugin starts, and run as
    many times as needed. A {!Fixed} command always runs with the same
    arguments; a {!Varying} command gets its arguments at each run, the
    program being the same. *)

module type S = sig
  module Fixed : sig
    type t

    val create : description:string -> program:string -> args:string list -> t
    (** [create ~description ~program ~args] is a command running [program]
        with [args]. Nothing is run or logged yet. *)

    val run :
         t
      -> read_out_line:(string -> 'a option)
      -> read_err_line:(string -> 'b option)
      -> 'a list * 'b list
    (** [run cmd ~read_out_line ~read_err_line] runs [cmd], applies
        [read_out_line] to each line it writes on stdout and [read_err_line] to
        each line it writes on stderr, and returns the values for which they
        returned [Some value]. The command line is logged the first time only. *)
  end

  module Varying : sig
    type t

    val create : description:string -> program:string -> t
    (** [create ~description ~program] is a command running [program] with
        arguments given at each run. Nothing is run or logged yet. *)

    val run :
         t
      -> args:string list
      -> read_out_line:(string -> 'a option)
      -> read_err_line:(string -> 'b option)
      -> 'a list * 'b list
    (** [run cmd ~args ~read_out_line ~read_err_line] runs the program of [cmd]
        with [args], like {!Fixed.run}. The command line is logged the first
        time and whenever [args] differ from those of the previous run. *)
  end
end

(** Commands logging through the given log module. A plugin gets them as [Process.Command]
    (see {!Rrdd_plugin.Process}), bound to its own log module. *)
module Make (_ : Debug.DEBUG) : S
