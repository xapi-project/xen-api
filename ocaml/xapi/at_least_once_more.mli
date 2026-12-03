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

(** Represents an idempotent background operation which needs to be re-executed when any of a number of external
    factors/ dependencies change. We attempt to minimise the number of times this background function is called. *)
type operation = unit -> unit

(** Instances of this type manage the background execution of the operation *)
type manager

val name_of_t : manager -> string
(** Return a human-readable name for this background operation for debugging purposes *)

val make : string -> operation -> manager
(** Create a manager instance *)

val again : manager -> unit
(** Signal the manager that some external factor has changed and therefore the background operation needs re-execution *)

(** The outcome of {!await} *)
type waited =
  | Not_finished  (** no run that covers the request has ended in time *)
  | Finished of (unit, exn * Printexc.raw_backtrace) result
      (** the outcome of the latest run, which covers the request *)

(** A background operation whose callers can wait for the run that covers
    their request *)
type waitable

val make_waitable : lock:Mutex.t -> string -> operation -> waitable
(** Each run takes [lock], then covers every request made so far; requests
    made while it runs share one more run *)

val request : waitable -> int
(** Asks for a run without waiting, and returns the request's number. Raises
    if no thread can be started; the request is then served with the next
    one. A request made by the operation itself would make it run again and
    again *)

val await : timeout:Mtime.Span.t option -> waitable -> int -> waited
(** Waits until a run that covers the request has ended, for at most
    [timeout] if given. A caller that holds [lock] is not answered before
    [timeout], as each run needs [lock]. Raises [Invalid_argument] if called
    by a run of the same operation, which would wait for itself *)

val again_after : waitable -> Mtime.Span.t -> unit
(** As {!request}, without waiting, after the delay. While one is queued,
    another call does nothing, so later calls never postpone it. If the run
    cannot start, the request is made again after the same delay. The job needs
    the scheduler's loop, which xapi starts *)
