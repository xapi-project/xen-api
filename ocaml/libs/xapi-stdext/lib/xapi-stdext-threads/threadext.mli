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

val mutex_execute_within :
  timeout:Mtime.Span.t -> Mutex.t -> (unit -> 'a) -> 'a option
(** As [Mutex.execute], once the mutex is free: it polls it for up to
    [timeout], and returns [None], without running the function, if it stays
    held. *)

module Mutex : sig val execute : Mutex.t -> (unit -> 'a) -> 'a end

module Semaphore : sig val execute : Semaphore.Counting.t -> (unit -> 'a) -> 'a
end

val thread_iter_all_exns : ('a -> unit) -> 'a list -> ('a * exn) list

val thread_iter : ('a -> unit) -> 'a list -> unit

module Delay : sig
  type t

  val make : unit -> t

  val wait : t -> float -> bool
  (** Blocks the calling thread for a given period of time with the option of
      returning early if someone calls 'signal'. Returns true if the full time
      period elapsed and false if signalled. Note that multiple 'signals' are
      coalesced; 'signals' sent before 'wait' is called are not lost.
      Only one thread should call 'wait' for a given 'Delay', attempts
      to call from multiple thread is an undefined behaviour. *)

  val signal : t -> unit
  (** Sends a signal to a waiting thread. See 'wait' *)
end

val retry :
     ?delay:Mtime.Span.t
  -> ?max_delay:Mtime.Span.t
  -> stop:(unit -> bool)
  -> (unit -> ('a, 'e) result)
  -> ('a, 'e) result
(** [retry ~stop f] calls [f] until it returns [Ok], or until [stop ()] is true
    after an [Error]. It then returns the [Error] of the call before the last
    one, if any: the deadline may have cut the last call short, and its error
    would then hide the cause. For example, a call that fails because an older
    lock file is still held, then runs out of time on its last try, reports
    the older lock file, not the lack of time. Between two calls it sleeps
    [delay] (default 50 ms), doubled after each call up to [max_delay]
    (default [delay]: a fixed delay). *)

val wait_timed_read : Unix.file_descr -> float -> bool

val wait_timed_write : Unix.file_descr -> float -> bool

module ThreadRuntimeContext : sig
  type t = {
      ocaml_tid: int
    ; thread_name: string
    ; mutable time_running: int
    ; mutable tepoch: int
    ; tgroup: Tgroup.Group.t
  }

  val create : ?thread_name:string -> unit -> t
  (** [create ()] creates and returns an initial thread local strorage for the
     current thread. *)

  val get : unit -> t
  (** [get ()] returns the current thread local storage. *)

  val update : (t -> t) -> t -> unit
  (** [update fn thread_ctx] updates the thread local storage based on
      the supplied arguments. *)

  val remove : unit -> unit
  (** [remove ()] removes the thread local storage of the current thread. *)
end

(** A log line that is written at once the first time, then at most once an
    hour *)
module Log_backoff : sig
  (** The state of one kind of line: when the next may be written, and how many
      were not written since the last one. Use one [t] for each place that
      logs. *)
  type t

  val create : unit -> t

  val log :
    t -> write:(string -> unit) -> ('a, unit, string, unit) format4 -> 'a
  (** [log t ~write fmt ...] gives [write] the formatted line the first time,
      and after that at most once an hour, with a suffix that counts the lines
      not written since the last one. [write] is the caller's own level
      function, for example [warn "%s"], so each line keeps the caller's module
      and level. A line that is not written is not formatted. *)

  (**/**)

  val create_with_clock : (unit -> Mtime.t) -> t
  (** For tests: a clock of their own *)
end
