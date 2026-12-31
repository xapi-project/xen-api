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

(** Periodic database garbage collection, and detection of rolling pool
    upgrades *)

val detect_rolling_upgrade : __context:Context.t -> unit
(** Compares the platform versions of the hosts and, if needed, marks the pool
    as being in a rolling upgrade, or as no longer being in one. When this
    changes, also runs the rolling upgrade script, if there is one. *)

val single_pass : unit -> unit
(** Runs the database garbage collection once, then updates which hosts are
    live and calls [detect_rolling_upgrade]. *)

val start_db_gc_thread : unit -> Thread.t
(** Starts a thread that runs [single_pass] every 30 seconds. *)
