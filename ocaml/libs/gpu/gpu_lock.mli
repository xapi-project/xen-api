(*
 * Copyright (C) 2026 Cloud Software Group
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

(** The host GPU lock, taken by the processes that change or read the state
    of the host's GPUs. Callers name what they do, never a lock mode; every
    wait is bounded and ends in a refusal; while [engaged] answers [false],
    nothing is locked. Take it inside the program's own locks, never around
    them; create it once per program; pass [keep_fds] to every child forked
    under it and [lock_args] to every helper, so that no work runs unlocked.
    Its takers run in the host's mount namespace, where the lock's census
    finds them. *)

type t

val create : ?dir:string -> engaged:(unit -> bool) -> unit -> t
(** No input or output; [engaged] is read at every call. One [t] serves all
    the program's threads. [dir], the lock files' directory, is for tests. *)

(** Work this process does itself, holding the lock exclusively; work it
    asks another daemon to do on its behalf is not [local]. *)
type local =
  | Unbind of Xcp_pci.address
  | Vf_enable of Xcp_pci.address
  | Vf_disable of Xcp_pci.address

(** Work done by a helper program, which takes the lock itself. *)
type helper =
  | Read of Xcp_pci.address  (** of a card's state: shared *)
  | Destroy_instance of Xcp_pci.address
      (** of one GPU instance of a card: exclusive *)
  | Create_instances of Xcp_pci.address
      (** of GPU instances of a card: exclusive *)
  | Set_mig_mode of Xcp_pci.address  (** of a card's MIG mode: exclusive *)

(** Why the lock was not taken, and how many held it, never who: a refusal's
    text reaches clients, so the holders are named only in the log. *)
type refusal

val transient : refusal -> bool
(** [true] when the lock was busy: the same call may succeed later. *)

val describe : refusal -> string
(** How [Refused] is printed. *)

(** Printed as the reason, the number of holders, and where to find who they
    are. *)
exception Refused of refusal

(** Its text names a command killed at its timeout and what it may have left *)
exception Killed of string

(** Limits on the work that [with_lock] runs: they apply only where the lock is
    engaged, so that elsewhere the work runs as it does without the lock. *)
type bounds

val timeout : bounds -> Mtime.Span.t -> Mtime.Span.t option
(** [Some span] where the lock is engaged, for a command forked under it *)

val wait_timeout : Mtime.Span.t
(** How long a daemon waits for another holder before refusing: about twice
    the longest hold measured, a VF enable of 16 s *)

val sriov_manage :
  bounds -> enable:bool -> Xcp_pci.address -> (Mtime.Span.t option -> 'a) -> 'a
(** [sriov_manage bounds ~enable card run] gives [run] the timeout of NVIDIA's
    sriov-manage, run with [-e] or [-d] on [card], where the lock is engaged.
    @raise Killed when it times out. *)

val num_vfs :
     ?sysfs:string
  -> ?err:(string -> string)
  -> string
  -> (int option, string) result
(** [num_vfs pci] is the number of virtual functions (VFs) that the PCI
    device named [pci] in [sysfs] has enabled, or [None] when it has no
    SR-IOV (its sriov_numvfs file does not exist). A file that cannot be
    read or parsed gives [Error "<err path>: <exception>"]; [err path] is
    ["Can't read <path>"] by default. [sysfs] is for tests. *)

(** What an unbind found when it set a card's driver unbind lock, a flag that
    it may clear only if it set it. [Busy]'s [tries] counts the tries where
    the lock is engaged. *)
type unbind_lock = private
  | Set_by_us
  | Already_set
  | Busy of {tries: int option}

val grab_unbind_lock :
     bounds
  -> Xcp_pci.address
  -> Mtime.Span.t
  -> tries:int
  -> read:(unit -> string)
  -> write:(string -> unit)
  -> unbind_lock
(** [grab_unbind_lock bounds card span ~tries ~read ~write] sets [card]'s flag
    and reads it back. Where the lock is engaged, each try reads the flag
    first, and the tries go on, backing off from 100 ms to 400 ms, until
    [tries] tries or a try that fails once [span] has passed: a try that
    sleeps in the driver cannot be cut short. Elsewhere it tries once, as
    without the lock: the flag, not read first, counts as [Already_set], and
    a failure is [Busy {tries= None}]. *)

val release_unbind_lock : unbind_lock -> write:(string -> unit) -> unit
(** Clears the flag only if it was [Set_by_us]. *)

val with_lock :
     t
  -> local
  -> timeout:Mtime.Span.t
  -> (keep_fds:Unix.file_descr list -> bounds:bounds -> 'a)
  -> 'a
(** Runs the function holding the lock, or unlocked with [keep_fds = \[\]] and
    unbounded when not engaged. A child it forks keeps [keep_fds] open, and so
    the lock; a missing or damaged lock object is repaired once.
    @raise Refused when [timeout] runs out or the object stays unusable; the
    function has not run. *)

val delegate :
     t
  -> helper
  -> timeout:Mtime.Span.t
  -> (lock_args:string list -> ('a, [`Lock_timeout | `Lock_unsafe]) result)
  -> ('a, refusal) result
(** Runs the function, which runs the helper with [lock_args], so that the
    helper takes the lock while this process holds nothing; each run, and the
    repair between them, waits up to [timeout]. If the helper finds the lock
    object unsafe, it is repaired once and the function runs again; a system
    call that fails in the repair gives a refusal. Returns a refusal without
    running it when not engaged, as a helper given no lock file would run
    unlocked; a busy refusal is not logged either. *)

(** The gate key kept in the lock object: what GPU tools may do. A value this
    version does not know reads as [Pending], the most restrictive; every
    creation or repair sets [Pending]. *)
type key = Pending | On | Off

(** The gate: the lock object and its key, which tells GPU tools what
    they may do. These work whether or not [engaged]. [ensure] and the key's
    reads and writes give a refusal, not an exception, when a system call
    fails. *)
module Gate : sig
  val ensure : t -> timeout:Mtime.Span.t -> (unit, refusal) result
  (** Makes the lock object usable: creates it, takes over one whose creator
      did not finish setting it up, or confirms it; never deletes or renames
      one. *)

  val read_key : t -> timeout:Mtime.Span.t -> (key option, refusal) result
  (** Waits up to [timeout] while another holds the lock alone; never creates
      anything; [None] when there is no lock object. *)

  val set_key : t -> timeout:Mtime.Span.t -> key -> (unit, refusal) result
  (** Writes the key while it holds the lock alone, waiting up to [timeout];
      like every taker, it creates a missing lock object or repairs a damaged
      one. *)

  val holders : t -> (string list, string) result
  (** Every holder as a JSON object of one line: its "pid", process "name",
      the "state" letter of its main thread, its "mode" ("exclusive",
      "shared", or "open" for an older lock file it has open), the lock
      "file" as device:inode, and its "d_threads" that wait in the kernel; or
      why they could not be listed. Later versions may add members. *)
end
