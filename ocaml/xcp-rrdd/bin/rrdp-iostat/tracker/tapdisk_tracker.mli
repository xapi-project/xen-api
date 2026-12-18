(*
 * Copyright (c) Cloud Software Group, Inc.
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

(** Decides, on each run of [tap-ctl list], which VDIs xcp-rrdd-iostat must
    drop from its VDI-to-VM map and whether it must rebuild the map. *)

(** [(pid, (minor, (sr, vdi)))], as parsed from [tap-ctl list] *)
type tapdisk = int * (int * (string * string))

type decision = {
    disappeared: tapdisk list
        (** tapdisks of the previous run that are gone: their VDIs must be
            removed from the map *)
  ; rebuild: string option  (** [Some reason] when the map must be rebuilt *)
  ; attempts: (int * int) list
        (** rebuilds tried so far for each tapdisk pid whose VDI is unmapped;
            to be passed back on the next run *)
}

val max_attempts : int
(** Rebuilds tried for a tapdisk whose VDI stays unmapped, before only the
    staleness of the map can trigger one *)

val decide :
     previous:tapdisk list
  -> current:tapdisk list
  -> mapped_vdis:string list
  -> attempts:(int * int) list
  -> map_initialised:bool
  -> map_stale:bool
  -> decision
(** [decide ~previous ~current ~mapped_vdis ~attempts ~map_initialised
    ~map_stale] compares the tapdisks of the previous run with the current
    ones. [mapped_vdis] are the VDIs in the map, [map_stale] tells whether it
    was last rebuilt over 5 minutes ago. *)
