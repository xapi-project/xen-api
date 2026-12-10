(*
 * Copyright (C) 2006-2011 Citrix Systems Inc.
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
(** Module that defines API functions for VGPU objects
 * @group Graphics
*)

val create :
     __context:Context.t
  -> vM:[`VM] Ref.t
  -> gPU_group:[`GPU_group] Ref.t
  -> device:string
  -> other_config:(string * string) list
  -> _type:[`VGPU_type] Ref.t
  -> [`VGPU] Ref.t
(** Create a VGPU. *)

val destroy : __context:Context.t -> self:[`VGPU] Ref.t -> unit
(** Destroy a VGPU. *)

val atomic_set_resident_on :
  __context:Context.t -> self:[`VGPU] Ref.t -> value:[`PGPU] Ref.t -> unit
(** Clear a VGPU's scheduled_to_be_resident_on field and set its resident_on
 *  field. This should always run on the pool master. *)

val copy :
     __context:Context.t
  -> ?preserve_compatibility_metadata:bool
  -> vm:[`VM] Ref.t
  -> [`VGPU] Ref.t
  -> [`VGPU] Ref.t
(** Duplicate a VGPU.

    [preserve_compatibility_metadata] defaults to [true], which is right for a
    snapshot or checkpoint: the copy stands for the same running vGPU on the
    same card. It is right too for a clone or copy of a suspended VM, which
    resumes from the source's memory image. A clone or copy of a halted VM
    must pass [false] — the new VM has never been resident on any pGPU, so
    the metadata would describe hardware it has never touched. *)

(* Determine whether a VGPU requires passthrough of an entire PGPU, or
 * will be only require part of the PGPU. *)
val requires_passthrough :
  __context:Context.t -> self:API.ref_VGPU -> [`PF | `VF] option
