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

(** The GPU partition helper's reply for one GPU, as the four cases xapi acts
    on. What they are read from must be readable: the GPU's address, the MIG
    mode, the case, the GPU instances and the sections' statuses. *)

(** Why the partitions of a GPU could not be read, when xapi finds it *)
type xapi_kind =
  | Helper_absent
  | Helper_not_executable
  | Caller_timeout
  | Helper_crashed
  | Decode_failed
  | Card_busy  (** another read of the GPU still runs *)

type reason =
  | Helper of Gpumon_interface.Partition_helper.V1_0.Kind.t
  | Xapi of xapi_kind

val string_of_reason : reason -> string
(** The reason's name, spelt as the helper's reply spells kinds *)

val host_wide : reason -> bool
(** The reason holds for every GPU of the host, so no other GPU is asked *)

(** Readers match the cases as [{mode; _}]: later fields are added, not edited *)
type t =
  | Partitions of {
        mode: Gpu.Partition_mode.mode
      ; gpu_instances:
          Gpumon_interface.Partition_helper.V1_0.Geometry.gpu_instance list
            (** those of every page, in order. Each has a name that the
                helper does not flag and that is valid XML text,
                and a placement on the GPU; a reply with any other is
                unreadable, whatever its case *)
    }
  | None_carved of {mode: Gpu.Partition_mode.mode}
      (** can be divided, is not *)
  | Unreadable of {mode: Gpu.Partition_mode.mode option; reason: reason}
      (** [mode] is [Some] when it was read *)
  | Not_applicable  (** cannot be divided *)

(** One GPU's question to the helper, made once: its arguments and the
    decoding both read it *)
type request = private {
    bdf: string
  ; page_size: int
  ; sections: Gpumon_interface.Partition_helper.V1_0.Section_token.t list
}

(** The checked pages of a reply whose case was read *)
type pages

(** One GPU's decoded reply, a record so that a field added later changes
    none of its readers *)
type reply = private {probe: t; pages: pages option; request: request}

(** What the helper printed and its exit code, [None] on a signal *)
type output = {exit: int option; stdout: string}

(** What one run of the helper gives: its output, or why there is none *)
type run_result = (output, xapi_kind) result

val request : page_size:int -> string -> request
(** The question for the GPU at a PCI address, in pages of [page_size] bytes,
    asking for no optional section *)

val with_sections :
     Gpumon_interface.Partition_helper.V1_0.Section_token.t list
  -> request
  -> request
(** The same question, asking the helper for these optional sections *)

val helper_args : request -> string list
(** The helper's arguments for the GPU at a PCI address *)

val axes : t -> Gpu.Partition_mode.mode option list
(** The argument of [Xapi_pgpu.update_partition_mode] *)

val decode : request -> run_result -> reply
(** The reply of a run of the helper for the request's GPU, or why there is
    none. Output that rpclib's parser accepts but cannot convert, such as a
    parenthesised list, which JSON does not allow, raises an exception that
    rpclib does not export *)

(** What a reader of a decoded reply can ask about the GPU *)
type _ question =
  | Mode : t question  (** the case and the partition mode: [reply.probe] *)
  | Creatable :
      Gpumon_interface.Partition_helper.V1_0.Creatable.view option question
      (** each GPU instance's creatable vGPU types, read with the sections
          the request asked for; [None] when the case was not read, and
          [Mode] says why *)
  | Profiles :
      Gpumon_interface.Partition_helper.V1_0.Geometry.profile list option
      question
      (** the driver's GPU instance profiles, with their slice counts, from
          the first page; [None] when the case was not read, or the helper
          did not read every profile, or they cannot be read *)

val ask : 'a question -> reply -> 'a
(** The answer to a question about a decoded reply *)
