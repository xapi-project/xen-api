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

val ask : 'a question -> reply -> 'a
(** The answer to a question about a decoded reply *)

(** Why the helper declines to remove a partition, before it changes the card
    or because it could not *)
type refusal =
  | No_write_verb  (** the helper does not list the command *)
  | Driver_too_old of string  (** the driver version, when reported *)
  | In_use of string  (** a vGPU or another user holds the partition *)
  | Expect_mismatch of string  (** the card's partition is not the one named *)
  | Lock_refused of string  (** the host GPU lock was not got *)
  | Helper_refused of string
      (** the helper refused before it touched the card: it may not act, or
          the card or library refused the call *)

val refusal_reason : refusal -> string
(** The reason as the error [GPU_PARTITION_REQUEST_REFUSED] names it *)

val refusal_message : refusal -> string

(** What a run of the remove command did *)
type destroy_outcome =
  | Reported  (** the helper reports the partition removed or absent *)
  | Refused of refusal  (** it changed nothing *)
  | Incomplete of string
      (** it removed the partition's compute instance and kept the GPU
          instance; the message says so *)
  | Unknown_outcome of string
      (** it may or may not have changed the card: no answer, or one that is
          not understood *)

val version_args : string list
(** The helper's arguments to list its commands and its library *)

val destroy_args : bdf:string -> profile_id:int -> start:int -> string list
(** The helper's arguments to remove the GPU instance of a profile that starts
    at a placement; the lock arguments follow *)

val check_write_verb : run_result -> (unit, refusal) result
(** From a run of [version_args]: the helper lists the remove command as
    supported, and the NVIDIA driver is 595.80 or later. A reply that does not
    say so is a refusal *)

val decode_destroy :
  run_result -> (destroy_outcome, [`Lock_timeout | `Lock_unsafe]) result
(** The outcome of a run of the remove command. The error is the host GPU
    lock's own refusal, which the caller words *)
