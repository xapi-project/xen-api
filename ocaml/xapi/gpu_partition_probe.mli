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
  | Catalogue :
      Gpumon_interface.Partition_helper.V1_0.Geometry.profile list option
      question
      (** the card's catalogue of profiles, from every page's geometry
          section, whatever its MIG mode; [None] when the case was not read,
          when the helper did not read the catalogue, or when any page's
          section could not be decoded: a catalogue that is only partly known
          is not a catalogue *)
  | Type_profiles :
      Gpumon_interface.Partition_helper.V1_0.Geometry.type_profile list question
      (** the GPU instance profile of each vGPU type, from every page in order;
          empty when the case was not read or the reply gives none. A page's
          profiles that cannot be decoded are logged and left out, and never
          make the read unreadable *)
  | Vgpus :
      Gpumon_interface.Partition_helper.V1_0.Vgpu.entry list option question
      (** NVIDIA's map of the card's vGPUs to its GPU instances, from every
          page in order; [None] when the case was not read, when page 1's
          section is not [ok] with its list, or when any page's part of it
          cannot be decoded: a map with a part missing would show a GPU
          instance as free that holds a vGPU. [Some []] is a map read with no
          vGPU on the card *)
  | Backend :
      Gpumon_interface.Partition_helper.V1_0.Envelope.Backend.t option question
      (** what the helper read the card with, as page 1 names it; [None] when
          the case was not read or page 1 does not name it readably *)
  | Type_map :
      Gpumon_interface.Partition_helper.V1_0.Geometry.type_profile list option
      question
      (** [Type_profiles] read whole: [None] when the case was not read or
          when any page's profiles cannot be decoded, as a map with a part
          missing would show a profile as used by no vGPU type that one uses.
          A page that gives none adds none *)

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
  | Row_without_profile_id of string
      (** a kept partition cannot be made again, as its row stores no profile
          id; the message names the row. Nothing ran *)
  | No_vfs_on_card of string
      (** the helper found no virtual functions enabled on the card *)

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

(** What a run of the create command did *)
type create_outcome =
  | Create_done  (** the helper reports the instances created *)
  | Create_refused of refusal  (** it changed nothing *)
  | Create_partly of string
      (** a create failed and the rollback did not finish: instances that this
          call made remain on the card; the message says so *)
  | Create_unknown of string
      (** it may or may not have changed the card: no answer, or one that is
          not understood *)

(** What a run of the MIG mode command did *)
type mode_outcome =
  | Mode_set of Gpumon_interface.Partition_helper.V1_0.Mig_mode.t option
      (** the helper set the mode, and reports the card's mode after *)
  | Mode_already of Gpumon_interface.Partition_helper.V1_0.Mig_mode.t option
      (** the card was at the mode: no set call was made *)
  | Mode_refused of refusal  (** it changed nothing *)
  | Mode_instances_present of string
      (** disabling was refused because GPU instances are on the card; it
          changed nothing *)
  | Mode_pending of string
      (** the set call was made and the mode takes effect later *)
  | Mode_unknown of string
      (** it may or may not have changed the card: no answer, or one that is
          not understood *)

val version_args : string list
(** The helper's arguments to list its commands and its library *)

val destroy_args : bdf:string -> profile_id:int -> start:int -> string list
(** The helper's arguments to remove the GPU instance of a profile that starts
    at a placement; the lock arguments follow *)

val create_command : string
(** The name under which the helper lists the command that creates GPU
    instances *)

val create_args : bdf:string -> instances:(int * int) list -> string list
(** The helper's arguments to create, on the GPU at [bdf], the GPU instance of
    each [(profile id, placement start)] pair, in that order; the lock
    arguments follow *)

val check_write_verb : run_result -> (unit, refusal) result
(** From a run of [version_args]: the helper lists the remove command as
    supported, and the NVIDIA driver is 595.80 or later. A reply that does not
    say so is a refusal *)

val driver_floor_text : string
(** The lowest driver version that the commands that change the card are allowed
    under, as dotted text *)

val mode_command : string
(** The name under which the helper lists the MIG mode command *)

val check_verb : command:string -> run_result -> (unit, refusal) result
(** As {!check_write_verb}, for the command the helper lists as [command]. The
    same 595.80 driver floor gates the mode command *)

val check_verb_budget :
  command:string -> run_result -> (int option, refusal) result
(** As {!check_verb}; gives the maximum duration in milliseconds that the helper
    lists for the command, if it lists one *)

val mode_args : bdf:string -> enable:bool -> string list
(** The helper's arguments to set the MIG mode of the GPU at [bdf]; the lock
    arguments follow *)

val decode_mode :
  run_result -> (mode_outcome, [`Lock_timeout | `Lock_unsafe]) result
(** The outcome of a run of the mode command. The error is the host GPU lock's
    own refusal, which the caller words. After any outcome but [Mode_set] and
    [Mode_already] the caller reads the card before it records its mode. Exit 2
    and 77 are refusals before the card is touched, and so are 64 and 69. Exit
    75 is a refusal only for a card in use, and a lock the caller words; its
    other kinds (the helper's deadline, a card not ready, a mode changed) can
    come after the set call ran, as can exit 1 (a failed read after the set),
    and these are [Mode_unknown]. Exit 3 is [Mode_pending] only for a pending
    activation. *)

val decode_destroy :
  run_result -> (destroy_outcome, [`Lock_timeout | `Lock_unsafe]) result
(** The outcome of a run of the remove command. The error is the host GPU
    lock's own refusal, which the caller words *)

val decode_create :
  run_result -> (create_outcome, [`Lock_timeout | `Lock_unsafe]) result
(** The outcome of a run of the create command, with the exits of
    {!decode_destroy}: a refusal before the card is touched is
    [Create_refused], and so is a refusal by the card, after which the helper
    has destroyed again what the call made; exit 3, a rollback that did not
    finish, is [Create_partly], and so is a create or rollback that failed,
    at any exit code, when it may have changed the card. The error side is
    the case where the host GPU lock was not got, by a timeout
    ([`Lock_timeout]) or as unsafe ([`Lock_unsafe]), so the command did not
    run; the caller words it *)
