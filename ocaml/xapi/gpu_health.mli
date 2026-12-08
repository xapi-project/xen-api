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

(** Tells a divided GPU that is stuck from one that is busy, from one reply of
    the GPU partition helper that asked for the creatable section, and from
    what xapi's records say about each GPU instance.

    Both a stuck GPU instance and a full one list no vGPU type as creatable,
    and every other surface shows both as fine. So an empty creatable list is
    never the test on its own: a GPU instance whose vGPUs use all of it lists
    none too, and reading that as stuck is the error that would reset a
    healthy card full of running VMs.

    {2 The joins}

    The verdict joins four sources, each with its own key, and states each:
    - a creatable entry with a GPU instance of the same reply, by [gi_id];
      the helper's reader does this join, and a GPU instance with no entry, or
      with two, is not read;
    - a GPU instance with the vGPU types that can use it, by the GPU
      instance's [profile_id] and each type's [gi_profile_id], from the same
      reply;
    - a GPU instance with NVIDIA's map of vGPUs, by [gi_id], from the same
      reply. A map entry whose [gi_id] is null is a vGPU that is not backed
      by a GPU instance, and holds none;
    - a GPU instance with xapi's partition rows, by the GPU instance's
      [gi_id] and the row's [vendor_slot_id]. The caller does this join, see
      {!holding}. A slot is a number for one boot of the card, which dividing
      it again renumbers.

    The two sides are counted differently. xapi's rows are intent, with
    reservations a VM holds before it runs; the card's GPU instances and its
    vGPU map are what exists now, with live domains only. The card lists vGPU
    types, xapi counts VGPUs. A suspended VM holds nothing on the card.

    Each verdict is computed from the reply and the records as given, and
    acts on nothing. The caller reads xapi's records after the helper's
    reply has returned, so that a VM that started in between shows on the
    xapi side. A verdict taken while a VM stops can be wrong, so a caller
    that acts on [Wedged] acts only on two agreeing verdicts some seconds
    apart. *)

(** What a reply says about a GPU instance or a whole card *)
type health =
  | Healthy  (** not stuck *)
  | Wedged  (** stuck: it can host no vGPU, and nothing uses it *)
  | Unknown  (** the reply or the records do not say: never a fault *)

val string_of_health : health -> string

(** What xapi's records say about the GPU instance in a slot *)
type holding =
  | Not_recorded
      (** no row with the slot is shown on the card, or more than one is *)
  | Unused  (** one row, and no VGPU runs on it or is reserved on it *)
  | Used  (** one row, and a VGPU runs on it or is reserved on it *)

(** Why a GPU instance has its verdict. The reasons for [Unknown] come first,
    then [Healthy], then the one for [Wedged] *)
type cause =
  | Not_read  (** its creatable vGPU types were not read *)
  | Read_failed of Gpumon_interface.Partition_helper.V1_0.Kind.t
      (** the read of its creatable vGPU types, or of the whole section,
          failed for this kind, such as [reset_required] *)
  | No_compute_instance
      (** it lists none and has no compute instance: no VM can start there,
          which is not the fault this verdict finds *)
  | Type_map_not_read
      (** it lists none, and the reply gives no vGPU type's GPU instance
          profile, or some page's profiles could not be read *)
  | Vgpu_map_not_read  (** it lists none, and NVIDIA's map was not read *)
  | Map_names_no_instance
      (** it lists none, and NVIDIA's map has a vGPU on a GPU instance the
          reply does not have *)
  | Not_on_record
      (** it lists none, and xapi has no row for its slot, or two *)
  | Arriving
      (** it lists none, the card shows no vGPU on it, and xapi's records
          have one running or reserved there: a VM is starting or stopping *)
  | Not_one_session
      (** it lists none, and the backend that read the card did not read it
          in one library session *)
  | Hosts_no_type
      (** it lists none, and no vGPU type of the reply uses its profile, as
          with a manifest that has no type for it: whether it can host
          anything is not known, so it is never [Healthy] *)
  | Listed  (** it lists vGPU types it can create *)
  | Full  (** it lists none, and the card shows a vGPU on it *)
  | Nothing_creatable
      (** it lists none while it has a compute instance, some vGPU type uses
          its profile, and neither the card nor xapi shows anything on it *)

val string_of_cause : cause -> string

(** Why the whole card has no per-instance verdict, or none but [Unknown] *)
type card_cause =
  | Unreadable of Gpu_partition_probe.reason
      (** the case could not be read; [Reset_required] is one of these *)
  | Not_divisible  (** the card cannot be divided *)
  | Not_divided  (** the card is not divided, or its mode is changing *)
  | No_instance  (** the reply lists no GPU instance *)
  | Per_instance  (** the verdict is that of its GPU instances *)

val string_of_card_cause : card_cause -> string

(** One reply and xapi's records, ready to classify. A record so that an input
    added later changes no reader *)
type report = private {
    probe: Gpu_partition_probe.t
  ; asked: bool  (** the run asked for the creatable section *)
  ; backend: Gpumon_interface.Partition_helper.V1_0.Envelope.Backend.t option
  ; creatable: Gpumon_interface.Partition_helper.V1_0.Creatable.view option
  ; type_map:
      Gpumon_interface.Partition_helper.V1_0.Geometry.type_profile list option
        (** [None] unless every page's profiles were read *)
  ; vgpus: Gpumon_interface.Partition_helper.V1_0.Vgpu.entry list option
  ; holdings: (int * holding) list
        (** by slot; a slot left out is [Not_recorded] *)
}

val report :
  holdings:(int * holding) list -> Gpu_partition_probe.reply -> report
(** [report ~holdings reply] gathers what the verdict reads from a decoded
    [reply], with xapi's records as [holdings], read after the reply *)

(** A card's verdict, with its GPU instances' *)
type verdict = {
    health: health
  ; card_cause: card_cause
  ; per_gpu_instance: (int * (health * cause)) list
        (** by [gi_id], in the reply's order; empty unless [card_cause] is
            [Per_instance] *)
}

val classify_gpu_instance :
     report
  -> Gpumon_interface.Partition_helper.V1_0.Geometry.gpu_instance
  -> health * cause
(** The verdict on one GPU instance of a divided card. It is [Wedged] only
    when all of these hold in the one reply and the records: MIG is enabled;
    the GPU instance has a compute instance; some vGPU type of the reply uses
    its profile; NVIDIA's map was read, shows no vGPU on it and names no GPU
    instance the reply lacks; xapi has one row for its slot and nothing runs
    on it or is reserved on it; the backend read the card in one library
    session; and its creatable list was read and is empty. A list not read is
    [Unknown], never [Wedged] *)

val classify : report -> verdict option
(** The card's verdict: [Wedged] when any GPU instance is, else [Unknown] when
    any is, else [Healthy]. A card whose case is not [Partitions] with MIG
    enabled is [Unknown], whatever the reason, as a failure to read the card
    is not a fault of the card. [None] when the run did not ask for the
    creatable section: there is no verdict, not an [Unknown] one *)

val health : report -> health option
(** [classify]'s health alone *)

val confirm_gap : Mtime.Span.t
(** How far apart two verdicts must be taken for {!confirms}: 2 s *)

val confirms : apart:Mtime.Span.t -> verdict -> verdict -> bool
(** [confirms ~apart first second] is whether two verdicts on one card agree
    that it is stuck, [apart] being the time from the end of the run that
    gave [first] to the start of the run that gave [second]: both are
    [Wedged], [apart] is at least {!confirm_gap}, and some GPU instance is
    [Wedged] in both. A VM that stops while the card is read can make one
    verdict [Wedged], never two that agree some seconds apart. As a slot is
    a number for one boot of the card, the caller takes both verdicts in one
    boot, and in one division of the card *)
