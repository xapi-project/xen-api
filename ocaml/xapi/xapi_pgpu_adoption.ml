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

module D = Debug.Make (struct let name = __MODULE__ end)

open D
module Adoption = Gpu.Gpu_partition_adoption

type start = {
    self: API.ref_PGPU
  ; own: API.partition_mode_intent
  ; effective: Gpu.Partition_mode_intent.effective
  ; adopting: bool
}

let start ~__context ~self ~may_adopt =
  let own = Db.PGPU.get_partition_mode_intent ~__context ~self in
  let effective = Xapi_pgpu.effective_partition_mode_intent ~__context ~self in
  {self; own; effective; adopting= may_adopt && effective = `adopted}

let adopts {adopting; _} = adopting

type recording = Record | Record_and_adopt | Withhold

let recording = function
  | {adopting= true; _} ->
      Record_and_adopt
  | {effective= `enabled; _} ->
      Record
  | {effective= `adopted | `disabled | `not_checked | `_external; _} ->
      Withhold

module Wire = Gpumon_interface.Partition_helper.V1_0

let profile_of_wire (p : Wire.Geometry.profile) =
  let slice_count =
    match p.signature with
    | Value {slice_count= Value n; _} ->
        Some n
    | Value {slice_count= Null; _} | Null ->
        None
  in
  {Adoption.id= p.profile_id; slice_count}

let gpu_instance_of_wire (gi : Wire.Geometry.gpu_instance) =
  let placement ({start; size} : Wire.Geometry.placement) =
    {Adoption.start; size}
  in
  {
    Adoption.profile= gi.profile_id
  ; name= gi.profile_name
  ; placement= placement gi.placement
  ; compute_instances=
      List.map
        (fun (ci : Wire.Geometry.compute_instance) -> placement ci.placement)
        gi.compute_instances
  }

let observation ~vfs reply =
  match Gpu_partition_probe.ask Mode reply with
  | Not_applicable ->
      Some Adoption.Not_divisible
  | None_carved {mode} ->
      Some (Adoption.Undivided {mode})
  | Partitions {mode; gpu_instances} ->
      Some
        (Adoption.Divided
           {
             disable_pending= mode = Gpu.Partition_mode.Disable_on_reboot
           ; vfs= vfs ()
           ; gpu_instances= List.map gpu_instance_of_wire gpu_instances
           ; profiles=
               Option.map (List.map profile_of_wire)
                 (Gpu_partition_probe.ask Profiles reply)
           }
        )
  | Unreadable _ ->
      None

let message ~send ~__context ~self observation =
  let name, priority = Api_messages.gpu_partitions_adopted in
  let priority =
    match Adoption.adopt observation with
    | Unrepresentable _ ->
        3L
    | Adopt _ | Nothing_to_adopt ->
        priority
  in
  let pci = Db.PGPU.get_PCI ~__context ~self in
  let address =
    if Db.is_valid_ref __context pci then
      Db.PCI.get_pci_id ~__context ~self:pci
    else
      "with no PCI record"
  in
  let body =
    Printf.sprintf "GPU %s (PGPU %s) %s" address
      (Db.PGPU.get_uuid ~__context ~self)
      (Adoption.describe observation)
  in
  let host = Db.PGPU.get_host ~__context ~self in
  send ~msg:(name, priority) ~cls:`Host
    ~obj_uuid:(Db.Host.get_uuid ~__context ~self:host)
    ~body

let finish ?(send = Xapi_alert.add) ~__context {self; own; adopting; _}
    observation =
  let fn = __FUNCTION__ in
  let uuid () = Db.PGPU.get_uuid ~__context ~self in
  if adopting then (
    let now = Db.PGPU.get_partition_mode_intent ~__context ~self in
    if now <> own then
      info
        "%s: PGPU %s: its partition_mode_intent was set during the read, so \
         the read does not adopt it"
        fn (uuid ())
    else
      let value =
        match Adoption.own_intent observation with
        | Enabled ->
            `enabled
        | Disabled ->
            `disabled
      in
      Db.PGPU.set_partition_mode_intent ~__context ~self ~value ;
      info "%s: PGPU %s: %s" fn (uuid ()) (Adoption.describe observation) ;
      message ~send ~__context ~self observation
  )
