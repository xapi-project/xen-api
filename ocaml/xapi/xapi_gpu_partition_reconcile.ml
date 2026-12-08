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

(* A new case of the probe's reply must be planned for, in the release profile
   too *)
[@@@warning "@8"]

module D = Debug.Make (struct let name = __MODULE__ end)

module Geometry = Gpumon_interface.Partition_helper.V1_0.Geometry

type row = API.ref_GPU_partition * Db_actions.gPU_partition_t

type manual_plan = {
    create: Geometry.gpu_instance list
  ; withheld: Geometry.gpu_instance list
  ; unseen: row list
  ; renumbered: (row * int64) list
}

let placement_of ((_, r) : row) : Geometry.placement =
  {
    start= Int64.to_int r.Db_actions.gPU_partition_placement_start
  ; size= Int64.to_int r.gPU_partition_placement_size
  }

(* Two placements overlap when each starts before the other ends. The probe
   records only placements that start at 0 or later and have a size of 1 or
   more, so a repeat overlaps its first copy *)
let overlap (a : Geometry.placement) (b : Geometry.placement) =
  a.start < b.start + b.size && b.start < a.start + a.size

(* Not by the vendor's id, which making the partition again can change *)
let same_partition ((_, r) as row : row) (gi : Geometry.gpu_instance) =
  String.equal r.Db_actions.gPU_partition_profile gi.profile_name
  && Int.equal (placement_of row).start gi.placement.start

(* A row whose partition was made again takes the id that the vendor gave it *)
let renumbered gpu_instances ((_, r) as row : row) =
  match List.find_opt (same_partition row) gpu_instances with
  | Some {Geometry.gi_id; _}
    when not (Int64.equal (Int64.of_int gi_id) r.gPU_partition_vendor_slot_id)
    ->
      Some (row, Int64.of_int gi_id)
  | Some _ | None ->
      None

(* A partition of a good read is a row already, or in the way of a row or of
   a partition planned before it, or a new row *)
let visit ~rows (create, withheld) (gi : Geometry.gpu_instance) =
  let in_its_way placement = overlap placement gi.placement in
  if List.exists (fun row -> same_partition row gi) rows then
    (create, withheld)
  else if
    List.exists (fun row -> in_its_way (placement_of row)) rows
    || List.exists
         (fun (planned : Geometry.gpu_instance) -> in_its_way planned.placement)
         create
  then
    (create, gi :: withheld)
  else
    (gi :: create, withheld)

let plan_manual ~rows : Gpu_partition_probe.t -> manual_plan = function
  | Partitions {gpu_instances; _} ->
      let create, withheld =
        List.fold_left (visit ~rows) ([], []) gpu_instances
      in
      let seen row = List.exists (same_partition row) gpu_instances in
      {
        create= List.rev create
      ; withheld= List.rev withheld
      ; unseen= List.filter (fun row -> not (seen row)) rows
      ; renumbered= List.filter_map (renumbered gpu_instances) rows
      }
  | None_carved _ | Not_applicable ->
      {create= []; withheld= []; unseen= rows; renumbered= []}
  | Unreadable _ ->
      {create= []; withheld= []; unseen= []; renumbered= []}

let string_of_instance (gi : Geometry.gpu_instance) =
  Printf.sprintf "%S at %d:%d" gi.profile_name gi.placement.start
    gi.placement.size

let string_of_row ((_, r) as row : row) =
  let {Geometry.start; size} = placement_of row in
  Printf.sprintf "%s (%S at %d:%d)" r.Db_actions.gPU_partition_uuid
    r.gPU_partition_profile start size

let string_of_renumbered (((_, r) as row : row), id) =
  Printf.sprintf "%s, vendor id %Ld to %Ld" (string_of_row row)
    r.gPU_partition_vendor_slot_id id

type recording = Record | Record_quietly | Withhold

type send =
  msg:string * int64 -> cls:API.cls -> obj_uuid:string -> body:string -> unit

(* One message on the GPU's host, naming the GPU by its address and uuid. A
   message that cannot be sent costs only itself *)
let tell ~(send : send) ~__context ~self msg text =
  try
    let pci = Db.PGPU.get_PCI ~__context ~self in
    let address =
      if Db.is_valid_ref __context pci then
        Db.PCI.get_pci_id ~__context ~self:pci
      else
        "with no PCI record"
    in
    let host = Db.PGPU.get_host ~__context ~self in
    send ~msg ~cls:`Host
      ~obj_uuid:(Db.Host.get_uuid ~__context ~self:host)
      ~body:
        (Printf.sprintf "GPU %s (PGPU %s) %s" address
           (Db.PGPU.get_uuid ~__context ~self)
           text
        )
  with e ->
    D.warn "%s: GPU %s: message %s not sent: %s" __FUNCTION__
      (Ref.string_of self) (fst msg) (Printexc.to_string e)

let names f l = String.concat "; " (List.map f l)

let apply_manual ?(send : send = Xapi_alert.add) ?(recording = Record)
    ~__context ~self read =
  let rows =
    Db.GPU_partition.get_internal_records_where ~__context
      ~expr:(Eq (Field "PGPU", Literal (Ref.string_of self)))
  in
  let plan = plan_manual ~rows read in
  let {create; withheld; unseen; renumbered}, held_back =
    match recording with
    | Record | Record_quietly ->
        (plan, [])
    | Withhold ->
        ({plan with create= []}, plan.create)
  in
  List.iter
    (fun (gi : Geometry.gpu_instance) ->
      Db.GPU_partition.create ~__context ~ref:(Ref.make ())
        ~uuid:Uuidx.(to_string (make ()))
        ~pGPU:self ~profile:gi.profile_name
        ~vendor_slot_id:(Int64.of_int gi.gi_id)
        ~placement_start:(Int64.of_int gi.placement.start)
        ~placement_size:(Int64.of_int gi.placement.size)
    )
    create ;
  List.iter
    (fun ((partition, _), value) ->
      Db.GPU_partition.set_vendor_slot_id ~__context ~self:partition ~value
    )
    renumbered ;
  if
    create <> []
    || withheld <> []
    || unseen <> []
    || renumbered <> []
    || held_back <> []
  then
    D.info
      "%s: GPU %s: recorded [%s]; withheld, as a row is in their way: [%s]; \
       withheld, as the GPU's partition_mode_intent does not let them be \
       recorded: [%s]; rows the read did not show: [%s]; rows the vendor \
       renumbered: [%s]"
      __FUNCTION__
      (Db.PGPU.get_uuid ~__context ~self)
      (names string_of_instance create)
      (names string_of_instance withheld)
      (names string_of_instance held_back)
      (names string_of_row unseen)
      (names string_of_renumbered renumbered) ;
  match (recording, rows, create, held_back) with
  | Record, [], _ :: _, _ ->
      tell ~send ~__context ~self Api_messages.gpu_partitions_adopted
        (Printf.sprintf
           "had no partition record; xapi now keeps the partitions made on it \
            by hand: %s"
           (names string_of_instance create)
        )
  | Withhold, _, _, _ :: _ ->
      tell ~send ~__context ~self Api_messages.gpu_partitions_withheld
        (Printf.sprintf
           "has partitions made by hand that xapi does not record, as its \
            partition_mode_intent resolves to %s: %s. They are left as they \
            are. To have xapi keep them, set the partition_mode_intent of the \
            GPU's group to adopted"
           (Record_util.partition_mode_intent_to_string
              ( Xapi_pgpu.effective_partition_mode_intent ~__context ~self
                :> API.partition_mode_intent
                )
           )
           (names string_of_instance held_back)
        )
  | (Record | Record_quietly | Withhold), _, _, _ ->
      ()
