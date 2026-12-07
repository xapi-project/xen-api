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

type type_row = API.ref_VGPU_type * Db_actions.vGPU_type_t

type manual_plan = {
    create: Geometry.gpu_instance list
  ; withheld: Geometry.gpu_instance list
  ; unseen: row list
  ; shown: row list
  ; renumbered: (row * int64) list
  ; identified: (row * int64) list
  ; renamed: (row * string) list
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

(* Not by the vendor's id, which making the partition again can change. By
   the profile's name, or by its id when both the row and the read give one:
   the create command takes the id, so a profile that the driver renamed is
   made again under its new name, and that is still the row's partition *)
let same_partition ((_, r) as row : row) (gi : Geometry.gpu_instance) =
  let same_id =
    Int64.compare r.Db_actions.gPU_partition_profile_id 0L >= 0
    && gi.profile_id >= 0
    && Int64.equal r.gPU_partition_profile_id (Int64.of_int gi.profile_id)
  in
  (String.equal r.gPU_partition_profile gi.profile_name || same_id)
  && Int.equal (placement_of row).start gi.placement.start

let shown_as row : Gpu_partition_probe.t -> Geometry.gpu_instance option =
  function
  | Partitions {gpu_instances; _} ->
      List.find_opt (same_partition row) gpu_instances
  | None_carved _ | Not_applicable | Unreadable _ ->
      None

(* A row whose partition was made again takes the id that the vendor gave it *)
let renumbered gpu_instances ((_, r) as row : row) =
  match List.find_opt (same_partition row) gpu_instances with
  | Some {Geometry.gi_id; _}
    when not (Int64.equal (Int64.of_int gi_id) r.gPU_partition_vendor_slot_id)
    ->
      Some (row, Int64.of_int gi_id)
  | Some _ | None ->
      None

(* A profile id that a read gives, when it is usable: a stored id is never
   negative, other than -1 (unknown) *)
let usable_id id =
  if id >= 0 then
    Some (Int64.of_int id)
  else
    None

(* The profile id that a read gives a partition, or -1 (unknown) *)
let profile_id_of (gi : Geometry.gpu_instance) =
  Option.value ~default:(-1L) (usable_id gi.profile_id)

(* A row whose stored profile id differs from the one the read gives its
   partition takes the read's, which is the id that making the partition needs.
   A read that gives no usable id never overwrites one *)
let identified gpu_instances ((_, r) as row : row) =
  match List.find_opt (same_partition row) gpu_instances with
  | Some gi -> (
    match usable_id gi.profile_id with
    | Some id when not (Int64.equal id r.Db_actions.gPU_partition_profile_id) ->
        Some (row, id)
    | Some _ | None ->
        None
  )
  | None ->
      None

(* A row whose partition the read shows under another profile name, which
   the driver gave the row's profile id, takes that name *)
let renamed gpu_instances ((_, r) as row : row) =
  match List.find_opt (same_partition row) gpu_instances with
  | Some gi when not (String.equal gi.profile_name r.gPU_partition_profile) ->
      Some (row, gi.profile_name)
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
      let shown, unseen = List.partition seen rows in
      {
        create= List.rev create
      ; withheld= List.rev withheld
      ; unseen
      ; shown
      ; renumbered= List.filter_map (renumbered gpu_instances) rows
      ; identified= List.filter_map (identified gpu_instances) rows
      ; renamed= List.filter_map (renamed gpu_instances) rows
      }
  | None_carved _ | Not_applicable ->
      {
        create= []
      ; withheld= []
      ; unseen= rows
      ; shown= []
      ; renumbered= []
      ; identified= []
      ; renamed= []
      }
  | Unreadable _ ->
      {
        create= []
      ; withheld= []
      ; unseen= []
      ; shown= []
      ; renumbered= []
      ; identified= []
      ; renamed= []
      }

type kept = {uuid: string; profile_id: int option; start: int}

let kept_of ((_, r) as row : row) =
  {
    uuid= r.Db_actions.gPU_partition_uuid
  ; profile_id=
      ( if Int64.compare r.Db_actions.gPU_partition_profile_id 0L >= 0 then
          Some (Int64.to_int r.gPU_partition_profile_id)
        else
          None
      )
  ; start= (placement_of row).start
  }

let being_destroyed ((_, r) : row) =
  match r.Db_actions.gPU_partition_state with
  | `destroying ->
      true
  | `pending | `present ->
      false

type unfit =
  | Place_taken of Geometry.gpu_instance
  | Overlaps of string
  | Profile_not_offered
  | Placement_not_offered
  | Over_instance_count of int

type unsatisfiable = (kept * unfit) list

(* The catalogue's profile that the row names, by its stored profile id
   alone: the create command takes the id, so a profile that the driver has
   renamed is made again under its new name *)
let offered_profile catalogue id =
  List.find_opt
    (fun (p : Geometry.profile) -> Int.equal p.profile_id id)
    catalogue

(* The catalogue's reason why the row, of profile [id], does not fit, given
   the read's partitions and the kept rows before it. A profile that lists no
   placement, or no instance count, does not judge them *)
let catalogue_unfit ~present ~earlier catalogue row id =
  match offered_profile catalogue id with
  | None ->
      Some Profile_not_offered
  | Some profile ->
      let start = (placement_of row).start in
      let starts_there (p : Geometry.placement) = Int.equal p.start start in
      let of_profile ids = List.length (List.filter (Int.equal id) ids) in
      let held =
        of_profile
          (List.map (fun (gi : Geometry.gpu_instance) -> gi.profile_id) present)
        + of_profile
            (List.filter_map (fun before -> (kept_of before).profile_id) earlier)
      in
      let placed_elsewhere =
        match profile.placements with
        | [] ->
            false
        | _ :: _ as placements ->
            not (List.exists starts_there placements)
      in
      if placed_elsewhere then
        Some Placement_not_offered
      else if profile.instance_count >= 1 && held >= profile.instance_count then
        Some (Over_instance_count profile.instance_count)
      else
        None

(* The first reason why the row does not fit, in this order: the read's
   partitions, the kept rows before it, then the catalogue *)
let unfit_of ~present ~earlier ~catalogue row =
  let place = placement_of row in
  let in_its_way placement = overlap place placement in
  match
    List.find_opt
      (fun (gi : Geometry.gpu_instance) -> in_its_way gi.placement)
      present
  with
  | Some gi ->
      Some (Place_taken gi)
  | None -> (
    match
      List.find_opt (fun before -> in_its_way (placement_of before)) earlier
    with
    | Some (_, r) ->
        Some (Overlaps r.Db_actions.gPU_partition_uuid)
    | None -> (
      match (catalogue, (kept_of row).profile_id) with
      | Some catalogue, Some id ->
          catalogue_unfit ~present ~earlier catalogue row id
      | None, _ | Some _, None ->
          None
    )
  )

let fit ~rows ~catalogue read =
  (* The helper's contract never lists an empty catalogue for one it read: a
     card with MIG off answers its profiles or none, and one with MIG on that
     finds no profile is unreadable. An empty list is a catalogue not read,
     and judges nothing, so that it never refuses every row *)
  let catalogue =
    match catalogue with Some [] -> None | Some (_ :: _) | None -> catalogue
  in
  let present =
    match read with
    | Gpu_partition_probe.Partitions {gpu_instances; _} ->
        gpu_instances
    | None_carved _ | Not_applicable | Unreadable _ ->
        []
  in
  let by_place a b =
    match Int.compare (placement_of a).start (placement_of b).start with
    | 0 ->
        String.compare (kept_of a).uuid (kept_of b).uuid
    | order ->
        order
  in
  let candidates =
    List.filter
      (fun row -> not (being_destroyed row))
      (plan_manual ~rows read).unseen
    |> List.stable_sort by_place
  in
  (* a row is judged against the rows before it that fit, so that a row that
     cannot be made is never the reason another one cannot *)
  let _, unfit =
    List.fold_left
      (fun (fitting, unfit) row ->
        match unfit_of ~present ~earlier:(List.rev fitting) ~catalogue row with
        | Some why ->
            (fitting, (kept_of row, why) :: unfit)
        | None ->
            (row :: fitting, unfit)
      )
      ([], []) candidates
  in
  match List.rev unfit with
  | [] ->
      Ok (List.map kept_of candidates)
  | _ :: _ as unfit ->
      Error unfit

(* The profile id that a read gives a vGPU type, when it is usable: a read
   that gives none, or a negative one, never overwrites a stored id *)
let type_profile_id (tp : Geometry.type_profile) =
  match tp.gi_profile_id with Value id -> usable_id id | Null -> None

(* The type that a read's [type_id] names is the row whose [internal_config]
   holds it, as the type scan stores it *)
let type_id_of ((_, r) : type_row) =
  Option.bind
    (List.assoc_opt Xapi_globs.vgpu_type_id
       r.Db_actions.vGPU_type_internal_config
    )
    int_of_string_opt

let plan_type_profile_ids ~rows type_profiles =
  let given_id row =
    Option.bind (type_id_of row) (fun type_id ->
        List.find_map
          (fun (tp : Geometry.type_profile) ->
            if Int.equal tp.type_id type_id then
              type_profile_id tp
            else
              None
          )
          type_profiles
    )
  in
  List.filter_map
    (fun ((_, r) as row : type_row) ->
      match given_id row with
      | Some id
        when not (Int64.equal id r.Db_actions.vGPU_type_partition_profile_id) ->
          Some (row, id)
      | Some _ | None ->
          None
    )
    rows

let string_of_instance (gi : Geometry.gpu_instance) =
  Printf.sprintf "%S at %d:%d" gi.profile_name gi.placement.start
    gi.placement.size

let string_of_row ((_, r) as row : row) =
  let {Geometry.start; size} = placement_of row in
  Printf.sprintf "%s (%S at %d:%d)" r.Db_actions.gPU_partition_uuid
    r.gPU_partition_profile start size

let string_of_renamed ((row : row), name) =
  Printf.sprintf "%s, to %S" (string_of_row row) name

let string_of_identified (((_, r) as row : row), id) =
  Printf.sprintf "%s, profile id %Ld to %Ld" (string_of_row row)
    r.gPU_partition_profile_id id

let string_of_renumbered (((_, r) as row : row), id) =
  Printf.sprintf "%s, vendor id %Ld to %Ld" (string_of_row row)
    r.gPU_partition_vendor_slot_id id

(* A row that is being destroyed keeps that state: the call that destroys it
   owns it. Any other row says what the last good read showed, and is written
   only when that changes *)
let changes_state state ((_, r) : row) =
  match r.Db_actions.gPU_partition_state with
  | `destroying ->
      false
  | (`pending | `present) as current ->
      current <> state

let set_state ~__context state ((self, _) as row : row) =
  if changes_state state row then
    Db.GPU_partition.set_state ~__context ~self ~value:state

type new_rows = [`Record | `Withhold]

let rows_of ~__context ~self =
  Db.GPU_partition.get_internal_records_where ~__context
    ~expr:(Eq (Field "PGPU", Literal (Ref.string_of self)))

let unrecorded ~__context ~self read =
  (plan_manual ~rows:(rows_of ~__context ~self) read).create

let apply_manual ~new_rows ~__context ~self read =
  let rows = rows_of ~__context ~self in
  let {create; withheld; unseen; shown; renumbered; identified; renamed} =
    plan_manual ~rows read
  in
  let create = match new_rows with `Record -> create | `Withhold -> [] in
  List.iter
    (fun (gi : Geometry.gpu_instance) ->
      Db.GPU_partition.create ~__context ~ref:(Ref.make ())
        ~uuid:Uuidx.(to_string (make ()))
        ~pGPU:self ~profile:gi.profile_name
        ~vendor_slot_id:(Int64.of_int gi.gi_id)
        ~placement_start:(Int64.of_int gi.placement.start)
        ~placement_size:(Int64.of_int gi.placement.size)
        ~state:`present ~managed_by:`manual ~profile_id:(profile_id_of gi)
    )
    create ;
  let shown_again = List.filter (changes_state `present) shown in
  List.iter (set_state ~__context `present) shown ;
  List.iter (set_state ~__context `pending) unseen ;
  List.iter
    (fun ((partition, _), value) ->
      Db.GPU_partition.set_vendor_slot_id ~__context ~self:partition ~value
    )
    renumbered ;
  List.iter
    (fun ((partition, _), value) ->
      Db.GPU_partition.set_profile_id ~__context ~self:partition ~value
    )
    identified ;
  List.iter
    (fun ((partition, _), value) ->
      Db.GPU_partition.set_profile ~__context ~self:partition ~value
    )
    renamed ;
  let names f l = String.concat "; " (List.map f l) in
  let something_to_say =
    match
      (create, withheld, unseen, shown_again, renumbered, identified, renamed)
    with
    | [], [], [], [], [], [], [] ->
        false
    | _ ->
        true
  in
  if something_to_say then
    D.info
      "%s: GPU %s: recorded [%s]; withheld, as a row is in their way: [%s]; \
       rows the read did not show: [%s]; rows the read shows again: [%s]; rows \
       the vendor renumbered: [%s]; rows given a profile id: [%s]; rows whose \
       profile the driver renamed: [%s]"
      __FUNCTION__
      (Db.PGPU.get_uuid ~__context ~self)
      (names string_of_instance create)
      (names string_of_instance withheld)
      (names string_of_row unseen)
      (names string_of_row shown_again)
      (names string_of_renumbered renumbered)
      (names string_of_identified identified)
      (names string_of_renamed renamed)

let string_of_unfit = function
  | Place_taken gi ->
      "the partition " ^ string_of_instance gi ^ " holds its place"
  | Overlaps uuid ->
      "the kept row " ^ uuid ^ " holds its place"
  | Profile_not_offered ->
      "the GPU offers no profile of its profile id"
  | Placement_not_offered ->
      "its profile cannot start there"
  | Over_instance_count count ->
      Printf.sprintf "the GPU holds at most %d partitions of its profile" count

let string_of_unsatisfiable unsatisfiable =
  String.concat "; "
    (List.map
       (fun ({uuid; start; _}, why) ->
         Printf.sprintf "%s at %d: %s" uuid start (string_of_unfit why)
       )
       unsatisfiable
    )

let restore ~__context ~self (reply : Gpu_partition_probe.reply) =
  let rows = rows_of ~__context ~self in
  let catalogue = Gpu_partition_probe.(ask Catalogue reply) in
  let verdict = fit ~rows ~catalogue reply.probe in
  ( match verdict with
  | Ok _ ->
      ()
  | Error unsatisfiable ->
      D.info
        "%s: GPU %s: no kept partition is made again, as these cannot be: [%s]"
        __FUNCTION__
        (Db.PGPU.get_uuid ~__context ~self)
        (string_of_unsatisfiable unsatisfiable)
  ) ;
  verdict

let apply_type_profiles ~__context type_profiles =
  let rows =
    Db.VGPU_type.get_internal_records_where ~__context
      ~expr:Xapi_database.Db_filter_types.True
  in
  let given = plan_type_profile_ids ~rows type_profiles in
  List.iter
    (fun ((self, _), value) ->
      Db.VGPU_type.set_partition_profile_id ~__context ~self ~value
    )
    given ;
  match given with
  | [] ->
      ()
  | _ :: _ ->
      D.info "%s: vGPU types given a profile id: [%s]" __FUNCTION__
        (String.concat "; "
           (List.map
              (fun (((_, r) : type_row), id) ->
                Printf.sprintf "%s (%s), profile id %Ld to %Ld"
                  r.Db_actions.vGPU_type_uuid r.vGPU_type_model_name
                  r.vGPU_type_partition_profile_id id
              )
              given
           )
        )
