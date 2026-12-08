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

type placement = {start: int; size: int}

type gpu_instance = {
    profile: int
  ; name: string
  ; placement: placement
  ; compute_instances: placement list
}

type profile = {id: int; slice_count: int option}

type observation =
  | Not_divisible
  | Undivided of {mode: Partition_mode.mode}
  | Divided of {
        disable_pending: bool
      ; vfs: int option
      ; gpu_instances: gpu_instance list
      ; profiles: profile list option
    }

type intent = Enabled | Disabled

let string_of_intent = function Enabled -> "enabled" | Disabled -> "disabled"

let own_intent = function
  | Not_divisible ->
      Disabled
  | Undivided {mode} ->
      if (Partition_mode.axis_of_mode mode).after then
        Enabled
      else
        Disabled
  | Divided {disable_pending; _} ->
      if disable_pending then
        Disabled
      else
        Enabled

type problem =
  | No_compute_instance
  | Not_default_compute_instance
  | Slice_count_unknown

type issue = Partitions_without_vfs | Gpu_instance of gpu_instance * problem

type answer =
  | Adopt of gpu_instance list
  | Nothing_to_adopt
  | Unrepresentable of issue list

let slice_count profiles id =
  Option.bind profiles (fun profiles ->
      Option.bind
        (List.find_opt (fun p -> p.id = id) profiles)
        (fun p -> p.slice_count)
  )

(* vGPUs run only on the default compute instance, which spans the whole GPU
   instance: one compute instance from slice 0 over all of its slices. The
   GPU instance's own placement is in other units, so it is not compared *)
let problem_of ~profiles gi =
  match gi.compute_instances with
  | [] ->
      Some No_compute_instance
  | _ :: _ :: _ ->
      Some Not_default_compute_instance
  | [ci] -> (
    match slice_count profiles gi.profile with
    | None ->
        Some Slice_count_unknown
    | Some size when ci = {start= 0; size} ->
        None
    | Some _ ->
        Some Not_default_compute_instance
  )

let by_placement a b = compare a.placement b.placement

let adopt = function
  | Not_divisible | Undivided _ | Divided {gpu_instances= []; _} ->
      Nothing_to_adopt
  | Divided {vfs; gpu_instances; profiles; _} -> (
      let gpu_instances = List.stable_sort by_placement gpu_instances in
      let without_vfs =
        match vfs with
        | Some 0 ->
            [Partitions_without_vfs]
        | Some _ | None ->
            []
      in
      let unexpressed =
        List.filter_map
          (fun gi ->
            Option.map (fun p -> Gpu_instance (gi, p)) (problem_of ~profiles gi)
          )
          gpu_instances
      in
      match without_vfs @ unexpressed with
      | [] ->
          Adopt gpu_instances
      | issues ->
          Unrepresentable issues
    )

let string_of_problem = function
  | No_compute_instance ->
      "has no compute instance, so no vGPU can start on it"
  | Not_default_compute_instance ->
      "does not have exactly one compute instance spanning it, the only kind a \
       vGPU runs on"
  | Slice_count_unknown ->
      "has a profile whose slice count the driver did not report, so its \
       compute instance was not checked"

let string_of_gpu_instance gi =
  Printf.sprintf "%s at %d:%d" gi.name gi.placement.start gi.placement.size

let string_of_issue = function
  | Partitions_without_vfs ->
      "its VFs are disabled, and enabling them, as a vGPU start does, destroys \
       its GPU instances"
  | Gpu_instance (gi, problem) ->
      string_of_gpu_instance gi ^ " " ^ string_of_problem problem

let pending = function
  | Undivided {mode= Partition_mode.Enable_on_reboot} ->
      "; MIG mode starts at the GPU's next reset"
  | Undivided {mode= Partition_mode.Disable_on_reboot}
  | Divided {disable_pending= true; _} ->
      "; MIG mode ends at the GPU's next reset"
  | Not_divisible
  | Undivided {mode= Partition_mode.(Not_supported | Disabled | Enabled)}
  | Divided {disable_pending= false; _} ->
      ""

let describe observation =
  let found =
    match (observation, adopt observation) with
    | Not_divisible, _ ->
        "the GPU cannot be divided"
    | (Undivided _ | Divided _), Nothing_to_adopt ->
        "no GPU instance"
    | _, Adopt gpu_instances ->
        let n = List.length gpu_instances in
        Printf.sprintf "%d GPU instance%s, %s" n
          ( if n = 1 then
              ""
            else
              "s"
          )
          (String.concat ", " (List.map string_of_gpu_instance gpu_instances))
    | _, Unrepresentable issues ->
        "its GPU instances cannot be kept as they are, and are left on the \
         GPU: "
        ^ String.concat "; " (List.map string_of_issue issues)
  in
  Printf.sprintf "adopted with partition_mode_intent %s: %s%s"
    (string_of_intent (own_intent observation))
    found (pending observation)
