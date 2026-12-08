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

(* The release profile does not make warning 8 an error, so without this a new
   case, kind or cause of the helper's reply would compile with no verdict *)
[@@@warning "@8"]

module Wire = Gpumon_interface.Partition_helper.V1_0
module Probe = Gpu_partition_probe

type health = Healthy | Wedged | Unknown

let string_of_health = function
  | Healthy ->
      "healthy"
  | Wedged ->
      "wedged"
  | Unknown ->
      "unknown"

type holding = Not_recorded | Unused | Used

type cause =
  | Not_read
  | Read_failed of Wire.Kind.t
  | No_compute_instance
  | Type_map_not_read
  | Vgpu_map_not_read
  | Map_names_no_instance
  | Not_on_record
  | Arriving
  | Not_one_session
  | Hosts_no_type
  | Listed
  | Full
  | Nothing_creatable

let string_of_cause = function
  | Not_read ->
      "its creatable vGPU types were not read"
  | Read_failed (Known _ as kind) ->
      "the read of its creatable vGPU types failed: "
      ^ Probe.string_of_reason (Helper kind)
  | Read_failed (Unknown _) ->
      (* The helper's own text, which is not checked, is not repeated *)
      "the read of its creatable vGPU types failed for a kind xapi does not \
       know"
  | No_compute_instance ->
      "it lists no creatable vGPU type and has no compute instance"
  | Type_map_not_read ->
      "it lists no creatable vGPU type and the vGPU types' profiles were not \
       read"
  | Vgpu_map_not_read ->
      "it lists no creatable vGPU type and NVIDIA's map of vGPUs was not read"
  | Map_names_no_instance ->
      "it lists no creatable vGPU type and NVIDIA's map has a vGPU on a GPU \
       instance the reply does not have"
  | Not_on_record ->
      "it lists no creatable vGPU type and xapi has no single partition for \
       its slot"
  | Arriving ->
      "it lists no creatable vGPU type, the card shows no vGPU on it, and xapi \
       has a VGPU running or reserved on it"
  | Not_one_session ->
      "it lists no creatable vGPU type, and the card was not read in one \
       library session"
  | Listed ->
      "it lists creatable vGPU types"
  | Full ->
      "it lists no creatable vGPU type and holds vGPUs: it is full"
  | Hosts_no_type ->
      "it lists no creatable vGPU type and no vGPU type uses its profile"
  | Nothing_creatable ->
      "it lists no creatable vGPU type while nothing uses it"

type card_cause =
  | Unreadable of Probe.reason
  | Not_divisible
  | Not_divided
  | No_instance
  | Per_instance

let string_of_card_cause = function
  | Unreadable reason ->
      "the GPU could not be read: " ^ Probe.string_of_reason reason
  | Not_divisible ->
      "the GPU cannot be divided"
  | Not_divided ->
      "the GPU is not divided, or its MIG mode is changing"
  | No_instance ->
      "the GPU lists no GPU instance"
  | Per_instance ->
      "the verdict of its GPU instances"

type report = {
    probe: Probe.t
  ; asked: bool
  ; backend: Wire.Envelope.Backend.t option
  ; creatable: Wire.Creatable.view option
  ; type_map: Wire.Geometry.type_profile list option
  ; vgpus: Wire.Vgpu.entry list option
  ; holdings: (int * holding) list
}

let report ~holdings (reply : Probe.reply) =
  let creatable = Wire.Sections.(token Creatable) in
  {
    probe= Probe.ask Mode reply
  ; asked= List.mem creatable reply.request.sections
  ; backend= Probe.ask Backend reply
  ; creatable= Probe.ask Creatable reply
  ; type_map= Probe.ask Type_map reply
  ; vgpus= Probe.ask Vgpus reply
  ; holdings
  }

type verdict = {
    health: health
  ; card_cause: card_cause
  ; per_gpu_instance: (int * (health * cause)) list
}

(* Only NVML reads every section in one session. nvidia-smi, the development
   stand-in, builds one reply from several commands, so a vGPU that starts
   between two of them shows in one section and not the other *)
let one_session = function
  | Some (Wire.Member.Known Wire.Envelope.Backend.Nvml) ->
      true
  | Some (Known (Nvidia_smi | Other)) | Some (Unknown _) | None ->
      false

(* A GPU instance's creatable read; a GPU instance with no read at all is
   not read *)
let creatable_read report gi_id =
  Option.bind report.creatable (fun (view : Wire.Creatable.view) ->
      List.assoc_opt gi_id view.per_gi
  )

let not_read_cause : Wire.Creatable.not_read -> cause = function
  | Not_asked
  | Section_absent
  | Section_malformed
  | Section_not_attempted
  | Section_status_unknown _
  | No_entry
  | Duplicate_entry
  | Slice_without_start
  | Entry_malformed
  | Entry_not_attempted
  | Entry_status_unknown _
  | Out_of_range ->
      Not_read
  | Section_failed kind ->
      Read_failed kind

(* NVIDIA's map places a vGPU on the GPU instance *)
let holds_vgpu vgpus gi_id =
  List.exists
    (fun (v : Wire.Vgpu.entry) ->
      match v.gi_id with Value id -> id = gi_id | Null -> false
    )
    vgpus

(* NVIDIA's map has a vGPU on a GPU instance that the reply does not list:
   the two sections disagree, so neither says the GPU instance is empty *)
let names_another_instance report vgpus =
  let listed =
    match report.probe with
    | Partitions {gpu_instances; _} ->
        List.map
          (fun (gi : Wire.Geometry.gpu_instance) -> gi.gi_id)
          gpu_instances
    | None_carved _ | Unreadable _ | Not_applicable ->
        []
  in
  List.exists
    (fun (v : Wire.Vgpu.entry) ->
      match v.gi_id with Value id -> not (List.mem id listed) | Null -> false
    )
    vgpus

let holding_of report gi_id =
  Option.value ~default:Not_recorded (List.assoc_opt gi_id report.holdings)

(* Why "nothing creatable" is not the test on its own: a GPU instance whose
   vGPUs use all of it lists nothing creatable too, and so does one that no
   vGPU type of the host can use, or one without a compute instance. Each
   check below rules one of them out before an empty list counts, and the
   full GPU instance comes first, as reading it as stuck would reset a healthy
   card full of running VMs *)
let nothing_listed report (gi : Wire.Geometry.gpu_instance) =
  match report.vgpus with
  | Some vgpus when holds_vgpu vgpus gi.gi_id ->
      (Healthy, Full)
  | Some _ | None -> (
      let used_by_a_type =
        List.exists
          (fun (t : Wire.Geometry.type_profile) ->
            match t.gi_profile_id with
            | Value id ->
                id = gi.profile_id
            | Null ->
                false
          )
          (Option.value ~default:[] report.type_map)
      in
      match (gi.compute_instances, report.type_map, report.vgpus) with
      | [], _, _ ->
          (Unknown, No_compute_instance)
      | _ :: _, (None | Some []), _ ->
          (Unknown, Type_map_not_read)
      | _ :: _, Some (_ :: _), _ when not used_by_a_type ->
          (Unknown, Hosts_no_type)
      | _ :: _, Some (_ :: _), None ->
          (Unknown, Vgpu_map_not_read)
      | _ :: _, Some (_ :: _), Some vgpus
        when names_another_instance report vgpus ->
          (Unknown, Map_names_no_instance)
      | _ :: _, Some (_ :: _), Some _ -> (
        match holding_of report gi.gi_id with
        | Not_recorded ->
            (Unknown, Not_on_record)
        | Used ->
            (Unknown, Arriving)
        | Unused when not (one_session report.backend) ->
            (Unknown, Not_one_session)
        | Unused ->
            (Wedged, Nothing_creatable)
      )
    )

let classify_gpu_instance report (gi : Wire.Geometry.gpu_instance) =
  match creatable_read report gi.gi_id with
  | None ->
      (Unknown, Not_read)
  | Some (Not_read cause) ->
      (Unknown, not_read_cause cause)
  | Some (Failed {kind; _}) ->
      (Unknown, Read_failed kind)
  | Some (Listed (_ :: _)) ->
      (Healthy, Listed)
  | Some (Listed []) ->
      nothing_listed report gi

(* Any stuck GPU instance makes the card stuck; else any unknown one leaves it
   unknown *)
let card_health verdicts =
  let has h = List.exists (fun (_, (h', _)) -> h' = h) verdicts in
  if has Wedged then
    Wedged
  else if has Unknown then
    Unknown
  else
    Healthy

let card health card_cause = {health; card_cause; per_gpu_instance= []}

(* A helper kind that says the card must be reset is a fault the helper
   reports, not one this verdict finds from the creatable set: the card is
   unknown here, and the caller that resets cards reads the reason *)
let unreadable reason =
  match reason with
  | Probe.Helper (Known Reset_required) ->
      card Unknown (Unreadable reason)
  | Probe.Helper
      (Known
         ( Not_supported
         | Invalid_state
         | Library_error
         | Not_found
         | Profile_catalogue_empty
         | Profile_catalogue_incomplete
         | Withdrawn
         | Device_not_found
         | Gpu_lost
         | Device_unhealthy
         | Usage
         | Schema_unsupported
         | Library_absent
         | Library_symbol_absent
         | Library_init_failed
         | Driver_not_loaded
         | Driver_library_mismatch
         | Library_too_old
         | Internal
         | Lock_timeout
         | In_use
         | Not_ready
         | Timeout
         | Mode_changed
         | No_permission
         | Lock_unsafe
         | Gate_key_not_on
         | Mode_unknown )
        )
  | Probe.Helper (Unknown _)
  | Probe.Xapi
      ( Helper_absent
      | Helper_not_executable
      | Caller_timeout
      | Helper_crashed
      | Decode_failed
      | Card_busy ) ->
      card Unknown (Unreadable reason)

let classify report =
  if not report.asked then
    None
  else
    Some
      ( match report.probe with
      | Unreadable {reason; _} ->
          unreadable reason
      | Not_applicable ->
          card Unknown Not_divisible
      | None_carved _ ->
          card Unknown Not_divided
      | Partitions
          {
            mode= Not_supported | Disabled | Enable_on_reboot | Disable_on_reboot
          ; _
          } ->
          card Unknown Not_divided
      | Partitions {mode= Enabled; gpu_instances= []; _} ->
          card Unknown No_instance
      | Partitions {mode= Enabled; gpu_instances; _} ->
          let per_gpu_instance =
            List.map
              (fun (gi : Wire.Geometry.gpu_instance) ->
                (gi.gi_id, classify_gpu_instance report gi)
              )
              gpu_instances
          in
          {
            health= card_health per_gpu_instance
          ; card_cause= Per_instance
          ; per_gpu_instance
          }
      )

let health report = Option.map (fun v -> v.health) (classify report)

let confirm_gap = Mtime.Span.(2 * s)

(* The GPU instances a verdict finds stuck *)
let wedged_instances verdict =
  List.filter_map
    (function
      | gi_id, (Wedged, _) -> Some gi_id | _, ((Healthy | Unknown), _) -> None
      )
    verdict.per_gpu_instance

let confirms ~apart first second =
  match (first.health, second.health) with
  | Wedged, Wedged ->
      Mtime.Span.compare apart confirm_gap >= 0
      && List.exists
           (fun gi_id -> List.mem gi_id (wedged_instances second))
           (wedged_instances first)
  | (Wedged | Healthy | Unknown), (Wedged | Healthy | Unknown) ->
      false
