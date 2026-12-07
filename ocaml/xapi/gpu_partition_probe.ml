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
   case or kind with no reading would still compile there. *)
[@@@warning "@8"]

module D = Debug.Make (struct let name = __MODULE__ end)

(* The snapshot that the views below read; a view of a later snapshot names
   its own *)
module Wire = Gpumon_interface.Partition_helper.V1_0
module Partition_mode = Gpu.Partition_mode
module Probe = Wire.Probe

(* What the mode and the case are read from: the GPU's address, the MIG mode
   and probe sections, and three members of the geometry section. It is read
   after the core, and a fault in any other member never reaches it *)
module Mode_view = struct
  open Wire

  type device = {bdf: string} [@@deriving rpcty]

  type nullable_device = device Member.nullable

  let typ_of_nullable_device = Member.typ_of_nullable typ_of_device

  type geometry = {
      status: Section_status.t
    ; gpu_instances: Geometry.nullable_gpu_instance_list
    ; profiles_status: Geometry.Profiles_status.t
  }
  [@@deriving rpcty]

  type data = {
      mig_mode: Mig_mode.t option
    ; geometry: geometry option
    ; probe: Probe.t option
  }
  [@@deriving rpcty]

  type t = {device: nullable_device; data: data} [@@deriving rpcty]
end

(* What a page after the first is read from: the GPU's address and the page's
   slice of the GPU instances, which it may leave out *)
module Next_view = struct
  type geometry = {gpu_instances: Wire.Geometry.gpu_instance list option}
  [@@deriving rpcty]

  type data = {geometry: geometry option} [@@deriving rpcty]

  type t = {device: Mode_view.device; data: data} [@@deriving rpcty]
end

(* The creatable section of page 1, read after the core. A fault in it is
   logged and costs only the creatable answer *)
module Creatable_view = struct
  type data = {creatable: Wire.Creatable.t option} [@@deriving rpcty]

  type t = {data: data} [@@deriving rpcty]
end

(* The slice of the creatable section that a page after the first holds,
   which it leaves out when it holds none *)
module Creatable_next_view = struct
  type data = {creatable: Wire.Creatable.Next.t option} [@@deriving rpcty]

  type t = {data: data} [@@deriving rpcty]
end

(* The catalogue of page 1, read after the core like the creatable section: a
   fault in it is logged and costs only the catalogue, so that a profile that
   cannot be decoded never makes the mode unreadable *)
module Catalogue_view = struct
  type geometry = {profiles: Wire.Geometry.nullable_profile_list}
  [@@deriving rpcty]

  type data = {geometry: geometry option} [@@deriving rpcty]

  type t = {data: data} [@@deriving rpcty]
end

(* The slice of the catalogue that a page after the first holds *)
module Catalogue_next_view = struct
  type geometry = {profiles: Wire.Geometry.profile list option}
  [@@deriving rpcty]

  type data = {geometry: geometry option} [@@deriving rpcty]

  type t = {data: data} [@@deriving rpcty]
end

(* The vGPU types' profiles that a page reports, whichever page it is. A fault
   in them is logged and costs only them *)
module Type_profiles_view = struct
  type geometry = {
      type_profiles: Wire.Geometry.nullable_type_profile_list option
  }
  [@@deriving rpcty]

  type data = {geometry: geometry option} [@@deriving rpcty]

  type t = {data: data} [@@deriving rpcty]
end

(* NVIDIA's map of the card's vGPUs to its GPU instances, as page 1 holds it,
   read after the core like the creatable section: a fault in it is logged and
   costs only the map *)
module Vgpus_view = struct
  type data = {vgpu: Wire.Vgpu.t option} [@@deriving rpcty]

  type t = {data: data} [@@deriving rpcty]
end

(* The slice of NVIDIA's map that a page after the first holds, which it
   leaves out when it holds none *)
module Vgpus_next_view = struct
  type vgpu = {vgpus: Wire.Vgpu.entry list option} [@@deriving rpcty]

  type data = {vgpu: vgpu option} [@@deriving rpcty]

  type t = {data: data} [@@deriving rpcty]
end

(* Which backend wrote page 1: only page 1 names it *)
module Backend_view = struct
  type implementation = {backend: Wire.Envelope.Backend.t} [@@deriving rpcty]

  type t = {implementation: implementation} [@@deriving rpcty]
end

type xapi_kind =
  | Helper_absent
  | Helper_not_executable
  | Caller_timeout
  | Helper_crashed
  | Decode_failed
  | Card_busy
[@@deriving rpcty]

type reason = Helper of Wire.Kind.t | Xapi of xapi_kind

let typ_of_xapi = Wire.Member.typ_of_open_enum typ_of_xapi_kind

let wire_name typ v = Rpcmarshal.marshal typ v |> Rpc.string_of_rpc

let string_of_reason = function
  | Helper kind ->
      wire_name Wire.Kind.typ_of kind
  | Xapi kind ->
      wire_name typ_of_xapi (Known kind)

(* A failure of the host, its GPU library or the helper, which every GPU would
   meet again. A timeout may pass, and a kind this version does not know may
   be the GPU's own, so the other GPUs are still read *)
let host_wide = function
  | Xapi (Helper_absent | Helper_not_executable)
  | Helper
      (Known
         ( Schema_unsupported
         | Library_absent
         | Library_symbol_absent
         | Library_init_failed
         | Driver_not_loaded
         | Driver_library_mismatch
         | Library_too_old
         | Lock_unsafe )
        ) ->
      true
  | Xapi (Caller_timeout | Helper_crashed | Decode_failed | Card_busy)
  | Helper
      ( Unknown _
      | Known
          ( Not_supported
          | Invalid_state
          | Library_error
          | Not_found
          | Profile_catalogue_empty
          | Profile_catalogue_incomplete
          | Withdrawn
          | Device_not_found
          | Gpu_lost
          | Reset_required
          | Device_unhealthy
          | Usage
          | Internal
          | Lock_timeout
          | In_use
          | Not_ready
          | Timeout
          | Mode_changed
          | No_permission
          | Gate_key_not_on
          | Mode_unknown ) ) ->
      false

type t =
  | Partitions of {
        mode: Partition_mode.mode
      ; gpu_instances: Wire.Geometry.gpu_instance list
    }
  | None_carved of {mode: Partition_mode.mode}
  | Unreadable of {mode: Partition_mode.mode option; reason: reason}
  | Not_applicable

(* Page 1 as read, built only by [read_page] *)
type first_page = {
    core: Wire.Envelope.Core.t
  ; mode: Mode_view.t
  ; creatable: (Wire.Creatable.t option, [`Msg of string]) result
  ; catalogue: (Wire.Geometry.profile list option, [`Msg of string]) result
  ; type_profiles: (Wire.Geometry.type_profile list, [`Msg of string]) result
  ; vgpus: (Wire.Vgpu.t option, [`Msg of string]) result
  ; backend: (Wire.Envelope.Backend.t, [`Msg of string]) result
}

(* A page after the first as read, built only by [read_next_page] *)
type next_page = {
    next: Next_view.t
  ; creatable: (Wire.Creatable.Next.t option, [`Msg of string]) result
  ; catalogue: (Wire.Geometry.profile list option, [`Msg of string]) result
  ; type_profiles: (Wire.Geometry.type_profile list, [`Msg of string]) result
  ; vgpus: (Wire.Vgpu.entry list option, [`Msg of string]) result
}

(* The pages of one reply, page 1 first *)
type pages = {first: first_page; next: next_page list}

type request = {
    bdf: string
  ; page_size: int
  ; sections: Wire.Section_token.t list
}

let request ~page_size bdf = {bdf; page_size; sections= []}

let with_sections sections r = {r with sections}

type reply = {probe: t; pages: pages option; request: request}

type output = {exit: int option; stdout: string}

type run_result = (output, xapi_kind) result

let schema_major = fst Wire.schema_version

let helper_args {bdf; page_size; sections; _} =
  [
    "mig"
  ; "--id=" ^ bdf
  ; "--geometry"
  ; Printf.sprintf "--schema=%d" schema_major
  ; Printf.sprintf "--page-size=%d" page_size
  ; "--page-encodings=identity"
  ]
  @
  match (sections : Wire.Section_token.t list :> string list) with
  | [] ->
      []
  | _ :: _ as names ->
      ["--sections=" ^ String.concat "," names]

let axes = function
  | Partitions {mode; _} | None_carved {mode; _} ->
      [Some mode]
  | Unreadable {mode; _} ->
      [mode]
  | Not_applicable ->
      [Some Partition_mode.Not_supported]

let ( let* ) = Result.bind

let decode_failed = Error (Xapi Decode_failed)

let require ok =
  if ok then
    Ok ()
  else
    decode_failed

(* A raw value, when given, agrees with the name *)
let mig_enabled (name : Wire.Mig_mode.Mode.nullable)
    (raw : Wire.Member.nullable_int) =
  match (name, raw) with
  | Value (Known Enabled), (Value 1 | Null) ->
      Ok (Some true)
  | Value (Known Disabled), (Value 0 | Null) ->
      Ok (Some false)
  | Value (Known (Enabled | Disabled)), Value _
  | Value (Known Wire.Mig_mode.Mode.Unknown), Value (0 | 1) ->
      decode_failed
  | (Null | Value (Known Wire.Mig_mode.Mode.Unknown | Unknown _)), _ ->
      Ok None

let mode_of_mig (m : Wire.Mig_mode.t) =
  let* current = mig_enabled m.current m.current_raw in
  let* after = mig_enabled m.pending m.pending_raw in
  match (m.capable, current, after) with
  | Value true, Some enabled, Some after ->
      Ok (Some Partition_mode.(axis_to_mode (axis ~enabled ~after)))
  | (Null | Value false), _, _ | _, None, _ | _, _, None ->
      Ok None

(* A helper never reports one of xapi's own reasons *)
let helper_reason kind =
  match
    Rpcmarshal.unmarshal typ_of_xapi (Rpcmarshal.marshal Wire.Kind.typ_of kind)
  with
  | Ok (Known _) ->
      decode_failed
  | Ok (Unknown _) | Error _ ->
      Ok (Helper kind)

(* A GPU instance is recorded as given: its name exactly, and its placement,
   which starts at 0 or later and has a size of 1 or more, so that a repeat
   overlaps its first copy *)
let recordable (gi : Wire.Geometry.gpu_instance) =
  Option.is_none gi.name_status
  && Xapi_stdext_encodings.Utf8.XML.is_valid gi.profile_name
  && gi.placement.start >= 0
  && gi.placement.size > 0
  && gi.placement.start <= max_int - gi.placement.size

(* The case is decided by data.probe; only a usage error, which stops before
   the probe, has none *)
let case_of_probe ~gpu_instances ~(error : Wire.Envelope.Core.nullable_error)
    (data : Mode_view.data) =
  let* mode = Option.fold ~none:(Ok None) ~some:mode_of_mig data.mig_mode in
  let mig_on =
    Option.fold ~none:false
      ~some:(fun m -> (Partition_mode.axis_of_mode m).enabled)
      mode
  in
  let capable =
    Option.map (fun (m : Wire.Mig_mode.t) -> m.capable) data.mig_mode
  in
  let profiles =
    Option.map (fun (g : Mode_view.geometry) -> g.profiles_status) data.geometry
  in
  (* With MIG on, the profiles never say that MIG is disabled, and are read
     when none is carved *)
  let* () = require (not (mig_on && profiles = Some (Known Mig_disabled))) in
  let unreadable = function
    | Wire.Member.Value kind ->
        let* reason = helper_reason kind in
        Ok (Unreadable {mode; reason})
    | Null ->
        decode_failed
  in
  match (data.probe, mode) with
  | Some {result= Known Probe.Case.Partitions; _}, Some mode
    when mig_on && gpu_instances <> [] ->
      Ok (Partitions {mode; gpu_instances})
  | Some {result= Known Probe.Case.None_carved; _}, Some mode
    when gpu_instances = []
         && ((not mig_on)
            || profiles = Some (Known Wire.Geometry.Profiles_status.Ok)
            ) ->
      Ok (None_carved {mode})
  | Some {result= Known Probe.Case.Not_applicable; _}, _
    when capable = Some (Value false) ->
      Ok Not_applicable
  | Some {result= Known Probe.Case.Unreadable; reason; _}, _ ->
      unreadable reason
  (* A newer helper's case reads as Unreadable; the log names the case *)
  | Some {result= Unknown name; _}, _ ->
      Ok (Unreadable {mode; reason= Helper (Unknown name)})
  | None, _ -> (
    match error with
    | Value {Wire.Envelope.Core.kind= Known Wire.Kind.Usage as kind; _} ->
        unreadable (Value kind)
    | Value _ | Null ->
        decode_failed
  )
  | ( Some
        {
          result= Known (Probe.Case.Partitions | None_carved | Not_applicable)
        ; _
        }
    , _ ) ->
      decode_failed

(* A view that cannot be read gets the reason of a reply without a document,
   so the detailed reason is logged *)
let data_unreadable ~bdf ~no_document (`Msg why) =
  D.debug "%s: GPU %s: %s" __FUNCTION__ bdf why ;
  no_document

let read_view typ_of ~bdf ~no_document rpc =
  Rpcmarshal.unmarshal typ_of rpc
  |> Result.map_error (data_unreadable ~bdf ~no_document)

(* A section the run may not have asked for, read from every page whatever
   the run asked: a fault in it is logged as a view's is, and kept as the
   result, so it never fails the page *)
let read_section typ_of ~bdf rpc =
  Rpcmarshal.unmarshal typ_of rpc
  |> Result.map_error (fun e -> data_unreadable ~bdf ~no_document:e e)

let first_creatable ~bdf rpc =
  read_section Creatable_view.typ_of ~bdf rpc
  |> Result.map (fun ({data= {creatable}} : Creatable_view.t) -> creatable)

let next_creatable ~bdf rpc =
  read_section Creatable_next_view.typ_of ~bdf rpc
  |> Result.map (fun ({data= {creatable}} : Creatable_next_view.t) -> creatable)

(* [None] when the page lists no catalogue: the helper did not read it *)
let first_catalogue ~bdf rpc =
  read_section Catalogue_view.typ_of ~bdf rpc
  |> Result.map (fun ({data= {geometry}} : Catalogue_view.t) ->
      match geometry with
      | Some {profiles= Value profiles} ->
          Some profiles
      | Some {profiles= Null} | None ->
          None
  )

let next_catalogue ~bdf rpc =
  read_section Catalogue_next_view.typ_of ~bdf rpc
  |> Result.map (fun ({data= {geometry}} : Catalogue_next_view.t) ->
      match geometry with Some {profiles} -> profiles | None -> None
  )

let read_type_profiles ~bdf rpc =
  read_section Type_profiles_view.typ_of ~bdf rpc
  |> Result.map (fun ({data= {geometry}} : Type_profiles_view.t) ->
      match geometry with
      | Some {type_profiles= Some (Value l)} ->
          l
      | Some {type_profiles= Some Null | None} | None ->
          []
  )

let first_vgpus ~bdf rpc =
  read_section Vgpus_view.typ_of ~bdf rpc
  |> Result.map (fun ({data= {vgpu}} : Vgpus_view.t) -> vgpu)

let next_vgpus ~bdf rpc =
  read_section Vgpus_next_view.typ_of ~bdf rpc
  |> Result.map (fun ({data= {vgpu}} : Vgpus_next_view.t) ->
      Option.bind vgpu (fun ({vgpus} : Vgpus_next_view.vgpu) -> vgpus)
  )

let read_backend ~bdf rpc =
  read_section Backend_view.typ_of ~bdf rpc
  |> Result.map (fun ({implementation= {backend}} : Backend_view.t) -> backend)

let read_page ~bdf ~no_document (core, rpc) =
  let* mode = read_view Mode_view.typ_of ~bdf ~no_document rpc in
  Ok
    {
      core
    ; mode
    ; creatable= first_creatable ~bdf rpc
    ; catalogue= first_catalogue ~bdf rpc
    ; type_profiles= read_type_profiles ~bdf rpc
    ; vgpus= first_vgpus ~bdf rpc
    ; backend= read_backend ~bdf rpc
    }

let read_next_page ~bdf ~no_document (_, rpc) =
  let* next = read_view Next_view.typ_of ~bdf ~no_document rpc in
  Ok
    ( {
        next
      ; creatable= next_creatable ~bdf rpc
      ; catalogue= next_catalogue ~bdf rpc
      ; type_profiles= read_type_profiles ~bdf rpc
      ; vgpus= next_vgpus ~bdf rpc
      }
      : next_page
      )

(* One reply per line, each shorter than the page size asked for; its core is
   read first, and its views only once every page's core is checked *)
let replies_of_stdout ~bdf ~page_size ~no_document stdout =
  let lines = String.split_on_char '\n' (String.trim stdout) in
  let* () =
    require (List.for_all (fun l -> String.length l < page_size) lines)
  in
  let read_core rpc =
    (rpc, Rpcmarshal.unmarshal Wire.Envelope.Core.typ_of rpc)
  in
  let reply line =
    match read_core (Jsonrpc.of_string line) with
    | rpc, Ok ({schema= "gpu-partition-helper"; schema_version= m, _; _} as core)
      when m = schema_major ->
        Ok (core, rpc)
    | _, Ok {schema= "gpu-partition-helper"; _} ->
        Error (Helper (Known Schema_unsupported))
    | _, Ok _ ->
        decode_failed
    (* rpclib reads an integer beyond 64 bits as a Failure *)
    | _, Error (`Msg why) | (exception (Yojson.Json_error why | Failure why)) ->
        D.debug "%s: GPU %s: %s" __FUNCTION__ bdf why ;
        Error no_document
  in
  Xapi_stdext_std.Listext.List.try_map reply lines

let read_pages ~bdf ~no_document = function
  | first :: next ->
      let* first = read_page ~bdf ~no_document first in
      let* next =
        Xapi_stdext_std.Listext.List.try_map
          (read_next_page ~bdf ~no_document)
          next
      in
      Ok {first; next}
  | [] ->
      decode_failed

(* Pages come in order, all with the first page's count and size, and the
   reply ends at its last page *)
let check_pages ~page_size ~no_document cores =
  let page (core : Wire.Envelope.Core.t) =
    match core.page with
    | None when List.compare_length_with cores 1 = 0 ->
        Some (1, 1, page_size)
    | Some {index; count; size; encoding= "identity"; _} when size <= page_size
      ->
        Some (index, count, size)
    | None | Some _ ->
        None
  in
  let pages = List.map page cores in
  match pages with
  | Some (_, count, size) :: _
    when pages = List.mapi (fun i _ -> Some (i + 1, count, size)) pages ->
      let n = List.length pages in
      if n < count then
        Error no_document
      else
        require (n = count)
  | (Some _ | None) :: _ | [] ->
      decode_failed

(* The GPU instances of a reply's pages, page 1's first *)
let gpu_instances {first; next} =
  let on_first =
    match first.mode.data.geometry with
    | Some {gpu_instances= Value l; _} ->
        l
    | Some {gpu_instances= Null; _} | None ->
        []
  in
  let on_next (p : next_page) =
    match p.next.data.geometry with
    | Some {gpu_instances= Some l; _} ->
        l
    | Some {gpu_instances= None; _} | None ->
        []
  in
  on_first @ List.concat_map on_next next

(* Page 1 gives the mode and the case. No page names another GPU, and a page
   after the first lists GPU instances only if page 1 read them *)
let case_of_pages ~bdf ({first; next} as pages) =
  let opened =
    match first.mode.data.geometry with
    | Some {gpu_instances= Value _; _} ->
        true
    | Some {gpu_instances= Null; _} | None ->
        false
  in
  let gpu_instances = gpu_instances pages in
  let asked =
    match first.mode.device with Null -> true | Value d -> d.bdf = bdf
  in
  if
    asked
    && List.for_all (fun (p : next_page) -> p.next.device.bdf = bdf) next
    && (opened || gpu_instances = [])
  then (
    List.iter
      (fun (gi : Wire.Geometry.gpu_instance) ->
        if not (recordable gi) then
          D.debug "%s: GPU %s: GPU instance %d %S at %d:%d cannot be recorded"
            __FUNCTION__ bdf gi.gi_id gi.profile_name gi.placement.start
            gi.placement.size
      )
      gpu_instances ;
    let* () = require (List.for_all recordable gpu_instances) in
    case_of_probe ~gpu_instances ~error:first.core.error first.mode.data
  ) else
    decode_failed

let decode ({bdf; page_size; _} as request) run =
  let pages =
    let* {exit; stdout} = Result.map_error (fun kind -> Xapi kind) run in
    (* Without a document, the exit code says why. An exec can fail after the
       access check passed, e.g. for a missing interpreter: 127 or 126 *)
    let no_document =
      match exit with
      | Some 0 ->
          Xapi Decode_failed
      | Some 127 ->
          Xapi Helper_absent
      | Some 126 ->
          Xapi Helper_not_executable
      | Some _ | None ->
          Xapi Helper_crashed
    in
    let* replies = replies_of_stdout ~bdf ~page_size ~no_document stdout in
    let* () = check_pages ~page_size ~no_document (List.map fst replies) in
    read_pages ~bdf ~no_document replies
  in
  let case = Result.bind pages (case_of_pages ~bdf) in
  let unreadable reason = Unreadable {mode= None; reason} in
  {
    probe= Result.fold ~ok:Fun.id ~error:unreadable case
  ; pages= Result.to_option (Result.bind case (fun (_ : t) -> pages))
  ; request
  }

let gpu_instance_ids pages =
  List.map
    (fun (gi : Wire.Geometry.gpu_instance) -> gi.gi_id)
    (gpu_instances pages)

(* The creatable section of each page, page 1's first *)
let creatable_sections {first; next} =
  {
    Wire.Creatable.first= first.creatable
  ; next= List.map (fun (p : next_page) -> p.creatable) next
  }

(* The catalogue of every page, page 1's first. It is read only when every
   page's section is: a catalogue with a slice missing would count a profile
   as unsupported that the card offers. A first page that lists no catalogue
   leaves it unread, whatever a later page lists *)
let catalogue {first; next} =
  let* head = first.catalogue in
  let* tail =
    Xapi_stdext_std.Listext.List.try_map
      (fun (p : next_page) -> p.catalogue)
      next
  in
  Ok
    (Option.map
       (fun head -> head @ List.concat_map (Option.value ~default:[]) tail)
       head
    )

(* NVIDIA's map from every page, page 1's first. Read only when page 1's
   section is [ok] with its list and every later page's slice is read: a map
   with a slice missing would show a GPU instance as free that holds a vGPU *)
let vgpus {first; next} =
  match first.vgpus with
  | Ok (Some {status= Known Ok; vgpus= Value head; _}) ->
      Xapi_stdext_std.Listext.List.try_map (fun (p : next_page) -> p.vgpus) next
      |> Result.to_option
      |> Option.map (fun tail ->
          head @ List.concat_map (Option.value ~default:[]) tail
      )
  | Ok (Some _) | Ok None | Error _ ->
      None

type _ question =
  | Mode : t question
  | Creatable : Wire.Creatable.view option question
  | Catalogue : Wire.Geometry.profile list option question
  | Type_profiles : Wire.Geometry.type_profile list question
  | Vgpus : Wire.Vgpu.entry list option question
  | Backend : Wire.Envelope.Backend.t option question
  | Type_map : Wire.Geometry.type_profile list option question

let ask : type a. a question -> reply -> a =
 fun question reply ->
  match question with
  | Mode ->
      reply.probe
  | Creatable ->
      Option.map
        (fun pages ->
          Wire.Creatable.per_gpu_instance ~asked:reply.request.sections
            ~gi_ids:(gpu_instance_ids pages) (creatable_sections pages)
        )
        reply.pages
  | Catalogue ->
      Option.bind reply.pages (fun pages ->
          Result.value (catalogue pages) ~default:None
      )
  | Type_profiles -> (
      (* A page whose profiles could not be read gives none *)
      let of_page = Result.value ~default:[] in
      match reply.pages with
      | Some {first; next} ->
          let on_next (p : next_page) = of_page p.type_profiles in
          of_page first.type_profiles @ List.concat_map on_next next
      | None ->
          []
    )
  | Vgpus ->
      Option.bind reply.pages vgpus
  | Backend ->
      Option.bind reply.pages (fun {first; _} -> Result.to_option first.backend)
  | Type_map ->
      (* Unlike [Type_profiles], a page whose profiles could not be read
         leaves the whole map unread *)
      Option.bind reply.pages (fun {first; next} ->
          Xapi_stdext_std.Listext.List.try_map Fun.id
            (first.type_profiles
            :: List.map (fun (p : next_page) -> p.type_profiles) next
            )
          |> Result.to_option
          |> Option.map List.concat
      )

(* The write verbs are the helper's minor version 1.1 *)
module Write_wire = Gpumon_interface.Partition_helper.V1_1

type refusal =
  | No_write_verb
  | Driver_too_old of string
  | In_use of string
  | Expect_mismatch of string
  | Lock_refused of string
  | Helper_refused of string
  | Row_without_profile_id of string
  | No_vfs_on_card of string

let refusal_reason = function
  | No_write_verb ->
      "no_write_verb"
  | Driver_too_old _ ->
      "driver_too_old"
  | In_use _ ->
      "in_use_on_card"
  | Expect_mismatch _ ->
      "expect_mismatch"
  | Lock_refused _ ->
      "gpu_lock_refused"
  | Helper_refused _ ->
      "helper_refused"
  | Row_without_profile_id _ ->
      "profile_id_unknown"
  | No_vfs_on_card _ ->
      "vfs_not_enabled"

let refusal_message = function
  | No_write_verb ->
      "the GPU partition helper does not offer the command that removes a \
       partition"
  | Driver_too_old version ->
      Printf.sprintf
        "the NVIDIA driver (%s) is older than 595.80, which a partition can be \
         removed under"
        version
  | In_use message
  | Expect_mismatch message
  | Lock_refused message
  | Helper_refused message
  | Row_without_profile_id message
  | No_vfs_on_card message ->
      message

type destroy_outcome =
  | Reported
  | Refused of refusal
  | Incomplete of string
  | Unknown_outcome of string

(* What a run of the create command did *)
type create_outcome =
  | Create_done  (** the helper reports the instances created *)
  | Create_refused of refusal  (** it changed nothing *)
  | Create_partly of string
      (** a create failed and the rollback did not finish: instances that this
          call made remain *)
  | Create_unknown of string
      (** it may or may not have changed the card: no answer, or one that is
          not understood *)

(* What a run of the mode command did *)
type mode_outcome =
  | Mode_set of Wire.Mig_mode.t option
      (** the helper set the mode, and reports the card's mode after *)
  | Mode_already of Wire.Mig_mode.t option
      (** the card was at the mode: no set call was made *)
  | Mode_refused of refusal  (** it changed nothing *)
  | Mode_instances_present of string
      (** disabling was refused: GPU instances are on the card; it changed
          nothing *)
  | Mode_pending of string
      (** the set call was made and the mode takes effect later *)
  | Mode_unknown of string
      (** it may or may not have changed the card: no answer, or one that is
          not understood *)

let version_args = ["--version"; Printf.sprintf "--schema=%d" schema_major]

let destroy_command = "mig --destroy-instance"

let create_command = "mig --create-instances"

let mode_command = "--multi-instance-gpu"

(* The lowest driver that the helper's commands that change the card (remove a
   partition, set the MIG mode) are allowed under *)
let driver_floor = [595; 80]

let driver_floor_text = String.concat "." (List.map string_of_int driver_floor)

(* A driver version is dotted decimal integers (no 0x, 0b or _ forms); one
   that is not, or is not reported, is below the floor *)
let driver_at_least_floor version =
  let part n acc = Option.bind n (fun n -> Option.map (List.cons n) acc) in
  let digits_only field =
    field <> "" && String.for_all (fun c -> c >= '0' && c <= '9') field
  in
  let number field =
    if digits_only field then
      int_of_string_opt field
    else
      None
  in
  let parts =
    List.fold_right part
      (List.map number (String.split_on_char '.' version))
      (Some [])
  in
  Option.fold ~none:false ~some:(fun p -> p >= driver_floor) parts

let destroy_args ~bdf ~profile_id ~start =
  [
    "mig"
  ; "--id=" ^ bdf
  ; "--destroy-instance"
  ; Printf.sprintf "--expect=%d:%d" profile_id start
  ; Printf.sprintf "--schema=%d" schema_major
  ]

let create_args ~bdf ~instances =
  [
    "mig"
  ; "--id=" ^ bdf
  ; "--create-instances"
  ; "--instances="
    ^ String.concat ","
        (List.map
           (fun (profile_id, start) -> Printf.sprintf "%d:%d" profile_id start)
           instances
        )
  ; Printf.sprintf "--schema=%d" schema_major
  ]

let parse_json typ_of stdout =
  match Jsonrpc.of_string (String.trim stdout) with
  | rpc ->
      Result.to_option (Rpcmarshal.unmarshal typ_of rpc)
  | exception (Yojson.Json_error _ | Failure _) ->
      None

(* The helper lists the command, and the driver is at the floor. Anything the
   reply does not say counts against the write. Gives the command's listed
   maximum duration, if it lists one *)
let check_verb_budget ~command : run_result -> (int option, refusal) result =
  function
  | Error
      ( Helper_absent
      | Helper_not_executable
      | Caller_timeout
      | Helper_crashed
      | Decode_failed
      | Card_busy ) ->
      Error No_write_verb
  | Ok {exit= Some 0; stdout} -> (
    match parse_json Wire.Version.typ_of_reply stdout with
    | None ->
        Error No_write_verb
    | Some {data= {verbs; _}; library; _} -> (
        let listed =
          List.find_opt
            (fun (v : Wire.Version.verb) ->
              String.equal v.command command
              && v.status = Known Wire.Version.Verb_status.Supported
            )
            verbs
        in
        let driver =
          match library with
          | Value {driver_version; _} ->
              driver_version
          | Null ->
              ""
        in
        match listed with
        | None ->
            Error No_write_verb
        | Some verb ->
            if driver_at_least_floor driver then
              Ok verb.max_duration_ms
            else
              Error (Driver_too_old driver)
      )
  )
  | Ok {exit= Some _ | None; _} ->
      Error No_write_verb

let check_verb ~command run = Result.map ignore (check_verb_budget ~command run)

let check_write_verb = check_verb ~command:destroy_command

(* The kinds of a create that failed after it began: the card may have
   changed, at any exit code *)
let may_have_changed : Write_wire.Write.Error_kind.t option -> bool = function
  | Some (Known (Write (Ci_create_failed | Rollback_failed))) ->
      true
  | Some
      (Known
         ( Write
             ( Expect_mismatch
             | Vgpu_resident
             | Ci_destroyed_gi_kept
             | Instances_present
             | Activation_pending
             | No_vfs
             | Placement_occupied
             | Insufficient_resources
             | Invalid_argument )
         | Common _ )
        )
  | Some (Unknown _)
  | None ->
      false

(* What a run of a command that destroys or creates instances did, [succeeded]
   saying which results of its report are the success. The lock's own refusals
   are given back, for the caller to say with the lock's words *)

let decode_write ~succeeded :
    run_result -> (destroy_outcome, [`Lock_timeout | `Lock_unsafe]) result =
  function
  | Error (Helper_absent | Helper_not_executable) ->
      Ok (Refused No_write_verb)
  | Error (Caller_timeout | Helper_crashed | Decode_failed | Card_busy) ->
      Ok (Unknown_outcome "the helper did not answer in time")
  | Ok {exit; stdout} -> (
      let reply = parse_json Write_wire.Write.typ_of_reply stdout in
      let message =
        match reply with
        | Some {error= Value {message; _}; _} ->
            message
        | Some {error= Null; _} | None ->
            "the helper gave no reason"
      in
      let kind =
        match reply with
        | Some {error= Value {kind; _}; _} ->
            Some kind
        | Some {error= Null; _} | None ->
            None
      in
      match (exit, reply) with
      | Some 0, Some {data= {report= Some {result= Known result; _}}; _}
        when succeeded result ->
          Ok Reported
      | Some 0, _ ->
          Ok (Unknown_outcome "the helper's report was not understood")
      | (Some _ | None), _ when may_have_changed kind ->
          Ok (Incomplete message)
      | Some (2 | 75 | 77), _ -> (
        match kind with
        | Some (Known (Write Expect_mismatch)) ->
            Ok (Refused (Expect_mismatch message))
        | Some (Known (Common Lock_timeout)) ->
            Error `Lock_timeout
        | Some (Known (Common Lock_unsafe)) ->
            Error `Lock_unsafe
        | Some (Known (Common (Gate_key_not_on | Withdrawn))) ->
            Ok (Refused No_write_verb)
        | Some (Known (Common No_permission)) ->
            Ok (Refused (Helper_refused message))
        | Some (Known (Write No_vfs)) ->
            Ok (Refused (No_vfs_on_card message))
        | Some (Known (Write Placement_occupied)) ->
            Ok (Refused (In_use message))
        | Some
            (Known
               ( Write
                   ( Vgpu_resident
                   | Ci_destroyed_gi_kept
                   | Instances_present
                   | Activation_pending
                   | Insufficient_resources
                   | Invalid_argument
                   | Ci_create_failed
                   | Rollback_failed )
               | Common _ )
              )
        | Some (Unknown _)
        | None ->
            Ok (Refused (In_use message))
      )
      (* These exits are given only before the card is touched: a usage
         error, a library that is not there, a card or library that refuses
         the destroy or create call itself. A failure after the first destroy
         or create is given as the partly done exit, so these are a refusal.
         The kinds of a create that failed after it began are
         [Incomplete] before this, at any exit *)
      | Some (1 | 64 | 69), _ ->
          Ok (Refused (Helper_refused message))
      | Some 3, _ ->
          Ok (Incomplete message)
      | Some _, _ | None, _ ->
          Ok (Unknown_outcome message)
    )

let decode_destroy =
  decode_write ~succeeded:(function
    | Write_wire.Write.Outcome.Destroyed | Absent ->
        true
    | Set | Already | Created ->
        false
    )

(* The create command shares the destroy's exits: a refusal before the card is
   touched (2), a refusal by the card after which the call was rolled back (1),
   and a partly done call (3) *)
let decode_create run =
  Result.map
    (function
      | Reported ->
          Create_done
      | Refused refusal ->
          Create_refused refusal
      | Incomplete message ->
          Create_partly message
      | Unknown_outcome message ->
          Create_unknown message
      )
    (decode_write
       ~succeeded:(function
         | Write_wire.Write.Outcome.Created ->
             true
         | Destroyed | Absent | Set | Already ->
             false
         )
       run
    )

let mode_args ~bdf ~enable =
  [
    "--id=" ^ bdf
  ; Printf.sprintf "--multi-instance-gpu=%d" (Bool.to_int enable)
  ; Printf.sprintf "--schema=%d" schema_major
  ]

(* What a run of the mode command did. The helper's deadline can expire, and
   another client can change the mode, after the set call ran, so an exit of 75
   other than a lock refusal or a card in use does not say the card was left
   alone; nor does exit 1, which a failed read after the set also gives. After
   any outcome but [Mode_set] and [Mode_already] and a refusal, the card is
   read again before its mode is recorded *)
let decode_mode :
    run_result -> (mode_outcome, [`Lock_timeout | `Lock_unsafe]) result =
  function
  | Error (Helper_absent | Helper_not_executable) ->
      Ok (Mode_refused No_write_verb)
  | Error (Caller_timeout | Helper_crashed | Decode_failed | Card_busy) ->
      Ok (Mode_unknown "the helper did not answer in time")
  | Ok {exit; stdout} -> (
      let reply = parse_json Write_wire.Write.typ_of_reply stdout in
      let message =
        match reply with
        | Some {error= Value {message; _}; _} ->
            message
        | Some {error= Null; _} | None ->
            "the helper gave no reason"
      in
      let kind =
        match reply with
        | Some {error= Value {kind; _}; _} ->
            Some kind
        | Some {error= Null; _} | None ->
            None
      in
      match (exit, reply) with
      | ( Some 0
        , Some
            {
              data=
                {
                  report=
                    Some {result= Known Set; mig_mode; partition= _; created= _}
                }
            ; _
            } ) ->
          Ok (Mode_set mig_mode)
      | ( Some 0
        , Some
            {
              data=
                {
                  report=
                    Some
                      {
                        result= Known Already
                      ; mig_mode
                      ; partition= _
                      ; created= _
                      }
                }
            ; _
            } ) ->
          Ok (Mode_already mig_mode)
      | Some 0, _ ->
          Ok (Mode_unknown "the helper's report was not understood")
      | Some (2 | 77), _ -> (
        match kind with
        | Some (Known (Write Instances_present)) ->
            Ok (Mode_instances_present message)
        | Some (Known (Write Vgpu_resident)) ->
            Ok (Mode_refused (In_use message))
        | Some (Known (Common Lock_timeout)) ->
            Error `Lock_timeout
        | Some (Known (Common Lock_unsafe)) ->
            Error `Lock_unsafe
        | Some (Known (Common (Gate_key_not_on | Withdrawn))) ->
            Ok (Mode_refused No_write_verb)
        | Some (Known (Common No_permission)) ->
            Ok (Mode_refused (Helper_refused message))
        | Some
            (Known
               ( Write
                   ( Expect_mismatch
                   | Ci_destroyed_gi_kept
                   | Activation_pending
                   | No_vfs
                   | Placement_occupied
                   | Insufficient_resources
                   | Invalid_argument
                   | Ci_create_failed
                   | Rollback_failed )
               | Common _ )
              )
        | Some (Unknown _)
        | None ->
            Ok (Mode_refused (In_use message))
      )
      | Some 75, _ -> (
        match kind with
        | Some (Known (Common Lock_timeout)) ->
            Error `Lock_timeout
        | Some (Known (Common In_use)) ->
            Ok (Mode_refused (In_use message))
        (* The helper's deadline (timeout), a card not ready, or a mode that
           changed under the set may come after the set call ran *)
        | Some (Known (Write _ | Common _)) | Some (Unknown _) | None ->
            Ok (Mode_unknown message)
      )
      | Some 3, _ -> (
        match kind with
        | Some (Known (Write Activation_pending)) ->
            Ok (Mode_pending message)
        | Some (Known (Write _ | Common _)) | Some (Unknown _) | None ->
            Ok (Mode_unknown message)
      )
      | Some (64 | 69), _ ->
          Ok (Mode_refused (Helper_refused message))
      | Some _, _ | None, _ ->
          Ok (Mode_unknown message)
    )
