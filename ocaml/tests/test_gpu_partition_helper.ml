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

open Gpu_partition_probe
module Wire = Gpumon_interface.Partition_helper.V1_0
module Partition_mode = Gpu.Partition_mode
module Mode = Wire.Mig_mode.Mode
module Probe = Wire.Probe

(* Replies of the GPU partition helper, as the helper writes them *)
let card = "0000:c4:00.0"

let device bdf : Wire.Device.t =
  {
    bdf
  ; library_bus_id= "0000" ^ bdf
  ; pci_device_id= Null
  ; pci_subsystem_id= Null
  ; name= "NVIDIA A30"
  ; name_status= None
  ; architecture= Known Ampere
  ; architecture_raw= 7
  }

let mig_mode current pending : Wire.Mig_mode.t =
  let raw = function Mode.Enabled -> 1 | Disabled -> 0 | Unknown -> 2 in
  {
    status= Known Wire.Section_status.Ok
  ; kind= Null
  ; capable= Value true
  ; current= Value (Known current)
  ; pending= Value (Known pending)
  ; current_raw= Value (raw current)
  ; pending_raw= Value (raw pending)
  }

let geometry profiles_status gpu_instances : Wire.Geometry.t =
  {
    status= Known Wire.Section_status.Ok
  ; kind= Null
  ; gpu_instances
  ; profiles_status= Known profiles_status
  ; profiles= Null
  ; profile_index_bound= Null
  ; type_profiles= Null
  }

let gpu_instance : Wire.Geometry.gpu_instance =
  {
    gi_id= 1
  ; profile_id= 47
  ; profile_name= "MIG 1g.24gb"
  ; name_status= None
  ; placement= {start= 0; size= 1}
  ; compute_instances=
      [{ci_id= 0; profile_id= 0; placement= {start= 0; size= 1}}]
  }

let error kind : Wire.Envelope.nullable_error =
  Value
    {
      kind
    ; message= "failed"
    ; library_call= Null
    ; symbol= Null
    ; schema_majors= None
    }

let reply ?mig_mode ?geometry ?(reason = Wire.Member.Null) result : Probe.reply
    =
  {
    schema= "gpu-partition-helper"
  ; schema_version= Wire.schema_version
  ; page= Some {index= 1; count= 1; size= 4096; encoding= "identity"}
  ; implementation=
      {name= "gpu-partition-helper"; version= "1"; backend= Known Nvml}
  ; command= ["mig"; "--id=" ^ card]
  ; status= Known Wire.Envelope.Status.Ok
  ; error= Null
  ; library= Null
  ; device= Value (device card)
  ; lock= Null
  ; data= Probe.make_data ?mig_mode ?geometry ~probe:{result; reason} ()
  }

let partitions =
  reply ~mig_mode:(mig_mode Enabled Enabled)
    ~geometry:(geometry Wire.Geometry.Profiles_status.Ok (Value [gpu_instance]))
    (Known Partitions)

let none_carved =
  reply
    ~mig_mode:(mig_mode Disabled Disabled)
    ~geometry:(geometry Mig_disabled Null)
    (Known None_carved)

let not_applicable =
  reply
    ~mig_mode:{(mig_mode Disabled Disabled) with capable= Value false}
    (Known Not_applicable)

(* A reply that stops at an error of the helper *)
let failed kind =
  {
    (reply ~reason:(Value kind) (Known Unreadable)) with
    status= Known Wire.Envelope.Status.Error
  ; error= error kind
  ; device= Null
  }

let with_data f (r : Probe.reply) = {r with data= f r.data}

let with_mig m = with_data (fun d -> {d with Probe.mig_mode= Some m})

let with_geometry profiles_status gpu_instances =
  with_data (fun d ->
      {d with Probe.geometry= Some (geometry profiles_status gpu_instances)}
  )

let with_probe ?(reason = Wire.Member.Null) result =
  with_data (fun d -> {d with Probe.probe= Some {result; reason}})

let without_probe r = with_data (fun d -> {d with Probe.probe= None}) r

let mig_on_none_carved =
  none_carved
  |> with_mig (mig_mode Enabled Enabled)
  |> with_geometry Wire.Geometry.Profiles_status.Ok (Value [])

(* A later page of the helper's page format holds an empty slice of the GPU
   instances *)
let later_page =
  with_geometry Wire.Geometry.Profiles_status.Ok (Value []) partitions

let page ?(size = 4096) ?(encoding = "identity") ~count index (r : Probe.reply)
    =
  {r with page= Some {index; count; size; encoding}}

(* The GPU instance is on page 2 *)
let pages ~count =
  List.map (function
    | 2 ->
        page ~count 2 partitions
    | index ->
        page ~count index later_page
    )

(* Two pages whose second is r *)
let second_page_differs r = pages ~count:2 [1] @ [page ~count:2 2 r]

(* [rpc] with the member at [path] replaced by [value]; a path to no member
   fails the test *)
let rec replaced path value rpc =
  match (path, rpc) with
  | key :: path, Rpc.Dict members -> (
    match List.assoc_opt key members with
    | Some member ->
        let member = replaced path value member in
        Rpc.Dict ((key, member) :: List.remove_assoc key members)
    | None ->
        Alcotest.failf "no member %s" key
  )
  | [], _ ->
      value
  | key :: _, _ ->
      Alcotest.failf "no member %s" key

(* The members of a page that the mode view does not declare, one beside the
   core and one in a section it reads, when the page has that section. Every
   page is written with them made unreadable: neither may cost the read *)
let not_declared (r : Probe.reply) =
  ["command"]
  :: Option.fold ~none:[]
       ~some:(fun _ -> [["data"; "geometry"; "type_profiles"]])
       r.data.geometry

(* The members that a page after the first keeps: those of the envelope's
   core, the GPU's address and its slices of the geometry's lists, a null list
   left out *)
let after_the_first members =
  let only keys = function
    | Rpc.Dict m ->
        Rpc.Dict (List.filter (fun (k, v) -> List.mem k keys && v <> Rpc.Null) m)
    | rpc ->
        rpc
  in
  List.filter_map
    (fun (key, value) ->
      match key with
      | "schema" | "schema_version" | "page" | "status" | "error" ->
          Some (key, value)
      | "device" ->
          Some (key, only ["bdf"] value)
      | "data" -> (
        match only ["geometry"] value with
        | Rpc.Dict [(geometry, lists)] ->
            Some
              ( key
              , Rpc.Dict [(geometry, only ["gpu_instances"; "profiles"] lists)]
              )
        | data ->
            Some (key, data)
      )
      | _ ->
          None
    )
    members

(* A page as the helper writes it, with f applied to its members *)
let edit_members f (r : Probe.reply) =
  match
    List.fold_left
      (fun rpc path -> replaced path (Rpc.Dict []) rpc)
      (Rpcmarshal.marshal Probe.typ_of_reply r)
      (not_declared r)
  with
  | Rpc.Dict members -> (
    match r.page with
    | Some {index; _} when index > 1 ->
        Jsonrpc.to_string (Rpc.Dict (f (after_the_first members)))
    | Some _ | None ->
        Jsonrpc.to_string (Rpc.Dict (f members))
  )
  | rpc ->
      Jsonrpc.to_string rpc

let written = edit_members Fun.id

(* The helper prints each page on one line *)
let lines replies =
  String.concat "" (List.map (fun r -> written r ^ "\n") replies)

let without_last_bytes n s = String.sub s 0 (String.length s - n)

(* One written line of the reply, padded with blanks to length bytes *)
let padded_to length r =
  let line = written r in
  without_last_bytes 1 line
  ^ String.make (length - String.length line) ' '
  ^ "}\n"

let with_member key value =
  edit_members (fun m -> (key, value) :: List.remove_assoc key m)

let without_member key =
  edit_members (fun members ->
      match List.assoc_opt key members with
      | Some _ ->
          List.remove_assoc key members
      | None ->
          Alcotest.failf "no member %s" key
  )

(* What xapi reads from a reply: its case and the partition mode read from it *)
let reading : (Gpu_partition_probe.t * API.partition_mode) Alcotest.testable =
  let instance (gi : Wire.Geometry.gpu_instance) =
    Printf.sprintf " %d %s at %d:%d" gi.gi_id gi.profile_name gi.placement.start
      gi.placement.size
  in
  let describe = function
    | Partitions {mode; gpu_instances} ->
        "partitions "
        ^ Partition_mode.string_of_mode mode
        ^ String.concat "," (List.map instance gpu_instances)
    | None_carved {mode; _} ->
        "none carved " ^ Partition_mode.string_of_mode mode
    | Unreadable {reason; _} ->
        "unreadable " ^ string_of_reason reason
    | Not_applicable ->
        "not applicable"
  in
  Alcotest.(
    pair
      (testable (Fmt.of_to_string describe) ( = ))
      (testable (Fmt.of_to_string API.partition_mode_to_string) ( = ))
  )

let read_as ?(asked = card) ?(exit = 0) stdout expected () =
  let {probe; _} =
    decode (request ~page_size:4096 asked) (Ok {exit= Some exit; stdout})
  in
  (probe, Partition_mode.(to_api (of_observations (axes probe))))
  |> Alcotest.check reading "case and partition mode" expected

let reads name ?asked ?exit replies expected =
  Alcotest.test_case name `Quick (read_as ?asked ?exit (lines replies) expected)

(* Output that no writer of the reply makes *)
let reads_output name ?exit stdout expected =
  Alcotest.test_case name `Quick (read_as ?exit stdout expected)

let partitioned =
  (Partitions {mode= Enabled; gpu_instances= [gpu_instance]}, `enabled)

(* A card divided into these GPU instances *)
let with_instances gpu_instances =
  with_geometry Wire.Geometry.Profiles_status.Ok (Value gpu_instances)
    partitions

let second = {gpu_instance with gi_id= 2; placement= {start= 1; size= 1}}

let unknown_because reason = (Unreadable {mode= None; reason}, `unknown)

let helper_said kind = unknown_because (Helper kind)

let refused = unknown_because (Xapi Decode_failed)

let crashed = unknown_because (Xapi Helper_crashed)

let mode_kept reason = (Unreadable {mode= Some Enabled; reason}, `enabled)

let reasons_are_spelt_as_the_helper_spells_kinds () =
  List.map string_of_reason [Helper (Known Lock_timeout); Xapi Card_busy]
  |> Alcotest.(check (list string)) "reasons" ["lock_timeout"; "card_busy"]

let decoding =
  [
    Alcotest.test_case "reasons are spelt as the helper spells kinds" `Quick
      reasons_are_spelt_as_the_helper_spells_kinds
  ; reads "a card with GPU instances reads as enabled" [partitions] partitioned
  ; reads "a card with MIG off and none carved reads as disabled" [none_carved]
      (None_carved {mode= Disabled}, `disabled)
  ; reads "a card whose MIG turns on at the next reset is enable_on_reboot"
      [with_mig (mig_mode Disabled Enabled) none_carved]
      (None_carved {mode= Enable_on_reboot}, `enable_on_reboot)
  ; reads "a card that cannot be partitioned reads as not_supported"
      [not_applicable]
      (Not_applicable, `not_supported)
  ; reads "a card whose MIG mode the backend cannot tell reads as unknown"
      [
        with_probe ~reason:(Value (Known Mode_unknown)) (Known Unreadable)
          (with_mig (mig_mode Unknown Enabled) mig_on_none_carved)
      ]
      (helper_said (Known Mode_unknown))
  ; reads "a later minor version is read"
      [{mig_on_none_carved with schema_version= (fst Wire.schema_version, 7)}]
      (None_carved {mode= Enabled}, `enabled)
  ; reads "a partial reply with a backend error reads its partitions"
      [
        {
          partitions with
          status= Known Partial
        ; error= error (Known Library_error)
        }
      ]
      partitioned
  ; reads "a reply in four pages reads as one"
      (pages ~count:4 [1; 2; 3; 4])
      partitioned
  ; reads "a lock timeout is kept as the reason" ~exit:75
      [failed (Known Lock_timeout)]
      (helper_said (Known Lock_timeout))
  ; reads "an unsafe lock is kept as the reason" ~exit:77
      [failed (Known Lock_unsafe)]
      (helper_said (Known Lock_unsafe))
  ; reads "a schema the helper does not support is kept as the reason" ~exit:64
      [failed (Known Schema_unsupported)]
      (helper_said (Known Schema_unsupported))
  ; reads "a backend error is kept as the reason" ~exit:1
      [failed (Known Library_error)]
      (helper_said (Known Library_error))
  ; reads "a usage error, which has no probe, is kept as the reason" ~exit:64
      [without_probe (failed (Known Usage))]
      (helper_said (Known Usage))
  ; reads "an unknown error kind is kept as the reason" ~exit:1
      [failed (Unknown "x_future")]
      (helper_said (Unknown "x_future"))
  ; reads "an unknown probe result keeps the mode read"
      [with_probe (Unknown "x_future") partitions]
      (mode_kept (Helper (Unknown "x_future")))
  ; reads "an unreadable card whose mode was read keeps it" ~exit:1
      [
        with_probe ~reason:(Value (Unknown "x_future")) (Known Unreadable)
          partitions
      ]
      (mode_kept (Helper (Unknown "x_future")))
  ; reads "an unknown envelope status is not read" ~exit:1
      [
        with_probe ~reason:(Value (Known Not_supported)) (Known Unreadable)
          {partitions with status= Unknown "x_future"}
      ]
      (mode_kept (Helper (Known Not_supported)))
  ; reads "a helper giving one of xapi's own reasons is refused" ~exit:75
      [failed (Unknown "caller_timeout")]
      refused
  ; reads "a reply without a probe, other than a usage error, is refused"
      ~exit:75
      [without_probe (failed (Known In_use))]
      refused
  ; reads "another major version reads as schema_unsupported"
      [{mig_on_none_carved with schema_version= (2, 0)}]
      (helper_said (Known Schema_unsupported))
  ; reads "a helper's refusal in another major reads as schema_unsupported"
      ~exit:64
      [
        without_probe
          {(failed (Known Schema_unsupported)) with schema_version= (2, 0)}
      ]
      (helper_said (Known Schema_unsupported))
  ; reads_output
      "a helper's refusal in another major, without data, reads as \
       schema_unsupported"
      ~exit:64
      (without_member "data"
         {(failed (Known Schema_unsupported)) with schema_version= (2, 0)}
      ^ "\n"
      )
      (helper_said (Known Schema_unsupported))
  ; reads "a card with none carved that lists a GPU instance is refused"
      [
        with_geometry Wire.Geometry.Profiles_status.Ok (Value [gpu_instance])
          mig_on_none_carved
      ]
      refused
  ; reads "a reply for another card is refused" ~asked:"0000:27:00.0"
      [partitions] refused
  ; reads "partitions without a GPU instance are refused" [later_page] refused
  ; reads "a GPU instance whose name the helper flags is refused"
      [with_instances [{gpu_instance with name_status= Some (Known Invalid)}]]
      refused
  ; reads
      "a GPU instance whose name the helper flags is refused when the MIG mode \
       is unknown"
      [
        with_probe ~reason:(Value (Known Mode_unknown)) (Known Unreadable)
          (with_mig (mig_mode Unknown Enabled)
             (with_instances
                [{gpu_instance with name_status= Some (Known Invalid)}]
             )
          )
      ]
      refused
  ; reads "a GPU instance whose name is not valid XML text is refused"
      [with_instances [{gpu_instance with profile_name= "MIG 1g.24gb\x01"}]]
      refused
  ; reads "a GPU instance with an empty placement is refused"
      [with_instances [{gpu_instance with placement= {start= 0; size= 0}}]]
      refused
  ; reads "a GPU instance placed before the GPU's start is refused"
      [with_instances [{gpu_instance with placement= {start= -1; size= 1}}]]
      refused
  ; reads "a GPU instance that ends past the largest integer is refused"
      [
        with_instances [{gpu_instance with placement= {start= max_int; size= 1}}]
      ]
      refused
  ; reads "none carved with MIG on and the profiles unread is refused"
      [with_geometry Error (Value []) mig_on_none_carved]
      refused
  ; reads "none carved without a known MIG mode is refused"
      [with_mig (mig_mode Unknown Enabled) none_carved]
      refused
  ; reads "not applicable on a card that can be partitioned is refused"
      [with_mig (mig_mode Disabled Disabled) not_applicable]
      refused
  ; reads "a reply of another schema is refused"
      [{partitions with schema= "gpu-partition-helper-other"}]
      refused
  ; reads "a raw MIG mode that disagrees with its name is refused"
      [
        with_mig
          {(mig_mode Enabled Enabled) with current_raw= Value 0}
          partitions
      ]
      refused
  ; reads "profiles saying MIG is off while MIG is on are refused"
      [with_geometry Mig_disabled (Value [gpu_instance]) partitions]
      refused
  ; reads "a raw value of 0 or 1 with the MIG mode unknown is refused" ~exit:75
      [
        with_mig
          {(mig_mode Unknown Unknown) with current_raw= Value 1}
          (failed (Known In_use))
      ]
      refused
  ; reads_output "a reply whose data cannot be read is refused"
      (with_member "data" (Rpc.Int 1L) partitions ^ "\n")
      refused
  ; reads_output
      "a reply whose data cannot be read, with a failing exit, reads as \
       helper_crashed"
      ~exit:1
      (with_member "data" (Rpc.Int 1L) partitions ^ "\n")
      crashed
  ; reads_output
      "output that is not JSON, with a failing exit, reads as helper_crashed"
      ~exit:9 "Segmentation fault\n" crashed
  ; reads_output "no output with exit 127 reads as helper_absent" ~exit:127 ""
      (unknown_because (Xapi Helper_absent))
  ; reads_output "no output with exit 126 reads as helper_not_executable"
      ~exit:126 ""
      (unknown_because (Xapi Helper_not_executable))
  ; reads_output "no output with exit 0 is refused" "" refused
  ; (* Rpc.Int holds 64 bits, so no writer makes this number *)
    reads_output "an integer beyond 64 bits is refused"
      (without_last_bytes 2 (lines [partitions])
      ^ {|,"x":18446744073709551616}|}
      ^ "\n"
      )
      refused
  ; (* Lines are read in a loop, so their number cannot exhaust the stack *)
    reads_output "a page followed by a million empty lines is refused"
      (written partitions ^ String.make 1_000_000 '\n' ^ written partitions)
      refused
  ; reads_output "a line as long as the page size is refused"
      (padded_to 4096 partitions)
      refused
  ; reads_output "a line one byte shorter than the page size is read"
      (padded_to 4095 partitions)
      partitioned
  ; reads "a reply cut after two of four pages, with exit 0, is refused"
      (pages ~count:4 [1; 2])
      refused
  ; reads
      "a reply cut after two of four pages, with a failing exit, reads as \
       helper_crashed"
      ~exit:1
      (pages ~count:4 [1; 2])
      crashed
  ; reads_output
      "a reply cut after one of four pages, with a failing exit, reads as \
       helper_crashed even if its data cannot be read"
      ~exit:1
      (with_member "data" (Rpc.Int 1L) (page ~count:4 1 partitions) ^ "\n")
      crashed
  ; reads "pages out of order are refused" (pages ~count:4 [1; 3; 2; 4]) refused
  ; reads "a repeated page is refused" (pages ~count:4 [1; 2; 2; 3; 4]) refused
  ; reads "a page count that changes between pages is refused"
      (pages ~count:4 [1] @ [page ~count:5 2 partitions] @ pages ~count:4 [3; 4])
      refused
  ; reads "a page larger than the size asked for is refused"
      [page ~size:4097 ~count:1 1 partitions]
      refused
  ; reads_output
      "a page larger than the size asked for, with a failing exit, is refused \
       even if its data cannot be read"
      ~exit:1
      (with_member "data" (Rpc.Int 1L) (page ~size:4097 ~count:1 1 partitions)
      ^ "\n"
      )
      refused
  ; reads "a page naming another card is refused"
      (second_page_differs
         {partitions with device= Value (device "0000:27:00.0")}
      )
      refused
  ; reads "the GPU instances of every page are read"
      [page ~count:2 1 partitions; page ~count:2 2 (with_instances [second])]
      ( Partitions {mode= Enabled; gpu_instances= [gpu_instance; second]}
      , `enabled
      )
  ; reads "a later page whose geometry carries only profiles is read"
      [
        page ~count:2 1 partitions
      ; page ~count:2 2
          (with_geometry Wire.Geometry.Profiles_status.Ok Null partitions)
      ]
      partitioned
  ; reads_output "a later page whose GPU instances are null is refused"
      (lines [page ~count:2 1 partitions]
      ^ with_member "data"
          (Rpc.Dict [("geometry", Rpc.Dict [("gpu_instances", Rpc.Null)])])
          (page ~count:2 2 partitions)
      ^ "\n"
      )
      refused
  ; reads
      "a later page listing GPU instances that page 1 did not read is refused"
      [
        page ~count:2 1
          (with_geometry Wire.Geometry.Profiles_status.Ok Null partitions)
      ; page ~count:2 2 partitions
      ]
      refused
  ; reads
      "a later page listing GPU instances when page 1 has no geometry is \
       refused"
      [
        page ~count:2 1
          (reply ~mig_mode:(mig_mode Enabled Enabled) (Known Partitions))
      ; page ~count:2 2 partitions
      ]
      refused
  ; reads
      "a later page without GPU instances is read when page 1 did not read them"
      [page ~count:2 1 none_carved; page ~count:2 2 none_carved]
      (None_carved {mode= Disabled}, `disabled)
  ; reads "a page after the last is refused"
      (pages ~count:4 [1; 2; 3; 4; 5])
      refused
  ; reads "a page encoding not offered is refused"
      [page ~encoding:"x" ~count:1 1 partitions]
      refused
  ; reads "a lone reply without a page member reads as one page"
      [{partitions with page= None}]
      partitioned
  ; reads_output "a last page without its newline is read"
      (without_last_bytes 1 (lines (pages ~count:4 [1; 2; 3; 4])))
      partitioned
  ; reads_output "a reply cut inside a page, with exit 0, is refused"
      (without_last_bytes 100 (lines (pages ~count:4 [1; 2; 3; 4])))
      refused
  ; reads "a first page announcing pages that never come is refused"
      [page ~count:65 1 partitions]
      refused
  ]

let a_helper_that_cannot_run_is_not_started () =
  let configured = !Xapi_globs.gpu_partition_helper in
  let not_executable = Filename.temp_file "gpu-partition-helper" "" in
  let run path =
    Xapi_globs.gpu_partition_helper := path ;
    Gpu_partition_helper.run_helper []
    |> Result.fold
         ~ok:(fun _ -> "ran")
         ~error:(fun k -> string_of_reason (Xapi k))
  in
  Xapi_stdext_pervasives.Pervasiveext.finally
    (fun () ->
      [run "/nonexistent/gpu-partition-helper"; run not_executable]
      |> Alcotest.(check (list string))
           "reasons of a missing and a non-executable helper"
           ["helper_absent"; "helper_not_executable"]
    )
    (fun () ->
      Xapi_globs.gpu_partition_helper := configured ;
      Sys.remove not_executable
    )

let nvidia_bdfs = ["0000:27:00.0"; "0000:3e:00.0"; card]

let partition_modes ~__context =
  List.map (fun self ->
      API.partition_mode_to_string (Db.PGPU.get_partition_mode ~__context ~self)
  )

(* A GPU of [host]; by default an NVIDIA GPU bound to the nvidia driver *)
let gpu ~__context ~host ?(vendor_id = "10de") ?(driver_name = "nvidia")
    ?(partition_mode = `disabled) pci_id =
  let pCI =
    Test_common.make_pci ~__context ~host ~vendor_id ~driver_name ~pci_id ()
  in
  Test_common.make_pgpu ~__context ~host ~pCI ~partition_mode ()

(* Under the GPU lock, a lock object that the helper finds unsafe is
   repaired, and the helper runs again *)
let a_locked_read_repairs_an_unsafe_lock () =
  let dir = Test_common.unused_path () in
  let lock = Gpu_lock.create ~dir ~engaged:(Fun.const true) () in
  let replies =
    Queue.of_seq
      (List.to_seq [(77, failed (Known Lock_unsafe)); (0, partitions)])
  in
  let run (_ : string list) =
    let exit, reply = Queue.pop replies in
    Ok {exit= Some exit; stdout= lines [reply]}
  in
  let {probe; _} = Gpu_partition_helper.read_card_locked ~lock ~run card in
  (probe, Partition_mode.(to_api (of_observations (axes probe))))
  |> Alcotest.check reading "read, after the repair" partitioned

(* The start's card read leaves out a GPU whose PCI record is gone, rather
   than fail on it, and still reads the others *)
let a_gpu_whose_pci_record_is_gone_is_not_read () =
  let __context = Test_common.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let gone = gpu ~__context ~host "0000:27:00.0" in
  let kept = gpu ~__context ~host "0000:41:00.0" in
  Db.PCI.destroy ~__context ~self:(Db.PGPU.get_PCI ~__context ~self:gone) ;
  let asked = ref [] in
  let read_card bdf =
    asked := bdf :: !asked ;
    failwith "not read"
  in
  let (_ : API.ref_PGPU list) =
    Gpu_partition_helper.read_cards_at_start ~__context ~host ~read_card
  in
  Alcotest.(check (pair (list string) (list string)))
    "GPUs read; partition modes"
    (["0000:41:00.0"], ["not_checked"; "unknown"])
    (!asked, partition_modes ~__context [gone; kept])

(* A start-up read of three GPUs bound to nvidia, the middle one failing, beside
   GPUs it must not ask *)
let read_at_start () =
  let __context = Test_common.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let cards = List.map (gpu ~__context ~host) nvidia_bdfs in
  let others =
    [
      gpu ~__context ~host ~vendor_id:"1002" "0000:3b:00.0"
    ; gpu ~__context ~host ~driver_name:"pciback" "0000:3c:00.0"
    ; gpu ~__context ~host:(Ref.make ()) "0000:3d:00.0"
    ]
  in
  let modes = partition_modes ~__context in
  (* The GPU in the middle has no answer, so its read raises *)
  let answers =
    [
      ( "--id=0000:27:00.0"
      , {
          (with_mig (mig_mode Disabled Enabled) none_carved) with
          device= Value (device "0000:27:00.0")
        }
      )
    ; ("--id=" ^ card, partitions)
    ]
  in
  let asked = ref [] in
  let answered = ref 0 in
  let written = ref [] in
  let run args =
    let read = List.filter (( <> ) "disabled") (modes cards) in
    written := (List.length !written, List.length read) :: !written ;
    asked := args :: !asked ;
    let answer =
      List.assoc (List.find (String.starts_with ~prefix:"--id=") args) answers
    in
    incr answered ;
    Ok {exit= Some 0; stdout= lines [answer]}
  in
  let (_ : API.ref_PGPU list) =
    Gpu_partition_helper.(
      read_cards_at_start ~__context ~host
        ~read_card:(read_card ~run ~lock_args:no_lock_args)
    )
  in
  let asked = List.sort (List.compare String.compare) !asked in
  (List.rev !written, asked, modes cards, modes others)

let each_card_keeps_its_stored_mode_until_its_answer_is_written () =
  let written, _, _, _ = read_at_start () in
  Alcotest.(check (list (pair int int)))
    "before each read, only the cards already read have changed"
    (List.map (fun (reads, _) -> (reads, reads)) written)
    written

let only_this_hosts_gpus_bound_to_nvidia_are_asked () =
  let _, asked, _, _ = read_at_start () in
  Alcotest.(check (list (list string)))
    "the helper's arguments for each card"
    (List.map
       (fun bdf ->
         [
           "mig"
         ; "--id=" ^ bdf
         ; "--geometry"
         ; Printf.sprintf "--schema=%d" (fst Wire.schema_version)
         ; "--page-size=65536"
         ; "--page-encodings=identity"
         ; "--lock-timeout=0"
         ]
       )
       nvidia_bdfs
    )
    asked

let a_failed_read_costs_only_its_card () =
  let _, _, modes, _ = read_at_start () in
  Alcotest.(check (list string))
    "the cards' partition modes"
    ["enable_on_reboot"; "unknown"; "enabled"]
    modes

let this_hosts_gpus_not_asked_read_not_checked () =
  let _, _, _, modes = read_at_start () in
  Alcotest.(check (list string))
    "the other GPUs' partition modes"
    ["not_checked"; "not_checked"; "disabled"]
    modes

(* GPUs bound to nvidia, by default divided, not divided and pending division,
   read with every read answering [reply] *)
let read_failing ?(stored = [`enabled; `disabled; `enable_on_reboot]) reply =
  let __context = Test_common.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let cards =
    List.map2
      (fun pci_id partition_mode -> gpu ~__context ~host ~partition_mode pci_id)
      nvidia_bdfs stored
  in
  let asked = ref 0 in
  let run _ = incr asked ; reply in
  let (_ : API.ref_PGPU list) =
    Gpu_partition_helper.(
      read_cards_at_start ~__context ~host
        ~read_card:(read_card ~run ~lock_args:no_lock_args)
    )
  in
  (!asked, partition_modes ~__context cards)

let every_read_fails name reason asked =
  Alcotest.test_case name `Quick @@ fun () ->
  Alcotest.(check (pair int (list string)))
    "GPUs asked, partition modes"
    (asked, ["possibly_enabled"; "unknown"; "possibly_enabled"])
    (read_failing (Error reason))

(* The first GPU asked reads as divided; which GPU is first is not fixed *)
let a_reason_of_the_host_does_not_copy_the_first_gpus_mode () =
  let too_old =
    with_probe ~reason:(Value (Known Library_too_old)) (Known Unreadable)
  in
  let reply = Ok {exit= Some 69; stdout= lines [too_old partitions]} in
  let asked, modes =
    read_failing ~stored:[`disabled; `disabled; `disabled] reply
  in
  Alcotest.(check (pair int (list string)))
    "GPUs asked, partition modes in any order"
    (1, ["enabled"; "unknown"; "unknown"])
    (asked, List.sort String.compare modes)

(* A GPU's rows come from the same answer as its partition mode *)
let the_start_up_read_records_the_partitions_it_reads () =
  let __context = Test_common.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let self = gpu ~__context ~host card in
  Db.PGPU.set_partition_mode_intent ~__context ~self ~value:`enabled ;
  let run _ = Ok {exit= Some 0; stdout= lines [partitions]} in
  let (_ : API.ref_PGPU list) =
    Gpu_partition_helper.(
      read_cards_at_start ~__context ~host
        ~read_card:(read_card ~run ~lock_args:no_lock_args)
    )
  in
  Db.PGPU.get_partitions ~__context ~self
  |> List.map (fun self -> Db.GPU_partition.get_profile ~__context ~self)
  |> Alcotest.(check (list string)) "the GPU's rows" ["MIG 1g.24gb"]

(* Three GPUs, the middle one stored as divided: its read finds the GPU lock
   busy, the others answer *)
let a_read_refused_at_the_lock_wait_writes_nothing_and_is_reported () =
  let __context = Test_common.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let cards =
    List.map2
      (fun pci_id partition_mode -> gpu ~__context ~host ~partition_mode pci_id)
      nvidia_bdfs
      [`disabled; `enabled; `disabled]
  in
  let busy = List.nth nvidia_bdfs 1 in
  let run args =
    if List.mem ("--id=" ^ busy) args then
      Ok {exit= Some 75; stdout= lines [failed (Known Lock_timeout)]}
    else
      Ok {exit= Some 0; stdout= lines [none_carved]}
  in
  let unread =
    Gpu_partition_helper.(
      read_cards_at_start ~__context ~host
        ~read_card:(read_card ~run ~lock_args:no_lock_args)
    )
  in
  let middle = List.nth cards 1 in
  Alcotest.(check (pair (list bool) string))
    "the GPU not read is the middle one; its partition mode" ([true], "enabled")
    ( List.map (( = ) middle) unread
    , Db.PGPU.get_partition_mode ~__context ~self:middle
      |> API.partition_mode_to_string
    )

(* One GPU of the host, bound to nvidia, asking [request] and holding [rows]
   partition rows, read once with the helper answering [reply]. The alerts sent
   are collected instead of sent *)
let read_asking ?(rows = 0) ~request reply f =
  let __context = Test_common.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let self = gpu ~__context ~host card in
  Db.PGPU.set_partition_mode_intent ~__context ~self ~value:request ;
  for _ = 1 to rows do
    let (_ : API.ref_GPU_partition) =
      Test_common.make_gpu_partition ~__context ~pGPU:self ()
    in
    ()
  done ;
  let sent = ref [] in
  let send ~msg:(name, _) ~cls:_ ~obj_uuid:_ ~body =
    sent := (name, body) :: !sent
  in
  let read ?(answer = reply) () =
    let run _ = Ok {exit= Some 0; stdout= lines [answer]} in
    Gpu_partition_helper.(
      read_cards_at_start ~__context ~host
        ~read_card:(read_card ~run ~lock_args:no_lock_args)
    )
  in
  let saved = !Gpu_partition_helper.send_alert in
  Gpu_partition_helper.send_alert := send ;
  Fun.protect
    ~finally:(fun () -> Gpu_partition_helper.send_alert := saved)
    (fun () -> f ~__context ~self ~read ~sent)

let profiles_of ~__context self =
  Db.PGPU.get_partitions ~__context ~self
  |> List.map (fun self -> Db.GPU_partition.get_profile ~__context ~self)

let states_of ~__context self =
  Db.PGPU.get_partitions ~__context ~self
  |> List.map (fun self ->
      API.gpu_partition_state_to_string
        (Db.GPU_partition.get_state ~__context ~self)
  )

let read_once ~request ?rows reply f =
  read_asking ?rows ~request reply (fun ~__context ~self ~read ~sent ->
      let (_ : API.ref_PGPU list) = read () in
      f ~__context ~self ~sent:!sent
  )

(* Planted fault: [new_rows_for] gives [`Record] for [`disabled] *)
let a_read_of_a_card_whose_request_is_disabled_records_no_hand_made_partition ()
    =
  read_once ~request:`disabled partitions (fun ~__context ~self ~sent:_ ->
      Alcotest.(check (list string))
        "the GPU's rows" []
        (profiles_of ~__context self)
  )

(* Planted fault: [new_rows_for] gives [`Record] for [`inherited] whatever the
   card's rows, as the read did before it looked at the request *)
let a_read_of_an_inherited_card_with_no_rows_records_no_hand_made_partition () =
  read_once ~request:`inherited partitions (fun ~__context ~self ~sent:_ ->
      Alcotest.(check (list string))
        "the GPU's rows" []
        (profiles_of ~__context self)
  )

(* Planted fault: [apply_manual] returns before its state updates when it is
   asked to withhold, so that the existing row stays present *)
let a_read_still_marks_the_existing_rows_of_a_card_whose_request_is_disabled ()
    =
  read_once ~request:`disabled ~rows:1 none_carved
    (fun ~__context ~self ~sent:_ ->
      Alcotest.(check (list string))
        "the row's state" ["pending"]
        (states_of ~__context self)
  )

(* Planted fault: [tell_not_recorded] sends at every read, without comparing
   with what it told before *)
let a_withheld_partition_is_told_once_in_a_message () =
  read_asking ~request:`disabled partitions
  @@ fun ~__context ~self ~read ~sent ->
  let (_ : API.ref_PGPU list) = read () in
  let (_ : API.ref_PGPU list) = read () in
  let uuid = Db.PGPU.get_uuid ~__context ~self in
  Alcotest.(check (list (pair string bool)))
    "the messages sent, and whether each names the GPU's xe key"
    [(fst Api_messages.gpu_partitions_not_recorded, true)]
    (List.map
       (fun (name, body) ->
         ( name
         , String.starts_with
             ~prefix:
               (Printf.sprintf
                  "GPU %s holds partitions that no GPU partition records" uuid
               )
             body
           && Astring.String.is_infix
                ~affix:
                  (Printf.sprintf
                     "xe pgpu-param-set uuid=%s partition-mode-intent=enabled"
                     uuid
                  )
                body
         )
       )
       !sent
    )

(* The alert sent at a read of a card that shows partitions, under [request] *)
let alert_body ?rows ~request () =
  read_asking ?rows ~request partitions
  @@ fun ~__context:_ ~self:_ ~read ~sent ->
  let (_ : API.ref_PGPU list) = read () in
  match !sent with
  | [(_, body)] ->
      body
  | other ->
      Alcotest.failf "%d alerts were sent, not one" (List.length other)

let names_the_command ?rows ~request intent =
  let body = alert_body ?rows ~request () in
  Astring.String.is_infix
    ~affix:
      (Printf.sprintf "partition-mode-intent=%s"
         (API.partition_mode_intent_to_string intent)
      )
    body

(* Planted fault: [next_step_of] names only [enabled], as it did before *)
let the_alert_for_a_disabled_card_offers_enabled_and_adopted () =
  Alcotest.(check (pair bool bool))
    "the alert names enabled, and adopted" (true, true)
    ( names_the_command ~request:`disabled `enabled
    , names_the_command ~request:`disabled `adopted
    )

(* Planted fault: [next_step_of] offers [adopted] whether or not the GPU holds
   rows. The setter refuses [adopted] for a GPU that holds rows *)
let the_alert_for_a_disabled_card_that_holds_rows_offers_enabled_not_adopted ()
    =
  Alcotest.(check (pair bool bool))
    "the alert names enabled, and not adopted" (true, false)
    ( names_the_command ~rows:1 ~request:`disabled `enabled
    , names_the_command ~rows:1 ~request:`disabled `adopted
    )

(* Planted fault: [next_step_of] names only [enabled] for [`inherited] *)
let the_alert_for_an_inherited_card_offers_enabled_and_adopted () =
  Alcotest.(check (pair bool bool))
    "the alert names enabled, and adopted" (true, true)
    ( names_the_command ~request:`inherited `enabled
    , names_the_command ~request:`inherited `adopted
    )

(* Planted fault: [tell_not_recorded] forgets nothing when a read withholds
   none, or when the request changes, so that a later withheld partition is not
   told again *)
let a_changed_request_tells_the_same_partition_again () =
  read_asking ~request:`inherited partitions
  @@ fun ~__context ~self ~read ~sent ->
  let (_ : API.ref_PGPU list) = read () in
  Db.PGPU.set_partition_mode_intent ~__context ~self ~value:`disabled ;
  let (_ : API.ref_PGPU list) = read () in
  Alcotest.(check int) "the messages sent" 2 (List.length !sent)

(* Planted fault: [tell_not_recorded] keeps what it told when a read withholds
   nothing, so that a partition that is withheld again later is not told *)
let a_partition_withheld_again_after_a_read_that_withheld_none_is_told_again ()
    =
  read_asking ~request:`disabled partitions
  @@ fun ~__context:_ ~self:_ ~read ~sent ->
  let (_ : API.ref_PGPU list) = read () in
  let (_ : API.ref_PGPU list) = read ~answer:none_carved () in
  let (_ : API.ref_PGPU list) = read () in
  Alcotest.(check int) "the messages sent" 2 (List.length !sent)

(* Planted fault: [new_rows_for] gives [`Withhold] for [`enabled] *)
let a_read_of_a_card_whose_request_is_enabled_records_its_hand_made_partitions
    () =
  read_once ~request:`enabled partitions (fun ~__context ~self ~sent ->
      Alcotest.(check (pair (list string) int))
        "the GPU's rows, and the messages sent" (["MIG 1g.24gb"], 0)
        (profiles_of ~__context self, List.length sent)
  )

(* Planted fault: the read of an [`inherited] card with no rows is made again
   after the request is set to [`enabled] with [`Withhold], so that the layout
   is never recorded *)
let enabled_on_a_hand_divided_card_keeps_its_partitions () =
  read_asking ~request:`inherited partitions
  @@ fun ~__context ~self ~read ~sent:_ ->
  let (_ : API.ref_PGPU list) = read () in
  let before = profiles_of ~__context self in
  Db.PGPU.set_partition_mode_intent ~__context ~self ~value:`enabled ;
  let (_ : API.ref_PGPU list) = read () in
  Alcotest.(check (pair (list string) (list string)))
    "the rows before and after the request is set to enabled"
    ([], ["MIG 1g.24gb"])
    (before, profiles_of ~__context self)

(* Planted fault: [new_rows_for] gives [`Record] for a GPU that follows
   [adopted], as it did before *)
let a_read_of_a_card_waiting_for_adoption_records_no_row_and_sends_nothing () =
  read_once ~request:`adopted partitions (fun ~__context ~self ~sent ->
      Alcotest.(check (pair (list string) int))
        "the GPU's rows, and the messages sent" ([], 0)
        (profiles_of ~__context self, List.length sent)
  )

(* The GPU's requested and applied run counts, after reading it once with the
   helper answering [reply], from counts [requested] and [applied] *)
let runs_after_a_read ?(requested = 0L) ?(applied = 0L) ~request reply =
  read_asking ~request reply @@ fun ~__context ~self ~read ~sent:_ ->
  Db.PGPU.set_partition_requested ~__context ~self ~value:requested ;
  Db.PGPU.set_partition_applied ~__context ~self ~value:applied ;
  let (_ : API.ref_PGPU list) = read () in
  ( Db.PGPU.get_partition_requested ~__context ~self
  , Db.PGPU.get_partition_applied ~__context ~self
  )

(* Planted fault: [record_probe] withholds the partitions of a GPU waiting for
   adoption and asks for nothing, so that the evaluation that read it does not
   adopt it unless it owed a run already *)
let a_read_of_a_card_waiting_for_adoption_that_shows_partitions_asks_for_a_run
    () =
  Alcotest.(check (list (pair int64 int64)))
    "the requested and applied counts after a read that shows partitions, one \
     that shows none, and one that shows partitions of a GPU owing a run"
    [(1L, 0L); (0L, 0L); (3L, 2L)]
    [
      runs_after_a_read ~request:`adopted partitions
    ; runs_after_a_read ~request:`adopted mig_on_none_carved
    ; runs_after_a_read ~requested:3L ~applied:2L ~request:`adopted partitions
    ]

(* Planted fault: [record_probe] asks for a run for every GPU that shows
   partitions with no row *)
let a_read_of_a_disabled_card_that_shows_partitions_asks_for_no_run () =
  Alcotest.(check (pair int64 int64))
    "the requested and applied counts" (0L, 0L)
    (runs_after_a_read ~request:`disabled partitions)

(* Planted fault: [record_probe] alerts for a GPU that follows [adopted], as for
   one that follows [disabled] *)
let a_read_of_a_card_that_follows_an_adopted_group_records_no_row_and_sends_nothing
    () =
  read_asking ~request:`inherited partitions
  @@ fun ~__context ~self ~read ~sent ->
  let group =
    Test_common.make_gpu_group ~__context ~partition_mode_intent:`adopted ()
  in
  Db.PGPU.set_GPU_group ~__context ~self ~value:group ;
  let (_ : API.ref_PGPU list) = read () in
  Alcotest.(check (pair (list string) int))
    "the GPU's rows, and the messages sent" ([], 0)
    (profiles_of ~__context self, List.length !sent)

let recording_by_request =
  Alcotest.
    [
      test_case
        "a read of a card whose request is disabled records no hand-made \
         partition"
        `Quick
        a_read_of_a_card_whose_request_is_disabled_records_no_hand_made_partition
    ; test_case
        "a read of an inherited card with no rows records no hand-made \
         partition"
        `Quick
        a_read_of_an_inherited_card_with_no_rows_records_no_hand_made_partition
    ; test_case
        "a read still marks the existing rows of a card whose request is \
         disabled"
        `Quick
        a_read_still_marks_the_existing_rows_of_a_card_whose_request_is_disabled
    ; test_case "a withheld partition is told once in a message" `Quick
        a_withheld_partition_is_told_once_in_a_message
    ; test_case "the alert for a disabled card offers enabled and adopted"
        `Quick the_alert_for_a_disabled_card_offers_enabled_and_adopted
    ; test_case
        "the alert for a disabled card that holds rows offers enabled, not \
         adopted"
        `Quick
        the_alert_for_a_disabled_card_that_holds_rows_offers_enabled_not_adopted
    ; test_case "the alert for an inherited card offers enabled and adopted"
        `Quick the_alert_for_an_inherited_card_offers_enabled_and_adopted
    ; test_case "a changed request tells the same partition again" `Quick
        a_changed_request_tells_the_same_partition_again
    ; test_case
        "a partition withheld again after a read that withheld none is told \
         again"
        `Quick
        a_partition_withheld_again_after_a_read_that_withheld_none_is_told_again
    ; test_case
        "a read of a card whose request is enabled records its hand-made \
         partitions"
        `Quick
        a_read_of_a_card_whose_request_is_enabled_records_its_hand_made_partitions
    ; test_case "enabled on a hand-divided card keeps its partitions" `Quick
        enabled_on_a_hand_divided_card_keeps_its_partitions
    ; test_case
        "a read of a card waiting for adoption records no row and sends nothing"
        `Quick
        a_read_of_a_card_waiting_for_adoption_records_no_row_and_sends_nothing
    ; test_case
        "a read of a card waiting for adoption that shows partitions asks for \
         a run"
        `Quick
        a_read_of_a_card_waiting_for_adoption_that_shows_partitions_asks_for_a_run
    ; test_case
        "a read of a disabled card that shows partitions asks for no run" `Quick
        a_read_of_a_disabled_card_that_shows_partitions_asks_for_no_run
    ; test_case
        "a read of a card that follows an adopted group records no row and \
         sends nothing"
        `Quick
        a_read_of_a_card_that_follows_an_adopted_group_records_no_row_and_sends_nothing
    ]

let starting_up =
  Alcotest.
    [
      test_case "a helper that cannot run is not started" `Quick
        a_helper_that_cannot_run_is_not_started
    ; test_case "a locked read repairs a lock the helper found unsafe" `Quick
        a_locked_read_repairs_an_unsafe_lock
    ; test_case "a GPU whose PCI record is gone is not read" `Quick
        a_gpu_whose_pci_record_is_gone_is_not_read
    ; test_case "each card keeps its stored mode until its answer is written"
        `Quick each_card_keeps_its_stored_mode_until_its_answer_is_written
    ; test_case "a read refused at its lock wait writes nothing and is reported"
        `Quick a_read_refused_at_the_lock_wait_writes_nothing_and_is_reported
    ; test_case "only this host's GPUs bound to nvidia are asked" `Quick
        only_this_hosts_gpus_bound_to_nvidia_are_asked
    ; test_case "a failed read costs only its card" `Quick
        a_failed_read_costs_only_its_card
    ; test_case
        "this host's GPUs not asked read not_checked, another host's GPU is \
         untouched"
        `Quick this_hosts_gpus_not_asked_read_not_checked
    ; every_read_fails
        "helper absent, a reason of the host: only the first GPU asked, the \
         GPUs that may be divided read possibly_enabled"
        Helper_absent 1
    ; every_read_fails
        "helper timeout, a reason of one GPU: every GPU asked, the GPUs that \
         may be divided read possibly_enabled"
        Caller_timeout 3
    ; test_case
        "library too old, a reason of the host: the GPUs not asked do not take \
         the first GPU's mode"
        `Quick a_reason_of_the_host_does_not_copy_the_first_gpus_mode
    ; test_case "the start-up read records the partitions it reads" `Quick
        the_start_up_read_records_the_partitions_it_reads
    ]

let asking_no_section_adds_no_sections_argument () =
  helper_args (request ~page_size:4096 card)
  |> List.filter (String.starts_with ~prefix:"--sections")
  |> Alcotest.(check (list string)) "the --sections arguments" []

let asking_creatable_adds_its_name_last () =
  let creatable = Wire.Sections.(token Creatable) in
  let args =
    helper_args (with_sections [creatable] (request ~page_size:4096 card))
  in
  Alcotest.(check (option string))
    "the last argument"
    (Some ("--sections=" ^ (creatable :> string)))
    (List.nth_opt (List.rev args) 0)

let asking =
  Alcotest.
    [
      test_case "asking for no section adds no --sections argument" `Quick
        asking_no_section_adds_no_sections_argument
    ; test_case
        "asking for the creatable section adds its name last, in --sections"
        `Quick asking_creatable_adds_its_name_last
    ]

(* The question for the GPU at bdf that asks for the creatable section *)
let creatable_request bdf =
  with_sections [Wire.Sections.(token Creatable)] (request ~page_size:4096 bdf)

let creatable_type type_id = Wire.Creatable.make_vgpu_type ~type_id ()

let listed ids = Wire.Creatable.Listed (List.map creatable_type ids)

(* GPU instance gi_id's ok entry, with these vGPU type ids *)
let ok_entry ~gi_id ids =
  Wire.Creatable.make_entry ~gi_id ~status:(Known Wire.Section_status.Ok)
    ~kind:Null ~library_call:Null
    ~vgpu_types:(Value (List.map creatable_type ids))
    ()

(* Page 1 with an ok creatable section of these entries *)
let with_creatable entries =
  let section =
    Wire.Creatable.make ~status:(Known Wire.Section_status.Ok) ~kind:Null
      ~gpu_instances:(Value entries) ()
  in
  with_data (fun d -> {d with Probe.creatable= Some section})

(* An item of the creatable list that is not an entry *)
let not_an_entry = Rpc.Int 1L

(* A page's members with these items as its slice of the creatable list, as a
   page after the first holds them; on page 1, a section without its status,
   which cannot be read. Passed to edit_members, which applies it after
   after_the_first, which would drop them *)
let with_creatable_slice items members =
  match List.assoc_opt "data" members with
  | Some (Rpc.Dict data) ->
      let section = Rpc.Dict [("gpu_instances", Rpc.Enum items)] in
      ("data", Rpc.Dict (("creatable", section) :: data))
      :: List.remove_assoc "data" members
  | Some _ | None ->
      Alcotest.fail "a page without its data"

let holding items = edit_members (with_creatable_slice items)

(* Written pages, as the helper prints them *)
let lines_of pages = String.concat "" (List.map (fun p -> p ^ "\n") pages)

(* The reply decoded from these written pages, by default for a run that
   asked for the creatable section *)
let decoded ?(request = creatable_request card) pages =
  decode request (Ok {exit= Some 0; stdout= lines_of pages})

(* Each GPU instance's creatable vGPU types, as a failing check prints them *)
let creatable_view : Wire.Creatable.view option Alcotest.testable =
  let print v =
    Rpcmarshal.marshal Wire.Creatable.typ_of_view v |> Jsonrpc.to_string
  in
  Alcotest.(option (testable (Fmt.of_to_string print) ( = )))

(* One read per GPU instance, with no entry left unmatched *)
let per_gi reads =
  Some Wire.Creatable.{per_gi= reads; unmatched= First_met.of_list Fun.id []}

let creatable_reads name ?request pages expected =
  Alcotest.test_case name `Quick @@ fun () ->
  ask Creatable (decoded ?request pages)
  |> Alcotest.check creatable_view "creatable vGPU types" expected

let reads_case_and_creatable name pages expected =
  Alcotest.test_case name `Quick @@ fun () ->
  let reply = decoded pages in
  let probe = ask Mode reply in
  ( (probe, Partition_mode.(to_api (of_observations (axes probe))))
  , ask Creatable reply
  )
  |> Alcotest.(check (pair reading creatable_view))
       "case, partition mode and creatable vGPU types" expected

(* Fault: the mode view reads the catalogue's member, so a catalogue that
   cannot be decoded makes the mode unreadable. A page whose [profiles]
   member is not a list costs only the catalogue *)
let a_faulty_profiles_costs_only_the_catalogue_not_the_mode_read () =
  let page =
    edit_members
      (fun members ->
        match List.assoc_opt "data" members with
        | Some data ->
            ("data", replaced ["geometry"; "profiles"] (Rpc.Int 1L) data)
            :: List.remove_assoc "data" members
        | None ->
            Alcotest.fail "a page without its data"
      )
      partitions
  in
  let reply = decoded [page] in
  Alcotest.(check bool)
    "the catalogue is not read" true
    (Option.is_none (ask Catalogue reply)) ;
  Alcotest.check reading "the mode is still read" partitioned
    (let probe = ask Mode reply in
     (probe, Partition_mode.(to_api (of_observations (axes probe))))
    )

(* A page's members with these items as its slice of the geometry's
   type_profiles, replacing what the page holds. Passed to edit_members,
   which applies it after after_the_first, which would drop them *)
let with_type_profiles_slice items members =
  let in_geometry = function
    | Rpc.Dict geometry ->
        Rpc.Dict
          (("type_profiles", Rpc.Enum items)
          :: List.remove_assoc "type_profiles" geometry
          )
    | rpc ->
        rpc
  in
  match List.assoc_opt "data" members with
  | Some (Rpc.Dict data) ->
      let geometry =
        Option.value ~default:(Rpc.Dict []) (List.assoc_opt "geometry" data)
      in
      ( "data"
      , Rpc.Dict
          (("geometry", in_geometry geometry)
          :: List.remove_assoc "geometry" data
          )
      )
      :: List.remove_assoc "data" members
  | Some _ | None ->
      Alcotest.fail "a page without its data"

let profile_entry id =
  Rpc.Dict [("type_id", Rpc.Int 1561L); ("gi_profile_id", id)]

(* A start-up read whose GPU's reply carries a vGPU type's profile id writes
   it to the type that the reply names by its type id. Planted fault:
   read_cards not recording the profiles of a good read *)
let a_read_records_the_profile_ids_of_the_types () =
  let __context = Test_common.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let (_ : API.ref_PGPU) = gpu ~__context ~host card in
  let self =
    Test_common.make_vgpu_type ~__context
      ~internal_config:[("type_id", "1561")]
      ~partition_profile_id:(-1L) ()
  in
  let reply =
    edit_members
      (with_type_profiles_slice [profile_entry (Rpc.Int 47L)])
      partitions
  in
  let run _ = Ok {exit= Some 0; stdout= reply ^ "\n"} in
  let (_ : API.ref_PGPU list) =
    Gpu_partition_helper.(
      read_cards_at_start ~__context ~host
        ~read_card:(read_card ~run ~lock_args:no_lock_args)
    )
  in
  Alcotest.check Alcotest.int64 "the type's profile id after the start's read"
    47L
    (Db.VGPU_type.get_partition_profile_id ~__context ~self)

(* The case and the vGPU types' profile ids that a reply of these pages gives *)
let reads_case_and_type_profiles name pages expected =
  Alcotest.test_case name `Quick @@ fun () ->
  let reply = decoded pages in
  let probe = ask Mode reply in
  ( (probe, Partition_mode.(to_api (of_observations (axes probe))))
  , List.map
      (fun (tp : Wire.Geometry.type_profile) ->
        ( tp.type_id
        , match tp.gi_profile_id with Value id -> Some id | Null -> None
        )
      )
      (ask Type_profiles reply)
  )
  |> Alcotest.(check (pair reading (list (pair int (option int)))))
       "case, partition mode and the vGPU types' profile ids" expected

let a_decoded_reply_records_its_request () =
  let {bdf; page_size; sections; _} = (decoded [written partitions]).request in
  (bdf, page_size, (sections : Wire.Section_token.t list :> string list))
  |> Alcotest.(check (triple string int (list string)))
       "the request recorded"
       (card, 4096, ["creatable"])

let answering =
  [
    creatable_reads
      "a reply that asked for creatable gives each GPU instance its list"
      [written (with_creatable [ok_entry ~gi_id:1 [10; 11]] partitions)]
      (per_gi [(1, listed [10; 11])])
  ; creatable_reads "a creatable entry continued on page 2 reads as one list"
      [
        written
          (page ~count:2 1 (with_creatable [ok_entry ~gi_id:1 [10]] partitions))
      ; holding
          [Jsonrpc.of_string {|{"gi_id": 1, "vgpu_types": [{"type_id": 11}]}|}]
          (page ~count:2 2 later_page)
      ]
      (per_gi [(1, listed [10; 11])])
  ; reads_case_and_creatable
      "a creatable section that cannot be read costs only the creatable \
       answer: the case is still read"
      [holding [not_an_entry] partitions]
      (partitioned, per_gi [(1, Wire.Creatable.(Not_read Section_malformed))])
  ; reads_case_and_creatable
      "a later page's creatable slice that cannot be read costs only the \
       creatable answer"
      [
        written
          (page ~count:2 1 (with_creatable [ok_entry ~gi_id:1 [10]] partitions))
      ; holding [not_an_entry] (page ~count:2 2 later_page)
      ]
      (partitioned, per_gi [(1, Wire.Creatable.(Not_read Section_malformed))])
  ; (* Planted fault: the profiles bound with let*, so that one bad entry
       makes the page, and the case with it, unreadable *)
    reads_case_and_type_profiles
      "a bad type_profiles entry costs only the profiles, not the read"
      [
        edit_members
          (with_type_profiles_slice [profile_entry (Rpc.String "47")])
          partitions
      ]
      (partitioned, [])
  ; (* Planted fault: only the first page's profiles taken *)
    reads_case_and_type_profiles
      "the profiles of page 2 are added to those of page 1"
      [
        edit_members
          (with_type_profiles_slice [profile_entry (Rpc.Int 47L)])
          (page ~count:2 1 partitions)
      ; edit_members
          (with_type_profiles_slice
             [
               Rpc.Dict
                 [("type_id", Rpc.Int 1562L); ("gi_profile_id", Rpc.Int 48L)]
             ]
          )
          (page ~count:2 2 later_page)
      ]
      (partitioned, [(1561, Some 47); (1562, Some 48)])
  ; Alcotest.test_case "a read records the profile ids of the types" `Quick
      a_read_records_the_profile_ids_of_the_types
  ; (* A request for another GPU, so the case is not read *)
    creatable_reads "a reply whose case is not read carries no pages"
      ~request:(creatable_request "0000:27:00.0")
      [written (with_creatable [ok_entry ~gi_id:1 [10]] partitions)]
      None
  ; creatable_reads "the GPU instances of every page are read in page order"
      [
        written
          (page ~count:2 1
             (with_creatable
                [ok_entry ~gi_id:2 [20]; ok_entry ~gi_id:1 [10]]
                partitions
             )
          )
      ; written
          (page ~count:2 2
             (with_geometry Wire.Geometry.Profiles_status.Ok
                (Value [{gpu_instance with gi_id= 2}])
                partitions
             )
          )
      ]
      (per_gi [(1, listed [10]); (2, listed [20])])
  ; creatable_reads
      "a reply that did not ask reads not asked for every GPU instance, even \
       with a section"
      ~request:(request ~page_size:4096 card)
      [written (with_creatable [ok_entry ~gi_id:1 [10]] partitions)]
      (per_gi [(1, Wire.Creatable.(Not_read Not_asked))])
  ; (* A run that does not ask, as xapi's own read at start, with a section
       that cannot be read on every page of one of the cases above *)
    reads_output "the creatable field changes no reading of the mode"
      (lines_of
         (List.map (holding [not_an_entry]) (pages ~count:4 [1; 2; 3; 4]))
      )
      partitioned
  ; Alcotest.test_case
      "a faulty profiles costs only the catalogue, not the mode read" `Quick
      a_faulty_profiles_costs_only_the_catalogue_not_the_mode_read
  ; Alcotest.test_case "a decoded reply records the request it was decoded with"
      `Quick a_decoded_reply_records_its_request
  ; (* A run that asked, from a helper that does not write the section *)
    creatable_reads
      "ask Creatable reads the sections of the request the reply records"
      [written partitions]
      (per_gi [(1, Wire.Creatable.(Not_read Section_absent))])
  ]

(* An observation's state, a start or a refusal, and the reason that its reply
   gives for a GPU that could not be read *)
let summary (seen : (unit, unit) Gpu_partition_helper.observation) =
  ( Result.fold
      ~ok:(function
        | Gpu.Gpu_partition_order.Holding _ ->
            "a holding start"
        | Gpu.Gpu_partition_order.(Vfs_disabled _ | Vfs_enabled _) ->
            "a start"
        )
      ~error:Gpu.Gpu_partition_order.string_of_refusal seen.state
  , match seen.reply.probe with
    | Unreadable {reason; _} ->
        string_of_reason reason
    | Partitions _ | None_carved _ | Not_applicable ->
        ""
  )

let ok_or_fail = function
  | Ok observation ->
      observation
  | Error why ->
      Alcotest.fail why

(* The observation of the GPU at [card] with [vfs] VFs, whose helper writes
   [replies] *)
let observed ?(exit = 0) ?num_vfs ~vfs replies =
  ok_or_fail
  @@ Gpu_partition_helper.observe_card
       ~num_vfs:(Option.value num_vfs ~default:(fun _ -> Ok vfs))
       ~read_card:(fun bdf ->
         decode
           (request ~page_size:4096 bdf)
           (Ok {exit= Some exit; stdout= lines replies})
       )
       (Xcp_pci.address_of_string card)

let observes name ?exit ~vfs replies expected =
  Alcotest.test_case name `Quick @@ fun () ->
  observed ?exit ~vfs replies
  |> summary
  |> Alcotest.(check (pair string string)) "state, reason" expected

let a_vf_count_that_cannot_be_read_is_an_error_before_the_gpu_is_read () =
  match
    Gpu_partition_helper.observe_card
      ~num_vfs:(fun _ -> Error "unreadable")
      ~read_card:(fun _ -> Alcotest.fail "the GPU was read")
      (Xcp_pci.address_of_string card)
  with
  | Ok (_ : (unit, unit) Gpu_partition_helper.observation) ->
      Alcotest.fail "the GPU was observed"
  | Error why ->
      Alcotest.(check string) "text" "the GPU could not be read: unreadable" why

let a_vf_count_that_cannot_be_read_the_second_time_is_an_error () =
  let counts = ref [Ok (Some 0); Error "unreadable again"] in
  let num_vfs _ =
    match !counts with
    | count :: rest ->
        counts := rest ;
        count
    | [] ->
        Alcotest.fail "the VF count was read a third time"
  in
  match
    Gpu_partition_helper.observe_card ~num_vfs
      ~read_card:(fun bdf ->
        decode
          (request ~page_size:4096 bdf)
          (Ok {exit= Some 0; stdout= lines [none_carved]})
      )
      (Xcp_pci.address_of_string card)
  with
  | Ok (_ : (unit, unit) Gpu_partition_helper.observation) ->
      Alcotest.fail "the GPU was observed"
  | Error why ->
      Alcotest.(check string)
        "text" "the GPU could not be read: unreadable again" why

let a_vf_count_that_changes_between_the_reads_is_a_contradiction () =
  let counts = ref [Some 0; Some 16] in
  let num_vfs _ =
    match !counts with
    | count :: rest ->
        counts := rest ;
        Ok count
    | [] ->
        Alcotest.fail "the VF count was read a third time"
  in
  ok_or_fail
  @@ Gpu_partition_helper.observe_card ~num_vfs
       ~read_card:(fun bdf ->
         decode
           (request ~page_size:4096 bdf)
           (Ok {exit= Some 0; stdout= lines [none_carved]})
       )
       (Xcp_pci.address_of_string card)
  |> summary
  |> Alcotest.(check (pair string string)) "state, reason" ("Contradiction", "")

let observing =
  [
    observes "a GPU with partitions and no VFs holds them" ~vfs:(Some 0)
      [partitions] ("a holding start", "")
  ; observes "a GPU read after a reboot gets a start" ~vfs:(Some 0)
      [none_carved] ("a start", "")
  ; observes "a divided GPU read without VFs or partitions gets a start"
      ~vfs:(Some 0) [mig_on_none_carved] ("a start", "")
  ; observes "a divided GPU whose partitions were not read is refused" ~exit:75
      ~vfs:(Some 16)
      [with_probe ~reason:(Value (Known In_use)) (Known Unreadable) partitions]
      ("Partitions_unreadable", "in_use")
  ; observes "a GPU whose mode was not read is refused, with its reason"
      ~exit:75 ~vfs:(Some 0)
      [failed (Known Lock_timeout)]
      ("Mode_unreadable", "lock_timeout")
  ; Alcotest.test_case
      "a VF count that cannot be read is an error before the GPU is read" `Quick
      a_vf_count_that_cannot_be_read_is_an_error_before_the_gpu_is_read
  ; Alcotest.test_case
      "a VF count that cannot be read the second time is an error" `Quick
      a_vf_count_that_cannot_be_read_the_second_time_is_an_error
  ; Alcotest.test_case
      "a VF count that changes between the reads is a contradiction" `Quick
      a_vf_count_that_changes_between_the_reads_is_a_contradiction
  ]

(* The decision on a read of an [adopted] GPU, as text *)
let adoption_text = function
  | Ok Gpu_partition_helper.Adopt ->
      "adopt"
  | Ok Gpu_partition_helper.Nothing_to_adopt ->
      "nothing to adopt"
  | Ok (Gpu_partition_helper.Unrepresentable _) ->
      "unrepresentable"
  | Error why ->
      "error: " ^ why

let adoption_of ?(rows = []) probe =
  adoption_text (Gpu_partition_helper.adoption_of_probe ~rows probe)

(* The probe of a read that shows partitions *)
let probe_showing_partitions () =
  (observed ~vfs:(Some 16) [partitions]).Gpu_partition_helper.reply.probe

(* Planted fault: the arms for [Partitions] and [None_carved] are swapped *)
let a_read_that_shows_partitions_is_adopted () =
  Alcotest.(check string)
    "the decision" "adopt"
    (adoption_of (probe_showing_partitions ()))

(* Planted fault: the arm for [None_carved] gives [Adopt] *)
let a_read_that_shows_none_adopts_nothing () =
  Alcotest.(check string)
    "the decision for a divided GPU with none" "nothing to adopt"
    (adoption_of (None_carved {mode= Partition_mode.Enabled}))

(* Planted fault: the arm for [Not_applicable] gives [Adopt] *)
let a_read_of_a_gpu_that_cannot_be_divided_adopts_nothing () =
  Alcotest.(check string)
    "the decision for a GPU that cannot be divided" "nothing to adopt"
    (adoption_of Not_applicable)

(* Planted fault: the arm for [Unreadable] gives [Nothing_to_adopt], or drops
   the reason *)
let an_unreadable_read_is_not_adopted () =
  let reason = Xapi Helper_crashed in
  Alcotest.(check string)
    "the decision, with the reason's name"
    ("error: " ^ string_of_reason reason)
    (adoption_of (Unreadable {mode= None; reason}))

(* Adopts the helper's reply [reply] on a GPU asking [request], then runs [f]
   on the GPU *)
let adopting ~request reply f =
  let __context = Test_common.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let self = gpu ~__context ~host card in
  Db.PGPU.set_partition_mode_intent ~__context ~self ~value:request ;
  Gpu_partition_helper.adopt_reply ~__context ~self
    (observed ~vfs:(Some 16) [reply]).Gpu_partition_helper.reply ;
  f ~__context ~self

let request_of ~__context self =
  API.partition_mode_intent_to_string
    (Db.PGPU.get_partition_mode_intent ~__context ~self)

(* Planted fault: the own request is not set, or the rows are not recorded *)
let an_adopted_gpu_that_shows_partitions_turns_enabled_with_its_rows () =
  adopting ~request:`adopted partitions @@ fun ~__context ~self ->
  Alcotest.(check (pair string (list string)))
    "the request, and the rows"
    ("enabled", ["MIG 1g.24gb"])
    (request_of ~__context self, profiles_of ~__context self)

(* Planted fault: the own request is set to [enabled] in every arm *)
let an_adopted_gpu_that_shows_no_partitions_stays_adopted () =
  adopting ~request:`adopted none_carved @@ fun ~__context ~self ->
  Alcotest.(check (pair string (list string)))
    "the request, and the rows" ("adopted", [])
    (request_of ~__context self, profiles_of ~__context self)

(* Planted fault: an [Error] decision sets the own request to [enabled] *)
let an_adopted_gpu_that_cannot_be_read_stays_adopted () =
  adopting ~request:`adopted (failed (Known Lock_timeout))
  @@ fun ~__context ~self ->
  Alcotest.(check (pair string (list string)))
    "the request, and the rows" ("adopted", [])
    (request_of ~__context self, profiles_of ~__context self)

(* Planted fault: [adopt_read] adopts whatever reply it is given, whatever the
   state of the read *)
let an_adopted_gpu_whose_read_state_is_refused_stays_adopted () =
  let __context = Test_common.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let self = gpu ~__context ~host card in
  Db.PGPU.set_partition_mode_intent ~__context ~self ~value:`adopted ;
  let counts = ref [Some 0; Some 16] in
  let num_vfs _ =
    match !counts with
    | count :: rest ->
        counts := rest ;
        Ok count
    | [] ->
        Alcotest.fail "the VF count was read a third time"
  in
  let observation = observed ~num_vfs ~vfs:None [partitions] in
  Alcotest.(check bool)
    "the read shows partitions, in a refused state" true
    (Result.is_error observation.Gpu_partition_helper.state) ;
  Gpu_partition_helper.adopt_read ~__context ~self (Ok observation) ;
  Alcotest.(check (pair string (list string)))
    "the request, and the rows" ("adopted", [])
    (request_of ~__context self, profiles_of ~__context self)

(* A GPU instance of profile 35, two slices wide from [start] *)
let wide_instance ~gi_id ~start =
  {
    gpu_instance with
    gi_id
  ; profile_id= 35
  ; profile_name= "MIG 2g.48gb"
  ; placement= {start; size= 2}
  }

(* A reply that shows the 1g partition at 0 and a 2g partition over it, as no
   card makes: the helper reports them, and the decoder does not refuse them *)
let overlapping =
  reply ~mig_mode:(mig_mode Enabled Enabled)
    ~geometry:
      (geometry Wire.Geometry.Profiles_status.Ok
         (Value [gpu_instance; wide_instance ~gi_id:2 ~start:0])
      )
    (Known Partitions)

(* A reply that shows the 1g partition at 0 and a 2g partition at 2 *)
let side_by_side =
  reply ~mig_mode:(mig_mode Enabled Enabled)
    ~geometry:
      (geometry Wire.Geometry.Profiles_status.Ok
         (Value [gpu_instance; wide_instance ~gi_id:2 ~start:2])
      )
    (Known Partitions)

let probe_of reply =
  (observed ~vfs:(Some 16) [reply]).Gpu_partition_helper.reply.probe

(* Planted fault: [adoption_of_probe] adopts every read that shows partitions,
   as it did before *)
let a_read_whose_partitions_overlap_cannot_be_adopted () =
  Alcotest.(check (pair string string))
    "the decisions for overlapping partitions, and for partitions side by side"
    ("unrepresentable", "adopt")
    (adoption_of (probe_of overlapping), adoption_of (probe_of side_by_side))

(* Planted fault: [adoption_of_probe] ignores its rows *)
let a_read_whose_partition_overlaps_a_row_cannot_be_adopted () =
  let __context = Test_common.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let pGPU = gpu ~__context ~host card in
  let (_ : API.ref_GPU_partition) =
    Test_common.make_gpu_partition ~__context ~pGPU ~profile:"MIG 2g.48gb"
      ~placement_start:0L ~placement_size:2L ()
  in
  let rows = Xapi_gpu_partition_reconcile.rows_of ~__context ~self:pGPU in
  Alcotest.(check string)
    "the decision" "unrepresentable"
    (adoption_of ~rows (probe_showing_partitions ()))

(* Planted fault: [adoption_of_probe] answers [Unrepresentable] whenever rows
   are given *)
let only_a_read_that_shows_partitions_can_be_unrepresentable () =
  let __context = Test_common.make_test_database () in
  let host = Helpers.get_localhost ~__context in
  let pGPU = gpu ~__context ~host card in
  let (_ : API.ref_GPU_partition) =
    Test_common.make_gpu_partition ~__context ~pGPU ~profile:"MIG 2g.48gb"
      ~placement_start:0L ~placement_size:2L ()
  in
  let rows = Xapi_gpu_partition_reconcile.rows_of ~__context ~self:pGPU in
  Alcotest.(check (list string))
    "the decisions for none carved, not applicable and unreadable"
    ["nothing to adopt"; "nothing to adopt"; "error: helper_crashed"]
    [
      adoption_of ~rows (None_carved {mode= Partition_mode.Enabled})
    ; adoption_of ~rows Not_applicable
    ; adoption_of ~rows (Unreadable {mode= None; reason= Xapi Helper_crashed})
    ]

(* The messages that [f] sends, collected instead of sent *)
let collecting_messages f =
  let sent = ref [] in
  let send ~msg:(name, _) ~cls:_ ~obj_uuid:_ ~body =
    sent := (name, body) :: !sent
  in
  let saved = !Gpu_partition_helper.send_alert in
  Gpu_partition_helper.send_alert := send ;
  Fun.protect
    ~finally:(fun () -> Gpu_partition_helper.send_alert := saved)
    (fun () -> f sent)

(* Planted fault: the arm for [Unrepresentable] sets the request to [enabled]
   and records the reply, as the arm for [Adopt] does *)
let an_adopted_gpu_whose_layout_cannot_be_recorded_stays_adopted_and_says_so ()
    =
  collecting_messages @@ fun sent ->
  adopting ~request:`adopted overlapping @@ fun ~__context ~self ->
  let uuid = Db.PGPU.get_uuid ~__context ~self in
  Alcotest.(check (triple string (list string) (list (pair string bool))))
    "the request, the rows, and the messages with whether each names the GPU \
     and the partition in the way"
    ("adopted", [], [(fst Api_messages.gpu_partitions_not_adopted, true)])
    ( request_of ~__context self
    , profiles_of ~__context self
    , List.map
        (fun (name, body) ->
          ( name
          , Astring.String.is_prefix
              ~affix:("GPU " ^ uuid ^ " was not adopted")
              body
            && Astring.String.is_infix ~affix:"MIG 2g.48gb" body
          )
        )
        !sent
    )

(* Planted fault: [tell_not_adopted] sends at every read, without comparing
   with what it told before *)
let the_same_unrepresentable_layout_read_twice_sends_one_message () =
  collecting_messages @@ fun sent ->
  adopting ~request:`adopted overlapping @@ fun ~__context ~self ->
  Gpu_partition_helper.adopt_reply ~__context ~self
    (observed ~vfs:(Some 16) [overlapping]).Gpu_partition_helper.reply ;
  Alcotest.(check int) "the messages sent" 1 (List.length !sent)

(* Planted fault: a read that has nothing to adopt does not forget what was
   told, so that the same layout made again is not told again *)
let an_unrepresentable_layout_made_again_is_told_again () =
  collecting_messages @@ fun sent ->
  adopting ~request:`adopted overlapping @@ fun ~__context ~self ->
  let adopt r =
    Gpu_partition_helper.adopt_reply ~__context ~self
      (observed ~vfs:(Some 16) [r]).Gpu_partition_helper.reply
  in
  adopt mig_on_none_carved ;
  adopt overlapping ;
  Alcotest.(check int) "the messages sent" 2 (List.length !sent)

(* A reply that shows the 1g partition with [compute_instances] *)
let partition_with compute_instances =
  reply ~mig_mode:(mig_mode Enabled Enabled)
    ~geometry:
      (geometry Wire.Geometry.Profiles_status.Ok
         (Value [{gpu_instance with compute_instances}])
      )
    (Known Partitions)

let compute_instance ci_id : Wire.Geometry.compute_instance =
  {ci_id; profile_id= 0; placement= {start= ci_id; size= 1}}

(* Planted fault: [adoption_of_probe] does not look at the compute
   instances *)
let a_partition_without_exactly_one_compute_instance_cannot_be_adopted () =
  Alcotest.(check (list string))
    "the decisions for none, one and two compute instances"
    ["unrepresentable"; "adopt"; "unrepresentable"]
    (List.map
       (fun cis -> adoption_of (probe_of (partition_with cis)))
       [[]; [compute_instance 0]; [compute_instance 0; compute_instance 1]]
    )

(* Planted fault: the arm for compute instances names no partition *)
let the_message_for_a_partition_without_a_compute_instance_names_it () =
  collecting_messages @@ fun sent ->
  adopting ~request:`adopted (partition_with []) @@ fun ~__context ~self ->
  Alcotest.(check (pair string (list bool)))
    "the request, and whether each message names the partition and the compute \
     instances"
    ("adopted", [true])
    ( request_of ~__context self
    , List.map
        (fun (_, body) ->
          Astring.String.is_infix ~affix:{|"MIG 1g.24gb" at 0:1|} body
          && Astring.String.is_infix ~affix:"compute instance" body
        )
        !sent
    )

(* Planted fault: [record_probe] forgets nothing that adoption told, so that a
   GPU read under another request and asked for adoption again is refused in
   silence *)
let a_read_under_another_request_forgets_why_adoption_was_refused () =
  read_asking ~request:`adopted overlapping
  @@ fun ~__context ~self ~read ~sent ->
  let adopt () =
    Gpu_partition_helper.adopt_reply ~__context ~self
      (observed ~vfs:(Some 16) [overlapping]).Gpu_partition_helper.reply
  in
  adopt () ;
  Db.PGPU.set_partition_mode_intent ~__context ~self ~value:`enabled ;
  let (_ : API.ref_PGPU list) = read ~answer:mig_on_none_carved () in
  Db.PGPU.set_partition_mode_intent ~__context ~self ~value:`adopted ;
  adopt () ;
  Alcotest.(check (list string))
    "the messages sent"
    [
      fst Api_messages.gpu_partitions_not_adopted
    ; fst Api_messages.gpu_partitions_not_adopted
    ]
    (List.map fst !sent)

(* Planted fault: [adoption_of_probe] does not look at the profile ids *)
let a_partition_whose_profile_id_is_not_given_cannot_be_adopted () =
  Alcotest.(check string)
    "the decision" "unrepresentable"
    (adoption_of
       (probe_of
          (reply ~mig_mode:(mig_mode Enabled Enabled)
             ~geometry:
               (geometry Wire.Geometry.Profiles_status.Ok
                  (Value [{gpu_instance with profile_id= -1}])
               )
             (Known Partitions)
          )
       )
    )

(* The reason that [adoption_of_probe] gives for a read that shows
   [gpu_instances] *)
let reason_for gpu_instances =
  match
    Gpu_partition_helper.adoption_of_probe ~rows:[]
      (probe_of
         (reply ~mig_mode:(mig_mode Enabled Enabled)
            ~geometry:
              (geometry Wire.Geometry.Profiles_status.Ok (Value gpu_instances))
            (Known Partitions)
         )
      )
  with
  | Ok (Unrepresentable why) ->
      why
  | Ok Adopt | Ok Nothing_to_adopt | Error _ ->
      Alcotest.fail "the read was not unrepresentable"

(* Planted fault: the reason names the partitions in the order of the read,
   so that the same layout read in another order is told again *)
let the_reason_names_the_partitions_in_the_same_order_whatever_the_read () =
  let one = {gpu_instance with compute_instances= []} in
  let other = {(wide_instance ~gi_id:2 ~start:2) with compute_instances= []} in
  Alcotest.(check string)
    "the reason for the read's two orders"
    (reason_for [one; other])
    (reason_for [other; one])

(* Planted fault: [adopt_reply] sends no message when it adopts *)
let an_adopted_gpu_is_told_once_with_its_partitions () =
  collecting_messages @@ fun sent ->
  adopting ~request:`adopted side_by_side @@ fun ~__context ~self ->
  let uuid = Db.PGPU.get_uuid ~__context ~self in
  Alcotest.(check (list (pair string bool)))
    "the messages, and whether each names the GPU and both partitions"
    [(fst Api_messages.gpu_partitions_adopted, true)]
    (List.map
       (fun (name, body) ->
         ( name
         , Astring.String.is_prefix ~affix:("GPU " ^ uuid ^ " was adopted") body
           && Astring.String.is_infix ~affix:{|"MIG 1g.24gb" at 0:1|} body
           && Astring.String.is_infix ~affix:{|"MIG 2g.48gb" at 2:2|} body
         )
       )
       !sent
    )

(* Planted fault: [adopt_reply] sends the adoption's message in every arm *)
let a_gpu_that_is_not_adopted_is_not_told_it_was () =
  let adopted_messages reply =
    collecting_messages @@ fun sent ->
    adopting ~request:`adopted reply @@ fun ~__context:_ ~self:_ ->
    List.length
      (List.filter
         (fun (name, _) ->
           String.equal name (fst Api_messages.gpu_partitions_adopted)
         )
         !sent
      )
  in
  Alcotest.(check (list int))
    "the adoption messages for none carved, unreadable and unrepresentable \
     reads"
    [0; 0; 0]
    (List.map adopted_messages
       [mig_on_none_carved; failed (Known Lock_timeout); overlapping]
    )

(* Planted fault: a failure to send the message escapes [adopt_reply] *)
let a_message_that_cannot_be_sent_leaves_the_adoption_done () =
  let saved = !Gpu_partition_helper.send_alert in
  let fail ~msg:_ ~cls:_ ~obj_uuid:_ ~body:_ = failwith "no message" in
  Gpu_partition_helper.send_alert := fail ;
  Fun.protect ~finally:(fun () -> Gpu_partition_helper.send_alert := saved)
  @@ fun () ->
  adopting ~request:`adopted partitions @@ fun ~__context ~self ->
  Alcotest.(check (pair string (list string)))
    "the request, and the rows"
    ("enabled", ["MIG 1g.24gb"])
    (request_of ~__context self, profiles_of ~__context self)

let adoption =
  [
    Alcotest.test_case "a read that shows partitions is adopted" `Quick
      a_read_that_shows_partitions_is_adopted
  ; Alcotest.test_case "a read that shows none adopts nothing" `Quick
      a_read_that_shows_none_adopts_nothing
  ; Alcotest.test_case "a read of a GPU that cannot be divided adopts nothing"
      `Quick a_read_of_a_gpu_that_cannot_be_divided_adopts_nothing
  ; Alcotest.test_case "an unreadable read is not adopted" `Quick
      an_unreadable_read_is_not_adopted
  ; Alcotest.test_case
      "an adopted GPU that shows partitions turns enabled, with its partitions \
       recorded as rows"
      `Quick an_adopted_gpu_that_shows_partitions_turns_enabled_with_its_rows
  ; Alcotest.test_case "an adopted GPU that shows no partitions stays adopted"
      `Quick an_adopted_gpu_that_shows_no_partitions_stays_adopted
  ; Alcotest.test_case "an adopted GPU that cannot be read stays adopted" `Quick
      an_adopted_gpu_that_cannot_be_read_stays_adopted
  ; Alcotest.test_case
      "an adopted GPU whose read state is refused stays adopted" `Quick
      an_adopted_gpu_whose_read_state_is_refused_stays_adopted
  ; Alcotest.test_case "a read whose partitions overlap cannot be adopted"
      `Quick a_read_whose_partitions_overlap_cannot_be_adopted
  ; Alcotest.test_case "a read whose partition overlaps a row cannot be adopted"
      `Quick a_read_whose_partition_overlaps_a_row_cannot_be_adopted
  ; Alcotest.test_case
      "only a read that shows partitions can be unrepresentable" `Quick
      only_a_read_that_shows_partitions_can_be_unrepresentable
  ; Alcotest.test_case
      "an adopted GPU whose layout cannot be recorded stays adopted and says so"
      `Quick
      an_adopted_gpu_whose_layout_cannot_be_recorded_stays_adopted_and_says_so
  ; Alcotest.test_case
      "the same unrepresentable layout read twice sends one message" `Quick
      the_same_unrepresentable_layout_read_twice_sends_one_message
  ; Alcotest.test_case "an unrepresentable layout made again is told again"
      `Quick an_unrepresentable_layout_made_again_is_told_again
  ; Alcotest.test_case
      "a read under another request forgets why adoption was refused" `Quick
      a_read_under_another_request_forgets_why_adoption_was_refused
  ; Alcotest.test_case
      "a partition whose profile id is not given cannot be adopted" `Quick
      a_partition_whose_profile_id_is_not_given_cannot_be_adopted
  ; Alcotest.test_case "an adopted GPU is told once, with its partitions" `Quick
      an_adopted_gpu_is_told_once_with_its_partitions
  ; Alcotest.test_case "a GPU that is not adopted is not told it was" `Quick
      a_gpu_that_is_not_adopted_is_not_told_it_was
  ; Alcotest.test_case "a message that cannot be sent leaves the adoption done"
      `Quick a_message_that_cannot_be_sent_leaves_the_adoption_done
  ; Alcotest.test_case
      "the reason names the partitions in the same order whatever the read"
      `Quick the_reason_names_the_partitions_in_the_same_order_whatever_the_read
  ; Alcotest.test_case
      "a partition without exactly one compute instance cannot be adopted"
      `Quick a_partition_without_exactly_one_compute_instance_cannot_be_adopted
  ; Alcotest.test_case
      "the message for a partition without a compute instance names it" `Quick
      the_message_for_a_partition_without_a_compute_instance_names_it
  ]

(* The helper's version reply and its reply to the command that removes a
   partition, as the helper writes them *)
module Write_wire = Gpumon_interface.Partition_helper.V1_1

let written_by typ r = Rpcmarshal.marshal typ r |> Jsonrpc.to_string

let implementation : Wire.Envelope.implementation =
  {name= "gpu-partition-helper"; version= "1"; backend= Known Nvml}

let library driver_version : Wire.Envelope.nullable_library =
  Value {name= "libnvidia-ml"; version= "13"; driver_version}

let destroy_verb = "mig --destroy-instance"

let version_reply ?(verbs = [destroy_verb]) ?max_duration_ms
    ?(status = Wire.Version.Verb_status.Supported) library : Wire.Version.reply
    =
  {
    schema= "gpu-partition-helper"
  ; schema_version= Wire.schema_version
  ; page= None
  ; implementation
  ; command= ["--version"]
  ; status= Known Wire.Envelope.Status.Ok
  ; error= Null
  ; library
  ; device= Null
  ; lock= Null
  ; data=
      Wire.Version.make_data ~schema_versions:[Wire.schema_version]
        ~verbs:
          (List.map
             (fun command ->
               {Wire.Version.command; status= Known status; max_duration_ms}
             )
             verbs
          )
        ~page_encodings:["identity"] ()
  }

let ran ?(exit = 0) stdout : run_result = Ok {exit= Some exit; stdout}

let version_run ?verbs ?max_duration_ms ?status library =
  ran
    (written_by Wire.Version.typ_of_reply
       (version_reply ?verbs ?max_duration_ms ?status library)
    )

let write_error kind : Write_wire.Write.nullable_error =
  Value
    {
      kind= Known kind
    ; message= "the helper's words"
    ; library_call= Null
    ; symbol= Null
    ; schema_majors= None
    }

let write_reply ?(error = Wire.Member.Null) ?report () : Write_wire.Write.reply
    =
  {
    schema= "gpu-partition-helper"
  ; schema_version= Wire.schema_version
  ; page= None
  ; implementation
  ; command= ["mig"; "--destroy-instance"]
  ; status= Known Wire.Envelope.Status.Ok
  ; error
  ; library= Null
  ; device= Value (device card)
  ; lock= Null
  ; data= {report}
  }

let report result : Write_wire.Write.report =
  {
    result= Known result
  ; partition= Value {profile_id= 47; placement= {start= 0; size= 1}}
  ; mig_mode= None
  ; created= None
  }

(* The report of the create command: the instances it made *)
let created_report : Write_wire.Write.report =
  {
    result= Known Created
  ; partition= Null
  ; mig_mode= None
  ; created=
      Some
        [
          {
            profile_id= 47
          ; placement= {start= 0; size= 1}
          ; gi_id= 3
          ; ci_id= Value 0
          }
        ]
  }

(* The report of the mode command: the mode after it *)
let mode_report result current pending : Write_wire.Write.report =
  {
    result= Known result
  ; partition= Null
  ; mig_mode= Some (mig_mode current pending)
  ; created= None
  }

let mode_run ?exit ?error ?report () =
  ran ?exit
    (written_by Write_wire.Write.typ_of_reply
       {(write_reply ?error ?report ()) with command= ["--multi-instance-gpu"]}
    )

let destroy_run ?exit ?error ?report () =
  ran ?exit
    (written_by Write_wire.Write.typ_of_reply (write_reply ?error ?report ()))

let create_run ?exit ?error ?report () =
  ran ?exit
    (written_by Write_wire.Write.typ_of_reply
       {
         (write_reply ?error ?report ()) with
         command= ["mig"; "--create-instances"]
       }
    )

let refusal_name = function Ok () -> "ok" | Error r -> refusal_reason r

let checks_write_verb name run expected =
  Alcotest.test_case name `Quick @@ fun () ->
  Alcotest.(check string)
    "verdict" expected
    (refusal_name (check_write_verb run))

let destroy_outcome_name = function
  | Ok Reported ->
      "reported"
  | Ok (Refused r) ->
      "refused " ^ refusal_reason r
  | Ok (Incomplete _) ->
      "incomplete"
  | Ok (Unknown_outcome _) ->
      "unknown"
  | Error `Lock_timeout ->
      "lock_timeout"
  | Error `Lock_unsafe ->
      "lock_unsafe"

let checks_mode_verb name run expected =
  Alcotest.test_case name `Quick @@ fun () ->
  Alcotest.(check string)
    "verdict" expected
    (refusal_name (check_verb ~command:mode_command run))

let decodes_destroy name run expected =
  Alcotest.test_case name `Quick @@ fun () ->
  Alcotest.(check string)
    "outcome" expected
    (destroy_outcome_name (decode_destroy run))

let create_outcome_name = function
  | Ok Create_done ->
      "created"
  | Ok (Create_refused r) ->
      "refused " ^ refusal_reason r
  | Ok (Create_partly _) ->
      "partly"
  | Ok (Create_unknown _) ->
      "unknown"
  | Error `Lock_timeout ->
      "lock_timeout"
  | Error `Lock_unsafe ->
      "lock_unsafe"

let decodes_create name run expected =
  Alcotest.test_case name `Quick @@ fun () ->
  Alcotest.(check string)
    "outcome" expected
    (create_outcome_name (decode_create run))

let create_arguments_name_the_card_and_the_pairs () =
  Alcotest.(check (list string))
    "arguments"
    [
      "mig"
    ; "--id=" ^ card
    ; "--create-instances"
    ; "--instances=47:4,14:0"
    ; "--schema=0"
    ]
    (create_args ~bdf:card ~instances:[(47, 4); (14, 0)])

let mode_text = function
  | None ->
      "no mode"
  | Some (m : Wire.Mig_mode.t) ->
      let name : Wire.Mig_mode.Mode.nullable -> string = function
        | Value (Known Enabled) ->
            "enabled"
        | Value (Known Disabled) ->
            "disabled"
        | Value (Known Unknown) | Value (Unknown _) | Null ->
            "unknown"
      in
      name m.current ^ "/" ^ name m.pending

let mode_outcome_name = function
  | Ok (Mode_set m) ->
      "set " ^ mode_text m
  | Ok (Mode_already m) ->
      "already " ^ mode_text m
  | Ok (Mode_refused r) ->
      "refused " ^ refusal_reason r
  | Ok (Mode_instances_present _) ->
      "instances_present"
  | Ok (Mode_pending _) ->
      "pending"
  | Ok (Mode_unknown _) ->
      "unknown"
  | Error `Lock_timeout ->
      "lock_timeout"
  | Error `Lock_unsafe ->
      "lock_unsafe"

let decodes_mode name run expected =
  Alcotest.test_case name `Quick @@ fun () ->
  Alcotest.(check string)
    "outcome" expected
    (mode_outcome_name (decode_mode run))

let mode_arguments_name_the_card_and_the_target enable value () =
  Alcotest.(check (list string))
    "arguments"
    ["--id=" ^ card; "--multi-instance-gpu=" ^ value; "--schema=0"]
    (mode_args ~bdf:card ~enable)

(* set_mig_mode_locked, as locked_destroy runs destroy_instance_locked; gives
   the outcome, the runs made, and the milliseconds each run was allowed *)
let locked_mode_with_waits ~engaged ~enable replies =
  let dir = Test_common.unused_path () in
  let lock = Gpu_lock.create ~dir ~engaged:(Fun.const engaged) () in
  let left = ref replies and runs = ref 0 and waits = ref [] in
  let run ~timeout (_ : string list) =
    incr runs ;
    waits :=
      Int64.to_int (Int64.div (Mtime.Span.to_uint64_ns timeout) 1_000_000L)
      :: !waits ;
    match !left with
    | reply :: rest ->
        left := rest ;
        reply
    | [] ->
        Alcotest.fail "the helper ran more often than expected"
  in
  let outcome =
    Gpu_partition_helper.set_mig_mode_locked ~lock ~run card ~enable
  in
  (mode_outcome_name (Ok outcome), !runs, List.rev !waits)

let locked_mode ~engaged ~enable replies =
  let outcome, runs, _ = locked_mode_with_waits ~engaged ~enable replies in
  (outcome, runs)

let locked_mode_is name ~engaged ?(enable = false) replies expected =
  Alcotest.test_case name `Quick @@ fun () ->
  Alcotest.(check (pair string int))
    "outcome and runs" expected
    (locked_mode ~engaged ~enable replies)

(* The version run waits 16 s; the mode run the time that the test names *)
let locked_mode_waits ?max_duration_ms name ~mode_wait_ms =
  Alcotest.test_case name `Quick @@ fun () ->
  let _, _, waits =
    locked_mode_with_waits ~engaged:true ~enable:false
      [
        version_run ~verbs:[mode_command] ?max_duration_ms (library "595.80")
      ; mode_run ~report:(mode_report Set Disabled Disabled) ()
      ]
  in
  Alcotest.(check (list int))
    "ms each run was allowed" [16_000; mode_wait_ms] waits

let mode_listed library = version_run ~verbs:[mode_command] library

(* create_instances_locked as locked_mode_with_waits runs set_mig_mode_locked *)
let locked_create_with_waits ?(engaged = true) replies =
  let dir = Test_common.unused_path () in
  let lock = Gpu_lock.create ~dir ~engaged:(Fun.const engaged) () in
  let left = ref replies and runs = ref 0 and waits = ref [] in
  let run ~timeout (_ : string list) =
    incr runs ;
    waits :=
      Int64.to_int (Int64.div (Mtime.Span.to_uint64_ns timeout) 1_000_000L)
      :: !waits ;
    match !left with
    | reply :: rest ->
        left := rest ;
        reply
    | [] ->
        Alcotest.fail "the helper ran more often than expected"
  in
  let outcome =
    Gpu_partition_helper.create_instances_locked ~lock ~run card
      ~instances:[(47, 0)]
  in
  (create_outcome_name (Ok outcome), !runs, List.rev !waits)

let locked_create_is name ?engaged replies expected =
  Alcotest.test_case name `Quick @@ fun () ->
  Alcotest.(check (triple string int (list int)))
    "outcome, runs, and the ms each run was allowed" expected
    (locked_create_with_waits ?engaged replies)

let create_listed ?max_duration_ms library =
  version_run ~verbs:[create_command] ?max_duration_ms library

let checks_create_offered name reply expected =
  Alcotest.test_case name `Quick @@ fun () ->
  Alcotest.(check string)
    "verdict" expected
    (refusal_name
       (Gpu_partition_helper.check_create_offered ~run:(fun ~timeout:_ _ ->
            reply
        )
       )
    )

let destroy_arguments_name_the_card_and_the_partition () =
  Alcotest.(check (list string))
    "arguments"
    ["mig"; "--id=" ^ card; "--destroy-instance"; "--expect=47:4"; "--schema=0"]
    (destroy_args ~bdf:card ~profile_id:47 ~start:4)

(* destroy_instance_locked against a lock and a helper that answers each run
   with the next of [replies]; gives the outcome and the runs made *)
let locked_destroy ~engaged replies =
  let dir = Test_common.unused_path () in
  let lock = Gpu_lock.create ~dir ~engaged:(Fun.const engaged) () in
  let left = ref replies and runs = ref 0 in
  let run (_ : string list) =
    incr runs ;
    match !left with
    | reply :: rest ->
        left := rest ;
        reply
    | [] ->
        Alcotest.fail "the helper ran more often than expected"
  in
  let outcome =
    Gpu_partition_helper.destroy_instance_locked ~lock ~run card ~profile_id:47
      ~start:0
  in
  (destroy_outcome_name (Ok outcome), !runs)

let locked_destroy_is name ~engaged replies expected =
  Alcotest.test_case name `Quick @@ fun () ->
  Alcotest.(check (pair string int))
    "outcome and runs" expected
    (locked_destroy ~engaged replies)

let writing =
  [
    checks_write_verb "a helper that lists the verb on driver 595.80 may write"
      (version_run (library "595.80"))
      "ok"
  ; checks_write_verb "a later driver may write"
      (version_run (library "600.1"))
      "ok"
  ; checks_write_verb "a driver of three parts at the floor may write"
      (version_run (library "595.80.1"))
      "ok"
  ; checks_write_verb "a driver below the floor is refused"
      (version_run (library "595.79"))
      "driver_too_old"
  ; checks_write_verb "a driver compared as numbers, not as text, is refused"
      (version_run (library "59.100"))
      "driver_too_old"
  ; checks_write_verb "a driver version that is not numbers is refused"
      (version_run (library "abc"))
      "driver_too_old"
  ; checks_write_verb "a driver version in hexadecimal is refused"
      (version_run (library "0x253.0x50"))
      "driver_too_old"
  ; checks_write_verb "a driver version with an underscore is refused"
      (version_run (library "595.8_0"))
      "driver_too_old"
  ; checks_write_verb "a driver version in binary is refused"
      (version_run (library "0b1001010011.0b1010000"))
      "driver_too_old"
  ; checks_write_verb "a reply with no library is refused" (version_run Null)
      "driver_too_old"
  ; checks_write_verb "a helper that does not list the verb is refused"
      (version_run ~verbs:["mig --geometry"] (library "595.80"))
      "no_write_verb"
  ; checks_write_verb "a verb that is withdrawn is refused"
      (version_run ~status:Withdrawn (library "595.80"))
      "no_write_verb"
  ; checks_write_verb "a helper that is absent is refused" (Error Helper_absent)
      "no_write_verb"
  ; checks_write_verb "a version reply that is not JSON is refused"
      (ran "not json") "no_write_verb"
  ; checks_write_verb "a version run that fails is refused" (ran ~exit:1 "")
      "no_write_verb"
  ; Alcotest.test_case "the destroy arguments name the card and the partition"
      `Quick destroy_arguments_name_the_card_and_the_partition
  ; decodes_destroy "a destroyed partition is reported"
      (destroy_run ~report:(report Destroyed) ())
      "reported"
  ; decodes_destroy "an absent partition is reported"
      (destroy_run ~report:(report Absent) ())
      "reported"
  ; decodes_destroy "an exit of 0 with no report is unknown" (destroy_run ())
      "unknown"
  ; decodes_destroy "a refusal for a partition that is not the one named"
      (destroy_run ~exit:2 ~error:(write_error (Write Expect_mismatch)) ())
      "refused expect_mismatch"
  ; decodes_destroy "a refusal for a vGPU on the partition is in use"
      (destroy_run ~exit:2 ~error:(write_error (Write Vgpu_resident)) ())
      "refused in_use_on_card"
  ; decodes_destroy "a busy partition is in use"
      (destroy_run ~exit:75 ~error:(write_error (Common In_use)) ())
      "refused in_use_on_card"
  ; decodes_destroy "a lock timeout is the lock's refusal"
      (destroy_run ~exit:75 ~error:(write_error (Common Lock_timeout)) ())
      "lock_timeout"
  ; decodes_destroy "an unsafe lock is the lock's refusal"
      (destroy_run ~exit:77 ~error:(write_error (Common Lock_unsafe)) ())
      "lock_unsafe"
  ; decodes_destroy "a gate key that is not on refuses the write"
      (destroy_run ~exit:77 ~error:(write_error (Common Gate_key_not_on)) ())
      "refused no_write_verb"
  ; decodes_destroy "a missing permission is the helper's refusal"
      (destroy_run ~exit:77 ~error:(write_error (Common No_permission)) ())
      "refused helper_refused"
  ; decodes_destroy "a withdrawn command refuses the write"
      (destroy_run ~exit:2 ~error:(write_error (Common Withdrawn)) ())
      "refused no_write_verb"
  ; decodes_destroy "a compute instance destroyed with its GPU instance kept"
      (destroy_run ~exit:3 ~error:(write_error (Write Ci_destroyed_gi_kept)) ())
      "incomplete"
  ; decodes_destroy
      "a card that refuses the call, exit 1, is the helper's refusal"
      (destroy_run ~exit:1 ~error:(write_error (Common Invalid_state)) ())
      "refused helper_refused"
  ; decodes_destroy "a usage error, exit 64, is the helper's refusal"
      (destroy_run ~exit:64 ~error:(write_error (Common Usage)) ())
      "refused helper_refused"
  ; decodes_destroy "a library that is absent, exit 69, is the helper's refusal"
      (destroy_run ~exit:69 ~error:(write_error (Common Library_absent)) ())
      "refused helper_refused"
  ; decodes_destroy "an internal error, exit 70, is unknown"
      (destroy_run ~exit:70 ~error:(write_error (Common Internal)) ())
      "unknown"
  ; decodes_destroy "an unusable card, exit 4, is unknown"
      (destroy_run ~exit:4 ~error:(write_error (Common Gpu_lost)) ())
      "unknown"
  ; decodes_destroy "a helper killed by a signal is unknown"
      (Ok {exit= None; stdout= ""})
      "unknown"
  ; decodes_destroy "output that is not JSON after exit 0 is unknown"
      (ran "not json") "unknown"
  ; decodes_destroy "a helper that is absent refuses the write"
      (Error Helper_absent) "refused no_write_verb"
  ; decodes_destroy "a helper that timed out is unknown" (Error Caller_timeout)
      "unknown"
  ; locked_destroy_is "a locked destroy runs the command under the lock"
      ~engaged:true
      [
        version_run (library "595.80"); destroy_run ~report:(report Destroyed) ()
      ]
      ("reported", 2)
  ; locked_destroy_is "a locked destroy repairs a lock the helper found unsafe"
      ~engaged:true
      [
        version_run (library "595.80")
      ; destroy_run ~exit:77 ~error:(write_error (Common Lock_unsafe)) ()
      ; destroy_run ~report:(report Destroyed) ()
      ]
      ("reported", 3)
  ; locked_destroy_is "a locked destroy with the gate key off is refused"
      ~engaged:true
      [
        version_run (library "595.80")
      ; destroy_run ~exit:77 ~error:(write_error (Common Gate_key_not_on)) ()
      ]
      ("refused no_write_verb", 2)
  ; locked_destroy_is "a locked destroy without the lock engaged runs nothing"
      ~engaged:false
      [version_run (library "595.80")]
      ("refused gpu_lock_refused", 1)
  ; locked_destroy_is "a locked destroy is not run when the verb is missing"
      ~engaged:true
      [version_run ~verbs:["mig --geometry"] (library "595.80")]
      ("refused no_write_verb", 1)
  ; Alcotest.test_case "the create arguments name the card and the pairs" `Quick
      create_arguments_name_the_card_and_the_pairs
  ; decodes_create "created instances are reported"
      (create_run ~report:created_report ())
      "created"
  ; decodes_create "an exit of 0 with no report is unknown" (create_run ())
      "unknown"
  ; decodes_create "an exit of 0 with the destroy outcome is unknown"
      (create_run ~report:(report Destroyed) ())
      "unknown"
  ; decodes_destroy "an exit of 0 with the create outcome is unknown"
      (destroy_run ~report:created_report ())
      "unknown"
    (* Planted fault: mapping No_vfs to In_use turns this case red *)
  ; decodes_create "a card whose VFs went down is refused as VFs not enabled"
      (create_run ~exit:2 ~error:(write_error (Write No_vfs)) ())
      "refused vfs_not_enabled"
  ; decodes_create "a place that is taken is refused"
      (create_run ~exit:2 ~error:(write_error (Write Placement_occupied)) ())
      "refused in_use_on_card"
  ; decodes_create "a card without the resources is the helper's refusal"
      (create_run ~exit:1 ~error:(write_error (Write Insufficient_resources)) ())
      "refused helper_refused"
  ; decodes_create "an argument the driver rejects is the helper's refusal"
      (create_run ~exit:1 ~error:(write_error (Write Invalid_argument)) ())
      "refused helper_refused"
  ; decodes_create "a compute instance that failed is partly done"
      (create_run ~exit:3 ~error:(write_error (Write Ci_create_failed)) ())
      "partly"
  ; decodes_create "a rollback that failed is partly done"
      (create_run ~exit:3 ~error:(write_error (Write Rollback_failed)) ())
      "partly"
    (* Planted fault: mapping the kind to In_use at exit 2 turns this red *)
  ; decodes_create "a rollback that failed at exit 2 is partly done"
      (create_run ~exit:2 ~error:(write_error (Write Rollback_failed)) ())
      "partly"
    (* Planted fault: mapping exit 1 to the helper's refusal turns this red *)
  ; decodes_create "a compute instance that failed at exit 1 is partly done"
      (create_run ~exit:1 ~error:(write_error (Write Ci_create_failed)) ())
      "partly"
  ; decodes_create "a lock timeout is the lock's refusal"
      (create_run ~exit:75 ~error:(write_error (Common Lock_timeout)) ())
      "lock_timeout"
  ; decodes_create "an unsafe lock is the lock's refusal"
      (create_run ~exit:77 ~error:(write_error (Common Lock_unsafe)) ())
      "lock_unsafe"
  ; decodes_create "an internal error, exit 70, is unknown"
      (create_run ~exit:70 ~error:(write_error (Common Internal)) ())
      "unknown"
  ; decodes_create "a helper that is absent refuses the write"
      (Error Helper_absent) "refused no_write_verb"
  ; decodes_create "a helper that timed out is unknown" (Error Caller_timeout)
      "unknown"
  ; Alcotest.test_case "a kept row without a profile id is refused by name"
      `Quick (fun () ->
        let refusal = Row_without_profile_id "the row" in
        Alcotest.(check (pair string string))
          "reason and message"
          ("profile_id_unknown", "the row")
          (refusal_reason refusal, refusal_message refusal)
    )
  ; locked_create_is "a locked create runs the command under the lock"
      [create_listed (library "595.80"); create_run ~report:created_report ()]
      ("created", 2, [16_000; 27_000])
  ; locked_create_is "a locked create without the lock engaged runs nothing"
      ~engaged:false
      [create_listed (library "595.80")]
      ("refused gpu_lock_refused", 1, [16_000])
  ; locked_create_is "a locked create is not run when the verb is missing"
      [version_run ~verbs:["mig --geometry"] (library "595.80")]
      ("refused no_write_verb", 1, [16_000])
  ; checks_create_offered
      "a helper that lists the create command on driver 595.80 offers it"
      (create_listed (library "595.80"))
      "ok"
  ; checks_create_offered "a helper that lists no create command does not"
      (version_run (library "595.80"))
      "no_write_verb"
  ; checks_create_offered "a create command below the driver floor is refused"
      (create_listed (library "595.79"))
      "driver_too_old"
  ; checks_mode_verb
      "a helper that lists the mode command on driver 595.80 may set"
      (mode_listed (library "595.80"))
      "ok"
  ; checks_mode_verb "a helper that lists only the destroy command may not set"
      (version_run (library "595.80"))
      "no_write_verb"
  ; checks_mode_verb "a mode command below the driver floor is refused"
      (mode_listed (library "595.79"))
      "driver_too_old"
  ; Alcotest.test_case "the mode arguments to disable name the card and 0"
      `Quick
      (mode_arguments_name_the_card_and_the_target false "0")
  ; Alcotest.test_case "the mode arguments to enable name the card and 1" `Quick
      (mode_arguments_name_the_card_and_the_target true "1")
  ; decodes_mode "a mode that was set is reported with the mode after"
      (mode_run ~report:(mode_report Set Disabled Disabled) ())
      "set disabled/disabled"
  ; decodes_mode "a card already at the mode is reported with its mode"
      (mode_run ~report:(mode_report Already Enabled Enabled) ())
      "already enabled/enabled"
  ; decodes_mode "a set report without a mode is still a set"
      (mode_run
         ~report:{(mode_report Set Disabled Disabled) with mig_mode= None}
         ()
      )
      "set no mode"
  ; decodes_mode "an exit of 0 with no report is unknown" (mode_run ())
      "unknown"
  ; decodes_mode "an exit of 0 with the destroy outcome is unknown"
      (mode_run ~report:(report Destroyed) ())
      "unknown"
  ; decodes_mode "an exit of 0 with an outcome of a later minor is unknown"
      (mode_run
         ~report:
           {(mode_report Set Disabled Disabled) with result= Unknown "reduced"}
         ()
      )
      "unknown"
  ; decodes_mode "a refusal for a vGPU on the card is in use"
      (mode_run ~exit:2 ~error:(write_error (Write Vgpu_resident)) ())
      "refused in_use_on_card"
  ; decodes_mode "a refusal for GPU instances on the card is instances present"
      (mode_run ~exit:2 ~error:(write_error (Write Instances_present)) ())
      "instances_present"
  ; decodes_mode "a card in use by another client is in use"
      (mode_run ~exit:75 ~error:(write_error (Common In_use)) ())
      "refused in_use_on_card"
  ; decodes_mode "a mode left pending, exit 3, is pending"
      (mode_run ~exit:3 ~error:(write_error (Write Activation_pending)) ())
      "pending"
  ; decodes_mode "a lock timeout is the lock's refusal"
      (mode_run ~exit:75 ~error:(write_error (Common Lock_timeout)) ())
      "lock_timeout"
  ; decodes_mode "an unsafe lock is the lock's refusal"
      (mode_run ~exit:77 ~error:(write_error (Common Lock_unsafe)) ())
      "lock_unsafe"
  ; decodes_mode "a gate key that is not on refuses the mode change"
      (mode_run ~exit:77 ~error:(write_error (Common Gate_key_not_on)) ())
      "refused no_write_verb"
  ; decodes_mode "a missing permission is the helper's refusal"
      (mode_run ~exit:77 ~error:(write_error (Common No_permission)) ())
      "refused helper_refused"
  ; decodes_mode
      "a card that is not MIG capable, exit 1, is unknown: exit 1 can follow \
       the set"
      (mode_run ~exit:1 ~error:(write_error (Common Not_supported)) ())
      "unknown"
  ; decodes_mode
      "a card that shows neither the mode nor a pending one after the set, \
       exit 1, is unknown"
      (mode_run ~exit:1 ~error:(write_error (Common Invalid_state)) ())
      "unknown"
  ; decodes_mode "the helper's deadline after the set, exit 75, is unknown"
      (mode_run ~exit:75 ~error:(write_error (Common Timeout)) ())
      "unknown"
  ; decodes_mode "a mode changed under the set, exit 75, is unknown"
      (mode_run ~exit:75 ~error:(write_error (Common Mode_changed)) ())
      "unknown"
  ; decodes_mode "a card not ready, exit 75, is unknown"
      (mode_run ~exit:75 ~error:(write_error (Common Not_ready)) ())
      "unknown"
  ; decodes_mode "an unknown kind at exit 75 is unknown"
      (mode_run ~exit:75
         ~error:
           (Value
              {
                kind= Unknown "later"
              ; message= "the helper's words"
              ; library_call= Null
              ; symbol= Null
              ; schema_majors= None
              }
           )
         ()
      )
      "unknown"
  ; decodes_mode
      "a kind that is not the pending activation at exit 3 is unknown"
      (mode_run ~exit:3 ~error:(write_error (Write Ci_destroyed_gi_kept)) ())
      "unknown"
  ; decodes_mode "a usage error, exit 64, is the helper's refusal"
      (mode_run ~exit:64 ~error:(write_error (Common Usage)) ())
      "refused helper_refused"
  ; decodes_mode "an unknown kind at exit 2 is in use"
      (mode_run ~exit:2
         ~error:
           (Value
              {
                kind= Unknown "later"
              ; message= "the helper's words"
              ; library_call= Null
              ; symbol= Null
              ; schema_majors= None
              }
           )
         ()
      )
      "refused in_use_on_card"
  ; decodes_mode "an internal error, exit 70, is unknown"
      (mode_run ~exit:70 ~error:(write_error (Common Internal)) ())
      "unknown"
  ; decodes_mode "a lost card, exit 4, is unknown"
      (mode_run ~exit:4 ~error:(write_error (Common Gpu_lost)) ())
      "unknown"
  ; decodes_mode "a helper killed by a signal is unknown"
      (Ok {exit= None; stdout= ""})
      "unknown"
  ; decodes_mode "output that is not JSON after exit 0 is unknown"
      (ran "not json") "unknown"
  ; decodes_mode "a helper that is absent refuses the mode change"
      (Error Helper_absent) "refused no_write_verb"
  ; decodes_mode "a helper that timed out is unknown" (Error Caller_timeout)
      "unknown"
  ; locked_mode_waits "the mode run waits 27 s when the helper lists no maximum"
      ~mode_wait_ms:27_000
  ; locked_mode_waits "the mode run waits the lock, the listed maximum and 2 s"
      ~max_duration_ms:15_000 ~mode_wait_ms:27_000
  ; locked_mode_waits "a longer listed maximum makes the mode run wait longer"
      ~max_duration_ms:20_000 ~mode_wait_ms:32_000
  ; locked_mode_waits "a listed maximum of 0 is not believed" ~max_duration_ms:0
      ~mode_wait_ms:27_000
  ; locked_mode_waits "a negative listed maximum is not believed"
      ~max_duration_ms:(-5) ~mode_wait_ms:27_000
  ; locked_mode_waits "a listed maximum over 60 s is not believed"
      ~max_duration_ms:60_001 ~mode_wait_ms:27_000
  ; locked_mode_is "a locked mode change runs the command under the lock"
      ~engaged:true
      [
        mode_listed (library "595.80")
      ; mode_run ~report:(mode_report Set Disabled Disabled) ()
      ]
      ("set disabled/disabled", 2)
  ; locked_mode_is "a locked mode change repairs a lock the helper found unsafe"
      ~engaged:true
      [
        mode_listed (library "595.80")
      ; mode_run ~exit:77 ~error:(write_error (Common Lock_unsafe)) ()
      ; mode_run ~report:(mode_report Set Disabled Disabled) ()
      ]
      ("set disabled/disabled", 3)
  ; locked_mode_is "a locked mode change without the lock engaged runs nothing"
      ~engaged:false
      [mode_listed (library "595.80")]
      ("refused gpu_lock_refused", 1)
  ; locked_mode_is "a locked mode change is not run when the command is missing"
      ~engaged:true
      [version_run (library "595.80")]
      ("refused no_write_verb", 1)
  ; locked_mode_is "a locked mode change is not run below the driver floor"
      ~engaged:true
      [mode_listed (library "595.79")]
      ("refused driver_too_old", 1)
  ]

(* -- run_steps ----------------------------------------------------------- *)

module Order = Gpu.Gpu_partition_order

(* The plan of a divided GPU with VFs and no partition: the one that a
   destroy of each of [places] extends, the first of them first *)
let destroying places =
  match
    Order.observe ~vfs:(Some 16) ~mode:(Some Partition_mode.Enabled)
      Order.Absent
  with
  | Ok (Order.Vfs_enabled (Order.Divided plan)) ->
      Order.steps
        (List.fold_left (fun plan place -> Order.destroy place plan) plan places)
  | Ok
      ( Order.Vfs_enabled (Order.Undivided _)
      | Order.Vfs_disabled (Order.Undivided _ | Order.Divided _)
      | Order.Holding _ )
  | Error _ ->
      Alcotest.fail "the observation was not of a divided GPU with VFs"

let name_of_step : (unit, int) Order.step -> string = function
  | Order.Vf_enable ->
      "vf_enable"
  | Order.Divide () ->
      "divide"
  | Order.Restore () ->
      "restore"
  | Order.Destroy place ->
      "destroy " ^ string_of_int place
  | Order.Undivide place ->
      "undivide " ^ string_of_int place

(* Runs the steps with an [exec] that fails on the steps that [fails_on]
   names. Gives what the runner answers, and the steps that [exec] was given *)
let run_destroying ~fails_on places =
  let given = ref [] in
  let exec step =
    given := name_of_step step :: !given ;
    if List.exists (String.equal (name_of_step step)) fails_on then
      Error "failed"
    else
      Ok ()
  in
  let answer =
    Gpu_partition_helper.run_steps ~exec (destroying places)
    |> Result.map_error (fun (step, failure) -> (name_of_step step, failure))
  in
  (answer, List.rev !given)

let run_steps_answer = Alcotest.(result unit (pair string string))

let runs_the_steps_in_the_order_they_were_planned () =
  let answer, given = run_destroying ~fails_on:[] [1; 2; 3] in
  Alcotest.check run_steps_answer "no failure" (Ok ()) answer ;
  Alcotest.(check (list string))
    "the first planned step first"
    ["destroy 1"; "destroy 2"; "destroy 3"]
    given

let runs_nothing_for_a_plan_with_no_step () =
  let answer, given = run_destroying ~fails_on:[] [] in
  Alcotest.check run_steps_answer "no failure" (Ok ()) answer ;
  Alcotest.(check (list string)) "no step was run" [] given

let stops_at_the_first_failure_and_names_the_first_step () =
  let answer, given = run_destroying ~fails_on:["destroy 1"] [1; 2; 3] in
  Alcotest.check run_steps_answer "the failed step and its failure"
    (Error ("destroy 1", "failed"))
    answer ;
  Alcotest.(check (list string)) "no later step was run" ["destroy 1"] given

let names_a_later_step_that_fails_after_the_earlier_ones_ran () =
  let answer, given = run_destroying ~fails_on:["destroy 2"] [1; 2; 3] in
  Alcotest.check run_steps_answer "the failed step and its failure"
    (Error ("destroy 2", "failed"))
    answer ;
  Alcotest.(check (list string))
    "the steps up to the failed one were run" ["destroy 1"; "destroy 2"] given

let running =
  [
    Alcotest.test_case "run_steps runs the steps in the planned order" `Quick
      runs_the_steps_in_the_order_they_were_planned
  ; Alcotest.test_case "run_steps runs nothing for a plan with no step" `Quick
      runs_nothing_for_a_plan_with_no_step
  ; Alcotest.test_case "run_steps stops at the first failure and names its step"
      `Quick stops_at_the_first_failure_and_names_the_first_step
  ; Alcotest.test_case "run_steps names a later step that fails" `Quick
      names_a_later_step_that_fails_after_the_earlier_ones_ran
  ]

let test =
  starting_up
  @ recording_by_request
  @ decoding
  @ asking
  @ answering
  @ observing
  @ adoption
  @ writing
  @ running

(* [scope] is the write scope for [f] only *)
let with_write_scope scope f =
  let before = !Xapi_globs.gpu_partitioning_write_scope in
  Xapi_globs.gpu_partitioning_write_scope := scope ;
  Fun.protect
    ~finally:(fun () -> Xapi_globs.gpu_partitioning_write_scope := before)
    f
