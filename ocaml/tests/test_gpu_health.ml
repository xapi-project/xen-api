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

(* The verdict on a divided GPU, from helper replies decoded as xapi decodes
   them. The layouts, type ids and creatable lists are those measured on one
   RTX PRO 6000 Blackwell board with a manifest that has MIG-backed types,
   unless a case says it is built from the reply's specification because no
   card produced it *)

open Gpu_health
module Wire = Gpumon_interface.Partition_helper.V1_0
module Probe = Wire.Probe

let card = "0000:c4:00.0"

let page_size = 65536

(* The manifest's types: sixteen of one slice use profile 47, eight of two
   slices profile 35, eight of four slices profile 32; the time-sliced ones
   use none *)
let one_slice_types =
  [
    1546
  ; 1547
  ; 1548
  ; 1549
  ; 1550
  ; 1551
  ; 1552
  ; 1553
  ; 1554
  ; 1555
  ; 1556
  ; 1558
  ; 1559
  ; 1561
  ; 1562
  ; 2158
  ]

let two_slice_types = [1564; 1565; 1567; 1568; 1570; 1571; 1573; 1574]

let four_slice_types = [1576; 1577; 1579; 1580; 1582; 1583; 1585; 1586]

let time_sliced_types = [222; 223; 230; 231]

(* DC-1-2Q, twelve to a GPU instance, and DC-1-24Q, one to a GPU instance *)
let dc_1_2q = 1546

let dc_1_24q = 1561

let type_profile ?gi_profile type_id : Wire.Geometry.type_profile =
  {
    type_id
  ; gi_profile_id=
      Option.fold ~none:Wire.Member.Null
        ~some:(fun p -> Wire.Member.Value p)
        gi_profile
  ; max_instance_per_gi= None
  }

let fixture_type_map =
  List.map (type_profile ~gi_profile:47) one_slice_types
  @ List.map (type_profile ~gi_profile:35) two_slice_types
  @ List.map (type_profile ~gi_profile:32) four_slice_types
  @ List.map type_profile time_sliced_types

(* The stock manifest has no MIG-backed type *)
let stock_type_map = List.map type_profile time_sliced_types

let device : Wire.Device.t =
  {
    bdf= card
  ; library_bus_id= "0000" ^ card
  ; pci_device_id= Null
  ; pci_subsystem_id= Null
  ; name= "NVIDIA RTX PRO 6000 Blackwell Server Edition"
  ; name_status= None
  ; architecture= Known Blackwell
  ; architecture_raw= 10
  }

let mig_mode current pending : Wire.Mig_mode.t =
  let raw = function
    | Wire.Mig_mode.Mode.Enabled ->
        1
    | Disabled ->
        0
    | Unknown ->
        2
  in
  {
    status= Known Ok
  ; kind= Null
  ; capable= Value true
  ; current= Value (Known current)
  ; pending= Value (Known pending)
  ; current_raw= Value (raw current)
  ; pending_raw= Value (raw pending)
  }

(* A GPU instance of a profile, with one compute instance or none *)
let gpu_instance ?(profile = 47) ?(compute = true) gi_id :
    Wire.Geometry.gpu_instance =
  {
    gi_id
  ; profile_id= profile
  ; profile_name= "MIG 1g.24gb+gfx"
  ; name_status= None
  ; placement= {start= gi_id; size= 1}
  ; compute_instances=
      ( if compute then
          [{ci_id= 0; profile_id= 0; placement= {start= 0; size= 1}}]
        else
          []
      )
  }

let ok_section = Wire.Member.Known Wire.Section_status.Ok

(* A vGPU in NVIDIA's map, on a GPU instance or, for a time-sliced one, on
   none *)
let vgpu ?gi_id ?(n = 0) type_id : Wire.Vgpu.entry =
  {
    uuid=
      Printf.sprintf "vgpu-%s-%d"
        (Option.fold ~none:"none" ~some:string_of_int gi_id)
        n
  ; gi_id= Option.fold ~none:Wire.Member.Null ~some:(fun i -> Value i) gi_id
  ; type_id
  }

let listing ~gi_id ids =
  Wire.Creatable.make_entry ~gi_id ~status:ok_section ~kind:Null
    ~library_call:Null
    ~vgpu_types:(Value (List.map (fun type_id -> Wire.Creatable.{type_id}) ids))
    ()

let failing ~gi_id kind =
  Wire.Creatable.make_entry ~gi_id ~status:(Known Error)
    ~kind:(Value (Known kind))
    ~library_call:
      (Value
         {
           function_= Value "nvmlGpuInstanceGetCreatableVgpus"
         ; code= Value 999
         ; name= Value "NVML_ERROR_UNKNOWN"
         ; text= Value "Unknown Error"
         }
      )
    ~vgpu_types:Null ()

let creatable_section entries =
  Wire.Creatable.make ~status:ok_section ~kind:Null
    ~gpu_instances:(Value entries) ()

(* A reply of a divided card with MIG enabled *)
let divided ?(mode = mig_mode Enabled Enabled)
    ?(backend = Wire.Member.Known Wire.Envelope.Backend.Nvml)
    ?(type_map = fixture_type_map) ?(vgpus = Wire.Member.Value [])
    ?(vgpu_status = ok_section) ?creatable gpu_instances : Probe.reply =
  {
    schema= "gpu-partition-helper"
  ; schema_version= Wire.schema_version
  ; page= Some {index= 1; count= 1; size= page_size; encoding= "identity"}
  ; implementation= {name= "gpu-partition-helper"; version= "1"; backend}
  ; command= ["mig"; "--id=" ^ card]
  ; status= Known Ok
  ; error= Null
  ; library= Null
  ; device= Value device
  ; lock= Null
  ; data=
      Probe.make_data ~mig_mode:mode
        ~geometry:
          {
            status= ok_section
          ; kind= Null
          ; gpu_instances= Value gpu_instances
          ; profiles_status= Known Ok
          ; profiles= Null
          ; profile_index_bound= Null
          ; type_profiles= Value type_map
          }
        ~vgpu:{status= vgpu_status; kind= Null; vgpus}
        ?creatable
        ~probe:{result= Known Partitions; reason= Null}
        ()
  }

(* A reply that stops at an error of the helper *)
let failed kind : Probe.reply =
  let r = divided [] in
  {
    r with
    status= Known Error
  ; error=
      Value
        {
          kind= Known kind
        ; message= "failed"
        ; library_call= Null
        ; symbol= Null
        ; schema_majors= None
        }
  ; device= Null
  ; data=
      Probe.make_data
        ~probe:{result= Known Unreadable; reason= Value (Known kind)}
        ()
  }

let not_divided ~capable mode : Probe.reply =
  let r = divided [] in
  {
    r with
    data=
      Probe.make_data
        ~mig_mode:{mode with capable= Value capable}
        ~geometry:
          {
            status= ok_section
          ; kind= Null
          ; gpu_instances= Null
          ; profiles_status= Known Mig_disabled
          ; profiles= Null
          ; profile_index_bound= Null
          ; type_profiles= Null
          }
        ~probe:
          {
            result=
              Known
                ( if capable then
                    Wire.Probe.Case.None_carved
                  else
                    Not_applicable
                )
          ; reason= Null
          }
        ()
  }

let written (r : Probe.reply) =
  Rpcmarshal.marshal Probe.typ_of_reply r |> Jsonrpc.to_string

let asking =
  Gpu_partition_probe.(
    request ~page_size card |> with_sections [Wire.Sections.(token Creatable)]
  )

let not_asking = Gpu_partition_probe.request ~page_size card

let decoded ?(request = asking) ?(exit = 0) stdout =
  Gpu_partition_probe.decode request (Ok {exit= Some exit; stdout})

(* xapi's records: one row per slot, with or without a VGPU *)
let unused slots = List.map (fun s -> (s, Unused)) slots

let verdict_printer v =
  match v with
  | None ->
      "no verdict"
  | Some {health; card_cause; per_gpu_instance} ->
      Printf.sprintf "%s (%s)%s" (string_of_health health)
        (string_of_card_cause card_cause)
        (String.concat ""
           (List.map
              (fun (gi, (h, c)) ->
                Printf.sprintf "; GI %d %s: %s" gi (string_of_health h)
                  (string_of_cause c)
              )
              per_gpu_instance
           )
        )

let verdict = Alcotest.testable (Fmt.of_to_string verdict_printer) ( = )

let classified ?request ?exit ?(holdings = []) reply =
  classify (report ~holdings (decoded ?request ?exit reply))

let per_instance health per_gpu_instance =
  Some {health; card_cause= Per_instance; per_gpu_instance}

let whole_card health card_cause =
  Some {health; card_cause; per_gpu_instance= []}

let case name ?request ?exit ?holdings stdout expected =
  Alcotest.test_case name `Quick @@ fun () ->
  Alcotest.check verdict "verdict" expected
    (classified ?request ?exit ?holdings stdout)

(* Four profile-47 GPU instances, 3 to 6, each with a compute instance *)
let four = List.map gpu_instance [3; 4; 5; 6]

let all_listing ids = List.map (fun gi_id -> listing ~gi_id ids) [3; 4; 5; 6]

let full_and_busy =
  [
    (* The false positive the verdict exists to avoid comes first. Each GPU
       instance holds one DC-1-24Q, its most, and so lists nothing *)
    case "a full card is healthy"
      ~holdings:(List.map (fun s -> (s, Used)) [3; 4; 5; 6])
      (written
         (divided
            ~vgpus:
              (Value (List.map (fun gi_id -> vgpu ~gi_id dc_1_24q) [3; 4; 5; 6]))
            ~creatable:(creatable_section (all_listing []))
            four
         )
      )
      (per_instance Healthy
         (List.map (fun gi -> (gi, (Healthy, Full))) [3; 4; 5; 6])
      )
  ; case "a full GPU instance is healthy before xapi's records show its VGPU"
      ~holdings:(unused [3; 4; 5; 6])
      (written
         (divided
            ~vgpus:(Value [vgpu ~gi_id:3 dc_1_24q])
            ~creatable:
              (creatable_section
                 (listing ~gi_id:3 []
                 :: List.map
                      (fun gi_id -> listing ~gi_id one_slice_types)
                      [4; 5; 6]
                 )
              )
            four
         )
      )
      (per_instance Healthy
         [
           (3, (Healthy, Full))
         ; (4, (Healthy, Listed))
         ; (5, (Healthy, Listed))
         ; (6, (Healthy, Listed))
         ]
      )
  ; case "a GPU instance full of twelve DC-1-2Q is healthy"
      ~holdings:[(3, Used)]
      (written
         (divided
            ~vgpus:(Value (List.init 12 (fun n -> vgpu ~gi_id:3 ~n dc_1_2q)))
            ~creatable:(creatable_section [listing ~gi_id:3 []])
            [gpu_instance 3]
         )
      )
      (per_instance Healthy [(3, (Healthy, Full))])
  ; case "a GPU instance listing only its occupant's type is healthy"
      ~holdings:[(5, Used); (3, Unused); (6, Unused)]
      (written
         (divided
            ~vgpus:(Value [vgpu ~gi_id:5 dc_1_2q])
            ~creatable:
              (creatable_section
                 [
                   listing ~gi_id:3 one_slice_types
                 ; listing ~gi_id:5 [dc_1_2q]
                 ; listing ~gi_id:6 one_slice_types
                 ]
              )
            (List.map gpu_instance [3; 5; 6])
         )
      )
      (per_instance Healthy
         [
           (3, (Healthy, Listed)); (5, (Healthy, Listed)); (6, (Healthy, Listed))
         ]
      )
  ; case "an empty card listing every type is healthy"
      ~holdings:(unused [3; 4; 5; 6])
      (written
         (divided
            ~creatable:(creatable_section (all_listing one_slice_types))
            four
         )
      )
      (per_instance Healthy
         (List.map (fun gi -> (gi, (Healthy, Listed))) [3; 4; 5; 6])
      )
  ; case "a suspended VM's GPU instance lists as an empty one and is healthy"
      ~holdings:(unused [3; 4])
      (written
         (divided
            ~vgpus:(Value [vgpu ~gi_id:3 dc_1_2q])
            ~creatable:
              (creatable_section
                 [listing ~gi_id:3 [dc_1_2q]; listing ~gi_id:4 one_slice_types]
              )
            (List.map gpu_instance [3; 4])
         )
      )
      (per_instance Healthy [(3, (Healthy, Listed)); (4, (Healthy, Listed))])
  ]

let stuck =
  [
    case "a GPU instance that lists nothing while nothing uses it is wedged"
      ~holdings:(unused [3; 4; 5; 6])
      (written
         (divided
            ~creatable:
              (creatable_section
                 (listing ~gi_id:3 []
                 :: List.map
                      (fun gi_id -> listing ~gi_id one_slice_types)
                      [4; 5; 6]
                 )
              )
            four
         )
      )
      (per_instance Wedged
         [
           (3, (Wedged, Nothing_creatable))
         ; (4, (Healthy, Listed))
         ; (5, (Healthy, Listed))
         ; (6, (Healthy, Listed))
         ]
      )
  ; case "a second dead GPU instance beside a busy one is wedged"
      ~holdings:[(3, Used); (4, Unused)]
      (written
         (divided
            ~vgpus:(Value [vgpu ~gi_id:3 dc_1_2q])
            ~creatable:
              (creatable_section
                 [listing ~gi_id:3 [dc_1_2q]; listing ~gi_id:4 []]
              )
            (List.map gpu_instance [3; 4])
         )
      )
      (per_instance Wedged
         [(3, (Healthy, Listed)); (4, (Wedged, Nothing_creatable))]
      )
  ; case "a time-sliced vGPU holds no GPU instance, so the empty one is wedged"
      ~holdings:(unused [3])
      (written
         (divided
            ~vgpus:(Value [vgpu 222])
            ~creatable:(creatable_section [listing ~gi_id:3 []])
            [gpu_instance 3]
         )
      )
      (per_instance Wedged [(3, (Wedged, Nothing_creatable))])
  ]

(* A dead GPU instance, with one input changed so that the reply or the
   records no longer say it is empty *)
let dead ?(type_map = fixture_type_map) ?(vgpus = Wire.Member.Value [])
    ?vgpu_status ?backend ?(compute = true) ?(profile = 47) () =
  written
    (divided ~type_map ~vgpus ?vgpu_status ?backend
       ~creatable:(creatable_section [listing ~gi_id:3 []])
       [gpu_instance ~compute ~profile 3]
    )

let one health cause = per_instance health [(3, (health, cause))]

let never_stuck =
  [
    case "a GPU instance with no compute instance is not wedged"
      ~holdings:(unused [3]) (dead ~compute:false ())
      (one Unknown No_compute_instance)
  ; case "a GPU instance with no compute instance listing types is healthy"
      ~holdings:(unused [3])
      (written
         (divided
            ~creatable:(creatable_section [listing ~gi_id:3 one_slice_types])
            [gpu_instance ~compute:false 3]
         )
      )
      (one Healthy Listed)
  ; case
      "with the stock manifest no type uses a profile, so the card is unknown"
      ~holdings:(unused [3; 4; 5; 6])
      (written
         (divided ~type_map:stock_type_map
            ~creatable:(creatable_section (all_listing []))
            four
         )
      )
      (per_instance Unknown
         (List.map (fun gi -> (gi, (Unknown, Hosts_no_type))) [3; 4; 5; 6])
      )
  ; case "a GPU instance of a profile no type uses is unknown, never healthy"
      ~holdings:(unused [3]) (dead ~profile:14 ())
      (one Unknown Hosts_no_type)
  ; case
      "a GPU instance no type uses beside healthy ones leaves the card unknown"
      ~holdings:(unused [3; 4])
      (written
         (divided
            ~creatable:
              (creatable_section
                 [listing ~gi_id:3 []; listing ~gi_id:4 one_slice_types]
              )
            [gpu_instance ~profile:14 3; gpu_instance 4]
         )
      )
      (per_instance Unknown
         [(3, (Unknown, Hosts_no_type)); (4, (Healthy, Listed))]
      )
  ; case "an empty list with the type map not read is unknown"
      ~holdings:(unused [3]) (dead ~type_map:[] ())
      (one Unknown Type_map_not_read)
  ; case "an empty list with NVIDIA's map not read is unknown"
      ~holdings:(unused [3])
      (dead ~vgpus:Null ~vgpu_status:(Known Error) ())
      (one Unknown Vgpu_map_not_read)
  ; case
      "an empty list with NVIDIA's map naming another GPU instance is unknown"
      ~holdings:(unused [3])
      (dead ~vgpus:(Value [vgpu ~gi_id:9 dc_1_2q]) ())
      (one Unknown Map_names_no_instance)
  ; case "an empty list with no row for its slot is unknown" ~holdings:[]
      (dead ())
      (one Unknown Not_on_record)
  ; case "an empty list with a VGPU starting there in xapi's records is unknown"
      ~holdings:[(3, Used)]
      (dead ()) (one Unknown Arriving)
  ; case "an empty list read by the nvidia-smi stand-in is never wedged"
      ~holdings:(unused [3])
      (dead ~backend:(Known Nvidia_smi) ())
      (one Unknown Not_one_session)
  ; case "an empty list read by a backend xapi does not know is never wedged"
      ~holdings:(unused [3])
      (dead ~backend:(Unknown "cuda") ())
      (one Unknown Not_one_session)
  ]

(* Built from the reply's specification: no card has produced these *)
let not_read =
  [
    case "a GPU instance whose read failed is unknown, never wedged"
      ~holdings:(unused [3; 4])
      (written
         (divided
            ~creatable:
              (creatable_section
                 [failing ~gi_id:3 Library_error; listing ~gi_id:4 []]
              )
            (List.map gpu_instance [3; 4])
         )
      )
      (per_instance Wedged
         [
           (3, (Unknown, Read_failed (Known Library_error)))
         ; (4, (Wedged, Nothing_creatable))
         ]
      )
  ; case "a GPU instance the section has no entry for is unknown"
      ~holdings:(unused [3; 4])
      (written
         (divided
            ~creatable:(creatable_section [listing ~gi_id:4 one_slice_types])
            (List.map gpu_instance [3; 4])
         )
      )
      (per_instance Unknown [(3, (Unknown, Not_read)); (4, (Healthy, Listed))])
  ; case "a GPU instance whose type id is out of range is unknown"
      ~holdings:(unused [3])
      (written
         (divided
            ~creatable:(creatable_section [listing ~gi_id:3 [1 lsl 32]])
            [gpu_instance 3]
         )
      )
      (one Unknown Not_read)
  ; case "a GPU instance listed twice is unknown" ~holdings:(unused [3])
      (written
         (divided
            ~creatable:
              (creatable_section [listing ~gi_id:3 []; listing ~gi_id:3 []])
            [gpu_instance 3]
         )
      )
      (one Unknown Not_read)
  ; case "a section that failed for the whole card leaves every GPU unknown"
      ~holdings:(unused [3; 4])
      (written
         (divided
            ~creatable:
              (Wire.Creatable.make ~status:(Known Error)
                 ~kind:(Value (Known Not_supported)) ~gpu_instances:Null ()
              )
            (List.map gpu_instance [3; 4])
         )
      )
      (per_instance Unknown
         [
           (3, (Unknown, Read_failed (Known Not_supported)))
         ; (4, (Unknown, Read_failed (Known Not_supported)))
         ]
      )
  ; case "a section not attempted leaves every GPU instance unknown"
      ~holdings:(unused [3])
      (written
         (divided
            ~creatable:
              (Wire.Creatable.make ~status:(Known Not_attempted) ~kind:Null
                 ~gpu_instances:Null ()
              )
            [gpu_instance 3]
         )
      )
      (one Unknown Not_read)
  ; case "a section of a status xapi does not know leaves it unknown"
      ~holdings:(unused [3])
      (written
         (divided
            ~creatable:
              (Wire.Creatable.make ~status:(Unknown "partial") ~kind:Null
                 ~gpu_instances:Null ()
              )
            [gpu_instance 3]
         )
      )
      (one Unknown Not_read)
  ; case "a helper that writes no section when asked leaves every GPU unknown"
      ~holdings:(unused [3; 4])
      (written (divided (List.map gpu_instance [3; 4])))
      (per_instance Unknown [(3, (Unknown, Not_read)); (4, (Unknown, Not_read))])
  ]

(* Two pages: page 1 holds the GPU instance and the two-slice types'
   profiles, page 2 a slice of profiles that cannot be read, where the
   one-slice types were *)
let map_with_a_page_lost =
  let first =
    divided
      ~type_map:(List.map (type_profile ~gi_profile:35) two_slice_types)
      ~creatable:(creatable_section [listing ~gi_id:3 []])
      [gpu_instance 3]
  in
  let first =
    {
      first with
      page= Some {index= 1; count= 2; size= page_size; encoding= "identity"}
    }
  in
  let second =
    match Rpcmarshal.marshal Probe.typ_of_reply first with
    | Rpc.Dict members ->
        Rpc.Dict
          (List.filter_map
             (fun (key, value) ->
               match key with
               | "schema" | "schema_version" | "status" | "error" ->
                   Some (key, value)
               | "page" ->
                   Some
                     ( key
                     , Rpcmarshal.marshal Wire.Envelope.typ_of_page
                         {
                           index= 2
                         ; count= 2
                         ; size= page_size
                         ; encoding= "identity"
                         }
                     )
               | "device" ->
                   Some (key, Rpc.Dict [("bdf", Rpc.String card)])
               | "data" ->
                   Some
                     ( key
                     , Rpc.Dict
                         [
                           ( "geometry"
                           , Rpc.Dict [("type_profiles", Rpc.Enum [Rpc.Int 1L])]
                           )
                         ]
                     )
               | _ ->
                   None
             )
             members
          )
    | rpc ->
        rpc
  in
  written first ^ "\n" ^ Jsonrpc.to_string second

let failed_reads =
  [
    case "a GPU instance whose read needs a reset says so in its cause"
      ~holdings:(unused [3])
      (written
         (divided
            ~creatable:(creatable_section [failing ~gi_id:3 Reset_required])
            [gpu_instance 3]
         )
      )
      (one Unknown (Read_failed (Known Reset_required)))
  ; Alcotest.test_case "a failed read's cause names a known kind" `Quick
      (fun () ->
        Alcotest.(check string)
          "cause" "the read of its creatable vGPU types failed: reset_required"
          (string_of_cause (Read_failed (Known Reset_required)))
    )
  ; Alcotest.test_case "a failed read's cause does not repeat an unknown kind"
      `Quick (fun () ->
        let cause = string_of_cause (Read_failed (Unknown "<script>")) in
        Alcotest.(check bool)
          "the helper's text is not in the cause" false
          (Astring.String.is_infix ~affix:"<script>" cause)
    )
  ; case
      "an empty list with a page of the type map lost is unknown, not healthy"
      ~holdings:(unused [3]) map_with_a_page_lost
      (one Unknown Type_map_not_read)
  ]

let no_verdict =
  [
    case "a run that did not ask has no verdict, even with a section"
      ~request:not_asking ~holdings:(unused [3]) (dead ()) None
  ; case "a run that did not ask has no verdict on a full card"
      ~request:not_asking
      (written
         (divided ~vgpus:(Value [vgpu ~gi_id:3 dc_1_24q]) [gpu_instance 3])
      )
      None
  ]

let whole_cards =
  [
    case "a GPU the helper could not read is unknown"
      (written (failed Library_error))
      (whole_card Unknown (Unreadable (Helper (Known Library_error))))
  ; case "a GPU the helper says needs a reset is unknown"
      (written (failed Reset_required))
      (whole_card Unknown (Unreadable (Helper (Known Reset_required))))
  ; case "a GPU whose lock was held by another reader is unknown"
      (written (failed Lock_timeout))
      (whole_card Unknown (Unreadable (Helper (Known Lock_timeout))))
  ; case "an asking run that an older helper refuses as usage is unknown"
      ~exit:64
      (written (failed Usage))
      (whole_card Unknown (Unreadable (Helper (Known Usage))))
  ; case "output xapi cannot decode is unknown" "{"
      (whole_card Unknown (Unreadable (Xapi Decode_failed)))
  ; case "a GPU that cannot be divided is unknown"
      (written (not_divided ~capable:false (mig_mode Disabled Disabled)))
      (whole_card Unknown Not_divisible)
  ; case "a GPU with MIG off is unknown"
      (written (not_divided ~capable:true (mig_mode Disabled Disabled)))
      (whole_card Unknown Not_divided)
  ; (* Not seen by this verdict: a card-level recovery action, read by no
       section of this reply, on a card with MIG on and no GPU instance *)
    case "a GPU with MIG on and nothing carved is unknown, an expected miss"
      (written
         ( divided ~creatable:(creatable_section []) [] |> fun r ->
           {
             r with
             data=
               {
                 r.data with
                 probe= Some {result= Known None_carved; reason= Null}
               }
           }
         )
      )
      (whole_card Unknown Not_divided)
  ; case "a GPU whose MIG mode turns off at its next reset is unknown"
      ~holdings:(unused [3])
      (written
         (divided
            ~mode:(mig_mode Enabled Disabled)
            ~creatable:(creatable_section [listing ~gi_id:3 []])
            [gpu_instance 3]
         )
      )
      (whole_card Unknown Not_divided)
  ; (* A card-wide failure of the section makes the envelope partial with its
       kind: the case stays read, so the verdict is per GPU instance *)
    case
      "a card-wide creatable error in the envelope does not make it unreadable"
      ~holdings:(unused [3])
      (written
         ( divided
             ~creatable:
               (Wire.Creatable.make ~status:(Known Error)
                  ~kind:(Value (Known Library_too_old)) ~gpu_instances:Null ()
               )
             [gpu_instance 3]
         |> fun r ->
           {
             r with
             status= Known Partial
           ; error=
               Value
                 {
                   kind= Known Library_too_old
                 ; message= "too old"
                 ; library_call= Null
                 ; symbol= Null
                 ; schema_majors= None
                 }
           }
         )
      )
      (one Unknown (Read_failed (Known Library_too_old)))
  ]

let health_alone () =
  let reply =
    decoded
      (written
         (divided
            ~vgpus:(Value [vgpu ~gi_id:3 dc_1_24q])
            ~creatable:(creatable_section [listing ~gi_id:3 []])
            [gpu_instance 3]
         )
      )
  in
  Alcotest.(check (option string))
    "health" (Some "healthy")
    (Option.map string_of_health (health (report ~holdings:[] reply)))

(* xapi's records, read from the database *)
let holding =
  Alcotest.testable
    (Fmt.of_to_string (function
      | Not_recorded ->
          "not recorded"
      | Unused ->
          "unused"
      | Used ->
          "used"
      ))
    ( = )

let with_card f () =
  let __context = Test_common.make_test_database () in
  let host = Test_common.make_host ~__context () in
  let card = Test_common.make_pgpu ~__context ~host () in
  f ~__context ~card

let row ~__context ~card ?state slot =
  Test_common.make_gpu_partition ~__context ~pGPU:card ?state
    ~vendor_slot_id:(Int64.of_int slot) ()

let holdings_are ~__context ~card expected =
  Xapi_gpu_health.holdings ~__context ~card
  |> Alcotest.(check (list (pair int holding))) "holdings" expected

let records =
  [
    Alcotest.test_case "a card with no row has no holding" `Quick
      (with_card @@ fun ~__context ~card -> holdings_are ~__context ~card [])
  ; Alcotest.test_case "a row with no VGPU is unused" `Quick
      ( with_card @@ fun ~__context ~card ->
        ignore (row ~__context ~card 3) ;
        holdings_are ~__context ~card [(3, Unused)]
      )
  ; Alcotest.test_case "a row with a VGPU running on it is used" `Quick
      ( with_card @@ fun ~__context ~card ->
        let partition = row ~__context ~card 3 in
        ignore
          (Test_common.make_vgpu ~__context ~resident_on_partition:partition ()) ;
        holdings_are ~__context ~card [(3, Used)]
      )
  ; Alcotest.test_case "a row a VGPU has reserved is used" `Quick
      ( with_card @@ fun ~__context ~card ->
        let partition = row ~__context ~card 3 in
        ignore
          (Test_common.make_vgpu ~__context
             ~scheduled_to_be_resident_on_partition:partition ()
          ) ;
        holdings_are ~__context ~card [(3, Used)]
      )
  ; Alcotest.test_case "two rows with one slot leave it not recorded" `Quick
      ( with_card @@ fun ~__context ~card ->
        ignore (row ~__context ~card 3) ;
        ignore (row ~__context ~card 3) ;
        holdings_are ~__context ~card [(3, Not_recorded)]
      )
  ; Alcotest.test_case "a row being destroyed leaves its slot not recorded"
      `Quick
      ( with_card @@ fun ~__context ~card ->
        ignore (row ~__context ~card ~state:`destroying 3) ;
        holdings_are ~__context ~card [(3, Not_recorded)]
      )
  ; Alcotest.test_case "a row the last read did not show names no slot" `Quick
      ( with_card @@ fun ~__context ~card ->
        ignore (row ~__context ~card ~state:`pending 3) ;
        holdings_are ~__context ~card []
      )
  ; Alcotest.test_case "another card's rows are not this card's" `Quick
      ( with_card @@ fun ~__context ~card ->
        let host = Test_common.make_host ~__context () in
        let other = Test_common.make_pgpu ~__context ~host () in
        ignore (row ~__context ~card:other 3) ;
        ignore (row ~__context ~card 4) ;
        holdings_are ~__context ~card [(4, Unused)]
      )
  ; Alcotest.test_case
      "a VGPU reserved on the card and on no partition leaves no slot unused"
      `Quick
      ( with_card @@ fun ~__context ~card ->
        ignore (row ~__context ~card 3) ;
        ignore (row ~__context ~card 4) ;
        ignore
          (Test_common.make_vgpu ~__context ~scheduled_to_be_resident_on:card ()) ;
        holdings_are ~__context ~card [(3, Not_recorded); (4, Not_recorded)]
      )
  ; Alcotest.test_case
      "a VGPU running on the card and on no partition leaves no slot unused"
      `Quick
      ( with_card @@ fun ~__context ~card ->
        ignore (row ~__context ~card 3) ;
        ignore (Test_common.make_vgpu ~__context ~resident_on:card ()) ;
        holdings_are ~__context ~card [(3, Not_recorded)]
      )
  ; Alcotest.test_case
      "a VGPU on the card that its partition holds leaves the other slots \
       unused"
      `Quick
      ( with_card @@ fun ~__context ~card ->
        let partition = row ~__context ~card 3 in
        ignore (row ~__context ~card 4) ;
        ignore
          (Test_common.make_vgpu ~__context ~resident_on:card
             ~resident_on_partition:partition ()
          ) ;
        holdings_are ~__context ~card [(3, Used); (4, Unused)]
      )
  ; Alcotest.test_case
      "a dead-looking GPU instance while a start has reserved only the card is \
       unknown"
      `Quick
      ( with_card @@ fun ~__context ~card ->
        ignore (row ~__context ~card 3) ;
        ignore
          (Test_common.make_vgpu ~__context ~scheduled_to_be_resident_on:card ()) ;
        let holdings = Xapi_gpu_health.holdings ~__context ~card in
        Alcotest.check verdict "verdict"
          (one Unknown Not_on_record)
          (classified ~holdings (dead ()))
      )
  ; Alcotest.test_case "a dead GPU instance with its unused row is wedged"
      `Quick
      ( with_card @@ fun ~__context ~card ->
        ignore (row ~__context ~card 3) ;
        let holdings = Xapi_gpu_health.holdings ~__context ~card in
        Alcotest.check verdict "verdict"
          (one Wedged Nothing_creatable)
          (classified ~holdings (dead ()))
      )
  ; Alcotest.test_case
      "a dead-looking GPU instance whose row a VGPU holds is unknown" `Quick
      ( with_card @@ fun ~__context ~card ->
        let partition = row ~__context ~card 3 in
        ignore
          (Test_common.make_vgpu ~__context ~resident_on_partition:partition ()) ;
        let holdings = Xapi_gpu_health.holdings ~__context ~card in
        Alcotest.check verdict "verdict" (one Unknown Arriving)
          (classified ~holdings (dead ()))
      )
  ]

(* Two verdicts, and the requires_reset field that admission reads *)

let wedged_on gis =
  {
    health= Wedged
  ; card_cause= Per_instance
  ; per_gpu_instance= List.map (fun gi -> (gi, (Wedged, Nothing_creatable))) gis
  }

let healthy_on_3 =
  {
    health= Healthy
  ; card_cause= Per_instance
  ; per_gpu_instance= [(3, (Healthy, Listed))]
  }

let unknown_card =
  {health= Unknown; card_cause= Not_divided; per_gpu_instance= []}

let seconds n = Mtime.Span.(n * s)

let milliseconds n = Mtime.Span.(n * ms)

(* Faults, each turning a case red: one Wedged verdict is enough (the first
   is not read); the gap is not checked; the two need not agree on a GPU
   instance *)
let confirmations =
  let case name expected ~apart first second =
    Alcotest.test_case name `Quick @@ fun () ->
    Alcotest.(check bool) "confirms" expected (confirms ~apart first second)
  in
  [
    case "two verdicts 2 s apart on one dead GPU instance confirm" true
      ~apart:(seconds 2) (wedged_on [3]) (wedged_on [3])
  ; case "two such verdicts a minute apart confirm" true ~apart:(seconds 60)
      (wedged_on [3]) (wedged_on [3])
  ; case "two such verdicts 1999 ms apart do not" false
      ~apart:(milliseconds 1999) (wedged_on [3]) (wedged_on [3])
  ; case "two verdicts on different GPU instances do not" false
      ~apart:(seconds 2) (wedged_on [3]) (wedged_on [4])
  ; case "two verdicts sharing one dead GPU instance confirm" true
      ~apart:(seconds 2)
      (wedged_on [3; 4])
      (wedged_on [4; 5])
  ; case "wedged, then healthy, does not" false ~apart:(seconds 2)
      (wedged_on [3]) healthy_on_3
  ; case "wedged, then unknown, does not" false ~apart:(seconds 2)
      (wedged_on [3]) unknown_card
  ; case "healthy, then wedged, does not" false ~apart:(seconds 2) healthy_on_3
      (wedged_on [3])
  ; case "unknown, then wedged, does not" false ~apart:(seconds 2) unknown_card
      (wedged_on [3])
  ]

(* A type the card supports and has room for, so that admission's answer
   turns on the card's health alone *)
let with_card_and_type f () =
  let __context = Test_common.make_test_database () in
  let host = Test_common.make_host ~__context () in
  let vgpu_type =
    Test_common.make_vgpu_type ~__context ~implementation:`nvidia
      ~size:(Int64.div Constants.pgpu_default_size 4L)
      ()
  in
  Db.VGPU_type.set_compatible_types_on_pgpu ~__context ~self:vgpu_type
    ~value:[vgpu_type] ;
  let card =
    Test_common.make_pgpu ~__context ~host ~supported_VGPU_types:[vgpu_type]
      ~enabled_VGPU_types:[vgpu_type] ()
  in
  f ~__context ~card ~vgpu_type

let requires_reset ~__context ~card expected =
  Alcotest.(check bool)
    "requires_reset" expected
    (Db.PGPU.get_requires_reset ~__context ~self:card)

let admission ~__context ~card ~vgpu_type =
  match
    Xapi_pgpu_helpers.get_remaining_capacity_internal ~__context ~self:card
      ~vgpu_type ~pre_allocate_list:[]
  with
  | Ok n ->
      Printf.sprintf "Ok %Ld" n
  | Error (Vgpu_refusal.Requires_reset _) ->
      "Requires_reset"
  | Error r ->
      Vgpu_refusal.to_string r

let listing_on_3 =
  written
    (divided
       ~creatable:(creatable_section [listing ~gi_id:3 one_slice_types])
       [gpu_instance 3]
    )

(* Each verdict from a reply joined to the records, as the card's host would
   take it *)
let verdict_of ~__context ~card reply =
  let holdings = Xapi_gpu_health.holdings ~__context ~card in
  classified ~holdings reply

let writer =
  [
    (* Faults: record writes nothing; admission does not read the field;
       a verdict that is not Wedged keeps the field set *)
    Alcotest.test_case
      "two verdicts on a dead GPU instance stop admission, a healthy pair lets \
       it in again"
      `Quick
      ( with_card_and_type @@ fun ~__context ~card ~vgpu_type ->
        ignore (row ~__context ~card 3) ;
        Alcotest.(check string)
          "admission before" "Ok 4"
          (admission ~__context ~card ~vgpu_type) ;
        let first = verdict_of ~__context ~card (dead ()) in
        let second = verdict_of ~__context ~card (dead ()) in
        Xapi_gpu_health.record ~__context ~card ~apart:(seconds 2) first second ;
        requires_reset ~__context ~card true ;
        Alcotest.(check string)
          "admission while stuck" "Requires_reset"
          (admission ~__context ~card ~vgpu_type) ;
        let first = verdict_of ~__context ~card listing_on_3 in
        let second = verdict_of ~__context ~card listing_on_3 in
        Xapi_gpu_health.record ~__context ~card ~apart:(seconds 2) first second ;
        requires_reset ~__context ~card false ;
        Alcotest.(check string)
          "admission after" "Ok 4"
          (admission ~__context ~card ~vgpu_type)
      )
  ; (* Fault: a single Wedged verdict sets the field *)
    Alcotest.test_case "verdicts too close together set nothing" `Quick
      ( with_card_and_type @@ fun ~__context ~card ~vgpu_type:_ ->
        ignore (row ~__context ~card 3) ;
        let first = verdict_of ~__context ~card (dead ()) in
        let second = verdict_of ~__context ~card (dead ()) in
        Xapi_gpu_health.record ~__context ~card ~apart:(milliseconds 500) first
          second ;
        requires_reset ~__context ~card false
      )
  ; (* Fault: a pair that does not confirm leaves an earlier verdict set,
       so a card that came back stays refused *)
    Alcotest.test_case "a pair that does not confirm clears the field" `Quick
      ( with_card_and_type @@ fun ~__context ~card ~vgpu_type:_ ->
        Db.PGPU.set_requires_reset ~__context ~self:card ~value:true ;
        Xapi_gpu_health.record ~__context ~card ~apart:(seconds 2)
          (Some (wedged_on [3]))
          (Some unknown_card) ;
        requires_reset ~__context ~card false
      )
  ; (* Fault: a run that did not ask the creatable section, and so gave no
       verdict, keeps the field set: "no verdict" read as "stuck" *)
    Alcotest.test_case "runs with no verdict clear the field" `Quick
      ( with_card_and_type @@ fun ~__context ~card ~vgpu_type:_ ->
        Db.PGPU.set_requires_reset ~__context ~self:card ~value:true ;
        let first =
          verdict_of ~__context ~card
            (written
               (divided
                  ~creatable:(creatable_section [listing ~gi_id:3 []])
                  [gpu_instance 3]
               )
            )
        in
        Xapi_gpu_health.record ~__context ~card ~apart:(seconds 2) first None ;
        requires_reset ~__context ~card false
      )
  ; (* An unreadable card is Unknown, never stuck. Fault: the writer reads a
       failed read as a fault of the card *)
    Alcotest.test_case "two unreadable replies clear the field" `Quick
      ( with_card_and_type @@ fun ~__context ~card ~vgpu_type ->
        Db.PGPU.set_requires_reset ~__context ~self:card ~value:true ;
        let reply = written (failed Wire.Kind.Reset_required) in
        let first = verdict_of ~__context ~card reply in
        let second = verdict_of ~__context ~card reply in
        Xapi_gpu_health.record ~__context ~card ~apart:(seconds 2) first second ;
        requires_reset ~__context ~card false ;
        Alcotest.(check string)
          "admission" "Ok 4"
          (admission ~__context ~card ~vgpu_type)
      )
  ; Alcotest.test_case "forget clears the field" `Quick
      ( with_card_and_type @@ fun ~__context ~card ~vgpu_type:_ ->
        Db.PGPU.set_requires_reset ~__context ~self:card ~value:true ;
        Xapi_gpu_health.forget ~__context ~card ~why:"a test" ;
        requires_reset ~__context ~card false
      )
  ]

let test =
  full_and_busy
  @ stuck
  @ never_stuck
  @ not_read
  @ failed_reads
  @ no_verdict
  @ whole_cards
  @ [
      Alcotest.test_case "health is the card's verdict alone" `Quick health_alone
    ]
  @ records
  @ confirmations
  @ writer
