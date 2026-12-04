open Idl_test_common

module GenPath = struct let test_data_path = "gpu_gen" end

module OldPath = struct let test_data_path = "test_data/gpumon" end

module C = Gpumon_interface.RPC_API (GenTestData (GenPath) (TJsonrpc))
module T = Gpumon_interface.RPC_API (TestOldRpcs (OldPath) (TJsonrpc))
open Gpumon_interface.Partition_helper.V1_0

(* Replies of the GPU partition helper *)
let placement : Geometry.placement = {start= 0; size= 1}

let profile : Geometry.profile =
  {
    profile_id= 47
  ; name= "MIG 1g.24gb"
  ; name_status= None
  ; instance_count= 4
  ; remaining= Value 3
  ; placements= [placement]
  ; signature=
      Value
        {
          slice_count= Value 1
        ; multiprocessor_count= Value 46
        ; copy_engine_count= Value 1
        ; decoder_count= Value 1
        ; encoder_count= Value 0
        ; jpeg_count= Value 1
        ; ofa_count= Value 0
        ; memory_size_mb= Value 24064
        ; capabilities= Null
        }
  }

let mig_mode mode raw : Mig_mode.t =
  {
    status= Known Section_status.Ok
  ; kind= Null
  ; capable= Value true
  ; current= Value (Known mode)
  ; pending= Value (Known mode)
  ; current_raw= Value raw
  ; pending_raw= Value raw
  }

let vgpu status kind vgpus : Vgpu.t option =
  Some {status= Known status; kind; vgpus}

let probe result reason : Probe.t option = Some {result= Known result; reason}

let partitions : Probe.reply =
  {
    schema= "gpu-partition-helper"
  ; schema_version= (0, 0)
  ; page= Some {index= 1; count= 1; size= 65536; encoding= "identity"}
  ; implementation=
      {name= "gpu-partition-helper"; version= "1.0"; backend= Known Nvml}
  ; command= ["mig"; "--id=0000:c4:00.0"; "--geometry"]
  ; status= Known Envelope.Status.Ok
  ; error= Null
  ; library=
      Value
        {name= "libnvidia-ml.so.1"; version= "595.80"; driver_version= "595.80"}
  ; device=
      Value
        {
          bdf= "0000:c4:00.0"
        ; library_bus_id= "00000000:C4:00.0"
        ; pci_device_id= Value "0x2bb510de"
        ; pci_subsystem_id= Null
        ; name= "NVIDIA RTX PRO 6000 Blackwell Server Edition"
        ; name_status= None
        ; architecture= Known Device.Architecture.Blackwell
        ; architecture_raw= 10
        }
  ; lock=
      Value
        {
          path= "/run/gpu.lock"
        ; inode= Value 12
        ; waited_ms= 0
        ; mode= Some (Known Lock.Mode.Shared)
        ; holders= None
        }
  ; data=
      Probe.make_data
        ~mig_mode:(mig_mode Mig_mode.Mode.Enabled 1)
        ~geometry:
          {
            status= Known Section_status.Ok
          ; kind= Null
          ; gpu_instances=
              Value
                [
                  {
                    gi_id= 3
                  ; profile_id= 47
                  ; profile_name= "MIG 1g.24gb"
                  ; name_status= None
                  ; placement
                  ; compute_instances= [{ci_id= 0; profile_id= 0; placement}]
                  }
                ]
          ; profiles_status= Known Geometry.Profiles_status.Ok
          ; profiles= Value [profile]
          ; profile_index_bound= Value {gi= 18; ci= 8}
          ; type_profiles=
              Value
                [
                  {
                    type_id= 1561
                  ; gi_profile_id= Value 47
                  ; max_instance_per_gi= Some (Value 1)
                  }
                ]
          }
        ?vgpu:
          (vgpu Section_status.Ok Null
             (Value [{uuid= "<vgpu-uuid>"; gi_id= Value 3; type_id= 1561}])
          )
        ?probe:(probe Probe.Case.Partitions Null)
        ()
  }

let none_carved =
  {
    partitions with
    data=
      Probe.make_data
        ~mig_mode:(mig_mode Mig_mode.Mode.Disabled 0)
        ~geometry:
          {
            status= Known Section_status.Ok
          ; kind= Null
          ; gpu_instances= Null
          ; profiles_status= Known Geometry.Profiles_status.Mig_disabled
          ; profiles= Null
          ; profile_index_bound= Null
          ; type_profiles= Null
          }
        ?vgpu:(vgpu Section_status.Ok Null (Value []))
        ?probe:(probe Probe.Case.None_carved Null)
        ()
  }

let library_call : Envelope.library_call =
  {
    function_= Value "nvmlDeviceGetActiveVgpus"
  ; code= Value 999
  ; name= Value "NVML_ERROR_UNKNOWN"
  ; text= Null
  }

let reply_error kind message library_call : Envelope.error =
  {kind= Known kind; message; library_call; symbol= Null; schema_majors= None}

let vgpus_unreadable =
  {
    partitions with
    status= Known Envelope.Status.Partial
  ; error=
      Value
        (reply_error Kind.Library_error "vGPUs unreadable" (Value library_call))
  ; data=
      {
        partitions.data with
        vgpu= vgpu Section_status.Error (Value (Known Kind.Library_error)) Null
      }
  }

let lock_timeout =
  {
    partitions with
    status= Known Envelope.Status.Error
  ; error= Value (reply_error Kind.Lock_timeout "host lock busy" Null)
  ; device= Null
  ; lock=
      Value
        {
          path= "/run/gpu.lock"
        ; inode= Null
        ; waited_ms= 5000
        ; mode= None
        ; holders=
            Some
              [
                {
                  pid= 4242
                ; name= "<process name>"
                ; state= "D"
                ; mode= Known Lock.Mode.Exclusive
                ; stuck_threads= Some [4243]
                }
              ]
        }
  ; data=
      Probe.make_data
        ?probe:(probe Probe.Case.Unreadable (Value (Known Kind.Lock_timeout)))
        ()
  }

let verb ?(status = Member.Known Version.Verb_status.Supported) ?max_duration_ms
    command : Version.verb =
  {command; status; max_duration_ms}

let version verbs : Version.reply =
  {
    schema= "gpu-partition-helper"
  ; schema_version= (0, 0)
  ; page= partitions.page
  ; implementation= partitions.implementation
  ; command= ["--version"]
  ; status= Known Envelope.Status.Ok
  ; error= Null
  ; library= partitions.library
  ; device= Null
  ; lock= Null
  ; data=
      Version.make_data
        ~schema_versions:[(0, 0)]
        ~verbs ~page_encodings:["identity"] ()
  }

(* A --version usage error: it has no data, which the helper writes as {} *)
let usage_error =
  {
    (version []) with
    status= Known Envelope.Status.Error
  ; error= Value (reply_error Kind.Usage "--schema=<major> is mandatory" Null)
  }

let creatable_type type_id = Creatable.make_vgpu_type ~type_id ()

(* Partitions' GPU instance 3, which can create two vGPU types *)
let entry_read =
  Creatable.make_entry ~gi_id:3 ~status:(Known Section_status.Ok) ~kind:Null
    ~library_call:Null
    ~vgpu_types:(Value [creatable_type 1561; creatable_type 1562])
    ()

(* The same GPU instance when its read failed, with the call of the sample
   above *)
let entry_failed =
  Creatable.make_entry ~gi_id:3 ~status:(Known Section_status.Error)
    ~kind:(Value (Known Kind.Library_error)) ~library_call:(Value library_call)
    ~vgpu_types:Null ()

(* A GPU instance whose read failed in the helper itself, with no call *)
let entry_internal =
  Creatable.make_entry ~gi_id:4 ~status:(Known Section_status.Error)
    ~kind:(Value (Known Kind.Internal)) ~library_call:Null ~vgpu_types:Null ()

let creatable_read entries =
  Creatable.make ~status:(Known Section_status.Ok) ~kind:Null
    ~gpu_instances:(Value entries) ()

let creatable_not_read status kind =
  Creatable.make ~status:(Known status) ~kind ~gpu_instances:Null ()

(* Partitions with a creatable section *)
let with_creatable section =
  {partitions with data= {partitions.data with creatable= Some section}}

let one_read = with_creatable (creatable_read [entry_read])

(* The canonical rpc format: members sorted by name *)
let rec canonical = function
  | Rpc.Dict members ->
      Rpc.Dict
        (List.map (fun (k, v) -> (k, canonical v)) members
        |> List.sort (fun (a, _) (b, _) -> String.compare a b)
        )
  | Rpc.Enum items ->
      Rpc.Enum (List.map canonical items)
  | rpc ->
      rpc

let json rpc = Jsonrpc.to_string (canonical rpc)

(* Sets the member at a path, or removes it *)
let rec edit rpc (path, value) =
  match (path, rpc) with
  | [k], Rpc.Dict ms when Option.is_some value || List.mem_assoc k ms ->
      Rpc.Dict
        (List.remove_assoc k ms
        @ Option.to_list (Option.map (fun v -> (k, v)) value)
        )
  | k :: path, Rpc.Dict ms when List.mem_assoc k ms ->
      Rpc.Dict
        ((k, edit (List.assoc k ms) (path, value)) :: List.remove_assoc k ms)
  | _ ->
      Alcotest.failf "edit: no member at %s" (String.concat "." path)

(* edit indexes no list, so a row that edits an item writes the whole list
   again: its first item edited, then the others *)
let first_edited typ path (first, others) edits =
  let item = Rpcmarshal.marshal typ in
  ( path
  , Some
      (Rpc.Enum (List.fold_left edit (item first) edits :: List.map item others))
  )

(* The one entry of a creatable section, edited *)
let entry_edited entry =
  first_edited Creatable.typ_of_entry
    ["data"; "creatable"; "gpu_instances"]
    (entry, [])

(* The first vGPU type of entry_read, edited *)
let type_edited =
  first_edited Creatable.typ_of_vgpu_type ["vgpu_types"]
    (creatable_type 1561, [creatable_type 1562])

(* What the reader makes of a written reply after the edits. Each case also
   checks whether Envelope.Core reads it. *)
type outcome =
  (* Written back as edited *)
  | Kept
  (* Written back without the edits *)
  | Dropped
  (* Data whose members are all unknown: data with no sections, written {} *)
  | No_sections
  (* Refused, while Envelope.Core reads it *)
  | Core_only
  (* Refused, and Envelope.Core refuses it too *)
  | Refused

let case typ (name, reply, edits, outcome) =
  let write = Rpcmarshal.marshal typ in
  let input = List.fold_left edit (write reply) in
  let test () =
    let expected =
      match outcome with
      | Kept ->
          (json (input edits), true)
      | Dropped ->
          (json (input []), true)
      | No_sections ->
          (json (input (edits @ [(["data"], Some (Rpc.Dict []))])), true)
      | Core_only ->
          ("refused", true)
      | Refused ->
          ("refused", false)
    in
    let rpc = input edits in
    ( Rpcmarshal.unmarshal typ rpc
      |> Result.fold ~error:(fun _ -> "refused") ~ok:(fun r -> json (write r))
    , Rpcmarshal.unmarshal Envelope.Core.typ_of rpc |> Result.is_ok
    )
    |> Alcotest.(check (pair string bool)) name expected
  in
  (name, `Quick, test)

let major_2 = (["schema_version"], Some (Rpc.Enum [Rpc.Int 2L; Rpc.Int 0L]))

let cases =
  [
    ("a reply with partitions reads back as written", partitions, [], Kept)
  ; ("a reply with none carved reads back as written", none_carved, [], Kept)
  ; ("a partial reply reads back as written", vgpus_unreadable, [], Kept)
  ; ("a lock timeout reply reads back as written", lock_timeout, [], Kept)
  ; ("a reply without page reads back", {partitions with page= None}, [], Kept)
  ; ( "device absent: only Core reads"
    , partitions
    , [(["device"], None)]
    , Core_only
    )
  ; ( "an integer as a string: refused"
    , partitions
    , [(["page"; "index"], Some (Rpc.String "1"))]
    , Refused
    )
  ; ( "an integer beyond OCaml's int: only Core reads"
    , partitions
    , [(["data"; "mig_mode"; "current_raw"], Some (Rpc.Int Int64.max_int))]
    , Core_only
    )
  ; ( "command absent: only Core reads"
    , partitions
    , [(["command"], None)]
    , Core_only
    )
  ; ( "geometry kind absent: only Core reads"
    , partitions
    , [(["data"; "geometry"; "kind"], None)]
    , Core_only
    )
  ; ( "vgpus not a list: only Core reads"
    , partitions
    , [(["data"; "vgpu"; "vgpus"], Some (Rpc.Int 3L))]
    , Core_only
    )
  ; ( "a newer helper's probe result is kept"
    , partitions
    , [(["data"; "probe"; "result"], Some (Rpc.String "x_future"))]
    , Kept
    )
  ; ( "a newer helper's member is dropped"
    , partitions
    , [(["data"; "x_future"], Some (Rpc.Int 1L))]
    , Dropped
    )
  ; ( "major 2 data with only unknown members: data with no sections"
    , partitions
    , [major_2; (["data"], Some (Rpc.Dict [("x_future", Rpc.Int 1L)]))]
    , No_sections
    )
  ; ( "major 2 without data: only Core reads"
    , partitions
    , [major_2; (["data"], None)]
    , Core_only
    )
  ; ( "a creatable section not attempted reads back as written"
    , with_creatable (creatable_not_read Section_status.Not_attempted Null)
    , [(["data"; "creatable"; "gpu_instances"], Some Rpc.Null)]
    , Kept
    )
  ; ( "a creatable entry without gi_id: only Core reads the reply"
    , one_read
    , [entry_edited entry_read [(["gi_id"], None)]]
    , Core_only
    )
  ; ( "a creatable type id beyond an OCaml int: only Core reads the reply"
    , one_read
    , [
        entry_edited entry_read
          [type_edited [(["type_id"], Some (Rpc.Int Int64.max_int))]]
      ]
    , Core_only
    )
  ]

let version_data sections =
  Version.make_data
    ~schema_versions:[(0, 0)]
    ~verbs:[] ~page_encodings:["identity"] ?sections ()

let version_cases =
  [
    ( "a --version reply reads back as written"
    , version [verb "--version"; verb "mig --geometry"]
    , []
    , Kept
    )
  ; ( "a command's maximum duration reads back"
    , version [verb ~max_duration_ms:3000 "mig --geometry"]
    , []
    , Kept
    )
  ; ( "a newer helper's command status is kept"
    , version [verb ~status:(Unknown "retired") "mig --geometry"]
    , []
    , Kept
    )
  ; ( "a usage error with data {}: only Core reads"
    , usage_error
    , [(["data"], Some (Rpc.Dict []))]
    , Core_only
    )
  ]

(* The wire names come from the field names, but for the one [@key] *)
let library_call_on_the_wire () =
  Alcotest.(check string)
    "library call"
    (json
       (Jsonrpc.of_string
          {|{"function":"nvmlDeviceGetActiveVgpus","code":999,"name":"NVML_ERROR_UNKNOWN","text":null}|}
       )
    )
    (json (Rpcmarshal.marshal Envelope.typ_of_library_call library_call))

let ok r = Result.fold r ~ok:Fun.id ~error:(fun (`Msg m) -> Alcotest.fail m)

(* Whether a string reads as a Known value, which a round trip cannot see:
   only the exact lower-case spelling of a known value does, and a kind that is
   not a probe's reads as Unknown. *)
let reads typ value ~known () =
  ok (Rpcmarshal.unmarshal typ (Rpc.String value))
  |> ( function Member.Known _ -> true | Member.Unknown _ -> false )
  |> Alcotest.(check bool) value known

(* What a JSON text reads as, compared with the value expected, as written *)
let read typ wire expected () =
  let written v = json (Rpcmarshal.marshal typ v) in
  Alcotest.(check string)
    wire (written expected)
    (written (ok (Rpcmarshal.unmarshal typ (Jsonrpc.of_string wire))))

(* What Envelope.Core reads from a reply written with the whole type, against
   the members it shares with the reply, both as written *)
let core_reads (reply : Probe.reply) =
  let error (e : Envelope.error) : Envelope.Core.error =
    {kind= e.kind; message= e.message; schema_majors= e.schema_majors}
  in
  let shared : Envelope.Core.t =
    {
      schema= reply.schema
    ; schema_version= reply.schema_version
    ; page= reply.page
    ; status= reply.status
    ; error= (match reply.error with Null -> Null | Value e -> Value (error e))
    }
  in
  read Envelope.Core.typ_of
    (Jsonrpc.to_string (Rpcmarshal.marshal Probe.typ_of_reply reply))
    shared

let type_profile max_instance_per_gi : Geometry.type_profile =
  {type_id= 1561; gi_profile_id= Value 47; max_instance_per_gi}

(* Each sample is written with V1_0's types, so it must carry V1_0's version *)
let carries_v1_0 name carried =
  ( name ^ " carries V1_0's schema_version"
  , `Quick
  , fun () -> Alcotest.(check (pair int int)) name schema_version carried
  )

let samples =
  [
    carries_v1_0 "partitions" partitions.schema_version
  ; carries_v1_0 "none carved" none_carved.schema_version
  ; carries_v1_0 "a partial reply" vgpus_unreadable.schema_version
  ; carries_v1_0 "a lock timeout" lock_timeout.schema_version
  ; carries_v1_0 "--version" (version []).schema_version
  ; carries_v1_0 "a usage error" usage_error.schema_version
  ]

(* The names of the members a value is written with, sorted *)
let members_written = function
  | Rpc.Dict members ->
      List.sort String.compare (List.map fst members)
  | rpc ->
      Alcotest.failf "written as %s, not as an object" (Rpc.to_string rpc)

let creatable_not_written_by_default () =
  Alcotest.(check (list string))
    "members written" []
    (members_written (Rpcmarshal.marshal Probe.typ_of_data (Probe.make_data ())))

(* The creatable section exactly as it goes on the wire, written by hand. The
   helper that writes this reply is another program, so these member names
   and nulls are a protocol that the types cannot check: a renamed field, a
   [@key], or a missing list written as [] instead of null still compiles and
   still reads back unchanged, and only this literal fails then. Members are
   compared sorted by name, so their order does not matter *)
let creatable_on_the_wire () =
  Alcotest.(check string)
    "creatable section"
    (json
       (Jsonrpc.of_string
          {|{"status": "ok", "kind": null,
             "gpu_instances": [
               {"gi_id": 3, "status": "ok", "kind": null,
                "library_call": null,
                "vgpu_types": [{"type_id": 1561}, {"type_id": 1562}]},
               {"gi_id": 4, "status": "error", "kind": "internal",
                "library_call": null, "vgpu_types": null}]}|}
       )
    )
    (json
       (Rpcmarshal.marshal Creatable.typ_of
          (creatable_read [entry_read; entry_internal])
       )
    )

let sections_not_written_by_default () =
  Alcotest.(check (list string))
    "members written"
    ["page_encodings"; "schema_versions"; "verbs"]
    (members_written
       (Rpcmarshal.marshal Version.typ_of_data (version_data None))
    )

(* The newest check, written once and never edited when a snapshot is
   added: it follows every section of 1.0 into the newest snapshot. It
   names the newest snapshot on purpose: it is a check, not a view. A
   snapshot that adds sections adds the same check for them *)
module Newest = Gpumon_interface.Partition_helper

(* Every section of 1.0, read from the typ of its sections, so that a
   section added to 1.0 is in the newest check with no edit here *)
let sections_of_1_0 () =
  match Sections.typ_of_known with
  | Rpc.Types.Variant {variants; _} ->
      List.map
        (fun (Rpc.Types.BoxedTag {Rpc.Types.tname; _}) ->
          ok (Rpcmarshal.unmarshal Sections.typ_of_known (Rpc.String tname))
        )
        variants
  | Rpc.Types.Basic _ | Rpc.Types.Struct _ | Rpc.Types.Abstract _ ->
      Alcotest.fail "the typ of the sections of 1.0 is not a variant"

(* Checked when this compiles: the newest Version lists sections in the
   newest snapshot's names *)
let _version_lists_newest_sections (sections : Newest.Sections.t list option)
    (data : Newest.Version.data) : Newest.Version.data =
  {data with sections}

let newest_name section =
  (Newest.Sections.token (Newest.Sections.of_v1_0 section) :> string)

let newest_reads_1_0_names () =
  List.iter
    (fun section ->
      match Newest.Sections.of_token (Sections.token section) with
      | Newest.Member.Known read ->
          Alcotest.(check string)
            "section" (newest_name section)
            (Newest.Sections.token read :> string)
      | Newest.Member.Unknown name ->
          Alcotest.failf "read back as an unknown section: %s" name
    )
    (sections_of_1_0 ())

let types ids = Member.Value (List.map creatable_type ids)

(* An ok entry on page 1 *)
let ok_entry ~gi_id ids =
  Creatable.make_entry ~gi_id ~status:(Known Section_status.Ok) ~kind:Null
    ~library_call:Null ~vgpu_types:(types ids) ()

(* The slices of entries on the pages after the first, built from this one
   value by record update, so that a member added to Creatable.Next.entry
   changes one literal *)
let base_slice : Creatable.Next.entry =
  {gi_id= 0; status= None; kind= None; library_call= None; vgpu_types= Value []}

(* An entry of page 1 as a later page holds it for GPU instance gi_id: the
   slice that continues it, with only its list, or the slice that starts it,
   with every member. gi_id is passed in, not read from the entry, so that
   the GPU instances a case names come from the case, not from
   Creatable.make_entry *)
let continuing ~gi_id (e : Creatable.entry) =
  {base_slice with gi_id; vgpu_types= e.vgpu_types}

let starting ~gi_id (e : Creatable.entry) =
  {
    (continuing ~gi_id e) with
    status= Some e.status
  ; kind= Some e.kind
  ; library_call= Some e.library_call
  }

(* A slice that continues an entry, and a slice that starts an ok entry *)
let slice ~gi_id ids = continuing ~gi_id (ok_entry ~gi_id ids)

let start ~gi_id ids = starting ~gi_id (ok_entry ~gi_id ids)

let pages first next : Creatable.pages = {first; next}

(* A page that carries the section, read *)
let carried section = Ok (Some section)

(* Page 1 with an ok section of these entries *)
let page_1 entries = carried (creatable_read entries)

(* Page 1 with GPU instance 1's ok entry, which lists type 10 *)
let page_1_gi_1 = page_1 [ok_entry ~gi_id:1 [10]]

(* Page 1 with a section not attempted, which opens no list *)
let page_1_not_attempted =
  carried (creatable_not_read Section_status.Not_attempted Null)

(* A page after the first that holds these slices of the list *)
let later slices = carried {Creatable.Next.gpu_instances= Some slices}

let unreadable = Error (`Msg "unreadable")

let listed ids = Creatable.Listed (List.map creatable_type ids)

let every gi_ids (read : Creatable.read) =
  List.map (fun gi_id -> (gi_id, read)) gi_ids

(* A view as a failing check prints it *)
let string_of_view v = json (Rpcmarshal.marshal Creatable.typ_of_view v)

let view = Alcotest.testable (Fmt.of_to_string string_of_view) ( = )

(* What these pages give for these GPU instances, read for a run that asked
   for these sections: per_gi, and the ids that name no GPU instance *)
let view_of ~asked ~gi_ids pages ~unmatched per_gi () =
  Alcotest.check view "view"
    {per_gi; unmatched= Creatable.First_met.of_list Fun.id unmatched}
    (Creatable.per_gpu_instance ~asked ~gi_ids pages)

(* For a run that asked for the creatable section, where no entry is left
   unmatched *)
let view_reads =
  view_of ~asked:[Sections.token Sections.Creatable] ~unmatched:[]

(* For a run that did not ask for it: every GPU instance reads as not
   asked *)
let view_not_asked ~gi_ids pages =
  view_of ~asked:[] ~gi_ids pages ~unmatched:[]
    (every gi_ids (Not_read Not_asked))

(* One named case per value *)
let each name test values = List.map (fun v -> (name v, test v)) values

(* Where a case puts e, the entry of GPU instance gi_id that it reads.
   On_page_1: e alone on page 1. Starts_on_page_2: page 1 holds GPU instance
   1's ok entry, which lists type 10 and is read too, so gi_id must not be 1;
   page 2 starts e, with every member. Continues_on_page_2: page 1 holds an
   ok entry of gi_id that lists type 10; page 2 continues it with e's list,
   and e's other members are not used *)
type layout = On_page_1 | Starts_on_page_2 | Continues_on_page_2

(* What GPU instance gi_id reads as, with its entry e laid out so *)
let entry_reads laid_out ~gi_id (e : Creatable.entry) expected =
  match laid_out with
  | On_page_1 ->
      view_reads ~gi_ids:[gi_id] (pages (page_1 [e]) []) [(gi_id, expected)]
  | Starts_on_page_2 ->
      view_reads ~gi_ids:[1; gi_id]
        (pages page_1_gi_1 [later [starting ~gi_id e]])
        [(1, listed [10]); (gi_id, expected)]
  | Continues_on_page_2 ->
      view_reads ~gi_ids:[gi_id]
        (pages (page_1 [ok_entry ~gi_id [10]]) [later [continuing ~gi_id e]])
        [(gi_id, expected)]

(* Pages that give no GPU instance a list: each one asked about reads as not
   read, for cause *)
let none_read ~gi_ids pages cause =
  view_reads ~gi_ids pages (every gi_ids (Not_read cause))

(* Page 1 alone, with a section of this status, kind and list *)
let section_reads ~gi_ids ~status ~kind ~gpu_instances cause =
  none_read ~gi_ids
    (pages (carried (Creatable.make ~status ~kind ~gpu_instances ())) [])
    cause

(* What entry_failed reads as *)
let failed_read =
  Creatable.Failed
    {kind= Known Kind.Library_error; library_call= Some library_call}

(* GPU instance 1's ok entry with a null list *)
let null_list_entry = {(ok_entry ~gi_id:1 []) with vgpu_types= Null}

(* The type ids just outside 0 .. 2^32 - 1, then those bounds, each the one
   type of GPU instance 1's ok entry on page 1 *)
let type_id_bounds =
  let one_type id = entry_reads On_page_1 ~gi_id:1 (ok_entry ~gi_id:1 [id]) in
  each
    (Printf.sprintf "a type id of %d reads as out of range")
    (fun id -> one_type id (Not_read Out_of_range))
    [-1; 4294967296]
  @ each
      (Printf.sprintf "a type id of %d reads as its list")
      (fun id -> one_type id (listed [id]))
      [0; 4294967295]

let values =
  [
    ("enabled is a known mode", reads Mig_mode.Mode.typ_of "enabled" ~known:true)
  ; ( "Enabled is an unknown mode"
    , reads Mig_mode.Mode.typ_of "Enabled" ~known:false
    )
  ; ( "caller_timeout, a reader's own reason, is an unknown kind"
    , reads Kind.typ_of "caller_timeout" ~known:false
    )
  ; ( "insufficient_resources, a later command's kind, is an unknown kind"
    , reads Kind.typ_of "insufficient_resources" ~known:false
    )
  ; ( "a library call is written with its wire names and null"
    , library_call_on_the_wire
    )
  ; ( "max_instance_per_gi left out reads None"
    , read Geometry.typ_of_type_profile {|{"type_id":1561,"gi_profile_id":47}|}
        (type_profile None)
    )
  ; ( "max_instance_per_gi null reads Some Null"
    , read Geometry.typ_of_type_profile
        {|{"type_id":1561,"gi_profile_id":47,"max_instance_per_gi":null}|}
        (type_profile (Some Null))
    )
  ; ( "max_instance_per_gi 1 reads Some (Value 1)"
    , read Geometry.typ_of_type_profile
        {|{"type_id":1561,"gi_profile_id":47,"max_instance_per_gi":1}|}
        (type_profile (Some (Value 1)))
    )
  ; ("Envelope.Core reads the page a reply carries", core_reads partitions)
  ; ( "Envelope.Core reads the schema majors an error carries"
    , core_reads
        {
          lock_timeout with
          page= None
        ; error=
            Value
              {
                (reply_error Kind.Schema_unsupported "major 2 only" Null) with
                schema_majors= Some [2]
              }
        }
    )
  ; ( "a maximum duration that is not an integer reads None"
    , read Version.typ_of_verb
        {|{"command":"--version","status":"supported","max_duration_ms":3.5}|}
        (verb "--version")
    )
  ; ( "probe data built without the creatable argument writes no creatable \
       member"
    , creatable_not_written_by_default
    )
  ; ( "a creatable section is written with its wire names and nulls"
    , creatable_on_the_wire
    )
  ; ( "a --version reply's sections read back as written"
    , read Version.typ_of_data
        {|{"schema_versions": [[0, 0]], "verbs": [],
           "page_encodings": ["identity"], "sections": ["creatable"]}|}
        (version_data (Some [Known Sections.Creatable]))
    )
  ; ( "--version data built without the sections argument has none"
    , sections_not_written_by_default
    )
  ; ( "the newest snapshot reads every section name of 1.0 back as that section"
    , newest_reads_1_0_names
    )
  ; ( "one page gives each GPU instance its list"
    , view_reads ~gi_ids:[1; 2]
        (pages (page_1 [ok_entry ~gi_id:1 [10; 11]; ok_entry ~gi_id:2 []]) [])
        [(1, listed [10; 11]); (2, listed [])]
    )
  ; ( "an entry continued on the next page reads as one list, in page order"
    , view_reads ~gi_ids:[1; 2]
        (pages
           (page_1 [ok_entry ~gi_id:1 [10; 11]])
           [later [slice ~gi_id:1 [12]; start ~gi_id:2 [20]]]
        )
        [(1, listed [10; 11; 12]); (2, listed [20])]
    )
  ; ( "an entry continued over three pages reads as one list"
    , view_reads ~gi_ids:[1; 2]
        (pages page_1_gi_1
           [
             later [slice ~gi_id:1 [11]]
           ; later [slice ~gi_id:1 [12]; start ~gi_id:2 []]
           ]
        )
        [(1, listed [10; 11; 12]); (2, listed [])]
    )
  ; ( "a GPU instance named twice on one page reads as a duplicate"
    , view_reads ~gi_ids:[1; 2]
        (pages
           (page_1
              [
                ok_entry ~gi_id:1 [5]
              ; ok_entry ~gi_id:1 [6]
              ; ok_entry ~gi_id:2 []
              ]
           )
           []
        )
        [(1, Not_read Duplicate_entry); (2, listed [])]
    )
  ; ( "a continued ok entry with a null list is malformed"
    , entry_reads Continues_on_page_2 ~gi_id:1 null_list_entry
        (Not_read Entry_malformed)
    )
  ; ( "a section asked for that no page carries reads as absent"
    , none_read ~gi_ids:[1; 2] (pages (Ok None) [Ok None]) Section_absent
    )
  ; ( "an ok section whose list is null on page 1 is malformed"
    , section_reads ~gi_ids:[1] ~status:(Known Section_status.Ok) ~kind:Null
        ~gpu_instances:Null Section_malformed
    )
  ; ( "a section not attempted reads as not attempted for every GPU instance"
    , section_reads ~gi_ids:[1; 2] ~status:(Known Section_status.Not_attempted)
        ~kind:Null ~gpu_instances:Null Section_not_attempted
    )
  ; ( "a failed section reads with its kind for every GPU instance"
    , section_reads ~gi_ids:[1; 2] ~status:(Known Section_status.Error)
        ~kind:(Value (Known Kind.Not_supported)) ~gpu_instances:Null
        (Section_failed (Known Kind.Not_supported))
    )
  ; ( "a failed section without a kind is malformed"
    , section_reads ~gi_ids:[1] ~status:(Known Section_status.Error) ~kind:Null
        ~gpu_instances:Null Section_malformed
    )
  ; ( "a newer helper's section status reads as unknown"
    , section_reads ~gi_ids:[1] ~status:(Unknown "x_future") ~kind:Null
        ~gpu_instances:Null (Section_status_unknown "x_future")
    )
  ; ( "a GPU instance without an entry reads as no entry"
    , view_reads ~gi_ids:[1; 2] (pages page_1_gi_1 [])
        [(1, listed [10]); (2, Not_read No_entry)]
    )
  ; ( "a failed entry reads with its kind and its call"
    , entry_reads On_page_1 ~gi_id:3 entry_failed failed_read
    )
  ; ( "a failed entry without a kind is malformed"
    , entry_reads On_page_1 ~gi_id:3
        {entry_failed with kind= Null}
        (Not_read Entry_malformed)
    )
  ; ( "a failed entry without a call reads with its kind alone"
    , entry_reads On_page_1 ~gi_id:4 entry_internal
        (Failed {kind= Known Kind.Internal; library_call= None})
    )
  ; ( "an entry not attempted reads as not attempted"
    , entry_reads On_page_1 ~gi_id:1
        {null_list_entry with status= Known Section_status.Not_attempted}
        (Not_read Entry_not_attempted)
    )
  ; ( "a newer helper's entry status reads as unknown"
    , entry_reads On_page_1 ~gi_id:1
        {(ok_entry ~gi_id:1 [10]) with status= Unknown "x_future"}
        (Not_read (Entry_status_unknown "x_future"))
    )
  ]
  @ type_id_bounds
  @ [
      ( "the entries of a section that is not ok are not read"
      , section_reads ~gi_ids:[1] ~status:(Known Section_status.Error)
          ~kind:(Value (Known Kind.Not_supported))
          ~gpu_instances:(Value [ok_entry ~gi_id:9 [1]])
          (Section_failed (Known Kind.Not_supported))
      )
    ; ( "results come in the order of the GPU instances given"
      , view_reads ~gi_ids:[2; 1]
          (pages (page_1 [ok_entry ~gi_id:1 [10]; ok_entry ~gi_id:2 [20]]) [])
          [(2, listed [20]); (1, listed [10])]
      )
    ; ( "an entry that starts on page 2 reads as its list"
      , entry_reads Starts_on_page_2 ~gi_id:2 (ok_entry ~gi_id:2 [20])
          (listed [20])
      )
    ; ( "pages of a run that did not ask read as not asked for every GPU \
         instance"
      , view_not_asked ~gi_ids:[1; 2] (pages (Ok None) [Ok None])
      )
    ; ( "a creatable section a run did not ask for is not read"
      , view_not_asked ~gi_ids:[1; 2]
          (pages (page_1 [ok_entry ~gi_id:1 [10]; ok_entry ~gi_id:2 []]) [])
      )
    ; ( "a GPU instance the reply names twice reads as a duplicate when its \
         entries are on two pages"
      , view_reads ~gi_ids:[1; 2; 1]
          (pages page_1_gi_1 [later [slice ~gi_id:1 [11]; start ~gi_id:2 []]])
          [
            (1, Not_read Duplicate_entry)
          ; (2, listed [])
          ; (1, Not_read Duplicate_entry)
          ]
      )
    ; ( "a creatable section unreadable on page 1 is malformed, never absent"
      , none_read ~gi_ids:[1] (pages unreadable []) Section_malformed
      )
    ; ( "a failed entry that starts on page 2 reads with its kind and its call"
      , entry_reads Starts_on_page_2 ~gi_id:3 entry_failed failed_read
      )
    ; ( "a slice that continues a failed entry is malformed"
      , view_reads ~gi_ids:[3]
          (pages (page_1 [entry_failed]) [later [slice ~gi_id:3 [1]]])
          [(3, Not_read Entry_malformed)]
      )
    ; ( "an entry that starts on a later page without its kind is malformed"
      , view_reads ~gi_ids:[1; 2]
          (pages page_1_gi_1 [later [{(start ~gi_id:2 [20]) with kind= None}]])
          [(1, listed [10]); (2, Not_read Entry_malformed)]
      )
    ; ( "an entry that starts on pages 2 and 3 reads as a duplicate"
      , view_reads ~gi_ids:[1; 2]
          (pages page_1_gi_1
             [later [start ~gi_id:2 [20]]; later [start ~gi_id:2 [21]]]
          )
          [(1, listed [10]); (2, Not_read Duplicate_entry)]
      )
    ; ( "a slice whose page before ends with another GPU instance reads as a \
         slice without a start"
      , view_reads ~gi_ids:[1; 2]
          (pages
             (page_1 [ok_entry ~gi_id:1 [10]; ok_entry ~gi_id:2 [20]])
             [later [slice ~gi_id:1 [11]]]
          )
          [(1, Not_read Slice_without_start); (2, listed [20])]
      )
    ; ( "a type id out of range in a later slice reads as out of range"
      , entry_reads Continues_on_page_2 ~gi_id:1
          (ok_entry ~gi_id:1 [4294967296])
          (Not_read Out_of_range)
      )
    ; ( "a slice naming no GPU instance is reported once, also over several \
         pages"
      , view_of
          ~asked:[Sections.token Sections.Creatable]
          ~gi_ids:[1]
          (pages
             (page_1 [ok_entry ~gi_id:9 [1]])
             [later [slice ~gi_id:9 [2]; start ~gi_id:1 []]]
          )
          ~unmatched:[9]
          [(1, listed [])]
      )
    ; ( "ids are kept once each, in the order first met"
      , fun () ->
          Alcotest.(check (list int))
            "ids" [8; 9; 7]
            (Creatable.First_met.of_list Fun.id [8; 9; 8; 7; 9] :> int list)
      )
    ; ( "a slice on page 3 after a page that does not carry the list reads as \
         a slice without a start"
      , view_reads ~gi_ids:[1]
          (pages page_1_gi_1 [Ok None; later [slice ~gi_id:1 [11]]])
          [(1, Not_read Slice_without_start)]
      )
    ; ( "an entry that starts on page 1 and again on page 2 reads as a duplicate"
      , view_reads ~gi_ids:[1]
          (pages page_1_gi_1 [later [start ~gi_id:1 [11]]])
          [(1, Not_read Duplicate_entry)]
      )
    ; ( "a slice on a later page with a kind but no status is malformed"
      , view_reads ~gi_ids:[1]
          (pages page_1_gi_1
             [later [{(slice ~gi_id:1 [11]) with kind= Some Null}]]
          )
          [(1, Not_read Entry_malformed)]
      )
    ; ( "a slice without status that is not the first of its page's list reads \
         as a slice without a start"
      , view_reads ~gi_ids:[1; 2]
          (pages page_1_gi_1 [later [start ~gi_id:2 [20]; slice ~gi_id:1 [11]]])
          [(1, Not_read Slice_without_start); (2, listed [20])]
      )
    ; ( "a later page without the section reads as no slice there"
      , view_reads ~gi_ids:[1] (pages page_1_gi_1 [Ok None]) [(1, listed [10])]
      )
    ; ( "a later page whose section cannot be read makes the section malformed"
      , none_read ~gi_ids:[1] (pages page_1_gi_1 [unreadable]) Section_malformed
      )
    ; ( "slices on a later page when page 1's section is not attempted make \
         the section malformed"
      , none_read ~gi_ids:[1]
          (pages page_1_not_attempted [later [start ~gi_id:1 [10]]])
          Section_malformed
      )
    ; ( "slices on a later page when page 1 has no section make the section \
         malformed"
      , none_read ~gi_ids:[1]
          (pages (Ok None) [later [start ~gi_id:1 [10]]])
          Section_malformed
      )
    ; ( "an empty later list after a section not attempted reads as not \
         attempted"
      , none_read ~gi_ids:[1]
          (pages page_1_not_attempted [later []])
          Section_not_attempted
      )
    ; ( "a later section without its list, with no section on page 1, reads as \
         absent"
      , none_read ~gi_ids:[1]
          (pages (Ok None) [carried {Creatable.Next.gpu_instances= None}])
          Section_absent
      )
    ; ( "an ok entry with a kind and a failed call reads as its list"
      , entry_reads On_page_1 ~gi_id:1
          {
            (ok_entry ~gi_id:1 [10]) with
            kind= Value (Known Kind.Internal)
          ; library_call= Value library_call
          }
          (listed [10])
      )
    ; ( "an ok entry whose list is null on page 1 is malformed"
      , entry_reads On_page_1 ~gi_id:1 null_list_entry (Not_read Entry_malformed)
      )
    ; ( "unreadable pages of a run that did not ask read as not asked"
      , view_not_asked ~gi_ids:[1] (pages unreadable [unreadable])
      )
    ]

(* Minor version 1.1: the reply of a command that changes the GPU *)
module V1_1 = Gpumon_interface.Partition_helper.V1_1
module Write = V1_1.Write
module Write_kind = V1_1.Write_kind

(* The names of an enumeration as the writer spells them: the constructor
   names in lower case, read from the typ of the enumeration *)
let lower_names variants =
  List.map
    (fun (Rpc.Types.BoxedTag {Rpc.Types.tname; _}) ->
      String.lowercase_ascii tname
    )
    variants

let write_kind_names =
  match Write_kind.typ_of_known with
  | Rpc.Types.Variant {variants; _} ->
      lower_names variants
  | Rpc.Types.Basic _ | Rpc.Types.Struct _ | Rpc.Types.Abstract _ ->
      Alcotest.fail "the typ of the write kinds is not a variant"

let kind_names_of_1_0 =
  match Kind.typ_of_known with
  | Rpc.Types.Variant {variants; _} ->
      lower_names variants
  | Rpc.Types.Basic _ | Rpc.Types.Struct _ | Rpc.Types.Abstract _ ->
      Alcotest.fail "the typ of the kinds of 1.0 is not a variant"

(* A value compared as the wire text it is written as *)
let on_the_wire typ =
  Alcotest.testable
    (fun ppf v -> Fmt.string ppf (json (Rpcmarshal.marshal typ v)))
    ( = )

let error_kind = on_the_wire Write.Error_kind.typ_of

let report = on_the_wire Write.typ_of_report

(* How a string reads as the kind of a write reply's error *)
let error_kind_reads value (expected : Write.Error_kind.t) () =
  ok (Rpcmarshal.unmarshal Write.Error_kind.typ_of (Rpc.String value))
  |> Alcotest.check error_kind value expected

(* The write kinds and the kinds of 1.0 do not overlap: each reads as Unknown
   with the other's type, and the type's own reads as Known *)
let write_kind_names_are_disjoint_from_1_0_kinds () =
  List.iter
    (fun name -> reads Kind.typ_of name ~known:false ())
    write_kind_names ;
  List.iter
    (fun name -> reads Write_kind.typ_of name ~known:true ())
    write_kind_names ;
  List.iter
    (fun name -> reads Write_kind.typ_of name ~known:false ())
    kind_names_of_1_0 ;
  List.iter
    (fun name -> reads Kind.typ_of name ~known:true ())
    kind_names_of_1_0

(* A reader of Envelope.Core, which a write reply's error also satisfies,
   keeps the write kind it does not know as the string it read *)
let core_reader_reads_a_write_kind_as_unknown () =
  let wire =
    {|{"schema":"gpu-partition-helper","schema_version":[0,0],"status":"error","error":{"kind":"vgpu_resident","message":"a vGPU runs"}}|}
  in
  match
    ok (Rpcmarshal.unmarshal Envelope.Core.typ_of (Jsonrpc.of_string wire))
  with
  | {error= Value {kind= Member.Unknown kind; _}; _} ->
      Alcotest.(check string) "kind" "vgpu_resident" kind
  | _ ->
      Alcotest.fail "the write kind did not read as Unknown"

let destroy_command = ["mig"; "--id=0000:c4:00.0"; "--destroy-instance"]

let create_command =
  ["mig"; "--id=0000:c4:00.0"; "--create-instances"; "--instances=19:4,14:0"]

let write_reply ?(command = destroy_command) ?(error = Member.Null)
    ?(status = Envelope.Status.Ok) report : Write.reply =
  {
    schema= partitions.schema
  ; schema_version= partitions.schema_version
  ; page= None
  ; implementation= partitions.implementation
  ; command
  ; status= Known status
  ; error
  ; library= partitions.library
  ; device= partitions.device
  ; lock= partitions.lock
  ; data= {report}
  }

let write_error kind : Write.nullable_error =
  Value
    {
      kind
    ; message= "refused"
    ; library_call= Null
    ; symbol= Null
    ; schema_majors= None
    }

let destroyed : Write.report =
  {
    result= Known Write.Outcome.Destroyed
  ; partition= Value {profile_id= 19; placement= {start= 4; size= 1}}
  ; mig_mode= None
  ; created= None
  }

let absent : Write.report =
  {
    result= Known Write.Outcome.Absent
  ; partition= Null
  ; mig_mode= None
  ; created= None
  }

let mode_set : Write.report =
  {
    result= Known Write.Outcome.Set
  ; partition= Null
  ; mig_mode= Some (mig_mode Mig_mode.Mode.Disabled 0)
  ; created= None
  }

let mode_already : Write.report =
  {mode_set with result= Known Write.Outcome.Already}

let created_two : Write.report =
  {
    absent with
    result= Known Write.Outcome.Created
  ; created=
      Some
        [
          {
            profile_id= 19
          ; placement= {start= 4; size= 1}
          ; gi_id= 3
          ; ci_id= Value 0
          }
        ; {
            profile_id= 14
          ; placement= {start= 0; size= 2}
          ; gi_id= 5
          ; ci_id= Value 0
          }
        ]
  }

let rollback_failed_one_remains : Write.report =
  {
    absent with
    result= Known Write.Outcome.Created
  ; created=
      Some
        [
          {profile_id= 14; placement= {start= 0; size= 2}; gi_id= 5; ci_id= Null}
        ]
  }

let write_cases =
  [
    ( "a write reply that destroyed an instance reads back as written"
    , write_reply (Some destroyed)
    , []
    )
  ; ( "a write reply that found the instance absent reads back as written"
    , write_reply (Some absent)
    , []
    )
  ; ( "a write reply with an outcome of a later minor reads back as written"
    , write_reply (Some {absent with result= Unknown "reduced"})
    , []
    )
  ; ( "a write reply with a write kind in error reads back as written"
    , write_reply ~status:Envelope.Status.Error
        ~error:
          (write_error (Known (Write.Error_kind.Write Write_kind.Vgpu_resident)))
        None
    , []
    )
  ; ( "a partly done write reply, the compute instance destroyed and the GPU \
       instance kept, reads back as written"
    , write_reply ~status:Envelope.Status.Error
        ~error:
          (write_error
             (Known (Write.Error_kind.Write Write_kind.Ci_destroyed_gi_kept))
          )
        None
    , []
    )
  ; ( "a write reply that created two instances reads back as written"
    , write_reply ~command:create_command (Some created_two)
    , []
    )
  ; ( "a write reply of a failed rollback lists the instances that remain"
    , write_reply ~command:create_command ~status:Envelope.Status.Error
        ~error:
          (write_error
             (Known (Write.Error_kind.Write Write_kind.Rollback_failed))
          )
        (Some rollback_failed_one_remains)
    , []
    )
  ; ( "a write reply with a kind of 1.0 in error reads back as written"
    , write_reply ~status:Envelope.Status.Error
        ~error:(write_error (Known (Write.Error_kind.Common Kind.Lock_timeout)))
        None
    , []
    )
  ; ( "a write reply with a kind that is unknown in error reads back as written"
    , write_reply ~status:Envelope.Status.Error
        ~error:(write_error (Unknown "caller_timeout"))
        None
    , []
    )
  ]

(* The report as it is written, whatever a reader of 1.1 makes of it *)
let report_on_the_wire (report : Write.report) wire () =
  Alcotest.(check string)
    "report"
    (json (Jsonrpc.of_string wire))
    (json (Rpcmarshal.marshal Write.typ_of_report report))

let report_reads wire (expected : Write.report) () =
  ok (Rpcmarshal.unmarshal Write.typ_of_report (Jsonrpc.of_string wire))
  |> Alcotest.check report wire expected

(* A helper of 1.0 has no write command, but its failure replies carry the same
   members: a reader of 1.1 reads them, with no report *)
let write_reply_reads_a_1_0_helper_failure () =
  let failure = {lock_timeout with data= Probe.make_data ()} in
  let reply =
    ok
      (Rpcmarshal.unmarshal Write.typ_of_reply
         (Rpcmarshal.marshal Probe.typ_of_reply failure)
      )
  in
  let kind =
    match reply.Write.error with Value {kind; _} -> Some kind | Null -> None
  in
  Alcotest.(check (option error_kind))
    "kind" (Some (Known (Write.Error_kind.Common Kind.Lock_timeout))) kind ;
  Alcotest.(check (option report)) "report" None reply.Write.data.Write.report

let write_values =
  [
    ( "write_kind_names_are_disjoint_from_1_0_kinds"
    , write_kind_names_are_disjoint_from_1_0_kinds
    )
  ; ( "write_reply_reads_a_1_0_kind_in_error"
    , error_kind_reads "lock_timeout"
        (Known (Write.Error_kind.Common Kind.Lock_timeout))
    )
  ; ( "write_reply_reads_a_write_kind_in_error"
    , error_kind_reads "ci_destroyed_gi_kept"
        (Known (Write.Error_kind.Write Write_kind.Ci_destroyed_gi_kept))
    )
  ; ( "write_reply_reads_an_unknown_kind_as_unknown"
    , error_kind_reads "caller_timeout" (Unknown "caller_timeout")
    )
  ; ( "write_reply_reads_a_wrong_case_kind_as_unknown"
    , error_kind_reads "Vgpu_resident" (Unknown "Vgpu_resident")
    )
  ; ( "core_reader_reads_a_write_kind_as_unknown"
    , core_reader_reads_a_write_kind_as_unknown
    )
  ; ( "report_destroyed_wire_text"
    , report_on_the_wire destroyed
        {|{"result":"destroyed","partition":{"profile_id":19,"placement":{"start":4,"size":1}}}|}
    )
  ; ( "outcome_set_wire_text"
    , report_on_the_wire mode_set
        {|{"result":"set","partition":null,"mig_mode":{"status":"ok","kind":null,"capable":true,"current":"disabled","pending":"disabled","current_raw":0,"pending_raw":0}}|}
    )
  ; ( "outcome_already_wire_text"
    , report_on_the_wire mode_already
        {|{"result":"already","partition":null,"mig_mode":{"status":"ok","kind":null,"capable":true,"current":"disabled","pending":"disabled","current_raw":0,"pending_raw":0}}|}
    )
  ; ( "report_with_mig_mode_reads_back_as_written"
    , fun () ->
        let wire = Rpcmarshal.marshal Write.typ_of_report mode_set in
        ok (Rpcmarshal.unmarshal Write.typ_of_report wire)
        |> Alcotest.check report "report" mode_set
    )
  ; ( "destroy_report_without_mig_mode_still_reads"
    , report_reads {|{"result":"absent","partition":null}|} absent
    )
  ; ( "instances_present_wire_name_reads_as_a_write_kind"
    , error_kind_reads "instances_present"
        (Known (Write.Error_kind.Write Write_kind.Instances_present))
    )
  ; ( "activation_pending_wire_name_reads_as_a_write_kind"
    , error_kind_reads "activation_pending"
        (Known (Write.Error_kind.Write Write_kind.Activation_pending))
    )
  ; ( "no_vfs_error_kind_wire_text"
    , error_kind_reads "no_vfs"
        (Known (Write.Error_kind.Write Write_kind.No_vfs))
    )
  ; ( "placement_occupied_error_kind_wire_text"
    , error_kind_reads "placement_occupied"
        (Known (Write.Error_kind.Write Write_kind.Placement_occupied))
    )
  ; ( "insufficient_resources_error_kind_wire_text"
    , error_kind_reads "insufficient_resources"
        (Known (Write.Error_kind.Write Write_kind.Insufficient_resources))
    )
  ; ( "invalid_argument_error_kind_wire_text"
    , error_kind_reads "invalid_argument"
        (Known (Write.Error_kind.Write Write_kind.Invalid_argument))
    )
  ; ( "ci_create_failed_error_kind_wire_text"
    , error_kind_reads "ci_create_failed"
        (Known (Write.Error_kind.Write Write_kind.Ci_create_failed))
    )
  ; ( "rollback_failed_error_kind_wire_text"
    , error_kind_reads "rollback_failed"
        (Known (Write.Error_kind.Write Write_kind.Rollback_failed))
    )
  ; ( "outcome_created_wire_text"
    , report_on_the_wire
        {absent with result= Known Write.Outcome.Created}
        {|{"result":"created","partition":null}|}
    )
  ; ( "created_list_wire_text"
    , report_on_the_wire created_two
        {|{"result":"created","partition":null,"created":[{"profile_id":19,"placement":{"start":4,"size":1},"gi_id":3,"ci_id":0},{"profile_id":14,"placement":{"start":0,"size":2},"gi_id":5,"ci_id":0}]}|}
    )
  ; ( "created_instance_without_ci_wire_text"
    , report_on_the_wire rollback_failed_one_remains
        {|{"result":"created","partition":null,"created":[{"profile_id":14,"placement":{"start":0,"size":2},"gi_id":5,"ci_id":null}]}|}
    )
  ; ( "created_empty_list_wire_text"
    , report_on_the_wire
        {created_two with created= Some []}
        {|{"result":"created","partition":null,"created":[]}|}
    )
  ; ( "report_without_created_still_reads"
    , report_reads {|{"result":"absent","partition":null}|} absent
    )
  ; ( "report_absent_wire_text"
    , report_on_the_wire absent {|{"result":"absent","partition":null}|}
    )
  ; ( "report_reads_an_unknown_result_as_unknown"
    , report_reads {|{"result":"reduced","partition":null}|}
        {absent with result= Unknown "reduced"}
    )
  ; ( "report_reads_a_wrong_case_result_as_unknown"
    , report_reads {|{"result":"Destroyed","partition":null}|}
        {absent with result= Unknown "Destroyed"}
    )
  ; ( "write_reply_reads_a_1_0_helper_failure"
    , write_reply_reads_a_1_0_helper_failure
    )
  ]

let tests =
  !C.implementation
  @ !T.implementation
  @ List.map (case Probe.typ_of_reply) cases
  @ List.map (case Version.typ_of_reply) version_cases
  @ samples
  @ List.map (fun (name, test) -> (name, `Quick, test)) values
  @ List.map
      (fun (name, reply, edits) ->
        case Write.typ_of_reply (name, reply, edits, Kept)
      )
      write_cases
  @ List.map (fun (name, test) -> (name, `Quick, test)) write_values
