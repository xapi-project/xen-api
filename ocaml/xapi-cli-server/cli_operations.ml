(*
 * Copyright (C) 2006-2009 Citrix Systems Inc.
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
(**
 * @group Command-Line Interface (CLI)
*)

open Cli_protocol
open Cli_util
open Cli_cmdtable
module Date = Clock.Date
module Listext = Xapi_stdext_std.Listext.List
module Unixext = Xapi_stdext_unix.Unixext

module D = Debug.Make (struct let name = __MODULE__ end)

open D
open Records

let failwith str = raise (Cli_util.Cli_failure str)

let failwithfmt fmt = Printf.ksprintf failwith fmt

exception ExitWithError of int

let bool_of_string param string =
  try Record_util.bool_of_string string
  with Record_util.Record_failure msg ->
    let msg = Printf.sprintf "Failed to parse parameter '%s': %s" param msg in
    raise (Record_util.Record_failure msg)

let get_bool_param params ?(default = false) param =
  Cli_args.get_opt param params
  |> Option.map (bool_of_string param)
  |> Option.value ~default

let get_float_param params param ~default =
  Cli_args.get_opt param params
  |> Fun.flip Option.bind float_of_string_opt
  |> Option.value ~default

let get_param params param ~default =
  Option.value ~default (Cli_args.get_opt param params)

let get_set_param params ?(default = []) param =
  Cli_args.get_opt param params
  |> Option.map (String.split_on_char ',')
  |> Option.value ~default

let get_map_param params ?(default = []) param =
  let get_map x =
    String.split_on_char ',' x
    |> List.filter_map (fun x ->
        match String.split_on_char ':' x with
        | [k; v] ->
            Some (k, v)
        | _ ->
            None
    )
  in
  Cli_args.get_opt param params |> Option.map get_map |> Option.value ~default

(** [get_unique_param param params] is intended to replace [List.assoc_opt] in
    the cases where a parameter can only exist once, as repeating it might
    force the CLI to make choices the user didn't foresee. In those cases
    raises an exception to warn the user to input it only once *)
let get_unique_param param params =
  match Cli_args.get_all param params with
  | [] ->
      None
  | [value] ->
      Some value
  | _ :: _ :: _ ->
      failwith
        (Printf.sprintf
           "Parameter %s is defined multiple times, define it only once." param
        )

let no_force_msg =
  "This operation is dangerous and may cause data loss. This operation must be \
   forced (use --force)."

let fail_without_force params =
  if not (get_bool_param params "force") then failwith no_force_msg

open Client

let progress_bar printer task_record =
  let progress = task_record.API.task_progress in
  let hashes = String.make (int_of_float (progress *. 70.)) '#' in
  let animation = "|/-\\" in
  let char =
    animation.[int_of_float (progress *. 100.) mod String.length animation]
  in
  let line =
    Printf.sprintf "\r %3d%% %c %s"
      (int_of_float (progress *. 100.))
      char hashes
  in
  Cli_printer.PStderr line |> printer

let wait_with_progress_bar printer rpc session_id task =
  Cli_util.track (progress_bar printer) rpc session_id task ;
  Cli_printer.PStderr "\n" |> printer ;
  Cli_util.result_from_task rpc session_id task

let wait _printer rpc session_id task =
  Cli_util.track (fun _ -> ()) rpc session_id task ;
  Cli_util.result_from_task rpc session_id task

let waiter printer rpc session_id params task =
  finally
    (fun () ->
      ( if Cli_args.exists "progress" params then
          wait_with_progress_bar
        else
          wait
      )
        printer rpc session_id task
    )
    (fun () -> Client.Task.destroy ~rpc ~session_id ~self:task)

let get_chunks fd =
  let buffer = Buffer.create 10240 in
  let rec f bytes_read =
    match unmarshal fd with
    | Blob (Chunk len) ->
        debug "Reading a chunk of %ld bytes" len ;
        let bytes_read = bytes_read + Int32.to_int len in
        if bytes_read > Constants.max_cli_upload_bytes then
          failwith
            (Printf.sprintf
               "Fatal error: A CLI client tried to transfer more than the \
                maximum allowed of %dB, aborting."
               Constants.max_cli_upload_bytes
            ) ;
        let data = Unixext.really_read_string fd (Int32.to_int len) in
        Buffer.add_string buffer data ;
        f bytes_read
    | Blob End ->
        Buffer.contents buffer
    | _ ->
        failwith "Thin CLI protocol error"
  in
  f 0

let get_client_file fd filename =
  marshal fd (Command (Load filename)) ;
  match unmarshal fd with
  | Response OK ->
      Some (get_chunks fd)
  | Response Failed ->
      None
  | _ ->
      failwith "Thin CLI protocol error"

let fail fd desc =
  marshal fd (Command (PrintStderr (Printf.sprintf "Failed to read %s\n" desc))) ;
  raise (ExitWithError 1)

let get_file_or_fail fd desc filename =
  match get_client_file fd filename with
  | None ->
      fail fd desc
  | Some chunks ->
      chunks

let diagnostic_timing_stats printer rpc session_id params =
  let counts = get_bool_param params "counts" in
  let sort = List.sort (fun (x, _) (y, _) -> String.compare x y) in
  let table_of_host host =
    [
      ("host-uuid", Client.Host.get_uuid ~rpc ~session_id ~self:host)
    ; ("host-name-label", Client.Host.get_name_label ~rpc ~session_id ~self:host)
    ]
    @
      try Client.Host.get_diagnostic_timing_stats ~rpc ~session_id ~host ~counts
      with e -> [("Error", Api_errors.to_string e)]
  in
  let all = List.map table_of_host (Client.Host.get_all ~rpc ~session_id) in
  let sorted = List.map sort all in
  printer (Cli_printer.PTable sorted)

let get_hosts_by_name_or_id rpc session_id name =
  let hosts = Client.Host.get_all_records_where ~rpc ~session_id ~expr:"true" in
  let allrecs =
    List.map
      (fun (host, host_r) ->
        let r = host_record rpc session_id host in
        r.setrefrec (host, host_r) ;
        r
      )
      hosts
  in
  let hosts =
    List.filter
      (fun x ->
        safe_get_field (field_lookup x.fields "name-label") = name
        || safe_get_field (field_lookup x.fields "uuid") = name
      )
      allrecs
  in
  hosts

let get_host_by_name_or_id rpc session_id name =
  let hosts = get_hosts_by_name_or_id rpc session_id name in
  if hosts = [] then failwith ("Host " ^ name ^ " not found") ;
  List.nth hosts 0

let get_host_from_session rpc session_id =
  Client.Session.get_this_host ~rpc ~session_id ~self:session_id

(* Create a VBD record in database and attempt to hotplug it, ignoring hotplug errors *)
let create_vbd_and_plug_with_other_config rpc session_id vm vdi device_name
    bootable rw cd unpluggable qtype qparams other_config =
  let vbd =
    Client.VBD.create ~rpc ~session_id ~vM:vm ~vDI:vdi ~userdevice:device_name
      ~bootable ~mode:rw ~_type:cd ~unpluggable ~empty:false
      ~qos_algorithm_type:qtype ~qos_algorithm_params:qparams ~other_config
      ~device:"" ~currently_attached:false
  in
  try Client.VBD.plug ~rpc ~session_id ~self:vbd
  with Api_errors.Server_error (_, _) as e ->
    debug "VBD created but not hotplugged: %s" (Api_errors.to_string e)

let create_vbd_and_plug rpc session_id vm vdi device_name bootable rw cd
    unpluggable qtype qparams =
  create_vbd_and_plug_with_other_config rpc session_id vm vdi device_name
    bootable rw cd unpluggable qtype qparams []

let create_owner_vbd_and_plug rpc session_id vm vdi device_name bootable rw cd
    unpluggable qtype qparams =
  create_vbd_and_plug_with_other_config rpc session_id vm vdi device_name
    bootable rw cd unpluggable qtype qparams
    [(Constants.owner_key, "")]

(* ---------------------------------------------------------------------
   CLI Operation Implementation
   --------------------------------------------------------------------- *)

let user_password_change _ rpc session_id params =
  let old_pwd = Cli_args.get_default "old" params ""
  (* "new" must be in params here, since it is a required parameter. *)
  and new_pwd = Cli_args.get "new" params in
  Client.Session.change_password ~rpc ~session_id ~old_pwd ~new_pwd

(** Low level CLI interface **)

(* Have a record for each class of the API, then accessor functions for it in a consistent way *)
(* e.g. vm-create vm-destroy vm-param-list vm-param-set vm-param-get vm-param-add vm-param-remove *)
(* create creates an instance of a class with a minimal set of required fields set on the cmd line *)
(* and the rest as optional params - e.g. *)
(* xe vm-create name-label=mynewvm name-description="a nice new vm" *)
(* and returns the uuid of the created object *)
(* vm-destroy takes the uuid and destroys the object *)
(* vm-param-list takes the uuid and lists either a default set of parameters, or those passed *)

let alltrue l = List.fold_left ( && ) true l

let safe_get_field x =
  try x.get () with
  | Api_errors.Server_error (s, _) as e ->
      if s = Api_errors.handle_invalid then
        "<invalid reference>"
      else
        raise e
  | e ->
      raise e

type fieldtype = Normal | Set of string | Map of string

let get_field_type fieldname record =
  if List.exists (fun field -> field.name = fieldname) record then
    Normal
  else if
    (* New 'normal' behaviour is to split map name from key by the separator ':' *)
    String.contains fieldname ':'
  then
    let i = String.index fieldname ':' in
    let real_fieldname = String.sub fieldname 0 i in
    try
      let field = List.find (fun field -> field.name = real_fieldname) record in
      if field.get_set <> None then
        Set field.name
      else if field.get_map <> None then
        Map field.name
      else
        failwith ("Field '" ^ field.name ^ "' is not a set or map")
    with Not_found -> failwith ("Unknown field '" ^ fieldname ^ "'")
  else
    (* Old behaviour is to match like this: param-name-key=value *)
    (* Find all the maps, then sort in length order, longest first *)
    let mapfields = List.filter (fun field -> field.get_map <> None) record in
    let mapfields =
      List.sort
        (fun a b -> compare (String.length b.name) (String.length a.name))
        mapfields
    in
    try
      (* Find the first (longest) matching field *)
      let field =
        List.find
          (fun field ->
            Astring.String.is_prefix ~affix:(field.name ^ "-") fieldname
          )
          mapfields
      in
      Map field.name
    with Not_found -> (
      let setfields = List.filter (fun field -> field.get_set <> None) record in
      let setfields =
        List.sort
          (fun a b -> compare (String.length b.name) (String.length a.name))
          setfields
      in
      try
        let field =
          List.find
            (fun field ->
              Astring.String.is_prefix ~affix:(field.name ^ "-") fieldname
            )
            setfields
        in
        Set field.name
      with _ -> failwith ("Unknown field '" ^ fieldname ^ "'")
    )

let filter_records_on_set_param records (k, v) s =
  (* On entry here, s is the name of the parameter, and k will be of the form s[:-]contains *)
  let n = String.length s in
  let contains = String.sub k (n + 1) (String.length k - n - 1) in
  if contains <> "contains" then
    failwith
      "Invalid syntax for set filtering (should be set-param:contains=key)" ;
  let filterfn record =
    let field = field_lookup record.fields s in
    let get_set =
      match field.get_set with
      | Some x ->
          x
      | None ->
          failwith (Printf.sprintf "Records broken (field %s)" s)
    in
    try
      let set = get_set () in
      let set, v =
        if field.case_insensitive then
          (List.map String.lowercase_ascii set, String.lowercase_ascii v)
        else
          (set, v)
      in
      List.exists (fun member -> v = member) set
    with _ -> false
  in
  List.filter filterfn records

let filter_records_on_map_param records (k, v) s =
  (* On entry here, s is the name of the parameter, and k will be of the form s[:-]key *)
  let n = String.length s in
  let key = String.sub k (n + 1) (String.length k - n - 1) in
  let filterfn record =
    let field = field_lookup record.fields s in
    let get_map =
      match field.get_map with
      | Some x ->
          x
      | None ->
          failwith (Printf.sprintf "Records broken (field %s)" s)
    in
    try
      let map = get_map () in
      let map, key, v =
        if field.case_insensitive then
          ( List.map (fun (k, v) -> (String.lowercase_ascii k, v)) map
          , String.lowercase_ascii key
          , String.lowercase_ascii v
          )
        else
          (map, key, v)
      in
      List.mem_assoc key map && List.assoc key map = v
    with _ -> false
  in
  List.filter filterfn records

let filter_records_on_normal_param records (k, v) =
  let filterfn record =
    let field = field_lookup record.fields k in
    let value = safe_get_field field in
    if field.case_insensitive then
      String.lowercase_ascii value = String.lowercase_ascii v
    else
      value = v
  in
  List.filter filterfn records

let filter_records_on_fields records (k, v) =
  (* Ignore empty lists *)
  if records = [] then
    []
  else
    (* We can only tell what types fields are by looking at a record itself. *)
    (* We use the first one *)
    let firstrec = List.hd records in
    (* Switch on the type of the field *)
    match get_field_type k firstrec.fields with
    | Normal ->
        filter_records_on_normal_param records (k, v)
    | Map s ->
        filter_records_on_map_param records (k, v) s
    | Set s ->
        filter_records_on_set_param records (k, v) s

let stdparams =
  [
    "server"
  ; "password"
  ; "port"
  ; "username"
  ; "minimal"
  ; "force"
  ; "multiple"
  ; "all"
  ; "message-priority"
  ; "trace"
  ; "report-ignored-params"
  ]

let map_contents = Cli_args.map_contents

(* [params_except extra params] is the [(key, value)] pairs of [params] with the
   standard framework keys and [extra] removed. Used by commands that treat every
   remaining pair as data (map/set contents, event filters, report query
   strings); it is the boundary past which the command line is plain data rather
   than tracked CLI arguments, so the returned entries are marked as read. *)
let params_except extra params =
  params
  |> Cli_args.filter_out (fun k -> List.mem k (extra @ stdparams))
  |> map_contents

(* [override_param key value params] prepends [key=value], overriding whatever the
   user supplied for [key] (subsequent lookups return [value]). The synthetic
   entry is marked read: it is never a parameter the user passed and forgot. *)
let override_param key value params =
  let params = Cli_args.add key value params in
  Cli_args.mark_used key params ;
  params

let choose_params ?(key = "params") params defaults =
  if Cli_args.exists key params then
    let ps = Cli_args.get key params in
    if ps = "all" then
      []
    else
      Astring.String.cuts ~sep:"," ps
  else
    defaults

let select_fields ?(key = "params") params records default_params =
  let params = choose_params ~key params default_params in
  if params = [] then
    List.map (fun record -> record.fields) records
  else
    List.map
      (fun record ->
        List.filter (fun field -> List.mem field.name params) record.fields
      )
      records

let print_field x =
  let append =
    if x.get_set <> None then (* Set *)
      if x.add_to_set = None then
        " (SRO)"
      else
        " (SRW)"
    else if x.get_map <> None then (* map *)
      if x.add_to_map = None then
        " (MRO)"
      else
        " (MRW)"
    else if x.set = None then
      " ( RO)"
    else
      " ( RW)"
  in
  let result = safe_get_field x in
  ( (x.name
    ^ append
    ^
    if x.deprecated then
      " [DEPRECATED]"
    else
      ""
    )
  , result
  )

type printer = Cli_printer.print_fn

type rpc = Rpc.call -> Rpc.response

type params = string Cli_args.t

(* Check the params for "database:vdi-uuid=" - if this parameter is present, *)
(* open the database on the specified VDI and use the resulting session_id. *)
(* If the parameter is not present, use the original session_id. *)
let with_specified_database rpc session_id params f =
  let database_params = Cli_maps.database params in
  let use_db_vdi = Cli_args.exists "vdi-uuid" database_params in
  let use_db_file = Cli_args.exists "filename" database_params in
  if use_db_vdi && use_db_file then
    failwith "xapi can query a DB vdi or a DB file, but not both." ;
  let session_id =
    if use_db_vdi then
      let database_vdi_uuid = Cli_args.get "vdi-uuid" database_params in
      let database_vdi =
        Client.VDI.get_by_uuid ~rpc ~session_id ~uuid:database_vdi_uuid
      in
      Client.VDI.open_database ~rpc ~session_id ~self:database_vdi
    else if use_db_file then
      let database_file = Cli_args.get "filename" database_params in
      Client.Session.create_from_db_file ~rpc ~session_id
        ~filename:database_file
    else
      session_id
  in
  finally
    (fun () -> f session_id)
    (fun () ->
      if use_db_vdi || use_db_file then Client.Session.logout ~rpc ~session_id
    )

let make_param_funs getallrecs getbyuuid record class_name def_filters
    def_list_params rpc session_id =
  let get_record2 rpc session_id x =
    let r = record rpc session_id x in
    r.fields
  in
  let get_record rpc session_id uuid =
    get_record2 rpc session_id (getbyuuid ~rpc ~session_id ~uuid)
  in
  let list printer rpc session_id params : unit =
    with_specified_database rpc session_id params (fun session_id ->
        let all = getallrecs ~rpc ~session_id ~expr:"true" in
        let all_recs =
          List.map
            (fun (r, x) ->
              let record = record rpc session_id r in
              record.setrefrec (r, x) ;
              record
            )
            all
        in
        (* Filter on everything on the cmd line except params=... *)
        let filter_params = params_except ["params"] params in
        (* Filter out all params beginning with "database:" *)
        let filter_params =
          List.filter
            (fun (p, _) -> not (Astring.String.is_prefix ~affix:"database:" p))
            filter_params
        in
        (* Add in the default filters *)
        let filter_params = def_filters @ filter_params in
        (* Filter all the records *)
        let records =
          List.fold_left filter_records_on_fields all_recs filter_params
        in
        let print_all = get_bool_param params "all" in
        let print_params =
          select_fields params
            ( if print_all then
                all_recs
              else
                records
            )
            def_list_params
        in
        let print_params =
          List.map
            (fun fields -> List.filter (fun field -> not field.hidden) fields)
            print_params
        in
        let print_params =
          List.map
            (fun fields ->
              List.map
                (fun field ->
                  if field.expensive then
                    makeexpensivefield field
                  else
                    field
                )
                fields
            )
            print_params
        in
        printer
          (Cli_printer.PTable (List.map (List.map print_field) print_params))
    )
  in
  let p_list printer rpc session_id params : unit =
    with_specified_database rpc session_id params (fun session_id ->
        let record = get_record rpc session_id (Cli_args.get "uuid" params) in
        let record = List.filter (fun field -> not field.hidden) record in
        printer (Cli_printer.PTable [List.map print_field record])
    )
  in
  let p_get printer rpc session_id params : unit =
    with_specified_database rpc session_id params (fun session_id ->
        let record = get_record rpc session_id (Cli_args.get "uuid" params) in
        let param = Cli_args.get "param-name" params in
        let x = field_lookup record param in
        let std () = printer (Cli_printer.PList [safe_get_field x]) in
        if Cli_args.exists "param-key" params then
          let key = Cli_args.get "param-key" params in
          match x.get_map with
          | Some f ->
              let result =
                try List.assoc key (f ())
                with _ ->
                  failwith (Printf.sprintf "Key %s not found in map" key)
              in
              printer (Cli_printer.PList [result])
          | None ->
              std ()
        else
          std ()
    )
  in
  let p_set (_ : printer) rpc session_id params =
    let record = get_record rpc session_id (Cli_args.get "uuid" params) in
    let set_params = params_except ["uuid"] params in
    (* Hashtable set_map_table contains key as set_map function
       and associated value as list of (key, value) pairs to set a map field *)
    let set_map_table :
        ((string * string) list -> unit, (string * string) list) Hashtbl.t =
      Hashtbl.create 10
    in
    let set_field (k, v) =
      let field_type = get_field_type k record in
      match field_type with
      | Map s -> (
          let field = field_lookup record s in
          let n = String.length s in
          let key = String.sub k (n + 1) (String.length k - n - 1) in
          let get_map =
            match field.get_map with
            | Some x ->
                x
            | None ->
                failwith (Printf.sprintf "Broken Records (field %s)" s)
          in
          (* If set_in_map is present, use it instead of using remove_from_map followed by add_to_map. *)
          (* If set_map is present then accumulate all (key, value) pairs into set_map_table *)
          match (field.set_in_map, field.set_map) with
          | Some set_in_map, None ->
              set_in_map key v
          | None, Some set_map ->
              let existing_params =
                Option.value
                  (Hashtbl.find_opt set_map_table set_map)
                  ~default:[]
              in
              Hashtbl.replace set_map_table set_map ((key, v) :: existing_params)
          | None, None ->
              let add_to_map =
                match field.add_to_map with
                | Some f ->
                    f
                | None ->
                    failwith ("Map field '" ^ s ^ "' is read-only.")
              in
              let remove_from_map =
                match field.remove_from_map with
                | Some f ->
                    f
                | None ->
                    failwith (Printf.sprintf "Records broken (field %s)" s)
              in
              let map = get_map () in
              if List.mem_assoc key map then remove_from_map key ;
              add_to_map key v
          | Some _, Some _ ->
              failwith (Printf.sprintf "Broken Records (field %s)" s)
        )
      | Set _ ->
          failwith "Cannot param-set on set fields"
      | Normal -> (
          let field = field_lookup record k in
          let set =
            match (field.set, field.add_to_map) with
            | Some f, _ ->
                f
            | None, Some _ ->
                failwith
                  ("Field '"
                  ^ k
                  ^ "' is a map or set. use the 'name:key=value' syntax."
                  )
            | None, None ->
                failwith ("Field '" ^ k ^ "' is read-only.")
          in
          try set v with
          | Failure e when e = "int_of_string" ->
              failwith ("Parameter " ^ k ^ " must be an integer")
          | Failure e when e = "float_of_string" ->
              failwith ("Parameter " ^ k ^ " must be a floating-point number")
          | Invalid_argument e when e = "bool_of_string" ->
              failwith ("Parameter " ^ k ^ " must be a boolean (true or false)")
          | e ->
              raise e
        )
    in
    List.iter set_field set_params ;
    Hashtbl.iter (fun func params -> func params) set_map_table
  in
  let p_add (_ : printer) rpc session_id params =
    let record = get_record rpc session_id (Cli_args.get "uuid" params) in
    let param_name = Cli_args.get "param-name" params in
    let filter_params =
      params_except ["uuid"; "param-name"; "param-key"] params
    in
    match field_lookup record param_name with
    | {add_to_set= Some f; _} ->
        if Cli_args.exists "param-key" params then
          let key = Cli_args.get "param-key" params in
          f key
        else
          failwith
            "When adding a key to a set, use the syntax: *-param-add \
             param-name=<name> param-key=<key>"
    | {add_to_map= Some f; _} ->
        List.iter (fun (k, x) -> f k x) filter_params
    | {get_set= Some _; add_to_set= None; _}
    | {get_map= Some _; add_to_map= None; _} ->
        failwith "Parameter is read-only"
    | _ ->
        failwith "Can only add to parameters of type Set or Map"
  in
  let p_remove (_ : printer) rpc session_id params =
    let record = get_record rpc session_id (Cli_args.get "uuid" params) in
    let param_name = Cli_args.get "param-name" params in
    let param_key = Cli_args.get "param-key" params in
    match field_lookup record param_name with
    | {get_set= Some g; remove_from_set= Some f; _} ->
        if List.mem param_key (g ()) then
          f param_key
        else
          failwith (Printf.sprintf "Key %s is not in the set" param_key)
    | {get_map= Some g; remove_from_map= Some f; _} ->
        if List.mem_assoc param_key (g ()) then
          f param_key
        else
          failwith (Printf.sprintf "Key %s is not in map" param_key)
    | {get_set= Some _; remove_from_set= None; _}
    | {get_map= Some _; remove_from_map= None; _} ->
        failwith "Cannot remove parameters from read-only map"
    | _ ->
        failwith "Can only remove from parameters of type Set or Map"
  in
  let p_clear (_ : printer) rpc session_id params =
    let record = get_record rpc session_id (Cli_args.get "uuid" params) in
    let param_name = Cli_args.get "param-name" params in
    match field_lookup record param_name with
    | {get_set= Some f; remove_from_set= Some g; _} ->
        List.iter g (f ())
    | {clear_map= Some g; _} ->
        g ()
    | {set_map= Some g; _} ->
        g []
    | {get_map= Some f; remove_from_map= Some g; _} ->
        List.iter g (List.map fst (f ()))
    | {set= Some f; _} -> (
      try f "" with _ -> failwith "Cannot clear this parameter"
    )
    | _ ->
        failwith "Can only clear RW parameters"
  in
  let gen_frontend (rpc : rpc) (session_id : API.ref_session) =
    let make_cmdtable_data (opname, reqd, optn, help, impl, std) =
      ( opname
      , {
          reqd
        ; optn
        ; help
        ; implementation= No_fd impl
        ; flags=
            ( if std then
                [Standard]
              else
                []
            )
        }
      )
    in
    try
      let all =
        List.filter
          (fun x -> not x.hidden)
          (record rpc session_id Ref.null).fields
      in
      let all_optn = List.map (fun r -> r.name) all in
      let settable =
        List.map (fun r -> r.name) (List.filter (fun r -> r.set <> None) all)
      in
      let settable =
        settable
        @ List.map
            (fun r -> r.name ^ ":")
            (List.filter
               (fun r ->
                 r.add_to_map <> None
                 || r.set_in_map <> None
                 || r.set_map <> None
               )
               all
            )
      in
      let addable =
        List.map
          (fun r -> r.name)
          (List.filter
             (fun r -> r.add_to_set <> None || r.add_to_map <> None)
             all
          )
      in
      let clearable =
        List.map
          (fun r -> r.name)
          (List.filter
             (fun r -> r.set <> None || r.get_set <> None || r.get_map <> None)
             all
          )
      in
      (* We need the names of the set and map filters *)
      let sm_param_names =
        let sets = List.filter (fun field -> field.get_set <> None) all in
        List.map (fun field -> field.name ^ ":contains") sets
      in
      let cli_name n = class_name ^ "-" ^ n in
      let plural =
        if class_name = "patch" then
          "patches"
        else
          class_name ^ "s"
      in
      let ops =
        [
          ( cli_name "list"
          , []
          , ("params" :: "database:" :: all_optn) @ sm_param_names
          , "Lists all the "
            ^ plural
            ^ ", filtering on the optional arguments. To filter on map \
               parameters, use the syntax 'map-param:key=value'"
          , list
          , class_name = "vm" || class_name = "network" || class_name = "sr"
          )
        ; ( cli_name "param-list"
          , ["uuid"]
          , ["database:"]
          , "Lists all the parameters of the object specified by the uuid."
          , p_list
          , false
          )
        ; ( cli_name "param-get"
          , ["uuid"; "param-name"]
          , ["param-key"; "database:"]
          , "Gets the parameter specified of the object. If the parameter is a \
             map of key=value pairs, use 'param-key=<key>' to get the value \
             associated with a particular key."
          , p_get
          , false
          )
        ]
      in
      let ops =
        if settable <> [] then
          ( cli_name "param-set"
          , ["uuid"]
          , settable
          , "Sets the parameter specified. If param-value is not given, the \
             parameter is set to a null value. To set a (key,value) pair in a \
             map parameter, use the syntax 'map-param:key=value'."
          , p_set
          , false
          )
          :: ops
        else
          ops
      in
      let ops =
        if addable <> [] then
          ops
          @ [
              ( cli_name "param-add"
              , ["uuid"; "param-name"]
              , ["param-key"]
              , "Adds to a set or map parameter. If the parameter is a set, \
                 use param-key=<key to add>. If the parameter is a map, pass \
                 the values to add as 'key=value' pairs."
              , p_add
              , false
              )
            ; ( cli_name "param-remove"
              , ["uuid"; "param-name"; "param-key"]
              , []
              , "Removes a member or a key,value pair from a set/map \
                 respectively."
              , p_remove
              , false
              )
            ]
        else
          ops
      in
      let ops =
        if clearable <> [] then
          ops
          @ [
              ( cli_name "param-clear"
              , ["uuid"; "param-name"]
              , []
              , "Clears the specified parameter (param-name can be "
                ^ String.concat "," clearable
                ^ ")."
              , p_clear
              , false
              )
            ]
        else
          ops
      in
      List.map make_cmdtable_data ops
    with _ -> []
  in
  gen_frontend rpc session_id

(* the fields to show when doing `xe <class>-list`, whereas
   `xe <class>-param-list uuid=...` shows all the non-hidden fields of a record *)
let gen_cmds rpc session_id =
  let mk = make_param_funs in
  List.concat
    [
      Client.Pool.(
        mk get_all_records_where get_by_uuid pool_record "pool" []
          ["uuid"; "name-label"; "name-description"; "master"; "default-SR"]
          rpc session_id
      )
    ; Client.PIF.(
        mk get_all_records_where get_by_uuid pif_record "pif" []
          [
            "uuid"
          ; "device"
          ; "VLAN"
          ; "MAC"
          ; "network-uuid"
          ; "currently-attached"
          ; "host-uuid"
          ]
          rpc session_id
      )
    ; Client.Bond.(
        mk get_all_records_where get_by_uuid bond_record "bond" []
          ["uuid"; "master"; "slaves"]
          rpc session_id
      )
    ; Client.VLAN.(
        mk get_all_records_where get_by_uuid vlan_record "vlan" []
          ["uuid"; "tagged-PIF"; "untagged-PIF"; "tag"]
          rpc session_id
      )
    ; Client.Tunnel.(
        mk get_all_records_where get_by_uuid tunnel_record "tunnel" []
          ["uuid"; "transport-PIF"; "access-PIF"; "status"]
          rpc session_id
      )
    ; Client.VIF.(
        mk get_all_records_where get_by_uuid vif_record "vif" []
          ["uuid"; "device"; "vm-uuid"; "network-uuid"]
          rpc session_id
      )
    ; Client.Network.(
        mk get_all_records_where get_by_uuid net_record "network" []
          ["uuid"; "name-label"; "name-description"; "bridge"]
          rpc session_id
      )
    ; Client.Console.(
        mk get_all_records_where get_by_uuid console_record "console" []
          ["uuid"; "vm-uuid"; "vm-name-label"; "protocol"; "location"]
          rpc session_id
      )
    ; Client.VM.(
        mk get_all_records_where get_by_uuid vm_record "vm"
          [("is-a-template", "false")]
          ["name-label"; "uuid"; "power-state"]
          rpc session_id
      )
    ; Client.VM.(
        mk get_all_records_where get_by_uuid vm_record "template"
          [("is-a-template", "true"); ("is-a-snapshot", "false")]
          ["name-label"; "name-description"; "uuid"]
          rpc session_id
      )
    ; Client.VM.(
        mk get_all_records_where get_by_uuid vm_record "snapshot"
          [("is-a-snapshot", "true")]
          [
            "name-label"
          ; "name-description"
          ; "uuid"
          ; "snapshot-of"
          ; "snapshot-time"
          ; "is-vmss-snapshot"
          ]
          rpc session_id
      )
    ; Client.Host.(
        mk get_all_records_where get_by_uuid host_record "host" []
          ["uuid"; "name-label"; "name-description"]
          rpc session_id
      )
    ; Client.Host_cpu.(
        mk get_all_records_where get_by_uuid host_cpu_record "host-cpu" []
          ["uuid"; "number"; "vendor"; "speed"; "utilisation"]
          rpc session_id
      )
    ; Client.Host_crashdump.(
        mk get_all_records_where get_by_uuid host_crashdump_record
          "host-crashdump" []
          ["uuid"; "host"; "timestamp"; "size"]
          rpc session_id
      )
    ; Client.Pool_patch.(
        mk get_all_records_where get_by_uuid pool_patch_record "patch" []
          [
            "uuid"
          ; "name-label"
          ; "name-description"
          ; "size"
          ; "hosts"
          ; "after-apply-guidance"
          ]
          rpc session_id
      )
    ; Client.Pool_update.(
        mk get_all_records_where get_by_uuid pool_update_record "update" []
          [
            "uuid"
          ; "name-label"
          ; "name-description"
          ; "version"
          ; "installation-size"
          ; "hosts"
          ; "after-apply-guidance"
          ]
          rpc session_id
      )
    ; Client.VDI.(
        mk get_all_records_where get_by_uuid vdi_record "vdi" []
          [
            "uuid"
          ; "name-label"
          ; "name-description"
          ; "virtual-size"
          ; "read-only"
          ; "sharable"
          ; "sr-uuid"
          ]
          rpc session_id
      )
    ; Client.VBD.(
        mk get_all_records_where get_by_uuid vbd_record "vbd" []
          ["uuid"; "vm-uuid"; "vm-name-label"; "vdi-uuid"; "device"; "empty"]
          rpc session_id
      )
    ; Client.SR.(
        mk get_all_records_where get_by_uuid sr_record "sr" []
          [
            "uuid"
          ; "name-label"
          ; "name-description"
          ; "host"
          ; "type"
          ; "content-type"
          ]
          rpc session_id
      )
    ; Client.SM.(
        mk get_all_records_where get_by_uuid sm_record "sm" []
          [
            "uuid"
          ; "type"
          ; "name-label"
          ; "name-description"
          ; "vendor"
          ; "copyright"
          ; "configuration"
          ]
          rpc session_id
      )
    ; Client.PBD.(
        mk get_all_records_where get_by_uuid pbd_record "pbd" []
          [
            "uuid"; "host-uuid"; "sr-uuid"; "device-config"; "currently-attached"
          ]
          rpc session_id
      )
    ; Client.Task.(
        mk get_all_records_where get_by_uuid task_record "task" []
          ["uuid"; "name-label"; "name-description"; "status"; "progress"]
          rpc session_id
      )
    ; Client.Subject.(
        mk get_all_records_where get_by_uuid subject_record "subject" []
          ["uuid"; "subject-identifier"; "other-config"; "roles"]
          rpc session_id
      )
    ; Client.Role.(
        mk
          (fun ~rpc ~session_id ~expr:_ ->
            get_all_records_where ~rpc ~session_id ~expr:"subroles<>[]"
          )
          get_by_uuid role_record "role" []
          ["uuid"; "name"; "description"; "subroles"]
          rpc session_id
      )
    ; Client.VMSS.(
        mk get_all_records_where get_by_uuid vmss_record "vmss" []
          [
            "uuid"
          ; "name-label"
          ; "name-description"
          ; "enabled"
          ; "type"
          ; "retained-snapshots"
          ; "frequency"
          ; "schedule"
          ; "last-run-time"
          ; "VMs"
          ]
          rpc session_id
      )
      (* ; Client.Blob.(mk get_all_records_where get_by_uuid blob_record "blob" [] ["uuid";"mime-type"] ~rpc ~session_id)
       		 *)
    ; Client.Message.(
        mk get_all_records_where get_by_uuid message_record "message" [] [] rpc
          session_id
      )
    ; Client.Secret.(
        mk get_all_records_where get_by_uuid secret_record "secret" [] [] rpc
          session_id
      )
    ; Client.VM_appliance.(
        mk get_all_records_where get_by_uuid vm_appliance_record "appliance" []
          [] rpc session_id
      )
    ; Client.VM_group.(
        mk get_all_records_where get_by_uuid vm_group_record "vm-group" []
          ["uuid"; "name-label"; "name-description"; "placement"; "vm-uuids"]
          rpc session_id
      )
    ; Client.PGPU.(
        mk get_all_records_where get_by_uuid pgpu_record "pgpu" []
          ["uuid"; "pci-uuid"; "vendor-name"; "device-name"; "gpu-group-uuid"]
          rpc session_id
      )
    ; Client.GPU_group.(
        mk get_all_records_where get_by_uuid gpu_group_record "gpu-group" []
          ["uuid"; "name-label"; "name-description"]
          rpc session_id
      )
    ; Client.VGPU.(
        mk get_all_records_where get_by_uuid vgpu_record "vgpu" []
          ["uuid"; "vm-uuid"; "device"; "gpu-group-uuid"]
          rpc session_id
      )
    ; Client.VGPU_type.(
        mk get_all_records_where get_by_uuid vgpu_type_record "vgpu-type" []
          ["uuid"; "vendor-name"; "model-name"; "max-resolution"; "max-heads"]
          rpc session_id
      )
    ; Client.GPU_partition.(
        mk get_all_records_where get_by_uuid gpu_partition_record
          "gpu-partition" []
          ["uuid"; "pgpu-uuid"; "profile"; "vendor-slot-id"; "state"]
          rpc session_id
      )
    ; Client.DR_task.(
        mk get_all_records_where get_by_uuid dr_task_record "drtask" [] [] rpc
          session_id
      )
    ; Client.PVS_site.(
        mk get_all_records_where get_by_uuid pvs_site_record "pvs-site" []
          [
            "uuid"
          ; "name-label"
          ; "name-description"
          ; "pvs-uuid"
          ; "pvs-server-uuids"
          ]
          rpc session_id
      )
    ; Client.PVS_server.(
        mk get_all_records_where get_by_uuid pvs_server_record "pvs-server" []
          ["uuid"; "addresses"; "pvs-site-uuid"]
          rpc session_id
      )
    ; Client.PVS_proxy.(
        mk get_all_records_where get_by_uuid pvs_proxy_record "pvs-proxy" []
          [
            "uuid"
          ; "vif-uuid"
          ; "pvs-site-uuid"
          ; "currently-attached"
          ; "cache-sr-uuid"
          ]
          rpc session_id
      )
    ; Client.PVS_cache_storage.(
        mk get_all_records_where get_by_uuid pvs_cache_storage_record
          "pvs-cache-storage" []
          ["uuid"; "host-uuid"; "sr-uuid"; "pvs-site-uuid"; "size"]
          rpc session_id
      )
    ; Client.Feature.(
        mk get_all_records_where get_by_uuid feature_record "feature" []
          [
            "uuid"
          ; "name-label"
          ; "name-description"
          ; "enabled"
          ; "experimental"
          ; "version"
          ; "host-uuid"
          ]
          rpc session_id
      )
    ; Client.SDN_controller.(
        mk get_all_records_where get_by_uuid sdn_controller_record
          "sdn-controller" []
          ["uuid"; "protocol"; "address"; "port"]
          rpc session_id
      )
    ; Client.PUSB.(
        mk get_all_records_where get_by_uuid pusb_record "pusb" []
          [
            "uuid"
          ; "path"
          ; "product-id"
          ; "product-desc"
          ; "vendor-id"
          ; "vendor-desc"
          ; "serial"
          ; "version"
          ; "description"
          ; "speed"
          ]
          rpc session_id
      )
    ; Client.USB_group.(
        mk get_all_records_where get_by_uuid usb_group_record "usb-group" []
          ["uuid"; "name-label"; "name-description"]
          rpc session_id
      )
    ; Client.VUSB.(
        mk get_all_records_where get_by_uuid vusb_record "vusb" []
          ["uuid"; "vm-uuid"; "usb-group-uuid"]
          rpc session_id
      )
    ; Client.Network_sriov.(
        mk get_all_records_where get_by_uuid network_sriov_record
          "network-sriov" []
          [
            "uuid"
          ; "physical-pif"
          ; "logical-pif"
          ; "requires-reboot"
          ; "configuration-mode"
          ]
          rpc session_id
      )
    ; Client.Cluster.(
        mk get_all_records_where get_by_uuid cluster_record "cluster" []
          [
            "uuid"
          ; "cluster-hosts"
          ; "cluster-token"
          ; "cluster-stack"
          ; "allowed-operations"
          ; "current-operations"
          ; "pool-auto-join"
          ; "cluster-config"
          ; "other-config"
          ]
          rpc session_id
      )
    ; Client.Cluster_host.(
        mk get_all_records_where get_by_uuid cluster_host_record "cluster-host"
          []
          [
            "uuid"
          ; "cluster"
          ; "pif"
          ; "host"
          ; "enabled"
          ; "allowed-operations"
          ; "current-operations"
          ; "other-config"
          ]
          rpc session_id
      )
    ; Client.Certificate.(
        mk get_all_records_where get_by_uuid certificate_record "certificate" []
          [
            "uuid"
          ; "type"
          ; "name"
          ; "host"
          ; "not-before"
          ; "not-after"
          ; "fingerprint"
          ; "purpose"
          ]
          rpc session_id
      )
    ; Client.Repository.(
        mk get_all_records_where get_by_uuid repository_record "repository" []
          [
            "uuid"
          ; "name-label"
          ; "name-description"
          ; "binary-url"
          ; "source-url"
          ; "update"
          ; "hash"
          ; "up-to-date"
          ; "gpgkey-path"
          ; "origin"
          ]
          rpc session_id
      )
    ; Client.Driver_variant.(
        mk get_all_records_where get_by_uuid driver_variant_record
          "hostdriver-variant" []
          [
            "uuid"
          ; "driver-name"
          ; "name"
          ; "version"
          ; "priority"
          ; "host-uuid"
          ; "driver-uuid"
          ; "active"
          ; "selected"
          ; "status"
          ; "hw-present"
          ]
          rpc session_id
      )
    ; Client.Host_driver.(
        mk get_all_records_where get_by_uuid host_driver_record "hostdriver" []
          [
            "uuid"
          ; "name"
          ; "host-uuid"
          ; "active-variant"
          ; "selected-variant"
          ; "variants"
          ; "variants-uuid"
          ]
          rpc session_id
      )
    ; Client.VTPM.(
        mk get_all_records_where get_by_uuid vtpm_record "vtpm" []
          ["uuid"; "vm-uuid"; "profile"]
          rpc session_id
      )
    ; Client.Observer.(
        mk get_all_records_where get_by_uuid observer_record "observer" []
          [
            "uuid"
          ; "name-label"
          ; "name-description"
          ; "host-uuids"
          ; "endpoints"
          ; "enabled"
          ]
          rpc session_id
      )
    ; Client.PCI.(
        mk get_all_records_where get_by_uuid pci_record "pci" []
          ["uuid"; "vendor-name"; "device-name"; "pci-id"]
          rpc session_id
      )
    ; Client.Caller.(
        mk get_all_records_where get_by_uuid caller_record "caller" []
          [
            "uuid"
          ; "name-label"
          ; "name-description"
          ; "user-agent"
          ; "client-ip"
          ; "last-access"
          ; "groups"
          ; "rate-limit"
          ]
          rpc session_id
      )
    ; Client.Rate_limit.(
        mk get_all_records_where get_by_uuid rate_limit_record "rate-limit" []
          ["uuid"; "name-label"; "callers"; "burst-size"; "fill-rate"]
          rpc session_id
      )
    ]

let message_create (_ : printer) rpc session_id params =
  let body = Cli_args.get "body" params in
  let priority =
    try Int64.of_string (Cli_args.get "priority" params)
    with _ -> failwith "Priority field should be an integer"
  in
  let name = Cli_args.get "name" params in
  let obj_uuid, cls =
    if Cli_args.exists "vm-uuid" params then
      (Cli_args.get "vm-uuid" params, `VM)
    else if Cli_args.exists "pool-uuid" params then
      (Cli_args.get "pool-uuid" params, `Pool)
    else if Cli_args.exists "sr-uuid" params then
      (Cli_args.get "sr-uuid" params, `SR)
    else if Cli_args.exists "host-uuid" params then
      (Cli_args.get "host-uuid" params, `Host)
    else
      raise
        (Cli_util.Cli_failure
           "Need one of: vm-uuid, host-uuid, sr-uuid or pool-uuid"
        )
  in
  ignore
    (Client.Message.create ~rpc ~session_id ~name ~priority ~cls ~obj_uuid ~body)

let message_destroy (_ : printer) rpc session_id params =
  let fail msg = raise (Cli_util.Cli_failure msg) in
  let uuid = Cli_args.get_opt "uuid" params in
  let uuids = Cli_args.get_opt "uuids" params in
  let uuids =
    match (uuid, uuids) with
    | Some uuid, None ->
        [uuid]
    | None, Some uuids ->
        String.split_on_char ',' uuids
    | Some _, Some _ ->
        fail "Ambiguous arguments; need one of uuid, uuids"
    | None, None ->
        fail "Need one of uuid, uuids"
  in
  let messages =
    uuids
    |> List.map (fun uuid -> Client.Message.get_by_uuid ~rpc ~session_id ~uuid)
  in
  Client.Message.destroy_many ~rpc ~session_id ~messages

let message_destroy_all (_ : printer) rpc session_id params =
  let fail msg = raise (Cli_util.Cli_failure msg) in
  let before_str = Cli_args.get_opt "before" params in
  let after_str = Cli_args.get_opt "after" params in
  let priority_str = Cli_args.get_opt "priority" params in
  let before =
    try Option.map Date.of_iso8601 before_str
    with _ ->
      fail
        "invalid timestamp format for 'before' (expected RFC3339, for example, \
         2025-01-01T00:00:00Z)"
  in
  let after =
    try Option.map Date.of_iso8601 after_str
    with _ ->
      fail
        "Invalid timestamp format for 'after' (expected RFC3339, for example, \
         2025-01-01T00:00:00Z)"
  in
  let priority =
    try Option.map (fun s -> Scanf.sscanf s " %Lu" Fun.id) priority_str
    with _ -> fail "Invalid priority format (expected positive integer)"
  in
  let filters =
    List.filter_map Fun.id
      [
        Option.map (fun b -> ("before", Date.to_rfc3339 b)) before
      ; Option.map (fun a -> ("after", Date.to_rfc3339 a)) after
      ; Option.map (fun p -> ("priority", Int64.to_string p)) priority
      ]
  in
  Client.Message.destroy_all ~rpc ~session_id ~filters

(* Pool operations *)

let get_pool_with_default rpc session_id params key =
  if Cli_args.exists key params then (* User provided a pool uuid. *)
    let pool_uuid = Cli_args.get key params in
    Client.Pool.get_by_uuid ~rpc ~session_id ~uuid:pool_uuid
  else (* User didn't provide a pool uuid: let's fetch the default pool. *)
    List.hd (Client.Pool.get_all ~rpc ~session_id)

let pool_enable_binary_storage (_ : printer) rpc session_id (_ : params) =
  Client.Pool.enable_binary_storage ~rpc ~session_id

let pool_disable_binary_storage (_ : printer) rpc session_id (_ : params) =
  Client.Pool.disable_binary_storage ~rpc ~session_id

let pool_ha_enable (_ : printer) rpc session_id params =
  let configuration = map_contents (Cli_maps.ha_config params) in
  let uuids =
    Option.fold ~none:[] ~some:(String.split_on_char ',')
      (Cli_args.get_opt "heartbeat-sr-uuids" params)
  in
  let srs =
    List.map (fun uuid -> Client.SR.get_by_uuid ~rpc ~session_id ~uuid) uuids
  in
  Client.Pool.enable_ha ~rpc ~session_id ~heartbeat_srs:srs ~configuration

let pool_ha_disable (_ : printer) rpc session_id (_ : params) =
  Client.Pool.disable_ha ~rpc ~session_id

let pool_ha_prevent_restarts_for (_ : printer) rpc session_id params =
  let seconds = Int64.of_string (Cli_args.get "seconds" params) in
  Client.Pool.ha_prevent_restarts_for ~rpc ~session_id ~seconds

let pool_ha_compute_max_host_failures_to_tolerate printer rpc session_id
    (_ : params) =
  let n =
    Client.Pool.ha_compute_max_host_failures_to_tolerate ~rpc ~session_id
  in
  printer (Cli_printer.PList [Int64.to_string n])

let pool_ha_compute_hypothetical_max_host_failures_to_tolerate printer rpc
    session_id params =
  (* Walk through the params in order constructing a VM -> restart_priority map *)
  let vms = Cli_args.get_all "vm-uuid" params
  and pri = Cli_args.get_all "restart-priority" params in
  if List.length vms <> List.length pri then
    failwith
      "Call requires an equal number of vm-uuid and restart-priority arguments" ;
  let vms =
    List.map (fun uuid -> Client.VM.get_by_uuid ~rpc ~session_id ~uuid) vms
  in
  let n =
    Client.Pool.ha_compute_hypothetical_max_host_failures_to_tolerate ~rpc
      ~session_id ~configuration:(List.combine vms pri)
  in
  printer (Cli_printer.PList [Int64.to_string n])

let pool_ha_compute_vm_failover_plan printer rpc session_id params =
  let host_uuids =
    String.split_on_char ',' (Cli_args.get "host-uuids" params)
  in
  let hosts =
    List.map
      (fun uuid -> Client.Host.get_by_uuid ~rpc ~session_id ~uuid)
      host_uuids
  in
  (* For now select all VMs resident on the given hosts *)
  let vms =
    List.concat_map
      (fun host -> Client.Host.get_resident_VMs ~rpc ~session_id ~self:host)
      hosts
  in
  let vms =
    List.filter
      (fun vm -> not (Client.VM.get_is_control_domain ~rpc ~session_id ~self:vm))
      vms
  in
  let plan =
    Client.Pool.ha_compute_vm_failover_plan ~rpc ~session_id ~failed_hosts:hosts
      ~failed_vms:vms
  in
  let table =
    List.map
      (fun (vm, result) ->
        ( Printf.sprintf "%s (%s)"
            (Client.VM.get_uuid ~rpc ~session_id ~self:vm)
            (Client.VM.get_name_label ~rpc ~session_id ~self:vm)
        , if List.mem_assoc "host" result then
            let host = Ref.of_string (List.assoc "host" result) in
            Printf.sprintf "%s (%s)"
              (Client.Host.get_uuid ~rpc ~session_id ~self:host)
              (Client.Host.get_name_label ~rpc ~session_id ~self:host)
          else if List.mem_assoc "error_code" result then
            List.assoc "error_code" result
          else
            "UNKNOWN"
        )
      )
      plan
  in
  printer (Cli_printer.PTable [("VM", "Destination Host or Error") :: table])

let host_ha_xapi_healthcheck fd (_ : printer) rpc session_id (_ : params) =
  try
    let result = Client.Host.ha_xapi_healthcheck ~rpc ~session_id in
    if not result then (
      marshal fd
        (Command (PrintStderr "Host.ha_xapi_healthcheck reports false\n")) ;
      raise (ExitWithError 2)
      (* comms failure exits with error 1 in the thin CLI itself *)
    ) ;
    marshal fd (Command (Print "xapi is healthy."))
  with e ->
    marshal fd
      (Command
         (PrintStderr
            (Printf.sprintf "Host.ha_xapi_healthcheck threw exception: %s\n"
               (Cli_util.string_of_exn e)
            )
         )
      ) ;
    raise (ExitWithError 3)

let pool_sync_database (_ : printer) rpc session_id (_ : params) =
  Client.Pool.sync_database ~rpc ~session_id

let pool_designate_new_master (_ : printer) rpc session_id params =
  let uuid = Cli_args.get "host-uuid" params in
  let host = Client.Host.get_by_uuid ~rpc ~session_id ~uuid in
  Client.Pool.designate_new_master ~rpc ~session_id ~host

let pool_management_reconfigure (_ : printer) rpc session_id params =
  let network =
    Client.Network.get_by_uuid ~rpc ~session_id
      ~uuid:(Cli_args.get "network-uuid" params)
  in
  Client.Pool.management_reconfigure ~rpc ~session_id ~network

let pool_join printer rpc session_id params =
  try
    let force = get_bool_param params "force" in
    let master_address = Cli_args.get "master-address" params in
    let master_username = Cli_args.get "master-username" params in
    let master_password = Cli_args.get "master-password" params in
    if force then
      Client.Pool.join_force ~rpc ~session_id ~master_address ~master_username
        ~master_password
    else
      Client.Pool.join ~rpc ~session_id ~master_address ~master_username
        ~master_password ;
    printer
      (Cli_printer.PList
         [
           "Host agent will restart and attempt to join pool in "
           ^ string_of_float !Constants.fuse_time
           ^ " seconds..."
         ]
      )
  with
  | Api_errors.Server_error (code, _)
  when code = Api_errors.pool_joining_host_connection_failed
  ->
    printer
      (Cli_printer.PList
         [
           "Host cannot contact destination host: connection refused."
         ; "Check destination host has services running and accessible from \
            this host."
         ]
      )

let pool_eject fd printer rpc session_id params =
  let uuid = Cli_args.get "host-uuid" params in
  let host = Client.Host.get_by_uuid ~rpc ~session_id ~uuid in
  let force = get_bool_param params "force" in
  let go () =
    Client.Pool.eject ~rpc ~session_id ~host ;
    printer
      (Cli_printer.PList
         [
           "Specified host will attempt to restart as a master of a new pool in "
           ^ string_of_float !Constants.fuse_time
           ^ " seconds..."
         ]
      )
  in
  if force then
    go ()
  else
    (* Best-effort attempt to warn the user that VDIs in local SRs are going to be lost. *)
    let warnings =
      try
        (* Find local SRs *)
        let pbds = Client.Host.get_PBDs ~rpc ~session_id ~self:host in
        (* Find the subset of SRs which cannot be seen from other hosts *)
        let srs =
          List.concat_map
            (fun pbd ->
              try
                let sr = Client.PBD.get_SR ~rpc ~session_id ~self:pbd in
                let other_pbds = Client.SR.get_PBDs ~rpc ~session_id ~self:sr in
                let other_hosts =
                  List.map
                    (fun pbd -> Client.PBD.get_host ~rpc ~session_id ~self:pbd)
                    other_pbds
                in
                let other_hosts_than_me =
                  List.filter (fun other -> other <> host) other_hosts
                in
                if other_hosts_than_me = [] then
                  [sr]
                else
                  []
              with _ -> []
            )
            pbds
        in
        let warnings = ref [] in
        List.iter
          (fun sr ->
            try
              let vdis = Client.SR.get_VDIs ~rpc ~session_id ~self:sr in
              List.iter
                (fun vdi ->
                  try
                    let uuid = Client.VDI.get_uuid ~rpc ~session_id ~self:vdi
                    and name_label =
                      Client.VDI.get_name_label ~rpc ~session_id ~self:vdi
                    in
                    warnings :=
                      Printf.sprintf "VDI: %s (%s)" uuid name_label :: !warnings
                  with _ -> ()
                )
                vdis
            with _ -> ()
          )
          srs ;
        !warnings
      with _ -> []
    in
    marshal fd
      (Command
         (Print
            "WARNING: Ejecting a host from the pool will reinitialise that \
             host's local SRs."
         )
      ) ;
    marshal fd
      (Command
         (Print "WARNING: Any data contained with the local SRs will be lost.")
      ) ;
    if warnings <> [] then (
      marshal fd (Command (Print "The following VDI objects will be destroyed:")) ;
      List.iter (fun msg -> marshal fd (Command (Print msg))) warnings
    ) ;
    if user_says_yes fd then go ()

let pool_emergency_reset_master printer rpc session_id params =
  let master_address = Cli_args.get "master-address" params in
  Client.Pool.emergency_reset_master ~rpc ~session_id ~master_address ;
  printer
    (Cli_printer.PList
       [
         "Host agent will restart and become slave of "
         ^ master_address
         ^ " in "
         ^ string_of_float !Constants.fuse_time
         ^ " seconds..."
       ]
    )

let pool_emergency_transition_to_master printer rpc session_id params =
  let force = get_bool_param params "force" in
  if (not (Pool_role.is_master ())) || force then (
    Client.Pool.emergency_transition_to_master ~rpc ~session_id ;
    printer
      (Cli_printer.PList
         [
           "Host agent will restart and transition to master in "
           ^ string_of_float !Constants.fuse_time
           ^ " seconds..."
         ]
      )
  ) else
    printer
      (Cli_printer.PList
         [
           "Host agent is already master. Use '--force' to execute the \
            operation anyway."
         ]
      )

let pool_recover_slaves printer rpc session_id (_ : params) =
  let hosts = Client.Pool.recover_slaves ~rpc ~session_id in
  let host_uuids =
    List.map
      (fun href -> Client.Host.get_uuid ~rpc ~session_id ~self:href)
      hosts
  in
  printer (Cli_printer.PList host_uuids)

let pool_initialize_wlb (_ : printer) rpc session_id params =
  let wlb_url = Cli_args.get "wlb_url" params in
  let wlb_username = Cli_args.get "wlb_username" params in
  let wlb_password = Cli_args.get "wlb_password" params in
  let xenserver_username = Cli_args.get "xenserver_username" params in
  let xenserver_password = Cli_args.get "xenserver_password" params in
  Client.Pool.initialize_wlb ~rpc ~session_id ~wlb_url ~wlb_username
    ~wlb_password ~xenserver_username ~xenserver_password

let pool_deconfigure_wlb (_ : printer) rpc session_id (_ : params) =
  Client.Pool.deconfigure_wlb ~rpc ~session_id

let pool_send_wlb_configuration (_ : printer) rpc session_id params =
  let config = map_contents (Cli_maps.config params) in
  Client.Pool.send_wlb_configuration ~rpc ~session_id ~config

let pool_retrieve_wlb_configuration printer rpc session_id _params =
  printer
    (Cli_printer.PTable
       [Client.Pool.retrieve_wlb_configuration ~rpc ~session_id]
    )

let pool_retrieve_wlb_recommendations printer rpc session_id _params =
  let table t =
    List.map
      (fun (vm, recom) ->
        ( Printf.sprintf "%s (%s)"
            (Client.VM.get_uuid ~rpc ~session_id ~self:vm)
            (Client.VM.get_name_label ~rpc ~session_id ~self:vm)
        , String.concat " " recom
        )
      )
      t
  in
  printer
    (Cli_printer.PTable
       [
         ("VM", "Host, OptID, RecID, Reason")
         :: table (Client.Pool.retrieve_wlb_recommendations ~rpc ~session_id)
       ]
    )

let pool_send_test_post printer rpc session_id params =
  let host = Cli_args.get "dest-host" params in
  let port = Int64.of_string (Cli_args.get "dest-port" params) in
  let body = Cli_args.get "body" params in
  printer
    (Cli_printer.PMsg
       (Client.Pool.send_test_post ~rpc ~session_id ~host ~port ~body)
    )

let pool_install_ca_certificate fd _printer rpc session_id params =
  let filename = Cli_args.get "filename" params in
  match get_client_file fd filename with
  | Some cert ->
      Client.Pool.install_ca_certificate ~rpc ~session_id
        ~name:(Filename.basename filename)
        ~cert
  | None ->
      marshal fd (Command (PrintStderr "Failed to read certificate\n")) ;
      raise (ExitWithError 1)

let pool_uninstall_ca_certificate _printer rpc session_id params =
  let name = Cli_args.get "name" params in
  let force = get_bool_param params "force" in
  Client.Pool.uninstall_ca_certificate ~rpc ~session_id ~name ~force

let pool_certificate_list printer rpc session_id _params =
  printer (Cli_printer.PList (Client.Pool.certificate_list ~rpc ~session_id))

let pool_crl_install fd _printer rpc session_id params =
  let filename = Cli_args.get "filename" params in
  match get_client_file fd filename with
  | Some cert ->
      Client.Pool.crl_install ~rpc ~session_id
        ~name:(Filename.basename filename)
        ~cert
  | None ->
      marshal fd (Command (PrintStderr "Failed to read CRL\n")) ;
      raise (ExitWithError 1)

let pool_crl_uninstall _printer rpc session_id params =
  let name = Cli_args.get "name" params in
  Client.Pool.crl_uninstall ~rpc ~session_id ~name

let pool_crl_list printer rpc session_id _params =
  printer (Cli_printer.PList (Client.Pool.crl_list ~rpc ~session_id))

let pool_certificate_sync _printer rpc session_id _params =
  Client.Pool.certificate_sync ~rpc ~session_id

let pool_enable_redo_log _printer rpc session_id params =
  let sr =
    Client.SR.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "sr-uuid" params)
  in
  Client.Pool.enable_redo_log ~rpc ~session_id ~sr

let pool_disable_redo_log _printer rpc session_id _params =
  Client.Pool.disable_redo_log ~rpc ~session_id

let pool_set_vswitch_controller _printer rpc session_id params =
  let address = Cli_args.get "address" params in
  Client.Pool.set_vswitch_controller ~rpc ~session_id ~address

let pool_disable_ssl_legacy _printer _rpc _session_id _params =
  warn "disable_ssl_legacy: doing nothing"

let pool_rotate_secret _printer rpc session_id _params =
  Client.Pool.rotate_secret ~rpc ~session_id

let pool_enable_tls_verification _printer rpc session_id _params =
  Client.Pool.enable_tls_verification ~rpc ~session_id

let pool_enable_client_certificate_auth _printer rpc session_id params =
  let pool = get_pool_with_default rpc session_id params "uuid" in
  let name = Cli_args.get "name" params in
  Client.Pool.enable_client_certificate_auth ~rpc ~session_id ~self:pool ~name

let pool_disable_client_certificate_auth _printer rpc session_id params =
  let pool = get_pool_with_default rpc session_id params "uuid" in
  Client.Pool.disable_client_certificate_auth ~rpc ~session_id ~self:pool

let pool_set_lldp_enabled _printer rpc session_id params =
  let pool = get_pool_with_default rpc session_id params "uuid" in
  let value = bool_of_string "value" (Cli_args.get "value" params) in
  let force = get_bool_param params "force" in
  Client.Pool.set_lldp_enabled ~rpc ~session_id ~self:pool ~value ~force

let pool_sync_updates printer rpc session_id params =
  let pool = get_pool_with_default rpc session_id params "uuid" in
  let force = get_bool_param params "force" in
  let token = get_param params "token" ~default:"" in
  let token_id = get_param params "token-id" ~default:"" in
  let username = get_param params "username" ~default:"" in
  let password = get_param params "password" ~default:"" in
  let hash =
    Client.Pool.sync_updates ~rpc ~session_id ~self:pool ~force ~token ~token_id
      ~username ~password
  in
  printer (Cli_printer.PList [hash])

let pool_configure_repository_proxy _printer rpc session_id params =
  let pool = get_pool_with_default rpc session_id params "uuid" in
  let url = Cli_args.get "proxy-url" params in
  let username = get_param params "proxy-username" ~default:"" in
  let password = get_param params "proxy-password" ~default:"" in
  Client.Pool.configure_repository_proxy ~rpc ~session_id ~self:pool ~url
    ~username ~password

let pool_disable_repository_proxy _printer rpc session_id params =
  let pool = get_pool_with_default rpc session_id params "uuid" in
  Client.Pool.disable_repository_proxy ~rpc ~session_id ~self:pool

let pool_reset_telemetry_uuid _printer rpc session_id params =
  let pool = get_pool_with_default rpc session_id params "uuid" in
  Client.Pool.reset_telemetry_uuid ~rpc ~session_id ~self:pool

let pool_configure_update_sync _printer rpc session_id params =
  let pool = get_pool_with_default rpc session_id params "uuid" in
  let update_sync_frequency =
    Record_util.update_sync_frequency_of_string
      (Cli_args.get "update-sync-frequency" params)
  in
  let day = Cli_args.get_opt "update-sync-day" params in
  let update_sync_day =
    match (update_sync_frequency, day) with
    | `daily, _ ->
        0L
    | `weekly, d ->
        let invalid_day_msg =
          "Invalid value for day picked, must be an integer from 0 to 6"
        in
        let day_int =
          try Option.(map Int64.of_string d |> get)
          with _ -> failwith invalid_day_msg
        in
        if day_int < 0L || day_int > 6L then
          failwith invalid_day_msg
        else
          day_int
  in
  Client.Pool.configure_update_sync ~rpc ~session_id ~self:pool
    ~update_sync_frequency ~update_sync_day

let pool_set_update_sync_enabled _printer rpc session_id params =
  let pool = get_pool_with_default rpc session_id params "uuid" in
  let value = get_bool_param params "value" in
  Client.Pool.set_update_sync_enabled ~rpc ~session_id ~self:pool ~value

let pool_install_trusted_certificate fd _printer rpc session_id params =
  let self = get_pool_with_default rpc session_id params "uuid" in
  let filename = Cli_args.get "filename" params in
  let ca = get_bool_param params ~default:true "ca" in
  let purpose =
    Cli_args.get_opt "purpose" params
    |> Option.map (fun ss ->
        String.split_on_char ',' ss
        |> List.map Record_util.certificate_purpose_of_string
    )
    |> function
    | Some purposes ->
        purposes
    | None ->
        []
  in
  match get_client_file fd filename with
  | Some cert ->
      Client.Pool.install_trusted_certificate ~rpc ~session_id ~self ~ca ~cert
        ~purpose
  | None ->
      marshal fd (Command (PrintStderr "Failed to read certificate\n")) ;
      raise (ExitWithError 1)

let pool_uninstall_trusted_certificate _printer rpc session_id params =
  let self = get_pool_with_default rpc session_id params "uuid" in
  let cert_uuid = Cli_args.get "certificate-uuid" params in
  let certificate =
    Client.Certificate.get_by_uuid ~rpc ~session_id ~uuid:cert_uuid
  in
  Client.Pool.uninstall_trusted_certificate ~rpc ~session_id ~self ~certificate

let vdi_type_of_string = function
  | "system" ->
      `system
  | "user" ->
      `user
  | "suspend" ->
      `suspend
  | "crashdump" ->
      `crashdump
  | x ->
      failwith (Printf.sprintf "Unknown vdi type: %s" x)

let vdi_create printer rpc session_id params =
  let sR =
    Client.SR.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "sr-uuid" params)
  in
  let name_label = Cli_args.get "name-label" params in
  let virtual_size =
    Record_util.bytes_of_string "virtual-size"
      (Cli_args.get "virtual-size" params)
  in
  let ty =
    if Cli_args.exists "type" params then
      vdi_type_of_string (Cli_args.get "type" params)
    else
      `user
  in
  let sharable = get_bool_param params "sharable" in
  let sm_config = map_contents (Cli_maps.sm_config params) in
  let tags = Cli_args.keys (Cli_args.consume (Cli_maps.tags params)) in
  let vdi =
    Client.VDI.create ~rpc ~session_id ~name_label ~name_description:"" ~sR
      ~virtual_size ~_type:ty ~sharable ~read_only:false ~xenstore_data:[]
      ~other_config:[] ~sm_config ~tags
  in
  let vdi_uuid = Client.VDI.get_uuid ~rpc ~session_id ~self:vdi in
  printer (Cli_printer.PList [vdi_uuid])

let vdi_introduce printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let sR =
    Client.SR.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "sr-uuid" params)
  in
  (* CA-13140: Some of the backends set their own name-labels, and the VDI introduce will
     	   not override them if we pass in the empty string. *)
  let name_label = try Cli_args.get "name-label" params with _ -> "" in
  let name_description =
    if Cli_args.exists "name-description" params then
      Cli_args.get "name-description" params
    else
      ""
  in
  let _type = vdi_type_of_string (Cli_args.get "type" params) in
  let sharable = get_bool_param params "sharable" in
  let read_only = get_bool_param params "read-only" in
  (* NB call is new so backwards compat other-config- not required *)
  let other_config = map_contents (Cli_maps.other_config params) in
  let xenstore_data = map_contents (Cli_maps.xenstore_data params) in
  let sm_config = map_contents (Cli_maps.sm_config params) in
  let location = Cli_args.get "location" params in
  let managed = get_bool_param params "managed" in
  let virtual_size = 0L and physical_utilisation = 0L in
  let metadata_of_pool = Ref.null in
  let is_a_snapshot = false in
  let snapshot_time = Date.epoch in
  let snapshot_of = Ref.null in
  let vdi =
    Client.VDI.introduce ~rpc ~session_id ~uuid ~name_label ~name_description
      ~sR ~_type ~sharable ~read_only ~other_config ~location ~xenstore_data
      ~sm_config ~managed ~virtual_size ~physical_utilisation ~metadata_of_pool
      ~is_a_snapshot ~snapshot_time ~snapshot_of
  in
  (* round-trip catches partial application errors *)
  let vdi_uuid = Client.VDI.get_uuid ~rpc ~session_id ~self:vdi in
  printer (Cli_printer.PList [vdi_uuid])

let vdi_resize _printer rpc session_id params =
  let vdi =
    Client.VDI.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  let new_size =
    Record_util.bytes_of_string "disk-size" (Cli_args.get "disk-size" params)
  in
  let online =
    Cli_args.exists "online" params && Cli_args.get "online" params = "true"
  in
  if online then
    Client.VDI.resize_online ~rpc ~session_id ~vdi ~size:new_size
  else
    Client.VDI.resize ~rpc ~session_id ~vdi ~size:new_size

let vdi_generate_config printer rpc session_id params =
  let vdi =
    Client.VDI.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  let host =
    Client.Host.get_by_uuid ~rpc ~session_id
      ~uuid:(Cli_args.get "host-uuid" params)
  in
  printer
    (Cli_printer.PList [Client.VDI.generate_config ~rpc ~session_id ~host ~vdi])

let vdi_copy printer rpc session_id params =
  let vdi =
    Client.VDI.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  let base_vdi =
    if Cli_args.exists "base-vdi-uuid" params then
      Client.VDI.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "base-vdi-uuid" params)
    else
      Ref.null
  in
  let sr, into_vdi =
    match
      (Cli_args.exists "sr-uuid" params, Cli_args.exists "into-vdi-uuid" params)
    with
    | false, false | true, true ->
        failwith
          "Please specify one but not both of: a destination sr-uuid (I will \
           create a fresh VDI); or a destination into-vdi-uuid (I will copy \
           the blocks into this VDI)"
    | true, false ->
        ( Client.SR.get_by_uuid ~rpc ~session_id
            ~uuid:(Cli_args.get "sr-uuid" params)
        , Ref.null
        )
    | false, true ->
        ( Ref.null
        , Client.VDI.get_by_uuid ~rpc ~session_id
            ~uuid:(Cli_args.get "into-vdi-uuid" params)
        )
  in
  let newvdi = Client.VDI.copy ~rpc ~session_id ~vdi ~sr ~base_vdi ~into_vdi in
  let newuuid = Client.VDI.get_uuid ~rpc ~session_id ~self:newvdi in
  printer (Cli_printer.PList [newuuid])

let vdi_pool_migrate printer rpc session_id params =
  let vdi =
    Client.VDI.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  and sr =
    Client.SR.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "sr-uuid" params)
  and options =
    match Cli_args.get_opt "dest-img-format" params with
    | Some v ->
        [("dest-img-format", v)]
    | None ->
        []
  in
  let newvdi = Client.VDI.pool_migrate ~rpc ~session_id ~vdi ~sr ~options in
  let newuuid = Client.VDI.get_uuid ~rpc ~session_id ~self:newvdi in
  printer (Cli_printer.PList [newuuid])

let vdi_clone printer rpc session_id params =
  let vdi =
    Client.VDI.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  let driver_params = map_contents (Cli_maps.driver_params params) in
  let name_label = Cli_args.get_opt "new-name-label" params in
  let name_description = Cli_args.get_opt "new-name-description" params in
  let newvdi = Client.VDI.clone ~rpc ~session_id ~vdi ~driver_params in
  Option.iter
    (fun x -> Client.VDI.set_name_label ~rpc ~session_id ~self:newvdi ~value:x)
    name_label ;
  Option.iter
    (fun x ->
      Client.VDI.set_name_description ~rpc ~session_id ~self:newvdi ~value:x
    )
    name_description ;
  let newuuid = Client.VDI.get_uuid ~rpc ~session_id ~self:newvdi in
  printer (Cli_printer.PList [newuuid])

let vdi_snapshot printer rpc session_id params =
  let vdi =
    Client.VDI.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  let driver_params = map_contents (Cli_maps.driver_params params) in
  let newvdi = Client.VDI.snapshot ~rpc ~session_id ~vdi ~driver_params in
  let newuuid = Client.VDI.get_uuid ~rpc ~session_id ~self:newvdi in
  printer (Cli_printer.PList [newuuid])

let vdi_destroy _printer rpc session_id params =
  let vdi =
    Client.VDI.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  Client.VDI.destroy ~rpc ~session_id ~self:vdi

let vdi_forget _printer rpc session_id params =
  let vdi =
    Client.VDI.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  Client.VDI.forget ~rpc ~session_id ~vdi

let vdi_update _printer rpc session_id params =
  let vdi =
    Client.VDI.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  Client.VDI.update ~rpc ~session_id ~vdi

let vdi_unlock _printer rpc session_id params =
  let vdi =
    Client.VDI.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  fail_without_force params ;
  Client.VDI.force_unlock ~rpc ~session_id ~vdi

let vdi_enable_cbt _printer rpc session_id params =
  let vdi =
    Client.VDI.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  Client.VDI.enable_cbt ~rpc ~session_id ~self:vdi

let vdi_disable_cbt _printer rpc session_id params =
  let vdi =
    Client.VDI.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  Client.VDI.disable_cbt ~rpc ~session_id ~self:vdi

let vdi_data_destroy _printer rpc session_id params =
  let vdi =
    Client.VDI.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  Client.VDI.data_destroy ~rpc ~session_id ~self:vdi

let vdi_list_changed_blocks socket _ rpc session_id params =
  let vdi_from =
    Client.VDI.get_by_uuid ~rpc ~session_id
      ~uuid:(Cli_args.get "vdi-from-uuid" params)
  in
  let vdi_to =
    Client.VDI.get_by_uuid ~rpc ~session_id
      ~uuid:(Cli_args.get "vdi-to-uuid" params)
  in
  let bitmap =
    Client.VDI.list_changed_blocks ~rpc ~session_id ~vdi_from ~vdi_to
  in
  marshal socket (Command (Print bitmap))

let diagnostic_vdi_status printer rpc session_id params =
  let vdi =
    Client.VDI.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  let vdi_r = vdi_record rpc session_id vdi in
  let vdi_fields =
    List.filter
      (fun x ->
        List.mem x.name
          [
            "uuid"
          ; "name-label"
          ; "sr-uuid"
          ; "mode"
          ; "read-only"
          ; "sharable"
          ; "storage-lock"
          ]
      )
      vdi_r.fields
  in
  printer (Cli_printer.PTable [List.map print_field vdi_fields]) ;
  let all_vbds = Client.VDI.get_VBDs ~rpc ~session_id ~self:vdi in
  let all_vbd_records = List.map (vbd_record rpc session_id) all_vbds in
  let active_records =
    List.filter
      (fun x -> (field_lookup x.fields "currently-attached").get () = "true")
      all_vbd_records
  in
  let inactive_records =
    Listext.set_difference all_vbd_records active_records
  in
  let show_vbds records =
    List.iter
      (fun vbd_record ->
        let fields =
          List.filter
            (fun x ->
              List.mem x.name
                [
                  "uuid"
                ; "userdevice"
                ; "device"
                ; "empty"
                ; "mode"
                ; "type"
                ; "storage-lock"
                ]
            )
            vbd_record.fields
        in
        printer (Cli_printer.PTable [List.map print_field fields])
      )
      records
  in
  if active_records = [] then
    printer (Cli_printer.PList ["no active VBDs."])
  else (
    printer (Cli_printer.PList ["active VBDs:"]) ;
    show_vbds active_records
  ) ;
  if inactive_records <> [] then (
    printer (Cli_printer.PList ["inactive VBDs:"]) ;
    show_vbds inactive_records
  )

(* Print a table of hosts, reporting whether a VM can start on each host and if not, why not! *)
let print_assert_exception e =
  let rec get_arg n xs =
    match (n, xs) with
    | 1, x :: _ ->
        x
    | n, _ :: xs ->
        get_arg (n - 1) xs
    | _ ->
        "<server did not provide reference>"
  in
  match e with
  | Api_errors.Server_error (code, params) when code = Api_errors.vm_requires_sr
    ->
      "VM requires access to SR: " ^ Cli_util.ref_convert (get_arg 2 params)
  | Api_errors.Server_error (code, _) when code = Api_errors.host_disabled ->
      "Host disabled (use 'xe host-enable' to re-enable)"
  | Api_errors.Server_error (code, _)
    when code = Api_errors.host_disabled_indefinitely ->
      "Host disabled indefinitely (use 'xe host-enable' to re-enable)"
  | Api_errors.Server_error (code, _) when code = Api_errors.host_not_live ->
      "Host down"
  | Api_errors.Server_error (code, _)
    when code = Api_errors.host_not_enough_free_memory ->
      Printf.sprintf "Not enough free memory"
  | Api_errors.Server_error (code, [vcpus; pcpus])
    when code = Api_errors.host_not_enough_pcpus ->
      Printf.sprintf "Not enough CPUs (VM needs %s, but host has %s)" vcpus
        pcpus
  | Api_errors.Server_error (code, params)
    when code = Api_errors.vm_requires_net ->
      "VM requires access to network: " ^ Cli_util.ref_convert (get_arg 2 params)
  | Api_errors.Server_error (code, params)
    when code = Api_errors.host_cannot_attach_network ->
      "Host cannot attach to network: " ^ Cli_util.ref_convert (get_arg 2 params)
  | Api_errors.Server_error (code, _) when code = Api_errors.vm_hvm_required ->
      "HVM not supported"
  | Api_errors.Server_error (code, [key; v])
    when code = Api_errors.invalid_value ->
      Printf.sprintf "Field has invalid value: %s = %s" key v
  (* Used by VM.assert_agile: *)
  | Api_errors.Server_error (code, [sr])
    when code = Api_errors.ha_constraint_violation_sr_not_shared ->
      Printf.sprintf
        "VM requires access to non-shared SR: %s. SR must both be marked as \
         shared and a properly configured PBD must be plugged-in on every host"
        (Cli_util.ref_convert sr)
  | Api_errors.Server_error (code, [net])
    when code = Api_errors.ha_constraint_violation_network_not_shared ->
      Printf.sprintf
        "VM requires access to non-shared Network: %s. Network must either be \
         entirely virtual or there must be a PIF connecting to this Network on \
         every host."
        (Cli_util.ref_convert net)
  | e ->
      Printexc.to_string e

let print_vm_host_report printer rpc session_id vm_ref =
  let hosts = Client.Host.get_all ~rpc ~session_id in
  let table =
    List.map
      (fun host ->
        ( Client.Host.get_name_label ~rpc ~session_id ~self:host
        , try
            Client.VM.assert_can_boot_here ~rpc ~session_id ~self:vm_ref ~host ;
            "OK"
          with e -> "Cannot start here [" ^ print_assert_exception e ^ "]"
        )
      )
      hosts
  in
  printer (Cli_printer.PTable [table])

let diagnostic_vm_status printer rpc session_id params =
  let vm =
    Client.VM.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  let vm_r = vm_record rpc session_id vm in
  let vm_fields =
    List.filter
      (fun x ->
        List.mem x.name ["uuid"; "name-label"; "power-state"; "possible-hosts"]
      )
      vm_r.fields
  in
  printer (Cli_printer.PTable [List.map print_field vm_fields]) ;
  printer (Cli_printer.PList ["Checking to see whether disks are attachable"]) ;
  let show_vbds records =
    List.iter
      (fun vbd_record ->
        let fields =
          List.filter
            (fun x ->
              List.mem x.name
                [
                  "uuid"
                ; "userdevice"
                ; "device"
                ; "vdi-uuid"
                ; "empty"
                ; "mode"
                ; "type"
                ; "storage-lock"
                ; "attachable"
                ]
            )
            vbd_record.fields
        in
        printer (Cli_printer.PTable [List.map print_field fields])
      )
      records
  in
  let all_vbds = Client.VM.get_VBDs ~rpc ~session_id ~self:vm in
  let all_vbd_records = List.map (vbd_record rpc session_id) all_vbds in
  show_vbds all_vbd_records ;
  printer
    (Cli_printer.PList ["Checking to see whether VM can boot on each host"]) ;
  print_vm_host_report printer rpc session_id vm ;
  printer
    (Cli_printer.PList
       [
         ( try
             Client.VM.assert_agile ~rpc ~session_id ~self:vm ;
             "VM is agile."
           with e -> "VM is not agile because: " ^ print_assert_exception e
         )
       ]
    )

(* VBD create destroy list param-list param-get param-set param-add param-remove *)

let vbd_create printer rpc session_id params =
  let vM =
    Client.VM.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "vm-uuid" params)
  in
  let empty = not (Cli_args.exists "vdi-uuid" params) in
  let vDI =
    if empty then
      Ref.null
    else
      Client.VDI.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "vdi-uuid" params)
  in
  let bootable = get_bool_param params "bootable" in
  let mode =
    if Cli_args.exists "mode" params then
      match String.lowercase_ascii (Cli_args.get "mode" params) with
      | "ro" ->
          `RO
      | "rw" ->
          `RW
      | x ->
          failwith
            (Printf.sprintf "Unknown mode: %s (should be \"ro\" or \"rw\"" x)
    else
      `RW
  in
  let _type =
    if Cli_args.exists "type" params then
      match String.lowercase_ascii (Cli_args.get "type" params) with
      | "cd" ->
          `CD
      | "disk" ->
          `Disk
      | "floppy" ->
          `Floppy
      | x ->
          failwith
            (Printf.sprintf
               {|"Unknown type: %s (should be "cd", "disk" or "floppy"|} x
            )
    else
      `Disk
  in
  let unpluggable = get_bool_param params ~default:true "unpluggable" in
  if _type = `Disk && empty then
    failwith "Empty VBDs can only be made for type=CD" ;
  let vbd =
    Client.VBD.create ~rpc ~session_id ~vM ~vDI
      ~userdevice:(Cli_args.get "device" params)
      ~bootable ~mode ~_type ~unpluggable ~empty ~qos_algorithm_type:""
      ~qos_algorithm_params:[] ~other_config:[] ~device:""
      ~currently_attached:false
  in
  let vbd_uuid = Client.VBD.get_uuid ~rpc ~session_id ~self:vbd in
  printer (Cli_printer.PList [vbd_uuid])

let vbd_destroy _printer rpc session_id params =
  let self =
    Client.VBD.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  Client.VBD.destroy ~rpc ~session_id ~self

let vbd_eject _printer rpc session_id params =
  let vbd =
    Client.VBD.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  Client.VBD.eject ~rpc ~session_id ~vbd

let vbd_insert _printer rpc session_id params =
  let vbd =
    Client.VBD.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  let uuid = Cli_args.get "vdi-uuid" params in
  let vdi = Client.VDI.get_by_uuid ~rpc ~session_id ~uuid in
  Client.VBD.insert ~rpc ~session_id ~vbd ~vdi

let vbd_plug _printer rpc session_id params =
  let vbd =
    Client.VBD.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  Client.VBD.plug ~rpc ~session_id ~self:vbd

let vbd_unplug _printer rpc session_id params =
  let vbd =
    Client.VBD.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  let timeout =
    if Cli_args.exists "timeout" params then
      try float_of_string (Cli_args.get "timeout" params)
      with _ ->
        failwith "Failed to parse parameter 'timeout': expecting a float"
    else
      0.
  in
  let force = get_bool_param params "force" in
  let start = Unix.gettimeofday () in
  try
    ( if force then
        Client.VBD.unplug_force
      else
        Client.VBD.unplug
    )
      ~rpc ~session_id ~self:vbd
  with
  | Api_errors.Server_error (code, _) as e
  when code = Api_errors.device_detach_rejected
  ->
    (* enter polling mode *)
    let unplugged = ref false in
    while (not !unplugged) && Unix.gettimeofday () -. start < timeout do
      Thread.delay 5. ;
      unplugged :=
        not (Client.VBD.get_currently_attached ~rpc ~session_id ~self:vbd)
    done ;
    if not !unplugged then raise e

let vbd_pause printer rpc session_id params =
  let vbd =
    Client.VBD.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  let token = Client.VBD.pause ~rpc ~session_id ~self:vbd in
  printer (Cli_printer.PList [token])

let vbd_unpause _printer rpc session_id params =
  let vbd =
    Client.VBD.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  let token = Cli_args.get "token" params in
  Client.VBD.unpause ~rpc ~session_id ~self:vbd ~token

(* SR scan *)
let sr_scan _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let sr = Client.SR.get_by_uuid ~rpc ~session_id ~uuid in
  Client.SR.scan ~rpc ~session_id ~sr

let parse_host_uuid ?(default_master = true) rpc session_id params =
  if Cli_args.exists "host-uuid" params then
    let uuid = Cli_args.get "host-uuid" params in
    Client.Host.get_by_uuid ~rpc ~session_id ~uuid
  else
    let hosts = Client.Host.get_all ~rpc ~session_id in
    let standalone = List.length hosts = 1 in
    if standalone || default_master then
      get_master ~rpc ~session_id
    else
      failwith "Required parameter not found: host-uuid"

(* SR create destroy list param-list param-get param-set param-add param-remove *)

let sr_create fd _printer rpc session_id params =
  let name_label = Cli_args.get "name-label" params in
  let name_description = Cli_args.get_default "name-description" params "" in
  let shared = get_bool_param params "shared" in
  let host = parse_host_uuid ~default_master:shared rpc session_id params in
  let physical_size =
    try
      Record_util.bytes_of_string "physical-size"
        (Cli_args.get "physical-size" params)
    with _ -> 0L
  in
  let _type = Cli_args.get "type" params in
  let content_type = Cli_args.get_default "content-type" params "" in
  let device_config = map_contents (Cli_maps.device_config params) in
  (* If the device-config parameter is of the form k-filename=v, then we assume the
     	   key is 'k' and the value is stored in a file named 'v' *)
  let suffix = "-filename" in
  let device_config =
    List.map
      (fun (k, v) ->
        if Astring.String.is_suffix ~affix:suffix k then (
          let k = String.sub k 0 (String.length k - String.length suffix) in
          match get_client_file fd v with
          | Some v ->
              (k, v)
          | None ->
              marshal fd
                (Command (PrintStderr (Printf.sprintf "File not found: %s" v))) ;
              failwith "File not found"
        ) else
          (k, v)
      )
      device_config
  in
  let sm_config = map_contents (Cli_maps.sm_config params) in
  let sr =
    Client.SR.create ~rpc ~session_id ~host ~device_config ~name_label
      ~name_description ~physical_size ~_type ~content_type ~shared ~sm_config
  in
  let sr_uuid = Client.SR.get_uuid ~rpc ~session_id ~self:sr in
  marshal fd (Command (Print sr_uuid))

let sr_introduce printer rpc session_id params =
  let name_label = Cli_args.get "name-label" params in
  let name_description = Cli_args.get_default "name-description" params "" in
  let _type = Cli_args.get "type" params in
  let content_type = Cli_args.get_default "content-type" params "" in
  let uuid = Cli_args.get "uuid" params in
  let shared = get_bool_param params "shared" in
  let sm_config = map_contents (Cli_maps.sm_config params) in
  let _ =
    Client.SR.introduce ~rpc ~session_id ~uuid ~name_label ~name_description
      ~_type ~content_type ~shared ~sm_config
  in
  printer (Cli_printer.PList [uuid])

type probe_result = Raw of string (* SMAPIv1 adapters return arbitrary data *)
[@@deriving rpcty]

let sr_probe printer rpc session_id params =
  let host = parse_host_uuid rpc session_id params in
  let _type = Cli_args.get "type" params in
  let device_config = map_contents (Cli_maps.device_config params) in
  let sm_config = map_contents (Cli_maps.sm_config params) in
  let txt =
    Client.SR.probe ~rpc ~session_id ~host ~_type ~device_config ~sm_config
  in
  try
    (* If it's the new format, try to print it more nicely *)
    match
      Rpcmarshal.unmarshal probe_result.Rpc.Types.ty (Xmlrpc.of_string txt)
    with
    | Ok (Raw x) ->
        printer (Cli_printer.PList [x])
    | Error (`Msg m) ->
        failwith (Printf.sprintf "Failed to unmarshal probe result: %s" m)
  with _ -> printer (Cli_printer.PList [txt])

let sr_probe_ext printer rpc session_id params =
  let host = parse_host_uuid rpc session_id params in
  let _type = Cli_args.get "type" params in
  let device_config = map_contents (Cli_maps.device_config params) in
  let sm_config = map_contents (Cli_maps.sm_config params) in
  let results =
    Client.SR.probe_ext ~rpc ~session_id ~host ~device_config ~_type ~sm_config
  in
  let srs, complete_configs, incomplete_configs =
    List.fold_left
      (fun (srs, complete_configs, incomplete_configs) x ->
        match x.API.probe_result_sr with
        | Some sr ->
            ((sr, x) :: srs, complete_configs, incomplete_configs)
        | None ->
            if x.API.probe_result_complete then
              (srs, x :: complete_configs, incomplete_configs)
            else
              (srs, complete_configs, x :: incomplete_configs)
      )
      ([], [], []) results
  in
  let print_sr x =
    let health_to_string = function
      | `healthy ->
          "healthy"
      | `recovering ->
          "recovering"
      | `unreachable ->
          "unreachable"
      | `unavailable ->
          "unavailable"
    in
    (match x.API.sr_stat_uuid with Some uuid -> [("uuid", uuid)] | None -> [])
    @ [
        ("name-label", x.sr_stat_name_label)
      ; ("name-description", x.sr_stat_name_description)
      ; ("total-space", Int64.to_string x.sr_stat_total_space)
      ; ("free-space", Int64.to_string x.sr_stat_free_space)
      ; ("clustered", string_of_bool x.sr_stat_clustered)
      ; ("health", x.API.sr_stat_health |> health_to_string)
      ]
  in
  if srs <> [] then (
    printer (Cli_printer.PMsg "The following SRs were found:") ;
    List.iteri
      (fun i (sr, probe_result) ->
        printer (Cli_printer.PMsg (Printf.sprintf "SR %d:" i)) ;
        printer (Cli_printer.PTable [print_sr sr]) ;
        printer (Cli_printer.PMsg (Printf.sprintf "SR %d configuration:" i)) ;
        printer
          (Cli_printer.PTable [probe_result.API.probe_result_configuration]) ;
        printer (Cli_printer.PMsg (Printf.sprintf "SR %d extra information:" i)) ;
        printer (Cli_printer.PTable [probe_result.API.probe_result_extra_info])
      )
      srs
  ) ;
  let print_config i probe_result =
    printer (Cli_printer.PMsg (Printf.sprintf "Configuration %d:" i)) ;
    printer (Cli_printer.PTable [probe_result.API.probe_result_configuration]) ;
    printer
      (Cli_printer.PMsg (Printf.sprintf "Configuration %d extra information:" i)) ;
    printer (Cli_printer.PTable [probe_result.API.probe_result_extra_info])
  in
  if complete_configs <> [] then (
    printer
      (Cli_printer.PMsg
         "Found the following complete configurations that can be used to \
          create SRs:"
      ) ;
    List.iteri print_config complete_configs
  ) ;
  if incomplete_configs <> [] then (
    printer
      (Cli_printer.PMsg
         "Found the following incomplete configurations that may contain SRs:"
      ) ;
    List.iteri print_config incomplete_configs
  )

let sr_destroy _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let sr = Client.SR.get_by_uuid ~rpc ~session_id ~uuid in
  Client.SR.destroy ~rpc ~session_id ~sr

let sr_forget _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let sr = Client.SR.get_by_uuid ~rpc ~session_id ~uuid in
  Client.SR.forget ~rpc ~session_id ~sr

let sr_update _printer rpc session_id params =
  let sr =
    Client.SR.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  Client.SR.update ~rpc ~session_id ~sr

let sr_enable_database_replication _printer rpc session_id params =
  let sr =
    Client.SR.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  Client.SR.enable_database_replication ~rpc ~session_id ~sr

let sr_disable_database_replication _printer rpc session_id params =
  let sr =
    Client.SR.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  Client.SR.disable_database_replication ~rpc ~session_id ~sr

(* PIF destroy* list param-list param-get param-set param-add param-remove *)

let pbd_create printer rpc session_id params =
  let host_uuid = Cli_args.get "host-uuid" params in
  let sr_uuid = Cli_args.get "sr-uuid" params in
  let device_config = map_contents (Cli_maps.device_config params) in
  let host = Client.Host.get_by_uuid ~rpc ~session_id ~uuid:host_uuid in
  let sR = Client.SR.get_by_uuid ~rpc ~session_id ~uuid:sr_uuid in
  let pbd =
    Client.PBD.create ~rpc ~session_id ~host ~sR ~device_config ~other_config:[]
  in
  let uuid = Client.PBD.get_uuid ~rpc ~session_id ~self:pbd in
  printer (Cli_printer.PList [uuid])

let pbd_destroy _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let pbd = Client.PBD.get_by_uuid ~rpc ~session_id ~uuid in
  Client.PBD.destroy ~rpc ~session_id ~self:pbd

let pbd_plug _printer rpc session_id params =
  let pbd =
    Client.PBD.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  Client.PBD.plug ~rpc ~session_id ~self:pbd

let pbd_unplug _printer rpc session_id params =
  let pbd =
    Client.PBD.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  Client.PBD.unplug ~rpc ~session_id ~self:pbd

let vif_create printer rpc session_id params =
  let device = Cli_args.get "device" params in
  let network_uuid = Cli_args.get "network-uuid" params in
  let vm_uuid = Cli_args.get "vm-uuid" params in
  let mac = Cli_args.get_default "mac" params "" in
  let mAC =
    if mac = "random" then
      Record_util.random_mac_local ()
    else
      mac
  in
  let vM = Client.VM.get_by_uuid ~rpc ~session_id ~uuid:vm_uuid in
  let network =
    Client.Network.get_by_uuid ~rpc ~session_id ~uuid:network_uuid
  in
  let mTU = Client.Network.get_MTU ~rpc ~session_id ~self:network in
  let vif =
    Client.VIF.create ~rpc ~session_id ~device ~network ~vM ~mAC ~mTU
      ~other_config:[] ~currently_attached:false ~qos_algorithm_type:""
      ~qos_algorithm_params:[] ~locking_mode:`network_default ~ipv4_allowed:[]
      ~ipv6_allowed:[] ~trunks:[]
  in
  let uuid = Client.VIF.get_uuid ~rpc ~session_id ~self:vif in
  printer (Cli_printer.PList [uuid])

let vif_destroy _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let vif = Client.VIF.get_by_uuid ~rpc ~session_id ~uuid in
  Client.VIF.destroy ~rpc ~session_id ~self:vif

let vif_plug _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let vif = Client.VIF.get_by_uuid ~rpc ~session_id ~uuid in
  Client.VIF.plug ~rpc ~session_id ~self:vif

let vif_unplug _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let vif = Client.VIF.get_by_uuid ~rpc ~session_id ~uuid in
  let force = get_bool_param params "force" in
  ( if force then
      Client.VIF.unplug_force
    else
      Client.VIF.unplug
  )
    ~rpc ~session_id ~self:vif

let vif_configure_ipv4 _printer rpc session_id params =
  let vif =
    Client.VIF.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  let mode =
    Record_util.vif_ipv4_configuration_mode_of_string
      (Cli_args.get "mode" params)
  in
  let address = Cli_args.get_default "address" params "" in
  let gateway = Cli_args.get_default "gateway" params "" in
  if mode = `Static && address = "" then
    failwith "Required parameter not found: address" ;
  Client.VIF.configure_ipv4 ~rpc ~session_id ~self:vif ~mode ~address ~gateway

let vif_configure_ipv6 _printer rpc session_id params =
  let vif =
    Client.VIF.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  let mode =
    Record_util.vif_ipv6_configuration_mode_of_string
      (Cli_args.get "mode" params)
  in
  let address = Cli_args.get_default "address" params "" in
  let gateway = Cli_args.get_default "gateway" params "" in
  if mode = `Static && address = "" then
    failwith "Required parameter not found: address" ;
  Client.VIF.configure_ipv6 ~rpc ~session_id ~self:vif ~mode ~address ~gateway

let vif_move _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let network_uuid = Cli_args.get "network-uuid" params in
  let vif = Client.VIF.get_by_uuid ~rpc ~session_id ~uuid in
  let network =
    Client.Network.get_by_uuid ~rpc ~session_id ~uuid:network_uuid
  in
  Client.VIF.move ~rpc ~session_id ~self:vif ~network

let net_create printer rpc session_id params =
  let network = Cli_args.get "name-label" params in
  let descr = Cli_args.get_default "name-description" params "" in
  let mTU =
    if Cli_args.exists "MTU" params then
      Int64.of_string (Cli_args.get "MTU" params)
    else
      1500L
  in
  let bridge = Cli_args.get_default "bridge" params "" in
  let managed = get_bool_param params ~default:true "managed" in
  let net =
    Client.Network.create ~rpc ~session_id ~name_label:network
      ~name_description:descr ~mTU ~other_config:[] ~bridge ~managed ~tags:[]
  in
  let uuid = Client.Network.get_uuid ~rpc ~session_id ~self:net in
  printer (Cli_printer.PList [uuid])

let net_destroy _printer rpc session_id params =
  let network =
    Client.Network.get_by_uuid ~rpc ~session_id
      ~uuid:(Cli_args.get "uuid" params)
  in
  ignore (Client.Network.destroy ~rpc ~session_id ~self:network)

let net_attach _printer rpc session_id params =
  let network =
    Client.Network.get_by_uuid ~rpc ~session_id
      ~uuid:(Cli_args.get "uuid" params)
  in
  let host =
    Client.Host.get_by_uuid ~rpc ~session_id
      ~uuid:(Cli_args.get "host-uuid" params)
  in
  let () = Client.Network.attach ~rpc ~session_id ~network ~host in
  ()

let vm_create printer rpc session_id params =
  let name_label = Cli_args.get "name-label" params in
  let name_description = Cli_args.get_default "name-description" params "" in
  let ( ** ) = Int64.mul in
  let mib = 1024L ** 1024L in
  let memory_max = 256L ** mib in
  let memory_min = 128L ** mib in
  let vm =
    Client.VM.create ~rpc ~session_id ~name_label ~name_description
      ~user_version:0L ~is_a_template:false ~blocked_operations:[]
      ~affinity:Ref.null ~memory_target:memory_max ~memory_static_max:memory_max
      ~memory_dynamic_max:memory_max ~memory_dynamic_min:memory_min
      ~memory_static_min:memory_min ~vCPUs_params:[] ~vCPUs_max:1L
      ~vCPUs_at_startup:1L ~actions_after_softreboot:`soft_reboot
      ~actions_after_shutdown:`destroy ~actions_after_reboot:`restart
      ~actions_after_crash:`destroy ~pV_bootloader:"" ~pV_kernel:""
      ~pV_ramdisk:"" ~pV_args:"" ~pV_bootloader_args:"" ~pV_legacy_args:""
      ~hVM_boot_policy:"" ~hVM_boot_params:[] ~hVM_shadow_multiplier:1.
      ~platform:[] ~pCI_bus:"" ~other_config:[] ~xenstore_data:[]
      ~recommendations:"" ~ha_always_run:false ~ha_restart_priority:"" ~tags:[]
      ~protection_policy:Ref.null ~is_snapshot_from_vmpp:false
      ~snapshot_schedule:Ref.null ~is_vmss_snapshot:false ~appliance:Ref.null
      ~start_delay:0L ~shutdown_delay:0L ~order:0L ~suspend_SR:Ref.null
      ~suspend_VDI:Ref.null ~version:0L ~generation_id:""
      ~hardware_platform_version:0L ~has_vendor_device:false ~reference_label:""
      ~domain_type:`unspecified ~nVRAM:[] ~last_booted_record:""
      ~last_boot_CPU_flags:[] ~power_state:`Halted
  in
  let uuid = Client.VM.get_uuid ~rpc ~session_id ~self:vm in
  printer (Cli_printer.PList [uuid])

let vm_destroy _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let vm = Client.VM.get_by_uuid ~rpc ~session_id ~uuid in
  if Client.VM.get_is_control_domain ~rpc ~session_id ~self:vm then
    raise
      (Api_errors.Server_error
         ( Api_errors.operation_not_allowed
         , ["You cannot destroy a control domain via the CLI"]
         )
      )
  else
    Client.VM.destroy ~rpc ~session_id ~self:vm

exception Finished

let event_wait_gen rpc session_id classname record_matches =
  (* Immediately register *)
  let classes = [classname] in
  (* Check to see if the condition is already satisfied - get all objects of whatever class specified... *)
  let poll () =
    let current_tbls =
      match classname with
      | "vm" ->
          List.map
            (fun x -> (vm_record rpc session_id x).fields)
            (Client.VM.get_all ~rpc ~session_id)
      | "vdi" ->
          List.map
            (fun x -> (vdi_record rpc session_id x).fields)
            (Client.VDI.get_all ~rpc ~session_id)
      | "sr" ->
          List.map
            (fun x -> (sr_record rpc session_id x).fields)
            (Client.SR.get_all ~rpc ~session_id)
      | "host" ->
          List.map
            (fun x -> (host_record rpc session_id x).fields)
            (Client.Host.get_all ~rpc ~session_id)
      | "network" ->
          List.map
            (fun x -> (net_record rpc session_id x).fields)
            (Client.Network.get_all ~rpc ~session_id)
      | "vif" ->
          List.map
            (fun x -> (vif_record rpc session_id x).fields)
            (Client.VIF.get_all ~rpc ~session_id)
      | "pif" ->
          List.map
            (fun x -> (pif_record rpc session_id x).fields)
            (Client.PIF.get_all ~rpc ~session_id)
      | "vbd" ->
          List.map
            (fun x -> (vbd_record rpc session_id x).fields)
            (Client.VBD.get_all ~rpc ~session_id)
      | "pbd" ->
          List.map
            (fun x -> (pbd_record rpc session_id x).fields)
            (Client.PBD.get_all ~rpc ~session_id)
      | "pool" ->
          List.map
            (fun x -> (pool_record rpc session_id x).fields)
            (Client.Pool.get_all ~rpc ~session_id)
      | "task" ->
          List.map
            (fun x -> (task_record rpc session_id x).fields)
            (Client.Task.get_all ~rpc ~session_id)
      | "subject" ->
          List.map
            (fun x -> (subject_record rpc session_id x).fields)
            (Client.Subject.get_all ~rpc ~session_id)
      | "role" ->
          List.map
            (fun x -> (role_record rpc session_id x).fields)
            (Client.Role.get_all ~rpc ~session_id)
      | "secret" ->
          List.map
            (fun x -> (secret_record rpc session_id x).fields)
            (Client.Secret.get_all ~rpc ~session_id)
      | "vmss" ->
          List.map
            (fun x -> (vmss_record rpc session_id x).fields)
            (Client.VMSS.get_all ~rpc ~session_id)
      | _ ->
          failwith
            ("Cli listening for class '"
            ^ classname
            ^ "' not currently implemented"
            )
    in
    debug "Getting all records" ;
    (* Records of every object of the class specified *)
    let all_recs =
      List.map
        (List.map (fun r -> (r.name, fun () -> safe_get_field r)))
        current_tbls
    in
    List.exists record_matches all_recs
  in
  let use_event_next = !Constants.use_event_next in
  let run () =
    if not (poll ()) then
      try
        let token = ref "" in
        while true do
          let events =
            if use_event_next then
              Event_types.events_of_rpc (Client.Event.next ~rpc ~session_id)
            else
              let event_from =
                Event_types.event_from_of_rpc
                  (Client.Event.from ~rpc ~session_id ~timeout:30. ~token:!token
                     ~classes
                  )
              in
              token := event_from.token ;
              event_from.events
          in
          let doevent event =
            let tbl =
              match Event_helper.record_of_event event with
              | Event_helper.VM (r, Some x) ->
                  let record = vm_record rpc session_id r in
                  record.setrefrec (r, x) ;
                  record.fields
              | Event_helper.VDI (r, Some x) ->
                  let record = vdi_record rpc session_id r in
                  record.setrefrec (r, x) ;
                  record.fields
              | Event_helper.SR (r, Some x) ->
                  let record = sr_record rpc session_id r in
                  record.setrefrec (r, x) ;
                  record.fields
              | Event_helper.Host (r, Some x) ->
                  let record = host_record rpc session_id r in
                  record.setrefrec (r, x) ;
                  record.fields
              | Event_helper.Network (r, Some x) ->
                  let record = net_record rpc session_id r in
                  record.setrefrec (r, x) ;
                  record.fields
              | Event_helper.VIF (r, Some x) ->
                  let record = vif_record rpc session_id r in
                  record.setrefrec (r, x) ;
                  record.fields
              | Event_helper.PIF (r, Some x) ->
                  let record = pif_record rpc session_id r in
                  record.setrefrec (r, x) ;
                  record.fields
              | Event_helper.VBD (r, Some x) ->
                  let record = vbd_record rpc session_id r in
                  record.setrefrec (r, x) ;
                  record.fields
              | Event_helper.PBD (r, Some x) ->
                  let record = pbd_record rpc session_id r in
                  record.setrefrec (r, x) ;
                  record.fields
              | Event_helper.Pool (r, Some x) ->
                  let record = pool_record rpc session_id r in
                  record.setrefrec (r, x) ;
                  record.fields
              | Event_helper.Task (r, Some x) ->
                  let record = task_record rpc session_id r in
                  record.setrefrec (r, x) ;
                  record.fields
              | Event_helper.VMSS (r, Some x) ->
                  let record = vmss_record rpc session_id r in
                  record.setrefrec (r, x) ;
                  record.fields
              | Event_helper.Secret (r, Some x) ->
                  let record = secret_record rpc session_id r in
                  record.setrefrec (r, x) ;
                  record.fields
              | _ ->
                  failwith
                    ("Cli listening for class '"
                    ^ classname
                    ^ "' not currently implemented"
                    )
            in
            let record =
              List.map (fun r -> (r.name, fun () -> safe_get_field r)) tbl
            in
            if record_matches record then raise_notrace Finished
          in
          List.iter doevent
            (List.filter (fun e -> e.Event_types.snapshot <> None) events)
        done
      with
      | Api_errors.Server_error (code, _)
        when code = Api_errors.events_lost && use_event_next ->
          debug "Got EVENTS_LOST; reregistering" ;
          Client.Event.unregister ~rpc ~session_id ~classes ;
          Client.Event.register ~rpc ~session_id ~classes ;
          if poll () then raise Finished
      | Finished ->
          ()
  in
  if use_event_next then (
    Client.Event.register ~rpc ~session_id ~classes ;
    debug "Registered for events" ;
    finally run (fun () -> Client.Event.unregister ~rpc ~session_id ~classes)
  ) else
    run ()

(* We're done. Unregister and finish *)

let event_wait _printer rpc session_id params =
  let classname = Cli_args.get "class" params in
  let filter_params = params_except ["class"] params in
  (* Each filter_params is a key value pair:
     	   (key, value) if the user entered "key=value"
     	   (key, "/=" value) if the user entered "key=/=value"
     	   We now parse these into a slightly nicer form *)
  let filter_params =
    List.map
      (fun (key, value) ->
        if Astring.String.is_prefix ~affix:"/=" value then
          let key' = key in
          let value' = String.sub value 2 (String.length value - 2) in
          (`NotEquals, key', value')
        else
          (`Equals, key, value)
      )
      filter_params
  in
  (* This returns true if the record matches the cmd line constraints *)
  let record_matches record =
    let matches =
      List.map
        (fun (operator, p, v) ->
          if not (List.mem_assoc p record) then
            failwith (Printf.sprintf "key missing: %s" p) ;
          let v' = List.assoc p record () in
          match operator with `NotEquals -> v <> v' | `Equals -> v = v'
        )
        filter_params
    in
    alltrue matches
  in
  event_wait_gen rpc session_id classname record_matches

(* TASK list *)

(* Convenience functions *)

let quote = Re.(compile (str {|"|}))

(* Escapes every quote character *)
let escape_quotes = Re.replace_string quote ~by:{|\"|}

let select_vms ?(include_control_vms = false) ?(include_template_vms = false)
    rpc session_id params ignore_params =
  (* Make sure we don't select a template or control domain by mistake *)
  let params =
    if not include_control_vms then
      override_param "is-control-domain" "false" params
    else
      params
  in
  let params =
    if not include_template_vms then
      override_param "is-a-template" "false" params
    else
      params
  in
  let vm_name_or_ref =
    try Some (Cli_args.get "vm" params |> escape_quotes) with _ -> None
  in
  let params, expr =
    match vm_name_or_ref with
    | None ->
        (params, "true")
    | Some v ->
        ( (* try matching vm=<name or uuid> *)
          Cli_args.remove "vm" params
        , Printf.sprintf
            "(field \"uuid\"=\"%s\") or (field \"name__label\"=\"%s\")" v v
        )
  in
  let vms = Client.VM.get_all_records_where ~rpc ~session_id ~expr in
  let all_recs =
    List.map
      (fun (vm, vm_r) ->
        let r = vm_record rpc session_id vm in
        r.setrefrec (vm, vm_r) ;
        r
      )
      vms
  in
  (* Filter on everything on the cmd line except params=... *)
  let filter_params =
    Cli_args.filter
      (fun p ->
        let p' =
          try
            let i = String.index p ':' in
            String.sub p 0 i
          with Not_found -> p
        in
        not (List.mem p' (stdparams @ ignore_params))
      )
      params
  in
  (* Filter all the records *)
  List.fold_left filter_records_on_fields all_recs (map_contents filter_params)

let select_hosts rpc session_id params ignore_params =
  let host_name_or_ref =
    try Some (Cli_args.get "host" params |> escape_quotes) with _ -> None
  in
  let params, expr =
    match host_name_or_ref with
    | None ->
        (params, "true")
    | Some v ->
        ( (* try matching host=<name or uuid> *)
          Cli_args.remove "host" params
        , Printf.sprintf
            "(field \"uuid\"=\"%s\") or (field \"hostname\"=\"%s\") or (field \
             \"name__label\"=\"%s\")"
            v v v
        )
  in
  let hosts = Client.Host.get_all_records_where ~rpc ~session_id ~expr in
  let all_recs =
    List.map
      (fun (host, host_r) ->
        let r = host_record rpc session_id host in
        r.setrefrec (host, host_r) ;
        r
      )
      hosts
  in
  let filter_params =
    Cli_args.filter
      (fun p ->
        let stem = List.hd (String.split_on_char ':' p) in
        not (List.mem stem (stdparams @ ignore_params))
      )
      params
  in
  (* Filter all the records *)
  List.fold_left filter_records_on_fields all_recs (map_contents filter_params)

let select_srs rpc session_id params ignore_params =
  let sr_name_or_ref =
    try Some (Cli_args.get "sr" params |> escape_quotes) with _ -> None
  in
  let params, expr =
    match sr_name_or_ref with
    | None ->
        (params, "true")
    | Some v ->
        ( (* try matching sr=<name or uuid> *)
          Cli_args.remove "sr" params
        , Printf.sprintf
            "(field \"uuid\"=\"%s\") or (field \"name__label\"=\"%s\")" v v
        )
  in
  let srs = Client.SR.get_all_records_where ~rpc ~session_id ~expr in
  let all_recs =
    List.map
      (fun (sr, sr_r) ->
        let r = sr_record rpc session_id sr in
        r.setrefrec (sr, sr_r) ;
        r
      )
      srs
  in
  let filter_params =
    Cli_args.filter
      (fun p ->
        let stem = List.hd (String.split_on_char ':' p) in
        not (List.mem stem (stdparams @ ignore_params))
      )
      params
  in
  (* Filter all the records *)
  List.fold_left filter_records_on_fields all_recs (map_contents filter_params)

exception Multiple_failure of (string * string) list

let format_message msg =
  Printf.sprintf "Message: time=%s priority=%Ld name='%s'"
    (Date.to_rfc3339 msg.API.message_timestamp)
    msg.API.message_priority msg.API.message_name

let wrap_op printer pri rpc session_id op e =
  let now = Unix.gettimeofday () in
  let result = op e in
  let msgs =
    try
      Client.Message.get ~rpc ~session_id ~cls:`VM
        ~obj_uuid:(safe_get_field (field_lookup e.fields "uuid"))
        ~since:(Date.of_unix_time now)
    with _ -> []
  in
  List.iter
    (fun (_, msg) ->
      if msg.API.message_priority < pri then
        printer (Cli_printer.PStderr (format_message msg ^ "\n"))
    )
    msgs ;
  result

let do_multiple op set =
  let fails = ref [] in
  let append_fail e msg =
    let uuid = safe_get_field (field_lookup e.fields "uuid") in
    fails := (uuid, msg) :: !fails
  in
  (* do every operations and record every failure *)
  let ret =
    List.map
      (fun e ->
        try Some (op e) with
        | Api_errors.Server_error (code, params) as exn ->
            ( match Cli_util.get_server_error code params with
            | None ->
                append_fail e (Cli_util.string_of_exn exn)
            | Some (msg, ps) ->
                append_fail e (msg ^ "\n" ^ String.concat "\n" ps)
            ) ;
            None
        | exn ->
            append_fail e (Cli_util.string_of_exn exn) ;
            None
      )
      set
  in
  let success =
    List.fold_left
      (fun acc e -> match e with None -> acc | Some x -> x :: acc)
      [] ret
  in
  if !fails <> [] then raise (Multiple_failure !fails) ;
  success

let do_vm_op ?(include_control_vms = false) ?(include_template_vms = false)
    printer rpc session_id op params ?(multiple = true) ignore_params =
  let msg_prio =
    try Int64.of_string (Cli_args.get "message-priority" params) with _ -> 5L
  in
  let op = wrap_op printer msg_prio rpc session_id op in
  try
    let vms =
      select_vms ~include_control_vms ~include_template_vms rpc session_id
        params ignore_params
    in
    match vms with
    | [] ->
        failwith "No matching VMs found"
    | [vm] ->
        [op vm]
    | _ ->
        if multiple && get_bool_param params "multiple" then
          do_multiple op vms
        else
          failwith
            ( if not multiple then
                "Multiple matches VMs found. Operation can only be performed \
                 on one VM at a time"
              else
                "Multiple matches VMs found. --multiple required to complete \
                 the operation"
            )
  with Records.CLI_failed_to_find_param name ->
    failwith
      ("Parameter '"
      ^ name
      ^ "' is not a field of the VM class. Failed to select VM for operation."
      )

let do_host_op rpc session_id op params ?(multiple = true) ignore_params =
  let hosts = select_hosts rpc session_id params ignore_params in
  match List.length hosts with
  | 0 ->
      failwith "No matching hosts found"
  | 1 ->
      [op 1 (List.hd hosts)]
  | len ->
      if multiple && get_bool_param params "multiple" then
        do_multiple (op len) hosts
      else
        failwith
          ( if not multiple then
              "Multiple matching hosts found. Operation can only be performed \
               on one host at a time"
            else
              "Multiple matching hosts found. --multiple required to complete \
               the operation"
          )

let do_sr_op rpc session_id op params ?(multiple = true) ignore_params =
  let srs = select_srs rpc session_id params ignore_params in
  match srs with
  | [] ->
      failwith "No matching hosts found"
  | [sr] ->
      [op sr]
  | _ ->
      if multiple && get_bool_param params "multiple" then
        do_multiple op srs
      else
        failwith
          ( if not multiple then
              "Multiple matching SRs found. Operation can only be performed on \
               one SR at a time"
            else
              "Multiple matching SRs found. --multiple required to complete \
               the operation"
          )

(* Execute f; if we get a no_hosts_available error then print a vm diagnostic table and reraise exception *)
let hook_no_hosts_available printer rpc session_id vm f =
  try f ()
  with Api_errors.Server_error (code, _) as e ->
    if code = Api_errors.no_hosts_available then (
      printer
        (Cli_printer.PList
           [
             "There are no suitable hosts to start this VM on."
           ; "The following table provides per-host reasons for why the VM \
              could not be started:"
           ; ""
           ]
        ) ;
      print_vm_host_report printer rpc session_id vm
    ) ;
    raise e

let vm_compute_memory_overhead printer rpc session_id params =
  ignore
    (do_vm_op ~include_control_vms:true printer rpc session_id
       (fun vm ->
         let memory_overhead =
           Client.VM.compute_memory_overhead ~rpc ~session_id ~vm:(vm.getref ())
         in
         printer (Cli_printer.PMsg (Int64.to_string memory_overhead))
       )
       params []
    )

let vm_memory_dynamic_range_set printer rpc session_id params =
  let min = Record_util.bytes_of_string "min" (Cli_args.get "min" params)
  and max = Record_util.bytes_of_string "max" (Cli_args.get "max" params) in
  ignore
    (do_vm_op ~include_control_vms:true ~include_template_vms:true printer rpc
       session_id
       (fun vm ->
         Client.VM.set_memory_dynamic_range ~rpc ~session_id
           ~self:(vm.getref ()) ~min ~max
       )
       params ["min"; "max"]
    )

let vm_memory_static_range_set printer rpc session_id params =
  let min = Record_util.bytes_of_string "min" (Cli_args.get "min" params)
  and max = Record_util.bytes_of_string "max" (Cli_args.get "max" params) in
  ignore
    (do_vm_op ~include_control_vms:true ~include_template_vms:true printer rpc
       session_id
       (fun vm ->
         Client.VM.set_memory_static_range ~rpc ~session_id ~self:(vm.getref ())
           ~min ~max
       )
       params ["min"; "max"]
    )

let vm_memory_limits_set printer rpc session_id params =
  let extract key = Record_util.bytes_of_string key (Cli_args.get key params) in
  let static_min = extract "static-min"
  and static_max = extract "static-max"
  and dynamic_min = extract "dynamic-min"
  and dynamic_max = extract "dynamic-max" in
  ignore
    (do_vm_op ~include_control_vms:true ~include_template_vms:true printer rpc
       session_id
       (fun vm ->
         Client.VM.set_memory_limits ~rpc ~session_id ~self:(vm.getref ())
           ~static_min ~static_max ~dynamic_min ~dynamic_max
       )
       params
       ["static-min"; "static-max"; "dynamic-min"; "dynamic-max"]
    )

let vm_memory_set printer rpc session_id params =
  let value =
    Record_util.bytes_of_string "memory" (Cli_args.get "memory" params)
  in
  ignore
    (do_vm_op ~include_control_vms:true ~include_template_vms:true printer rpc
       session_id
       (fun vm ->
         Client.VM.set_memory ~rpc ~session_id ~self:(vm.getref ()) ~value
       )
       params ["memory"]
    )

let vm_memory_target_set printer rpc session_id params =
  let target =
    Record_util.bytes_of_string "target" (Cli_args.get "target" params)
  in
  ignore
    (do_vm_op ~include_control_vms:true printer rpc session_id
       (fun vm ->
         Client.VM.set_memory_dynamic_range ~rpc ~session_id
           ~self:(vm.getref ()) ~min:target ~max:target
       )
       params ["target"]
    )

let vm_memory_target_wait printer rpc session_id params =
  ignore
    (do_vm_op ~include_control_vms:true printer rpc session_id
       (fun vm ->
         let vm = vm.getref () in
         Client.VM.wait_memory_target_live ~rpc ~session_id ~self:vm
       )
       params []
    )

(** This implements the key:file=/path/to/file.txt syntax. The value for
    key is the content of a file requested from the client *)
let args_file fd ((k, v) as p) =
  match Astring.String.cut ~sep:":" k with
  | Some (key, "file") -> (
    match get_client_file fd v with
    | Some s ->
        (key, s)
    | None ->
        marshal fd
          (Command (PrintStderr (Printf.sprintf "Failed to read file %s\n" v))) ;
        raise (ExitWithError 1)
  )
  | _ ->
      p

let vm_call_plugin fd printer rpc session_id params =
  let vm_uuid = Cli_args.get "vm-uuid" params in
  let vm = Client.VM.get_by_uuid ~rpc ~session_id ~uuid:vm_uuid in
  let plugin = Cli_args.get "plugin" params in
  let fn = Cli_args.get "fn" params in
  let args = map_contents (Cli_maps.args params) in
  let args = List.map (args_file fd) args in
  let result = Client.VM.call_plugin ~rpc ~session_id ~vm ~plugin ~fn ~args in
  printer (Cli_printer.PList [result])

let vm_call_host_plugin fd printer rpc session_id params =
  let vm_uuid = Cli_args.get "vm-uuid" params in
  let vm = Client.VM.get_by_uuid ~rpc ~session_id ~uuid:vm_uuid in
  let plugin = Cli_args.get "plugin" params in
  let fn = Cli_args.get "fn" params in
  let args = map_contents (Cli_maps.args params) in
  let args = List.map (args_file fd) args in
  let result =
    Client.VM.call_host_plugin ~rpc ~session_id ~vm ~plugin ~fn ~args
  in
  printer (Cli_printer.PList [result])

let data_source_to_kvs ds =
  [
    ("name_label", ds.API.data_source_name_label)
  ; ("name_description", ds.API.data_source_name_description)
  ; ("enabled", string_of_bool ds.API.data_source_enabled)
  ; ("standard", string_of_bool ds.API.data_source_standard)
  ; ("min", string_of_float ds.API.data_source_min)
  ; ("max", string_of_float ds.API.data_source_max)
  ; ("units", ds.API.data_source_units)
  ]

let vm_data_source_list printer rpc session_id params =
  ignore
    (do_vm_op ~include_control_vms:true printer rpc session_id ~multiple:false
       (fun vm ->
         let vm = vm.getref () in
         let dss = Client.VM.get_data_sources ~rpc ~session_id ~self:vm in
         let output = List.map data_source_to_kvs dss in
         printer (Cli_printer.PTable output)
       )
       params []
    )

let vm_data_source_record printer rpc session_id params =
  ignore
    (do_vm_op ~include_control_vms:true printer rpc session_id ~multiple:false
       (fun vm ->
         let vm = vm.getref () in
         let data_source = Cli_args.get "data-source" params in
         Client.VM.record_data_source ~rpc ~session_id ~self:vm ~data_source
       )
       params ["data-source"]
    )

let vm_data_source_query printer rpc session_id params =
  ignore
    (do_vm_op ~include_control_vms:true printer rpc session_id ~multiple:false
       (fun vm ->
         let self = vm.getref () in
         let data_source = Cli_args.get "data-source" params in
         let value =
           Client.VM.query_data_source ~rpc ~session_id ~self ~data_source
         in
         printer (Cli_printer.PList [Printf.sprintf "%f" value])
       )
       params ["data-source"]
    )

let vm_data_source_forget printer rpc session_id params =
  ignore
    (do_vm_op ~include_control_vms:true printer rpc session_id ~multiple:false
       (fun vm ->
         let self = vm.getref () in
         let data_source = Cli_args.get "data-source" params in
         Client.VM.forget_data_source_archives ~rpc ~session_id ~self
           ~data_source
       )
       params ["data-source"]
    )

let vm_sysprep fd printer rpc session_id params =
  let filename = Cli_args.get "filename" params in
  let timeout =
    match Cli_args.get "timeout" params |> float_of_string with
    | exception _ ->
        3.0 *. 60.0 (* default in the CLI, no default in the API *)
    | s when s < 0.0 ->
        0.0
    | s ->
        s
  in
  let unattend =
    match get_client_file fd filename with
    | Some xml ->
        xml |> SecretString.of_string
    | None ->
        marshal fd (Command (PrintStderr "Failed to read file.\n")) ;
        raise (ExitWithError 1)
  in
  ignore
    (do_vm_op printer rpc session_id
       (fun vm ->
         Client.VM.sysprep ~rpc ~session_id ~self:(vm.getref ()) ~unattend
           ~timeout
       )
       params ["filename"; "timeout"]
    )

(* APIs to collect SR level RRDs *)
let sr_data_source_list printer rpc session_id params =
  ignore
    (do_sr_op rpc session_id ~multiple:false
       (fun sr ->
         let sr = sr.getref () in
         let dss = Client.SR.get_data_sources ~rpc ~session_id ~sr in
         let output = List.map data_source_to_kvs dss in
         printer (Cli_printer.PTable output)
       )
       params []
    )

let sr_data_source_record _printer rpc session_id params =
  ignore
    (do_sr_op rpc session_id ~multiple:false
       (fun sr ->
         let sr = sr.getref () in
         let data_source = Cli_args.get "data-source" params in
         Client.SR.record_data_source ~rpc ~session_id ~sr ~data_source
       )
       params ["data-source"]
    )

let sr_data_source_query printer rpc session_id params =
  ignore
    (do_sr_op rpc session_id ~multiple:false
       (fun sr ->
         let sr = sr.getref () in
         let data_source = Cli_args.get "data-source" params in
         let value =
           Client.SR.query_data_source ~rpc ~session_id ~sr ~data_source
         in
         printer (Cli_printer.PList [Printf.sprintf "%f" value])
       )
       params ["data-source"]
    )

let sr_data_source_forget _printer rpc session_id params =
  ignore
    (do_sr_op rpc session_id ~multiple:false
       (fun sr ->
         let sr = sr.getref () in
         let data_source = Cli_args.get "data-source" params in
         Client.SR.forget_data_source_archives ~rpc ~session_id ~sr ~data_source
       )
       params ["data-source"]
    )

let host_data_source_list printer rpc session_id params =
  ignore
    (do_host_op rpc session_id ~multiple:false
       (fun _ host ->
         let host = host.getref () in
         let dss = Client.Host.get_data_sources ~rpc ~session_id ~host in
         let output = List.map data_source_to_kvs dss in
         printer (Cli_printer.PTable output)
       )
       params []
    )

let host_data_source_record _printer rpc session_id params =
  ignore
    (do_host_op rpc session_id ~multiple:false
       (fun _ host ->
         let host = host.getref () in
         let data_source = Cli_args.get "data-source" params in
         Client.Host.record_data_source ~rpc ~session_id ~host ~data_source
       )
       params ["data-source"]
    )

let host_data_source_query printer rpc session_id params =
  ignore
    (do_host_op rpc session_id ~multiple:false
       (fun _ host ->
         let host = host.getref () in
         let data_source = Cli_args.get "data-source" params in
         let value =
           Client.Host.query_data_source ~rpc ~session_id ~host ~data_source
         in
         printer (Cli_printer.PList [Printf.sprintf "%f" value])
       )
       params ["data-source"]
    )

let host_data_source_forget _printer rpc session_id params =
  ignore
    (do_host_op rpc session_id ~multiple:false
       (fun _ host ->
         let host = host.getref () in
         let data_source = Cli_args.get "data-source" params in
         Client.Host.forget_data_source_archives ~rpc ~session_id ~host
           ~data_source
       )
       params ["data-source"]
    )

let host_compute_free_memory printer rpc session_id params =
  ignore
    (do_host_op rpc session_id ~multiple:false
       (fun _ host ->
         let host = host.getref () in
         let free_memory =
           Client.Host.compute_free_memory ~rpc ~session_id ~host
         in
         printer (Cli_printer.PMsg (Int64.to_string free_memory))
       )
       params []
    )

let host_compute_memory_overhead printer rpc session_id params =
  ignore
    (do_host_op rpc session_id ~multiple:false
       (fun _ host ->
         let host = host.getref () in
         let memory_overhead =
           Client.Host.compute_memory_overhead ~rpc ~session_id ~host
         in
         printer (Cli_printer.PMsg (Int64.to_string memory_overhead))
       )
       params []
    )

let host_get_server_certificate printer rpc session_id params =
  ignore
    (do_host_op rpc session_id ~multiple:false
       (fun _ host ->
         let host = host.getref () in
         printer
           (Cli_printer.PMsg
              (Client.Host.get_server_certificate ~rpc ~session_id ~host)
           )
       )
       params []
    )

let host_refresh_server_certificate _printer rpc session_id params =
  ignore
    (do_host_op rpc session_id ~multiple:false
       (fun _ host ->
         let host = host.getref () in
         Client.Host.refresh_server_certificate ~rpc ~session_id ~host
       )
       params []
    )

let host_install_server_certificate fd _printer rpc session_id params =
  let certificate =
    Cli_args.get "certificate" params |> get_file_or_fail fd "certificate"
  in
  let private_key =
    Cli_args.get "private-key" params |> get_file_or_fail fd "private key"
  in
  let certificate_chain =
    get_unique_param "certificate-chain" params
    |> Option.fold ~none:"" ~some:(get_file_or_fail fd "certificate chain")
  in
  ignore
    (do_host_op rpc session_id ~multiple:false
       (fun _ host ->
         let host = host.getref () in
         Client.Host.install_server_certificate ~rpc ~session_id ~host
           ~certificate ~private_key ~certificate_chain
       )
       params
       ["certificate"; "private-key"; "certificate-chain"]
    )

let host_get_sm_diagnostics printer rpc session_id params =
  ignore
    (do_host_op rpc session_id ~multiple:false
       (fun _ host ->
         let host = host.getref () in
         printer
           (Cli_printer.PMsg
              (Client.Host.get_sm_diagnostics ~rpc ~session_id ~host)
           )
       )
       params []
    )

let host_get_thread_diagnostics printer rpc session_id params =
  ignore
    (do_host_op rpc session_id ~multiple:false
       (fun _ host ->
         let host = host.getref () in
         printer
           (Cli_printer.PMsg
              (Client.Host.get_thread_diagnostics ~rpc ~session_id ~host)
           )
       )
       params []
    )

let host_sm_dp_destroy _printer rpc session_id params =
  let dp = Cli_args.get "dp" params in
  let allow_leak = get_bool_param params "allow-leak" in
  ignore
    (do_host_op rpc session_id ~multiple:false
       (fun _ host ->
         let host = host.getref () in
         Client.Host.sm_dp_destroy ~rpc ~session_id ~host ~dp ~allow_leak
       )
       params ["dp"; "allow-leak"]
    )

let vm_memory_shadow_multiplier_set printer rpc session_id params =
  let multiplier =
    try float_of_string (Cli_args.get "multiplier" params)
    with _ ->
      failwith "Failed to parse parameter 'multiplier': expecting a float"
  in
  let (_ : unit list) =
    do_vm_op printer rpc session_id
      (fun vm ->
        let vm = vm.getref () in
        Client.VM.set_shadow_multiplier_live ~rpc ~session_id ~self:vm
          ~multiplier
      )
      params ["multiplier"]
  in
  ()

let vm_query_services printer rpc session_id params =
  ignore
    (do_vm_op printer rpc session_id
       (fun vm ->
         let vm = vm.getref () in
         let record = Client.VM.query_services ~rpc ~session_id ~self:vm in
         printer (Cli_printer.PTable [("Type", "Name") :: record])
       )
       params []
    )

let vm_start printer rpc session_id params =
  let force = get_bool_param params "force" in
  let start_paused = get_bool_param params "paused" in
  ignore
    (do_vm_op ~include_control_vms:true printer rpc session_id
       (fun vm ->
         let vm = vm.getref () in
         let task =
           if Cli_args.exists "on" params then
             let host =
               get_host_by_name_or_id rpc session_id (Cli_args.get "on" params)
             in
             Client.Async.VM.start_on ~rpc ~session_id ~vm
               ~host:(host.getref ()) ~start_paused ~force
           else
             Client.Async.VM.start ~rpc ~session_id ~vm ~start_paused ~force
         in
         hook_no_hosts_available printer rpc session_id vm (fun () ->
             waiter printer rpc session_id params task
         )
       )
       params
       ["on"; "paused"; "progress"]
    )

let vm_suspend printer rpc session_id params =
  ignore
    (do_vm_op printer rpc session_id
       (fun vm ->
         let task =
           Client.Async.VM.suspend ~rpc ~session_id ~vm:(vm.getref ())
         in
         waiter printer rpc session_id params task
       )
       params ["progress"]
    )

let vm_resume printer rpc session_id params =
  let force = get_bool_param params "force" in
  ignore
    (do_vm_op printer rpc session_id
       (fun vm ->
         if Cli_args.exists "on" params then
           let host =
             get_host_by_name_or_id rpc session_id (Cli_args.get "on" params)
           in
           let task =
             Client.Async.VM.resume_on ~rpc ~session_id ~vm:(vm.getref ())
               ~host:(host.getref ()) ~start_paused:false ~force
           in
           waiter printer rpc session_id params task
         else
           let vm = vm.getref () in
           hook_no_hosts_available printer rpc session_id vm (fun () ->
               let task =
                 Client.Async.VM.resume ~rpc ~session_id ~vm ~start_paused:false
                   ~force
               in
               waiter printer rpc session_id params task
           )
       )
       params ["on"; "progress"]
    )

let vm_restart_device_models printer rpc session_id params =
  ignore
    (do_vm_op printer rpc session_id
       (fun vm ->
         Client.VM.restart_device_models ~rpc ~session_id ~self:(vm.getref ())
       )
       params []
    )

let vm_pause printer rpc session_id params =
  ignore
    (do_vm_op printer rpc session_id
       (fun vm -> Client.VM.pause ~rpc ~session_id ~vm:(vm.getref ()))
       params []
    )

let vm_unpause printer rpc session_id params =
  ignore
    (do_vm_op printer rpc session_id
       (fun vm -> Client.VM.unpause ~rpc ~session_id ~vm:(vm.getref ()))
       params []
    )

(* A helper function for VM install *)
let is_recommended recommendations_xml fieldname =
  let rec seek_recommendation i =
    if Xmlm.eoi i then
      false
    else
      match Xmlm.input i with
      | `El_start ((ns, tag), attrs)
        when tag = "restriction" && List.mem ((ns, "field"), fieldname) attrs ->
          List.mem ((ns, "value"), "true") attrs
      | _ ->
          seek_recommendation i
  in
  let i = Xmlm.make_input (`String (0, recommendations_xml)) in
  try seek_recommendation i
  with Xmlm.Error ((line, col), err) ->
    debug "Invalid VM.recommendations xml at line %d, column %d: %s" line col
      (Xmlm.error_message err) ;
    false

let vm_install_real printer rpc session_id template name description params =
  let sr_ref =
    if Client.VM.get_is_a_snapshot ~rpc ~session_id ~self:template then
      if
        false
        || Cli_args.exists "sr-name-label" params
        || Cli_args.exists "sr-uuid" params
      then
        failwith
          "Do not use the sr-name-label or sr-uuid argument when installing \
           from a snapshot. By default, it will install each new disk on the \
           same SR as the corresponding snapshot disks."
      else
        Some Ref.null
    else
      None
  in
  let sr_ref =
    match sr_ref with
    | Some _ ->
        sr_ref
    | None ->
        if Cli_args.exists "sr-uuid" params then
          let uuid = Cli_args.get "sr-uuid" params in
          Some (Client.SR.get_by_uuid ~rpc ~session_id ~uuid)
        else
          None
  in
  let sr_ref =
    if Cli_args.exists "sr-name-label" params then
      let name = Cli_args.get "sr-name-label" params in
      match Client.SR.get_by_name_label ~rpc ~session_id ~label:name with
      | [] ->
          failwith "No SR with that name-label found"
      | sr_list -> (
        match sr_ref with
        | Some sr ->
            if List.mem sr sr_list then
              sr_ref
            else
              failwith
                "SR specified via sr-uuid doesn't have the name specified via \
                 sr-name-label"
        | None -> (
          match sr_list with
          | [x] ->
              Some x
          | _ ->
              failwith "Multiple SRs with that name-label found"
        )
      )
    else
      sr_ref
  in
  let suspend_sr_ref =
    match sr_ref with
    | Some sr -> (
      try
        (* sr-uuid and/or sr-name-label was specified - use this as the suspend_SR *)
        ignore (Client.SR.get_uuid ~rpc ~session_id ~self:sr) ;
        sr
      with _ ->
        (* Template is a snapshot - copy the suspend_SR from the template *)
        Client.VM.get_suspend_SR ~rpc ~session_id ~self:template
    )
    | None ->
        (* Not a snapshot and no sr-uuid or sr-name-label specified - copy the suspend_SR from the template *)
        Client.VM.get_suspend_SR ~rpc ~session_id ~self:template
  in
  (* It's fine that we still don't have a SR information till this step, we'll do
     	   a VM.clone instead of VM.copy. However we need to figure out sr_uuid for
     	   provisioning disks if any. *)
  let sr_uuid =
    match sr_ref with
    | Some self when self <> Ref.null ->
        Client.SR.get_uuid ~rpc ~session_id ~self
    | _ -> (
      match get_default_sr_uuid rpc session_id with
      | Some uuid ->
          uuid
      | None ->
          let other_config =
            Client.VM.get_other_config ~rpc ~session_id ~self:template
          in
          if List.mem_assoc "disks" other_config then
            failwith
              "Failed to find a valid default SR for the Pool. Please provide \
               an sr-name-label or sr-uuid parameter."
          else
            ""
    )
  in
  let new_vm =
    match sr_ref with
    | Some sr when sr <> Ref.null ->
        Client.VM.copy ~rpc ~session_id ~vm:template ~new_name:name ~sr
    | _ ->
        Client.VM.clone ~rpc ~session_id ~vm:template ~new_name:name
  in
  try
    Client.VM.set_name_description ~rpc ~session_id ~self:new_vm
      ~value:description ;
    Client.VM.set_suspend_SR ~rpc ~session_id ~self:new_vm ~value:suspend_sr_ref ;
    rewrite_provisioning_xml rpc session_id new_vm sr_uuid ;
    let recommendations =
      Client.VM.get_recommendations ~rpc ~session_id ~self:template
    in
    let licerr =
      Api_errors.Server_error
        ( Api_errors.license_restriction
        , [Features.name_of_feature Features.PCI_device_for_auto_update]
        )
    in
    let pool = get_pool ~rpc ~session_id in
    let policy_vendor_device_is_ok =
      not (Client.Pool.get_policy_no_vendor_device ~rpc ~session_id ~self:pool)
    in
    let want_dev =
      is_recommended recommendations "has-vendor-device"
      && policy_vendor_device_is_ok
    in
    ( try
        Client.VM.set_has_vendor_device ~rpc ~session_id ~self:new_vm
          ~value:want_dev
      with e when e = licerr ->
        (* No longer licensed, this should not happen. CA-371529 *)
        let msg =
          Printf.sprintf
            "Note: the VM template recommends setting has-vendor-device=true \
             (to provide the option of obtaining PV drivers through Windows \
             Update), but a suitable licence has not been deployed for this \
             host. Ignoring this recommendation and continuing with \
             installation of VM %S..."
            (Client.VM.get_name_label ~rpc ~session_id ~self:new_vm)
        in
        warn "%s" msg ;
        Cli_printer.PStderr (msg ^ "\n") |> printer
    ) ;
    Client.VM.provision ~rpc ~session_id ~vm:new_vm ;

    (* Client.VM.start ~rpc ~session_id new_vm false true; *)
    (* stop install starting VMs *)

    (* copy BIOS strings if needed *)
    ( if Cli_args.exists "copy-bios-strings-from" params then
        let host =
          Client.Host.get_by_uuid ~rpc ~session_id
            ~uuid:(Cli_args.get "copy-bios-strings-from" params)
        in
        Client.VM.copy_bios_strings ~rpc ~session_id ~vm:new_vm ~host
    ) ;
    let vm_uuid = Client.VM.get_uuid ~rpc ~session_id ~self:new_vm in
    printer (Cli_printer.PList [vm_uuid])
  with e ->
    (try Client.VM.destroy ~rpc ~session_id ~self:new_vm with _ -> ()) ;
    raise e

(* The process of finding the VM in this case is special-cased since we want to call the
 * params 'template-name', like a foreign key, sort of *)
let vm_install printer rpc session_id params =
  (* Filter on everything on the cmd line except params=... *)
  let template =
    if Cli_args.exists "template-uuid" params then
      try
        Client.VM.get_by_uuid ~rpc ~session_id
          ~uuid:(Cli_args.get "template-uuid" params)
      with _ -> failwith "Cannot find template"
    else
      let filter_params =
        [("is-a-template", "true"); ("is-control-domain", "false")]
      in
      let vms = Client.VM.get_all_records_where ~rpc ~session_id ~expr:"true" in
      let all_recs =
        List.map
          (fun (vm, vm_r) ->
            let r = vm_record rpc session_id vm in
            r.setrefrec (vm, vm_r) ;
            r
          )
          vms
      in
      let find_by_name name =
        let templates =
          List.fold_left filter_records_on_fields all_recs
            (("name-label", name) :: filter_params)
        in
        match templates with
        | [] ->
            failwith "No templates matched"
        | [x] ->
            x.getref ()
        | _ :: _ :: _ ->
            failwith "More than one matching template found"
      in
      if
        Cli_args.exists "template-name-label" params
        || Cli_args.exists "template-name" params
      then
        let template_name =
          if Cli_args.exists "template-name-label" params then
            Cli_args.get "template-name-label" params
          else
            Cli_args.get "template-name" params
        in
        find_by_name template_name
      else if Cli_args.exists "template" params then
        try
          Client.VM.get_by_uuid ~rpc ~session_id
            ~uuid:(Cli_args.get "template" params)
        with _ -> find_by_name (Cli_args.get "template" params)
      else
        failwith
          "Template must be specified by parameter 'template-uuid', \
           'template-name', 'template-name-label' or 'template'"
  in
  if not (Client.VM.get_is_a_template ~rpc ~session_id ~self:template) then
    failwith "Can only install from templates" ;
  let new_name = Cli_args.get "new-name-label" params in
  let new_description = "Installed via xe CLI" in
  (* Client.VM.get_name_description ~rpc ~session_id template in *)
  vm_install_real printer rpc session_id template new_name new_description
    params

let console fd _printer rpc session_id params =
  let c =
    match select_vms ~include_control_vms:true rpc session_id params [] with
    | [vm_r] -> (
        let vm = vm_r.getref () in
        let cs = Client.VM.get_consoles ~rpc ~session_id ~self:vm in
        try
          List.find
            (fun c ->
              Client.Console.get_protocol ~rpc ~session_id ~self:c = `vt100
            )
            cs
        with Not_found ->
          marshal fd (Command (PrintStderr "No text console available\n")) ;
          raise (ExitWithError 1)
      )
    | [] ->
        marshal fd (Command (PrintStderr "No VM found\n")) ;
        raise (ExitWithError 1)
    | _ :: _ :: _ ->
        marshal fd
          (Command
             (PrintStderr
                "Multiple VMs found: please narrow your request to one VM.\n"
             )
          ) ;
        raise (ExitWithError 1)
  in
  let vm = Client.Console.get_VM ~rpc ~session_id ~self:c in
  let vm_name_label = Client.VM.get_name_label ~rpc ~session_id ~self:vm in
  marshal fd
    (Command
       (Print
          (Printf.sprintf
             "Connecting to console on VM %s. Press Ctrl + ']' to quit."
             vm_name_label
          )
       )
    ) ;
  let l = Client.Console.get_location ~rpc ~session_id ~self:c in
  let uri = Printf.sprintf "%s&session_id=%s" l (Ref.string_of session_id) in
  marshal fd (Command (HttpConnect uri)) ;
  let response = ref (Response Wait) in
  while !response = Response Wait do
    response := unmarshal fd
  done ;
  match !response with Response OK -> () | _ -> failwith "Failure"

let vm_uninstall_common fd _printer rpc session_id params vms =
  let toremove = ref [] in
  let toprint = ref [] in
  (* Destroy the disks too *)
  let choose_objects_to_delete vm =
    let vbds = Client.VM.get_VBDs ~rpc ~session_id ~self:vm in
    let string_of_vdi vdi =
      (* add extra text if the VDI is being shared *)
      let r = Client.VDI.get_record ~rpc ~session_id ~self:vdi in
      Printf.sprintf "VDI: %s (%s) %s" r.API.vDI_uuid r.API.vDI_name_label
        ( match r.API.vDI_VBDs with
        | [] | [_] ->
            ""
        | _ :: _ :: _ ->
            " ** WARNING: disk is shared by other VMs"
        )
    in
    let string_of_vm vm =
      let r = Client.VM.get_record ~rpc ~session_id ~self:vm in
      Printf.sprintf "VM : %s (%s)" r.API.vM_uuid r.API.vM_name_label
    in
    (* NB If a VDI is deleted then the VBD may be GCed at any time. *)
    let vdis =
      List.concat_map
        (fun vbd ->
          try
            (* We only destroy VDIs where VBD.other_config contains 'owner' *)
            let other_config =
              Client.VBD.get_other_config ~rpc ~session_id ~self:vbd
            in
            let vdi = Client.VBD.get_VDI ~rpc ~session_id ~self:vbd in
            (* Double-check the VDI actually exists *)
            ignore (Client.VDI.get_uuid ~rpc ~session_id ~self:vdi) ;
            if List.mem_assoc Constants.owner_key other_config then
              [vdi]
            else
              []
          with _ -> []
        )
        vbds
    in
    let suspend_VDI =
      try
        let vdi = Client.VM.get_suspend_VDI ~rpc ~session_id ~self:vm in
        ignore (Client.VDI.get_uuid ~rpc ~session_id ~self:vdi) ;
        vdi
      with _ -> Ref.null
    in
    let output =
      (string_of_vm vm :: List.map string_of_vdi vdis)
      @
      if suspend_VDI = Ref.null then
        []
      else
        [string_of_vdi suspend_VDI]
    in
    toprint := !toprint @ output ;
    let destroy () =
      if Client.VM.get_power_state ~rpc ~session_id ~self:vm <> `Halted then
        Client.VM.hard_shutdown ~rpc ~session_id ~vm ;
      Client.VM.destroy ~rpc ~session_id ~self:vm ;
      List.iter (fun vdi -> Client.VDI.destroy ~rpc ~session_id ~self:vdi) vdis ;
      if suspend_VDI <> Ref.null then
        try Client.VDI.destroy ~rpc ~session_id ~self:suspend_VDI with _ -> ()
    in
    toremove := !toremove @ [destroy]
  in
  List.iter choose_objects_to_delete vms ;
  marshal fd (Command (Print "The following items are about to be destroyed")) ;
  List.iter (fun s -> marshal fd (Command (Print s))) !toprint ;
  if get_bool_param params "force" then (
    List.iter (fun f -> f ()) !toremove ;
    marshal fd (Command (Print "All objects destroyed"))
  ) else if user_says_yes fd then (
    List.iter (fun f -> f ()) !toremove ;
    marshal fd (Command (Print "All objects destroyed"))
  )

let vm_uninstall fd printer rpc session_id params =
  let vms =
    do_vm_op printer rpc session_id (fun vm -> vm.getref ()) params []
  in
  let snapshots =
    List.concat_map
      (fun vm -> Client.VM.get_snapshots ~rpc ~session_id ~self:vm)
      vms
  in
  vm_uninstall_common fd printer rpc session_id params (vms @ snapshots)

let get_templateVM_by_uuid rpc session_id template_uuid =
  let template_ref =
    Client.VM.get_by_uuid ~rpc ~session_id ~uuid:template_uuid
  in
  if not (Client.VM.get_is_a_template ~rpc ~session_id ~self:template_ref) then
    failwith
      (Printf.sprintf
         "This operation can only be performed on a VM template. %s is not a \
          VM template."
         template_uuid
      ) ;
  template_ref

let template_uninstall fd printer rpc session_id params =
  let uuid = Cli_args.get "template-uuid" params in
  let vm = get_templateVM_by_uuid rpc session_id uuid in
  vm_uninstall_common fd printer rpc session_id params [vm]

let vm_clone_aux clone_op printer include_template_vms rpc session_id params =
  let new_name = Cli_args.get "new-name-label" params in
  let desc = Cli_args.get_opt "new-name-description" params in
  let new_vms =
    do_vm_op printer ~include_template_vms rpc session_id
      (fun vm -> clone_op ~rpc ~session_id ~vm:(vm.getref ()) ~new_name)
      params
      ["new-name-label"; "new-name-description"; "ignore-vdi-uuids"]
  in
  Option.iter
    (fun desc ->
      Client.VM.set_name_description ~rpc ~session_id ~self:(List.hd new_vms)
        ~value:desc
    )
    desc ;
  printer
    (Cli_printer.PList
       (List.map
          (fun vm -> Client.VM.get_uuid ~rpc ~session_id ~self:vm)
          new_vms
       )
    )

let vm_clone printer = vm_clone_aux Client.VM.clone printer true

let vm_snapshot printer rpc session_id params =
  let ignore_vdis_uuids =
    match Cli_args.get_opt "ignore-vdi-uuids" params with
    | None ->
        []
    | Some x ->
        String.split_on_char ',' x
  in
  let ignore_vdis =
    List.map
      (fun vdi_uuid -> Client.VDI.get_by_uuid ~rpc ~session_id ~uuid:vdi_uuid)
      ignore_vdis_uuids
  in
  vm_clone_aux
    (Client.VM.snapshot ~ignore_vdis)
    printer false rpc session_id params

let vm_snapshot_with_quiesce printer =
  vm_clone_aux Client.VM.snapshot_with_quiesce printer false

let vm_checkpoint printer = vm_clone_aux Client.VM.checkpoint printer false

let get_snapshot_uuid params =
  if Cli_args.exists "snapshot-uuid" params then
    Cli_args.get "snapshot-uuid" params
  else if Cli_args.exists "uuid" params then
    Cli_args.get "uuid" params
  else
    raise (failwith "Required parameter not found: snapshot-uuid or uuid.")

let get_snapshotVM_by_uuid rpc session_id snap_uuid =
  let snap_ref = Client.VM.get_by_uuid ~rpc ~session_id ~uuid:snap_uuid in
  if not (Client.VM.get_is_a_snapshot ~rpc ~session_id ~self:snap_ref) then
    failwith
      (Printf.sprintf
         "This operation can only be performed on a VM snapshot. %s is not a \
          VM snapshot."
         snap_uuid
      ) ;
  snap_ref

let snapshot_revert _printer rpc session_id params =
  let snap_uuid = get_snapshot_uuid params in
  let snap_ref = get_snapshotVM_by_uuid rpc session_id snap_uuid in
  Client.VM.revert ~rpc ~session_id ~snapshot:snap_ref

let snapshot_op op printer rpc session_id params =
  let new_name = Cli_args.get "new-name-label" params in
  let desc =
    if Cli_args.exists "new-name-description" params then
      Some (Cli_args.get "new-name-description" params)
    else
      None
  in
  let uuid = get_snapshot_uuid params in
  let ref = get_snapshotVM_by_uuid rpc session_id uuid in
  let new_ref = op ~rpc ~session_id ~vm:ref ~new_name in
  Option.iter
    (fun value ->
      Client.VM.set_name_description ~rpc ~session_id ~self:new_ref ~value
    )
    desc ;
  let new_uuid = Client.VM.get_uuid ~rpc ~session_id ~self:new_ref in
  printer (Cli_printer.PList [new_uuid])

let snapshot_clone printer = snapshot_op Client.VM.clone printer

let snapshot_copy printer rpc session_id params =
  let sr =
    if Cli_args.exists "sr-uuid" params then
      Client.SR.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "sr-uuid" params)
    else
      Ref.null
  in
  let op = Client.VM.copy ~sr in
  snapshot_op op printer rpc session_id params

let snapshot_destroy _printer rpc session_id params =
  let snap_uuid = get_snapshot_uuid params in
  let snap_ref = get_snapshotVM_by_uuid rpc session_id snap_uuid in
  if Client.VM.get_power_state ~rpc ~session_id ~self:snap_ref <> `Halted then
    Client.VM.hard_shutdown ~rpc ~session_id ~vm:snap_ref ;
  Client.VM.destroy ~rpc ~session_id ~self:snap_ref

let snapshot_uninstall fd printer rpc session_id params =
  let snap_uuid = get_snapshot_uuid params in
  let snap_ref = get_snapshotVM_by_uuid rpc session_id snap_uuid in
  vm_uninstall_common fd printer rpc session_id params [snap_ref]

let vm_copy printer rpc session_id params =
  let new_name = Cli_args.get "new-name-label" params in
  let desc = Cli_args.get_opt "new-name-description" params in
  let sr =
    if Cli_args.exists "sr-uuid" params then
      Client.SR.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "sr-uuid" params)
    else
      Ref.null
  in
  let new_vms =
    do_vm_op printer ~multiple:false ~include_template_vms:true rpc session_id
      (fun vm ->
        Client.VM.copy ~rpc ~session_id ~vm:(vm.getref ()) ~new_name ~sr
      )
      params
      ["new-name-label"; "sr-uuid"; "new-name-description"]
  in
  Option.iter
    (fun desc ->
      Client.VM.set_name_description ~rpc ~session_id ~self:(List.hd new_vms)
        ~value:desc
    )
    desc ;
  printer
    (Cli_printer.PList
       (List.map
          (fun vm -> Client.VM.get_uuid ~rpc ~session_id ~self:vm)
          new_vms
       )
    )

let vm_reset_powerstate printer rpc session_id params =
  fail_without_force params ;
  ignore
    (do_vm_op printer rpc session_id
       (fun vm ->
         Client.VM.power_state_reset ~rpc ~session_id ~vm:(vm.getref ())
       )
       params []
    )

let snapshot_reset_powerstate _printer rpc session_id params =
  fail_without_force params ;
  let snapshot_uuid = get_snapshot_uuid params in
  let snapshot = get_snapshotVM_by_uuid rpc session_id snapshot_uuid in
  Client.VM.power_state_reset ~rpc ~session_id ~vm:snapshot

let vm_shutdown printer rpc session_id params =
  let force = get_bool_param params "force" in
  ignore
    ( if force then
        do_vm_op printer rpc session_id
          (fun vm ->
            Client.Async.VM.hard_shutdown ~rpc ~session_id ~vm:(vm.getref ())
            |> waiter printer rpc session_id params
          )
          params ["progress"]
      else
        do_vm_op printer rpc session_id
          (fun vm ->
            Client.Async.VM.clean_shutdown ~rpc ~session_id ~vm:(vm.getref ())
            |> waiter printer rpc session_id params
          )
          params ["progress"]
    )

let vm_reboot printer rpc session_id params =
  let force = get_bool_param params "force" in
  ignore
    ( if force then
        do_vm_op printer rpc session_id
          (fun vm -> Client.VM.hard_reboot ~rpc ~session_id ~vm:(vm.getref ()))
          params []
      else
        do_vm_op printer rpc session_id
          (fun vm -> Client.VM.clean_reboot ~rpc ~session_id ~vm:(vm.getref ()))
          params []
    )

let vm_compute_maximum_memory printer rpc session_id params =
  let total =
    Record_util.bytes_of_string "total" (Cli_args.get "total" params)
  in
  let approximate = get_bool_param params "approximate" in
  ignore
    (do_vm_op printer rpc session_id
       (fun vm ->
         let max =
           Client.VM.maximise_memory ~rpc ~session_id ~self:(vm.getref ())
             ~total ~approximate
         in
         printer (Cli_printer.PList [Printf.sprintf "%Ld" max])
       )
       params ["total"; "approximate"]
    )

let vm_retrieve_wlb_recommendations printer rpc session_id params =
  let table vm =
    List.map
      (fun (host, recom) ->
        ( Client.Host.get_name_label ~rpc ~session_id ~self:host
          ^ "("
          ^ Client.Host.get_uuid ~rpc ~session_id ~self:host
          ^ ")"
        , String.concat " " recom
        )
      )
      (Client.VM.retrieve_wlb_recommendations ~rpc ~session_id ~vm:(vm.getref ())
      )
  in
  try
    let vms = select_vms rpc session_id params [] in
    match vms with
    | [] ->
        failwith "No matching VMs found"
    | [x] ->
        printer
          (Cli_printer.PTable
             [("Host(Uuid)", "Stars, RecID, ZeroScoreReason") :: table x]
          )
    | _ :: _ :: _ ->
        failwith
          "Multiple VMs found. Operation can only be performed on one VM at a \
           time"
  with Records.CLI_failed_to_find_param name ->
    failwith
      ("Parameter '"
      ^ name
      ^ "' is not a field of the VM class. Failed to select VM for operation."
      )

let vm_migrate_sxm_params =
  [
    "remote-master"
  ; "remote-username"
  ; "vif"
  ; "remote-password"
  ; "remote-network"
  ; "vdi"
  ; "vgpu"
  ; "image-format"
  ]

let vm_migrate printer rpc session_id params =
  (* Accept host-uuid and host-name as aliases of host, for backwards
     compatibility. *)
  Cli_args.rename_key ~from_:"host-uuid" ~to_:"host" params ;
  Cli_args.rename_key ~from_:"host-name" ~to_:"host" params ;
  let compress =
    (* Avoid setting a default for the compress option here if none
       given; let the API decide if no option is given. Otherwise API and
       CLI could implement different defaults *)
    let key = "compress" in
    match Cli_args.get_opt key params with Some v -> [(key, v)] | None -> []
  in
  let options =
    (* For each boolean option, take the value given on the command line or
       default to "false", then validate it and canonicalise it to
       "true"/"false". *)
    let bool_option key =
      let raw = Cli_args.get_opt key params |> Option.value ~default:"false" in
      (key, string_of_bool (bool_of_string key raw))
    in
    compress @ List.map bool_option ["force"; "live"; "copy"]
  in
  (* We assume the user wants to do Storage XenMotion if they supply any of the
     SXM-specific parameters, and then we use the new codepath. *)
  let use_sxm_migration =
    (* This is a safe assumption, because vm_migrate_sxm_params do not clash with
       the VM selector keys. *)
    let is_sxm_param k =
      List.exists
        (fun p -> Astring.String.is_prefix ~affix:p k)
        vm_migrate_sxm_params
    in
    List.exists is_sxm_param (Cli_args.keys params)
  in
  if use_sxm_migration then (
    printer
      (Cli_printer.PMsg
         "Performing a storage live migration. Your VM's VDIs will be migrated \
          with the VM."
      ) ;
    if
      not
        (Cli_args.exists "remote-master" params
        && Cli_args.exists "remote-username" params
        && Cli_args.exists "remote-password" params
        )
    then
      failwith
        "Storage live migration requires remote-master, remote-username, and \
         remote-password to be specified. Please see 'xe help vm-migrate' for \
         help." ;
    let ip = Cli_args.get "remote-master" params in
    let remote_rpc xml =
      let open Xmlrpc_client in
      let http = xmlrpc ~version:"1.0" "/" in
      XMLRPC_protocol.rpc ~srcstr:"cli" ~dststr:"dst_xapi"
        ~transport:
          (SSL
             (SSL.make ~verify_cert:None ~use_fork_exec_helper:false (), ip, 443)
          )
        ~http xml
    in
    let uname = Cli_args.get "remote-username" params in
    let pwd = Cli_args.get "remote-password" params in
    let remote_session =
      Client.Session.login_with_password ~rpc:remote_rpc ~uname ~pwd
        ~version:"1.3" ~originator:Xapi_version.xapi_user_agent
    in
    let remote f = f ~rpc:remote_rpc ~session_id:remote_session in
    finally
      (fun () ->
        let host =
          let expr_match x =
            Printf.sprintf
              {|(field "hostname"="%s") or (field "name__label"="%s") or (field "uuid"="%s")|}
              x x x
          in
          let expr, fail_msg =
            match Cli_args.get_opt "host" params with
            | Some x ->
                (expr_match x, Printf.sprintf "Failed to find host: %s" x)
            | None ->
                ("true", Printf.sprintf "Failed to find a suitable host")
          in
          match remote Client.Host.get_all_where ~expr with
          | host :: _ ->
              host
          | [] ->
              failwith fail_msg
        in
        let network =
          let expr x =
            Printf.sprintf
              {|(field "bridge"="%s") or (field "name__label"="%s") or (field "uuid"="%s")|}
              x x x
          in
          match Cli_args.get_opt "remote-network" params with
          | Some x -> (
            match remote Client.Network.get_all_where ~expr:(expr x) with
            | network :: _ ->
                network
            | [] ->
                failwith (Printf.sprintf "Failed to find network: %s" x)
          )
          | None -> (
              let expr =
                Printf.sprintf
                  {|(field "host"="%s") and (field "management"="true")|}
                  Ref.(string_of host)
              in
              let management_pifs = remote Client.PIF.get_all_where ~expr in
              match management_pifs with
              | [] ->
                  let host_uuid = remote Client.Host.get_uuid ~self:host in
                  failwith
                    (Printf.sprintf "Could not find management PIF on host %s"
                       host_uuid
                    )
              | pif :: _ ->
                  remote Client.PIF.get_network ~self:pif
            )
        in
        let vif_map =
          List.map
            (fun (vif_uuid, net_uuid) ->
              let vif =
                Client.VIF.get_by_uuid ~rpc ~session_id ~uuid:vif_uuid
              in
              let net = remote Client.Network.get_by_uuid ~uuid:net_uuid in
              (vif, net)
            )
            (map_contents (Cli_maps.vif params))
        in
        let vdi_map =
          List.map
            (fun (vdi_uuid, sr_uuid) ->
              let vdi =
                Client.VDI.get_by_uuid ~rpc ~session_id ~uuid:vdi_uuid
              in
              let sr = remote Client.SR.get_by_uuid ~uuid:sr_uuid in
              (vdi, sr)
            )
            (map_contents (Cli_maps.vdi params))
        in
        let vgpu_map =
          List.map
            (fun (vgpu_uuid, gpu_group_uuid) ->
              let vgpu =
                Client.VGPU.get_by_uuid ~rpc ~session_id ~uuid:vgpu_uuid
              in
              let gpu_group =
                remote Client.GPU_group.get_by_uuid ~uuid:gpu_group_uuid
              in
              (vgpu, gpu_group)
            )
            (map_contents (Cli_maps.vgpu params))
        in
        let preferred_sr =
          (* The preferred SR is determined to be as the SR that the
             destination host has a PDB attached to it, and among the choices
             of that the shared is preferred first (as it is recommended to
             have shared storage in pool to host VMs), and then the one with
             the maximum available space *)
          try
            let host_attached_pbds =
              let expr =
                Printf.sprintf
                  {|(field "host"="%s") and (field "currently_attached"="true")|}
                  (Ref.string_of host)
              in
              remote Client.PBD.get_all_records_where ~expr
            in
            let shared_non_iso_srs () =
              let expr =
                {|(not (field "content_type"="iso")) and (field "shared"="true")|}
              in
              remote Client.SR.get_all_where ~expr
            in
            let local_non_iso_srs () =
              let expr =
                {|(not (field "content_type"="iso")) and (field "shared"="false")|}
              in
              remote Client.SR.get_all_where ~expr
            in
            let get_free_space_of non_iso_srs =
              host_attached_pbds
              |> List.filter_map (fun (_, pbd_rec) ->
                  let sr = pbd_rec.API.pBD_SR in
                  if List.mem sr non_iso_srs then
                    let size = remote Client.SR.get_physical_size ~self:sr in
                    let used =
                      remote Client.SR.get_physical_utilisation ~self:sr
                    in
                    Some (sr, Int64.sub size used)
                  else
                    None
              )
            in
            let find_most_free_space srs =
              match
                List.fast_sort
                  (fun (_, a) (_, b) -> Int64.compare b a)
                  (get_free_space_of srs)
              with
              | (sr, _) :: _ ->
                  Some sr
              | [] ->
                  None
            in
            match find_most_free_space (shared_non_iso_srs ()) with
            | Some sr ->
                Some sr
            | None ->
                find_most_free_space (local_non_iso_srs ())
          with exn ->
            printer
              (Cli_printer.PMsg
                 (Printf.sprintf
                    "Couldn't compute preferred SR, continuing with the \
                     user-provided VDI mapping. The reason is: %s"
                    (Printexc.to_string exn)
                 )
              ) ;

            None
        in
        let vdi_map =
          match preferred_sr with
          | None ->
              vdi_map
          | Some preferred_sr ->
              let vms =
                select_vms ~include_template_vms:true rpc session_id params
                  ("host"
                  :: "host-uuid"
                  :: "host-name"
                  :: "live"
                  :: "force"
                  :: "copy"
                  :: "compress"
                  :: vm_migrate_sxm_params
                  )
              in
              if vms = [] then failwith "No matching VMs found" ;
              let vbds =
                Client.VM.get_VBDs ~rpc ~session_id
                  ~self:((List.hd vms).getref ())
              in
              let vbds =
                List.filter
                  (fun vbd ->
                    not (Client.VBD.get_empty ~rpc ~session_id ~self:vbd)
                  )
                  vbds
              in
              let vdis =
                List.map
                  (fun vbd -> Client.VBD.get_VDI ~rpc ~session_id ~self:vbd)
                  vbds
              in
              let overrides =
                List.map
                  (fun vdi ->
                    if List.mem_assoc vdi vdi_map then
                      (vdi, List.assoc vdi vdi_map)
                    else
                      (vdi, preferred_sr)
                  )
                  vdis
              in
              let filtered_orig_list =
                List.filter
                  (fun (vdi, _) -> not (List.mem_assoc vdi overrides))
                  vdi_map
              in
              overrides @ filtered_orig_list
        in
        let params =
          Cli_args.filter_out
            (fun s ->
              String.length s >= 5
              &&
              let start = String.sub s 0 4 in
              start = "vif:" || start = "vdi:"
            )
            params
        in
        let host_name_label =
          Client.Host.get_name_label ~rpc:remote_rpc ~session_id:remote_session
            ~self:host
        in
        let network_name_label =
          Client.Network.get_name_label ~rpc:remote_rpc
            ~session_id:remote_session ~self:network
        in
        printer
          (Cli_printer.PMsg
             (Printf.sprintf
                "Will migrate to remote host: %s, using remote network: %s. \
                 Here is the VDI mapping:"
                host_name_label network_name_label
             )
          ) ;
        List.iter
          (fun (vdi, sr) ->
            printer
              (Cli_printer.PMsg
                 (Printf.sprintf "VDI %s -> SR %s"
                    (Client.VDI.get_uuid ~rpc ~session_id ~self:vdi)
                    (remote Client.SR.get_uuid ~self:sr)
                 )
              )
          )
          vdi_map ;
        let token =
          remote Client.Host.migrate_receive ~host ~network ~options
        in
        let vdi_format_map =
          List.map
            (fun (vdi_uuid, vdi_fmt) ->
              let vdi =
                Client.VDI.get_by_uuid ~rpc ~session_id ~uuid:vdi_uuid
              in
              (vdi, vdi_fmt)
            )
            (map_contents (Cli_maps.image_format params))
        in
        let new_vm =
          do_vm_op ~include_control_vms:false ~include_template_vms:true printer
            rpc session_id
            (fun vm ->
              Client.VM.migrate_send ~rpc ~session_id ~vm:(vm.getref ())
                ~dest:token ~live:true ~vdi_map ~vdi_format_map ~vif_map
                ~options ~vgpu_map
            )
            params
            (["host"; "host-uuid"; "host-name"; "live"; "force"; "copy"]
            @ vm_migrate_sxm_params
            )
          |> List.hd
        in
        if get_bool_param params "copy" then
          printer (Cli_printer.PList [remote Client.VM.get_uuid ~self:new_vm])
      )
      (fun () ->
        Client.Session.logout ~rpc:remote_rpc ~session_id:remote_session
      )
  ) else (
    if not (Cli_args.exists "host" params) then
      failwith "No destination host specified" ;
    let host =
      (get_host_by_name_or_id rpc session_id (Cli_args.get "host" params))
        .getref ()
    in
    ignore
      (do_vm_op ~include_control_vms:true printer rpc session_id
         (fun vm ->
           Client.VM.pool_migrate ~rpc ~session_id ~vm:(vm.getref ()) ~host
             ~options
         )
         params
         ["host"; "host-uuid"; "host-name"; "live"; "compress"]
      )
  )

let vm_disk_list_aux vm is_cd_list printer rpc session_id params =
  let vbds =
    List.filter
      (fun self ->
        Client.VBD.get_type ~rpc ~session_id ~self
        =
        if is_cd_list then
          `CD
        else
          `Disk
      )
      (vm.record ()).API.vM_VBDs
  in
  let vbdrecords = List.map (fun vbd -> vbd_record rpc session_id vbd) vbds in
  let vdirecords =
    List.map
      (fun self ->
        if not (Client.VBD.get_empty ~rpc ~session_id ~self) then
          Some
            (vdi_record rpc session_id
               (Client.VBD.get_VDI ~rpc ~session_id ~self)
            )
        else
          None
      )
      vbds
  in
  let selectedvbd =
    select_fields ~key:"vbd-params" params vbdrecords
      ( if is_cd_list then
          ["uuid"; "vm-name-label"; "userdevice"; "empty"]
        else
          ["uuid"; "vm-name-label"; "userdevice"]
      )
  in
  let rec doit vbds vdis n =
    match (vbds, vdis) with
    | [], [] ->
        ()
    | vbd :: vbds, vdi :: vdis ->
        let disk =
          ( if is_cd_list then
              "CD "
            else
              "Disk "
          )
          ^ string_of_int n
        in
        printer (Cli_printer.PMsg (disk ^ " VBD:")) ;
        printer (Cli_printer.PTable [List.map print_field vbd]) ;
        (* Only print out the VDI if there is one - empty cds don't have one *)
        ( match vdi with
        | Some vdi ->
            let selectedvdi =
              List.hd
                (select_fields ~key:"vdi-params" params [vdi]
                   ["uuid"; "name-label"; "virtual-size"; "sr-name-label"]
                )
            in
            printer (Cli_printer.PMsg (disk ^ " VDI:")) ;
            printer (Cli_printer.PTable [List.map print_field selectedvdi])
        | None ->
            ()
        ) ;
        doit vbds vdis (n + 1)
    | _ ->
        failwith "Unexpected mismatch in list length in vm_disk_list"
  in
  doit selectedvbd vdirecords 0

let vm_disk_list is_cd_list printer rpc session_id params =
  let op vm = vm_disk_list_aux vm is_cd_list printer rpc session_id params in
  let (_ : unit list) =
    do_vm_op printer rpc session_id op params ["vbd-params"; "vdi-params"]
  in
  ()

let snapshot_disk_list is_cd_list printer rpc session_id params =
  let snapshot_uuid = get_snapshot_uuid params in
  let snapshot_ref = get_snapshotVM_by_uuid rpc session_id snapshot_uuid in
  let snapshot = vm_record rpc session_id snapshot_ref in
  vm_disk_list_aux snapshot is_cd_list printer rpc session_id params

let vm_crashdump_list printer rpc session_id params =
  let op vm =
    let records =
      List.map
        (fun crashdump -> (crashdump_record rpc session_id crashdump).fields)
        (vm.record ()).API.vM_crash_dumps
    in
    printer (Cli_printer.PTable (List.map (List.map print_field) records))
  in
  ignore (do_vm_op printer rpc session_id op params [])

(* Disk add creates a VDI with the size, sr specified. The name and sector size
 * can be optionally specified. A VBD is then creased with the device name as specified *)
let vm_disk_add printer rpc session_id params =
  (* Required params *)
  let vdi_size =
    Record_util.bytes_of_string "disk-size" (Cli_args.get "disk-size" params)
  in
  let vbd_device = Cli_args.get "device" params in
  let sr =
    if Cli_args.exists "sr-uuid" params then
      let sr_uuid = Cli_args.get "sr-uuid" params in
      Client.SR.get_by_uuid ~rpc ~session_id ~uuid:sr_uuid
    else
      match get_default_sr_uuid rpc session_id with
      | Some uuid ->
          Client.SR.get_by_uuid ~rpc ~session_id ~uuid
      | None ->
          failwith
            "No default Pool SR set; you must specify an SR on the commandline"
  in
  (* Optional params *)
  let vdi_name = "Created by xe" in
  let op vm =
    let vm = vm.getref () in
    let vmuuid = Client.VM.get_uuid ~rpc ~session_id ~self:vm in
    let sm_config = [(Constants._sm_vm_hint, vmuuid)] in
    let vdi =
      Client.VDI.create ~rpc ~session_id ~name_label:vdi_name
        ~name_description:vdi_name ~sR:sr ~virtual_size:vdi_size ~_type:`user
        ~sharable:false ~read_only:false ~other_config:[] ~xenstore_data:[]
        ~sm_config ~tags:[]
    in
    try
      let _ =
        create_owner_vbd_and_plug rpc session_id vm vdi vbd_device false `RW
          `Disk true "" []
      in
      ()
    with e ->
      Client.VDI.destroy ~rpc ~session_id ~self:vdi ;
      raise e
  in
  ignore
    (do_vm_op printer rpc session_id op params
       ["sr-uuid"; "device"; "disk-size"]
    )

let vm_disk_remove printer rpc session_id params =
  let device = Cli_args.get "device" params in
  let op vm =
    let vm = vm.getref () in
    let vm_record = Client.VM.get_record ~rpc ~session_id ~self:vm in
    let vbd_to_remove =
      List.filter
        (fun x -> device = Client.VBD.get_userdevice ~rpc ~session_id ~self:x)
        vm_record.API.vM_VBDs
    in
    if vbd_to_remove = [] then
      failwith "Disk not found"
    else
      let vbd = List.nth vbd_to_remove 0 in
      let vdi = Client.VBD.get_VDI ~rpc ~session_id ~self:vbd in
      Client.VBD.destroy ~rpc ~session_id ~self:vbd ;
      Client.VDI.destroy ~rpc ~session_id ~self:vdi
  in
  ignore (do_vm_op printer rpc session_id op params ["device"])

let vm_cd_remove printer rpc session_id params =
  let disk_name = Cli_args.get "cd-name" params in
  let op vm =
    let vm_record = vm.record () in
    let vbd_to_remove =
      List.filter
        (fun x ->
          try
            let vdi = Client.VBD.get_VDI ~rpc ~session_id ~self:x in
            let sr = Client.VDI.get_SR ~rpc ~session_id ~self:vdi in
            "iso" = Client.SR.get_content_type ~rpc ~session_id ~self:sr
            && disk_name = Client.VDI.get_name_label ~rpc ~session_id ~self:vdi
          with _ (* VDI handle invalid *) -> disk_name = "<EMPTY>"
        )
        vm_record.API.vM_VBDs
    in
    if vbd_to_remove = [] then
      raise (failwith "Disk not found")
    else
      let vbd = List.nth vbd_to_remove 0 in
      Client.VBD.destroy ~rpc ~session_id ~self:vbd
  in
  ignore (do_vm_op printer rpc session_id op params ["cd-name"])

let vm_cd_add printer rpc session_id params =
  let cd_name = Cli_args.get "cd-name" params in
  let vdis = Client.VDI.get_by_name_label ~rpc ~session_id ~label:cd_name in
  let vdis =
    List.filter
      (fun vdi ->
        let sr = Client.VDI.get_SR ~rpc ~session_id ~self:vdi in
        "iso" = Client.SR.get_content_type ~rpc ~session_id ~self:sr
      )
      vdis
  in
  if vdis = [] then failwith ("CD " ^ cd_name ^ " not found!") ;
  let vdi = List.nth vdis 0 in
  let op vm =
    create_vbd_and_plug rpc session_id (vm.getref ()) vdi
      (Cli_args.get "device" params)
      false `RO `CD true "" []
  in
  ignore
    (do_vm_op printer rpc session_id op params
       ["cd-name"; "device"; "cd-location"]
    )

(* cd-location was a geneva-style param *)

let vm_cd_eject printer rpc session_id params =
  let op vm =
    let vm_record = vm.record () in
    let vbds = vm_record.API.vM_VBDs in
    let cdvbds =
      List.filter
        (fun vbd -> Client.VBD.get_type ~rpc ~session_id ~self:vbd = `CD)
        vbds
    in
    ( match cdvbds with
    | [] ->
        failwith "No CDs found"
    | [_] ->
        ()
    | _ :: _ :: _ ->
        failwith "Two or more CDs found. Please use vbd-eject"
    ) ;
    let cd = List.hd cdvbds in
    Client.VBD.eject ~rpc ~session_id ~vbd:cd
  in
  ignore (do_vm_op printer rpc session_id op params [])

let vm_cd_insert printer rpc session_id params =
  let cd_name = Cli_args.get "cd-name" params in
  let vdis = Client.VDI.get_by_name_label ~rpc ~session_id ~label:cd_name in
  let vdis =
    List.filter
      (fun vdi ->
        let sr = Client.VDI.get_SR ~rpc ~session_id ~self:vdi in
        "iso" = Client.SR.get_content_type ~rpc ~session_id ~self:sr
      )
      vdis
  in
  ( match vdis with
  | [] ->
      failwith ("CD " ^ cd_name ^ " not found")
  | [_] ->
      ()
  | _ :: _ :: _ ->
      failwith
        ("Multiple CDs named "
        ^ cd_name
        ^ " found. Please use vbd-insert and specify uuids"
        )
  ) ;
  let op vm =
    let vm_record = vm.record () in
    let vbds = vm_record.API.vM_VBDs in
    let cdvbds =
      List.filter
        (fun vbd ->
          Client.VBD.get_type ~rpc ~session_id ~self:vbd = `CD
          && Client.VBD.get_empty ~rpc ~session_id ~self:vbd
        )
        vbds
    in
    match cdvbds with
    | [] ->
        raise
          (Api_errors.Server_error
             (Api_errors.vm_no_empty_cd_vbd, [Ref.string_of (vm.getref ())])
          )
    | [cd] ->
        Client.VBD.insert ~rpc ~session_id ~vbd:cd ~vdi:(List.hd vdis)
    | _ :: _ :: _ ->
        failwith "Two or more empty CD devices found. Please use vbd-insert"
  in
  ignore (do_vm_op printer rpc session_id op params ["cd-name"])

let host_careful_op op warnings fd _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let host = Client.Host.get_by_uuid ~rpc ~session_id ~uuid in
  let force = get_bool_param params "force" in
  let go () = ignore (op ~rpc ~session_id ~self:host) in
  if force then
    go ()
  else (
    (* Best-effort attempt to warn the user *)
    List.iter (fun x -> marshal fd (Command (Print x))) warnings ;
    if user_says_yes fd then go ()
  )

let host_forget x =
  let warnings =
    [
      "WARNING: A host should only be forgotten if it is physically \
       unrecoverable;"
    ; "WARNING: if possible, Hosts should be 'ejected' from the Pool instead."
    ; "WARNING: Once a host has been forgotten it will have to be re-installed."
    ; "WARNING: This operation is irreversible."
    ]
  in
  host_careful_op Client.Host.destroy warnings x

let host_declare_dead x =
  let warnings =
    [
      "WARNING: A host should only be declared dead if it is verified offline."
    ; "WARNING: Performing this operation if the host is still online and has \
       any"
    ; "WARNING: running VMs may lead to possible data loss and/or corruption."
    ]
  in
  host_careful_op
    (fun ~rpc ~session_id ~self ->
      Client.Host.declare_dead ~rpc ~session_id ~host:self
    )
    warnings x

let host_license_add fd _printer rpc session_id params =
  let host =
    if Cli_args.exists "host-uuid" params then
      Client.Host.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "host-uuid" params)
    else
      get_host_from_session rpc session_id
  in
  let license_file = Cli_args.get "license-file" params in
  match get_client_file fd license_file with
  | Some license -> (
      debug "Checking license [%s]" license ;
      try
        Client.Host.license_add ~rpc ~session_id ~host
          ~contents:(Base64.encode_string license) ;
        marshal fd (Command (Print "License applied."))
      with _ ->
        marshal fd (Command (PrintStderr "Failed to apply license file.\n")) ;
        raise (ExitWithError 1)
    )
  | None ->
      marshal fd (Command (PrintStderr "Failed to read license file.\n")) ;
      raise (ExitWithError 1)

let host_license_remove _printer rpc session_id params =
  let host =
    if Cli_args.exists "host-uuid" params then
      Client.Host.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "host-uuid" params)
    else
      get_host_from_session rpc session_id
  in
  Client.Host.license_remove ~rpc ~session_id ~host

let host_license_view printer rpc session_id params =
  let host =
    if Cli_args.exists "host-uuid" params then
      Client.Host.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "host-uuid" params)
    else
      get_host_from_session rpc session_id
  in
  let params = Client.Host.get_license_params ~rpc ~session_id ~self:host in
  let tohide = ["sku_type"] in
  let params = List.filter (fun (x, _) -> not (List.mem x tohide)) params in
  printer (Cli_printer.PTable [params])

let with_license_server_changes printer rpc session_id params hosts f =
  (* Save the original license server details for each host;
     	 * in case of failure we will need to roll back. *)
  let current_license_servers =
    List.map
      (fun host ->
        (host, Client.Host.get_license_server ~rpc ~session_id ~self:host)
      )
      hosts
  in
  (* Set any new license server address across the pool. *)
  ( if Cli_args.exists "license-server-address" params then
      let address = Cli_args.get "license-server-address" params in
      List.iter
        (fun host ->
          Client.Host.remove_from_license_server ~rpc ~session_id ~self:host
            ~key:"address" ;
          Client.Host.add_to_license_server ~rpc ~session_id ~self:host
            ~key:"address" ~value:address
        )
        hosts
  ) ;
  (* Set any new license server port across the pool. *)
  ( if Cli_args.exists "license-server-port" params then
      let port = Cli_args.get "license-server-port" params in
      let port_int = try int_of_string port with _ -> -1 in
      if port_int < 0 || port_int > 65535 then
        printer
          (Cli_printer.PStderr
             "NOTE: The given port number is invalid; reverting to the current \
              value.\n"
          )
      else
        List.iter
          (fun host ->
            Client.Host.remove_from_license_server ~rpc ~session_id ~self:host
              ~key:"port" ;
            Client.Host.add_to_license_server ~rpc ~session_id ~self:host
              ~key:"port" ~value:port
          )
          hosts
  ) ;
  try f rpc session_id with
  | Api_errors.Server_error (name, [msg1; msg2])
    when name = Api_errors.license_checkout_error ->
      (* Put back original license_server_details *)
      List.iter
        (fun (host, license_server) ->
          Client.Host.set_license_server ~rpc ~session_id ~self:host
            ~value:license_server
        )
        current_license_servers ;
      printer (Cli_printer.PStderr (Printf.sprintf "%s: %s\n" msg1 msg2)) ;
      raise (ExitWithError 1)
  | Api_errors.Server_error (name, _) as e
    when name = Api_errors.invalid_edition ->
      let host = get_host_from_session rpc session_id in
      let editions =
        Client.Host.get_editions ~rpc ~session_id ~self:host
        |> String.concat ", "
      in
      printer (Cli_printer.PStderr ("Valid editions are: " ^ editions ^ "\n")) ;
      raise e
  | e ->
      raise e

let host_apply_edition printer rpc session_id params =
  let host =
    if Cli_args.exists "host-uuid" params then
      Client.Host.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "host-uuid" params)
    else
      get_host_from_session rpc session_id
  in
  let edition = Cli_args.get "edition" params in
  with_license_server_changes printer rpc session_id params [host]
    (fun rpc session_id ->
      Client.Host.apply_edition ~rpc ~session_id ~host ~edition ~force:false
  )

let host_all_editions printer rpc session_id _params =
  let host = get_host_from_session rpc session_id in
  let editions = Client.Host.get_editions ~rpc ~session_id ~self:host in
  printer (Cli_printer.PList editions)

let host_evacuate _printer rpc session_id params =
  let network =
    Cli_args.get_opt "network-uuid" params
    |> Option.fold ~none:Ref.null ~some:(fun uuid ->
        Client.Network.get_by_uuid ~rpc ~session_id ~uuid
    )
  in
  let evacuate_batch_size =
    match Cli_args.get_opt "batch-size" params with
    | Some x ->
        Scanf.sscanf x "%Lu%!" Fun.id
    | None ->
        0L
  in
  ignore
    (do_host_op rpc session_id ~multiple:false
       (fun _ host ->
         Client.Host.evacuate ~rpc ~session_id ~host:(host.getref ()) ~network
           ~evacuate_batch_size
       )
       params
       ["network-uuid"; "batch-size"]
    )

let host_get_vms_which_prevent_evacuation printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let host = Client.Host.get_by_uuid ~rpc ~session_id ~uuid in
  let vms =
    Client.Host.get_vms_which_prevent_evacuation ~rpc ~session_id ~self:host
  in
  let op (vm, error) =
    let error = String.concat "," error in
    let record = vm_record rpc session_id vm in
    let extra_field = make_field ~name:"reason" ~get:(fun () -> error) () in
    let record = {record with fields= record.fields @ [extra_field]} in
    let selected =
      List.hd (select_fields params [record] ["uuid"; "name-label"; "reason"])
    in
    let table = List.map print_field selected in
    printer (Cli_printer.PTable [table])
  in
  ignore (List.iter op vms)

let host_retrieve_wlb_evacuate_recommendations printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let host = Client.Host.get_by_uuid ~rpc ~session_id ~uuid in
  let vms =
    Client.Host.retrieve_wlb_evacuate_recommendations ~rpc ~session_id
      ~self:host
  in
  let table =
    List.map
      (fun (vm, result) ->
        ( Printf.sprintf "%s (%s)"
            (Client.VM.get_uuid ~rpc ~session_id ~self:vm)
            (Client.VM.get_name_label ~rpc ~session_id ~self:vm)
        , String.concat " " result
        )
      )
      vms
  in
  printer (Cli_printer.PTable [("VM", "[Host, RecID] / Error") :: table])

let host_shutdown_agent _printer rpc session_id _params =
  ignore (Client.Host.shutdown_agent ~rpc ~session_id)

let host_update_firewalld_service_status _printer rpc session_id _params =
  ignore (Client.Host.update_firewalld_service_status ~rpc ~session_id)

let vdi_import fd _printer rpc session_id params =
  let filename = Cli_args.get "filename" params in
  let vdi =
    Client.VDI.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  let format =
    if Cli_args.exists "format" params then
      "&format=" ^ Cli_args.get "format" params
    else
      ""
  in
  let progress_bar = get_bool_param params "progress" in
  let make_command task_id =
    let prefix = uri_of_someone rpc session_id Master in
    let uri =
      Printf.sprintf "%s%s?session_id=%s&task_id=%s&vdi=%s%s" prefix
        Constants.import_raw_vdi_uri (Ref.string_of session_id)
        (Ref.string_of task_id) (Ref.string_of vdi) format
    in
    debug "requesting HttpPut('%s','%s')" filename uri ;
    HttpPut (filename, uri)
  in
  ignore
    (track_http_operation ~progress_bar fd rpc session_id make_command
       "VDI import"
    )

let vdi_export fd _printer rpc session_id params =
  let filename = Cli_args.get "filename" params in
  let vdi =
    Client.VDI.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  let format =
    if Cli_args.exists "format" params then
      "&format=" ^ Cli_args.get "format" params
    else
      ""
  in
  let base =
    if Cli_args.exists "base" params then
      "&base=" ^ Cli_args.get "base" params
    else
      ""
  in
  let progress_bar = get_bool_param params "progress" in
  let make_command task_id =
    let prefix = uri_of_someone rpc session_id Master in
    let uri =
      Printf.sprintf "%s%s?session_id=%s&task_id=%s&vdi=%s%s%s" prefix
        Constants.export_raw_vdi_uri (Ref.string_of session_id)
        (Ref.string_of task_id) (Ref.string_of vdi) format base
    in
    debug "requesting HttpGet('%s','%s')" filename uri ;
    HttpGet (filename, uri)
  in
  ignore
    (track_http_operation ~progress_bar fd rpc session_id make_command
       "VDI export"
    )

let wait_for_task_complete rpc session_id task_id =
  let finished () =
    match Client.Task.get_status ~rpc ~session_id ~self:task_id with
    | `success | `failure | `cancelled ->
        true
    | _ ->
        false
  in
  (* All successes and failures are communicated via the task object *)
  while not (finished ()) do
    Thread.delay 1.0
  done

let download_file rpc session_id task fd filename uri label =
  marshal fd (Command (HttpGet (filename, uri))) ;
  let response = ref (Response Wait) in
  while !response = Response Wait do
    response := unmarshal fd
  done ;
  let ok =
    match !response with
    | Response OK ->
        true
    | Response Failed ->
        (* Need to check whether the thin cli managed to contact the server
           				   or not. If not, we need to mark the task as failed *)
        if Client.Task.get_progress ~rpc ~session_id ~self:task < 0.0 then
          Client.Task.set_status ~rpc ~session_id ~self:task ~value:`failure ;
        false
    | _ ->
        false
  in
  wait_for_task_complete rpc session_id task ;
  (* Check the server status -- even if the client thinks it's ok, we need
     	   to check that the server does too. *)
  match Client.Task.get_status ~rpc ~session_id ~self:task with
  | `success ->
      if ok then (
        if filename <> "" then
          marshal fd (Command (Print (Printf.sprintf "%s succeeded" label)))
      ) else (
        marshal fd
          (Command
             (PrintStderr (Printf.sprintf "%s failed, unknown error.\n" label))
          ) ;
        raise (ExitWithError 1)
      )
  | `failure ->
      let result = Client.Task.get_error_info ~rpc ~session_id ~self:task in
      if result = [] then
        marshal fd
          (Command
             (PrintStderr (Printf.sprintf "%s failed, unknown error\n" label))
          )
      else
        raise (Api_errors.Server_error (List.hd result, List.tl result))
  | `cancelled ->
      marshal fd (Command (PrintStderr (Printf.sprintf "%s cancelled\n" label))) ;
      raise (ExitWithError 1)
  | _ ->
      marshal fd (Command (PrintStderr "Internal error\n")) ;
      (* should never happen *)
      raise (ExitWithError 1)

let download_file_with_task fd rpc session_id filename uri query label task_name
    =
  let task =
    Client.Task.create ~rpc ~session_id ~label:task_name ~description:""
  in
  (* Initially mark the task progress as -1.0. The first thing the HTTP handler does it to mark it as zero *)
  (* This is used as a flag to show that the 'ownership' of the task has been passed to the handler, and it's *)
  (* not our responsibility any more to mark the task as completed/failed/etc. *)
  Client.Task.set_progress ~rpc ~session_id ~self:task ~value:(-1.0) ;
  finally
    (fun () ->
      download_file rpc session_id task fd filename
        (Printf.sprintf "%s?session_id=%s&task_id=%s%s%s" uri
           (Ref.string_of session_id) (Ref.string_of task)
           ( if query = "" then
               ""
             else
               "&"
           )
           query
        )
        label
    )
    (fun () -> Client.Task.destroy ~rpc ~session_id ~self:task)

let pool_retrieve_wlb_report fd _printer rpc session_id params =
  let report = Cli_args.get "report" params in
  let filename = Cli_args.get_default "filename" params "" in
  let other_params = params_except ["report"; "filename"] params in
  download_file_with_task fd rpc session_id filename Constants.wlb_report_uri
    (Printf.sprintf "report=%s%s%s" (Http.urlencode report)
       ( if other_params = [] then
           ""
         else
           "&"
       )
       (String.concat "&"
          (List.map
             (fun (k, v) ->
               Printf.sprintf "%s=%s" (Http.urlencode k) (Http.urlencode v)
             )
             other_params
          )
       )
    )
    "Report generation"
    (Printf.sprintf "WLB report: %s" report)

let pool_retrieve_wlb_diagnostics fd _printer rpc session_id params =
  let filename = Cli_args.get_default "filename" params "" in
  download_file_with_task fd rpc session_id filename
    Constants.wlb_diagnostics_uri "" "WLB diagnostics download"
    "WLB diagnostics download"

let vm_import fd _printer rpc session_id params =
  let sr =
    if Cli_args.exists "sr-uuid" params then
      Client.SR.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "sr-uuid" params)
    else
      match Cli_util.get_default_sr_uuid rpc session_id with
      | Some uuid ->
          Client.SR.get_by_uuid ~rpc ~session_id ~uuid
      | None ->
          raise
            (Cli_util.Cli_failure "No SR specified and Pool default SR is null")
  in
  let _type = get_param ~default:"default" params "type" in
  let full_restore = get_bool_param params "preserve" in
  let vm_metadata_only = get_bool_param params "metadata" in
  let force = get_bool_param params "force" in
  let dry_run = get_bool_param params "dry-run" in
  let vdi_map = map_contents (Cli_maps.vdi params) in
  if Cli_args.exists "url" params && Cli_args.exists "filename" params then (
    marshal fd
      (Command
         (PrintStderr
            "Invalid arguments. The 'url' and 'filename' parameters should not \
             both be specified.\n"
         )
      ) ;
    raise (ExitWithError 1)
  ) ;
  if Vpx_types.of_string _type <> Vpx_types.XenServer then
    let username = Cli_args.get "host-username" params in
    let password = Cli_args.get "host-password" params in
    let remote_config = map_contents (Cli_maps.remote_config params) in
    Client.VM.import_convert ~rpc ~session_id ~_type ~username ~password ~sr
      ~remote_config
  else if Cli_args.exists "url" params then
    let url = Cli_args.get "url" params in
    let vm_refs =
      Client.VM.import ~rpc ~session_id ~url ~sr ~full_restore ~force
    in
    let uuids =
      List.map (fun self -> Client.VM.get_uuid ~rpc ~session_id ~self) vm_refs
    in
    marshal fd (Command (Print (String.concat "," uuids)))
  else
    let filename = Cli_args.get "filename" params in
    if (not vm_metadata_only) && dry_run then (
      marshal fd
        (Command (PrintStderr "Only metadata import function support dry-run\n")) ;
      raise (ExitWithError 1)
    ) ;
    (* Special-case where the user accidentally sets filename=<path to ova.xml file> *)
    let filename =
      if
        Astring.String.is_suffix ~affix:"ova.xml"
          (String.lowercase_ascii filename)
      then
        String.sub filename 0 (String.length filename - String.length "ova.xml")
      else
        filename
    in
    let make_command task_id =
      let prefix = uri_of_someone rpc session_id Master in
      let uri =
        Printf.sprintf
          "%s%s?session_id=%s&task_id=%s&restore=%b&force=%b&dry_run=%b%s%s"
          prefix
          ( if vm_metadata_only then
              Constants.import_metadata_uri
            else
              Constants.import_uri
          )
          (Ref.string_of session_id) (Ref.string_of task_id) full_restore force
          dry_run
          ( if sr <> Ref.null then
              "&sr_id=" ^ Ref.string_of sr
            else
              ""
          )
          (String.concat ""
             (List.map (fun (a, b) -> "&vdi:" ^ a ^ "=" ^ b) vdi_map)
          )
      in
      debug "requesting HttpPut('%s','%s')" filename uri ;
      HttpPut (filename, uri)
    in
    let importtask =
      Option.map
        (fun uuid -> Client.Task.get_by_uuid ~rpc ~session_id ~uuid)
        (Cli_args.get_opt "task-uuid" params)
    in
    let result =
      track_http_operation ?use_existing_task:importtask fd rpc session_id
        make_command "VM import"
    in
    let vmrefs = result |> Xmlrpc.of_string |> API.ref_VM_set_of_rpc in
    let uuids =
      List.map (fun self -> Client.VM.get_uuid ~rpc ~session_id ~self) vmrefs
    in
    let uuids =
      if uuids = [] && dry_run then
        ["xxxxxxxx-xxxx-xxxx-xxxx-xxxxxxxxxxxx"]
      else
        uuids
    in
    marshal fd (Command (Print (String.concat "," uuids)))

let blob_get fd _printer rpc session_id params =
  let blob_uuid = Cli_args.get "uuid" params in
  let blob_ref = Client.Blob.get_by_uuid ~rpc ~session_id ~uuid:blob_uuid in
  let filename = Cli_args.get "filename" params in
  let blobtask =
    Client.Task.create ~rpc ~session_id
      ~label:(Printf.sprintf "Obtaining blob, ref=%s" (Ref.string_of blob_ref))
      ~description:""
  in
  Client.Task.set_progress ~rpc ~session_id ~self:blobtask ~value:(-1.0) ;
  let bloburi =
    Printf.sprintf "%s?session_id=%s&task_id=%s&ref=%s" Constants.blob_uri
      (Ref.string_of session_id) (Ref.string_of blobtask)
      (Ref.string_of blob_ref)
  in
  finally
    (fun () ->
      marshal fd (Command (HttpGet (filename, bloburi))) ;
      let response = ref (Response Wait) in
      while !response = Response Wait do
        response := unmarshal fd
      done ;
      let ok =
        match !response with
        | Response OK ->
            true
        | Response Failed ->
            if Client.Task.get_progress ~rpc ~session_id ~self:blobtask < 0.0
            then
              Client.Task.set_status ~rpc ~session_id ~self:blobtask
                ~value:`failure ;
            false
        | _ ->
            false
      in
      wait_for_task_complete rpc session_id blobtask ;
      (* if the client thinks it's ok, check that the server does too *)
      match Client.Task.get_status ~rpc ~session_id ~self:blobtask with
      | `success ->
          if ok then
            marshal fd (Command (Print "Blob get succeeded"))
          else (
            marshal fd
              (Command (PrintStderr "Blob get failed, unknown error.\n")) ;
            raise (ExitWithError 1)
          )
      | `failure ->
          let result =
            Client.Task.get_error_info ~rpc ~session_id ~self:blobtask
          in
          if result = [] then
            marshal fd (Command (PrintStderr "Blob get failed, unknown error\n"))
          else
            raise (Api_errors.Server_error (List.hd result, List.tl result))
      | `cancelled ->
          marshal fd (Command (PrintStderr "Blob get cancelled\n")) ;
          raise (ExitWithError 1)
      | _ ->
          marshal fd (Command (PrintStderr "Internal error\n")) ;
          (* should never happen *)
          raise (ExitWithError 1)
    )
    (fun () -> Client.Task.destroy ~rpc ~session_id ~self:blobtask)

let blob_put fd _printer rpc session_id params =
  let blob_uuid = Cli_args.get "uuid" params in
  let blob_ref = Client.Blob.get_by_uuid ~rpc ~session_id ~uuid:blob_uuid in
  let filename = Cli_args.get "filename" params in
  let blobtask =
    Client.Task.create ~rpc ~session_id
      ~label:(Printf.sprintf "Blob PUT, ref=%s" (Ref.string_of blob_ref))
      ~description:""
  in
  Client.Task.set_progress ~rpc ~session_id ~self:blobtask ~value:(-1.0) ;
  let bloburi =
    Printf.sprintf "%s?session_id=%s&task_id=%s&ref=%s" Constants.blob_uri
      (Ref.string_of session_id) (Ref.string_of blobtask)
      (Ref.string_of blob_ref)
  in
  finally
    (fun () ->
      marshal fd (Command (HttpPut (filename, bloburi))) ;
      let response = ref (Response Wait) in
      while !response = Response Wait do
        response := unmarshal fd
      done ;
      let ok =
        match !response with
        | Response OK ->
            true
        | Response Failed ->
            if Client.Task.get_progress ~rpc ~session_id ~self:blobtask < 0.0
            then
              Client.Task.set_status ~rpc ~session_id ~self:blobtask
                ~value:`failure ;
            false
        | _ ->
            false
      in
      wait_for_task_complete rpc session_id blobtask ;
      (* if the client thinks it's ok, check that the server does too *)
      match Client.Task.get_status ~rpc ~session_id ~self:blobtask with
      | `success ->
          if ok then
            marshal fd (Command (Print "Blob put succeeded"))
          else (
            marshal fd
              (Command (PrintStderr "Blob put failed, unknown error.\n")) ;
            raise (ExitWithError 1)
          )
      | `failure ->
          let result =
            Client.Task.get_error_info ~rpc ~session_id ~self:blobtask
          in
          if result = [] then
            marshal fd (Command (PrintStderr "Blob put failed, unknown error\n"))
          else
            raise (Api_errors.Server_error (List.hd result, List.tl result))
      | `cancelled ->
          marshal fd (Command (PrintStderr "Blob put cancelled\n")) ;
          raise (ExitWithError 1)
      | _ ->
          marshal fd (Command (PrintStderr "Internal error\n")) ;
          (* should never happen *)
          raise (ExitWithError 1)
    )
    (fun () -> Client.Task.destroy ~rpc ~session_id ~self:blobtask)

let blob_create printer rpc session_id params =
  let name = Cli_args.get "name" params in
  let mime_type = Cli_args.get_default "mime-type" params "" in
  let public = get_bool_param params "public" in
  if Cli_args.exists "vm-uuid" params then
    let uuid = Cli_args.get "vm-uuid" params in
    let vm = Client.VM.get_by_uuid ~rpc ~session_id ~uuid in
    let blob =
      Client.VM.create_new_blob ~rpc ~session_id ~vm ~name ~mime_type ~public
    in
    let blob_uuid = Client.Blob.get_uuid ~rpc ~session_id ~self:blob in
    printer (Cli_printer.PList [blob_uuid])
  else if Cli_args.exists "pool-uuid" params then
    let uuid = Cli_args.get "pool-uuid" params in
    let pool = Client.Pool.get_by_uuid ~rpc ~session_id ~uuid in
    let blob =
      Client.Pool.create_new_blob ~rpc ~session_id ~pool ~name ~mime_type
        ~public
    in
    let blob_uuid = Client.Blob.get_uuid ~rpc ~session_id ~self:blob in
    printer (Cli_printer.PList [blob_uuid])
  else if Cli_args.exists "sr-uuid" params then
    let uuid = Cli_args.get "sr-uuid" params in
    let sr = Client.SR.get_by_uuid ~rpc ~session_id ~uuid in
    let blob =
      Client.SR.create_new_blob ~rpc ~session_id ~sr ~name ~mime_type ~public
    in
    let blob_uuid = Client.Blob.get_uuid ~rpc ~session_id ~self:blob in
    printer (Cli_printer.PList [blob_uuid])
  else if Cli_args.exists "host-uuid" params then
    let uuid = Cli_args.get "host-uuid" params in
    let host = Client.Host.get_by_uuid ~rpc ~session_id ~uuid in
    let blob =
      Client.Host.create_new_blob ~rpc ~session_id ~host ~name ~mime_type
        ~public
    in
    let blob_uuid = Client.Blob.get_uuid ~rpc ~session_id ~self:blob in
    printer (Cli_printer.PList [blob_uuid])
  else if Cli_args.exists "network-uuid" params then
    let uuid = Cli_args.get "network-uuid" params in
    let network = Client.Network.get_by_uuid ~rpc ~session_id ~uuid in
    let blob =
      Client.Network.create_new_blob ~rpc ~session_id ~network ~name ~mime_type
        ~public
    in
    let blob_uuid = Client.Blob.get_uuid ~rpc ~session_id ~self:blob in
    printer (Cli_printer.PList [blob_uuid])
  else
    raise
      (Cli_util.Cli_failure
         "Need one of: vm-uuid, host-uuid, network-uuid, sr-uuid or pool-uuid"
      )

let export_common fd _printer rpc session_id params filename num ?task_uuid
    compression preserve_power_state vm =
  let vm_metadata_only = get_bool_param params "metadata" in
  let export_snapshots = get_bool_param params "include-snapshots" in
  let uri, extra_args =
    if vm_metadata_only then
      ( Constants.export_metadata_uri
      , Printf.sprintf "&excluded_device_types=%s"
          (get_param params ~default:"" "excluded-device-types")
      )
    else
      (Constants.export_uri, "")
  in
  let vm_record = vm.record () in
  let exporttask, task_destroy_fn =
    match task_uuid with
    | None ->
        (* manage task internally *)
        let exporttask =
          Client.Task.create ~rpc ~session_id ~label:"Export of VM"
            ~description:vm_record.API.vM_uuid
        in
        ( exporttask
        , fun () -> Client.Task.destroy ~rpc ~session_id ~self:exporttask
        )
    | Some task_uuid ->
        (* do not destroy the task that has been received *)
        (Client.Task.get_by_uuid ~rpc ~session_id ~uuid:task_uuid, fun () -> ())
  in
  (* Initially mark the task progress as -1.0. The first thing the export
     handler does it to mark it as zero. This is used as a flag to show that
     the 'ownership' of the task has been passed to the handler, and it's
     not our responsibility any more to mark the task as completed/failed/etc.
  *)
  Client.Task.set_progress ~rpc ~session_id ~self:exporttask ~value:(-1.0) ;
  finally
    (fun () ->
      let num = Atomic.fetch_and_add num 1 in
      let f =
        if num > 1 then
          filename ^ string_of_int num
        else
          filename
      in
      download_file rpc session_id exporttask fd f
        (Printf.sprintf
           "%s?session_id=%s&task_id=%s&ref=%s&%s=%s&preserve_power_state=%b&export_snapshots=%b%s"
           uri (Ref.string_of session_id) (Ref.string_of exporttask)
           (Ref.string_of (vm.getref ()))
           Constants.use_compression
           (Compression_algorithms.to_string compression)
           preserve_power_state export_snapshots extra_args
        )
        "Export"
    )
    (fun () -> task_destroy_fn ())

let get_compression_algorithm params =
  Option.bind
    (Cli_args.get_opt "compress" params)
    Compression_algorithms.of_string

let vm_export fd printer rpc session_id params =
  let filename = Cli_args.get "filename" params in
  let compression = get_compression_algorithm params in
  let preserve_power_state = get_bool_param params "preserve-power-state" in
  let task_uuid = Cli_args.get_opt "task-uuid" params in
  let num = Atomic.make 1 in
  let op vm =
    export_common fd printer rpc session_id params filename num ?task_uuid
      compression preserve_power_state vm
  in
  ignore
    (do_vm_op printer rpc session_id op params
       [
         "filename"
       ; "metadata"
       ; "compress"
       ; "preserve-power-state"
       ; "include-snapshots"
       ; "excluded-device-types"
       ]
    )

let vm_export_aux obj_type fd printer rpc session_id params =
  let filename = Cli_args.get "filename" params in
  let compression = get_compression_algorithm params in
  let preserve_power_state = get_bool_param params "preserve-power-state" in
  let uuid = Cli_args.get (obj_type ^ "-uuid") params in
  let vm = Client.VM.get_by_uuid ~rpc ~session_id ~uuid in
  let is_template () = Client.VM.get_is_a_template ~rpc ~session_id ~self:vm in
  let is_snapshot () = Client.VM.get_is_a_snapshot ~rpc ~session_id ~self:vm in
  let msg () =
    Printf.sprintf
      "This operation can only be performed on a VM %s. %s is not a VM %s."
      obj_type uuid obj_type
  in
  if obj_type = "template" && not (is_template ()) then failwith (msg ()) ;
  if obj_type = "snapshot" && not (is_snapshot ()) then failwith (msg ()) ;
  let num = Atomic.make 1 in
  export_common fd printer rpc session_id params filename num compression
    preserve_power_state
    (vm_record rpc session_id vm)

let vm_copy_bios_strings printer rpc session_id params =
  let host =
    Client.Host.get_by_uuid ~rpc ~session_id
      ~uuid:(Cli_args.get "host-uuid" params)
  in
  let op vm =
    Client.VM.copy_bios_strings ~rpc ~session_id ~vm:(vm.getref ()) ~host
  in
  ignore (do_vm_op printer rpc session_id op params ["host-uuid"])

let vm_is_bios_customized printer rpc session_id params =
  let op vm =
    let bios_strings =
      Client.VM.get_bios_strings ~rpc ~session_id ~self:(vm.getref ())
    in
    if bios_strings = [] then
      printer
        (Cli_printer.PMsg "The BIOS strings of this VM have not yet been set.")
    else if bios_strings = Constants.generic_bios_strings then
      printer (Cli_printer.PMsg "This VM is BIOS-generic.")
    else
      printer (Cli_printer.PMsg "This VM is BIOS-customized.")
  in
  ignore (do_vm_op printer rpc session_id op params [])

let template_export fd printer = vm_export_aux "template" fd printer

let snapshot_export fd printer = vm_export_aux "snapshot" fd printer

let vm_vcpu_hotplug printer rpc session_id params =
  let vcpus = Cli_args.get "new-vcpus" params in
  let nvcpu =
    try Int64.of_string vcpus
    with _ ->
      failwith "Failed to parse parameter 'new-vcpus': expecting an integer"
  in
  let op vm =
    Client.VM.set_VCPUs_number_live ~rpc ~session_id ~self:(vm.getref ()) ~nvcpu
  in
  ignore (do_vm_op printer rpc session_id op params ["new-vcpus"])

let vm_vif_list printer rpc session_id params =
  let op vm =
    let vm_record = vm.record () in
    let vifs = vm_record.API.vM_VIFs in
    let table vif =
      let record = vif_record rpc session_id vif in
      let selected =
        List.hd
          (select_fields params [record]
             [
               "uuid"
             ; "device"
             ; "MAC"
             ; "network-uuid"
             ; "network-name-label"
             ; "vm-name-label"
             ]
          )
      in
      List.map print_field selected
    in
    printer (Cli_printer.PTable (List.map table vifs))
  in
  ignore
    (do_vm_op printer rpc session_id op
       (override_param "multiple" "true" params)
       ["params"]
    )

(* always list multiple vms *)

let with_database_vdi rpc session_id params f =
  let database_params = Cli_maps.database params in
  let database_uuid =
    if Cli_args.exists "vdi-uuid" database_params then
      Cli_args.get "vdi-uuid" database_params
    else
      failwith
        "A parameter of the form 'database:vdi-uuid=<uuid>' must be specified \
         to run this command."
  in
  let database_vdi =
    Client.VDI.get_by_uuid ~rpc ~session_id ~uuid:database_uuid
  in
  let database_session =
    Client.VDI.open_database ~rpc ~session_id ~self:database_vdi
  in
  finally
    (fun () -> f database_session)
    (fun () -> Client.Session.logout ~rpc ~session_id:database_session)

let vm_recover _printer rpc session_id params =
  let force = get_bool_param params "force" in
  let uuid = Cli_args.get "uuid" params in
  with_database_vdi rpc session_id params (fun database_session ->
      let vm = Client.VM.get_by_uuid ~rpc ~session_id:database_session ~uuid in
      Client.VM.recover ~rpc ~session_id:database_session ~self:vm
        ~session_to:session_id ~force
  )

let vm_assert_can_be_recovered _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  with_database_vdi rpc session_id params (fun database_session ->
      let vm = Client.VM.get_by_uuid ~rpc ~session_id:database_session ~uuid in
      Client.VM.assert_can_be_recovered ~rpc ~session_id:database_session
        ~self:vm ~session_to:session_id
  )

let vm_set_uefi_mode printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let mode = Record_util.vm_uefi_mode_of_string (Cli_args.get "mode" params) in
  let vm = Client.VM.get_by_uuid ~rpc ~session_id ~uuid in
  let result = Client.VM.set_uefi_mode ~rpc ~session_id ~self:vm ~mode in
  printer (Cli_printer.PMsg result)

let vm_get_secureboot_readiness printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let vm = Client.VM.get_by_uuid ~rpc ~session_id ~uuid in
  let result = Client.VM.get_secureboot_readiness ~rpc ~session_id ~self:vm in
  printer
    (Cli_printer.PMsg (Record_util.vm_secureboot_readiness_to_string result))

let vm_update_secureboot_certificates_on_boot printer rpc session_id params =
  let mark = get_bool_param params "mark" in
  ignore
    (do_vm_op printer rpc session_id
       (fun vm ->
         Client.VM.update_secureboot_certificates_on_boot ~rpc ~session_id
           ~self:(vm.getref ()) ~mark
       )
       params ["mark"]
    )

let cd_list printer rpc session_id params =
  let srs = Client.SR.get_all_records_where ~rpc ~session_id ~expr:"true" in
  let cd_srs =
    List.filter
      (fun (_, sr_record) -> sr_record.API.sR_content_type = "iso")
      srs
  in
  let cd_vdis =
    List.concat_map
      (fun (self, _) -> Client.SR.get_VDIs ~rpc ~session_id ~self)
      cd_srs
  in
  let table cd =
    let record = vdi_record rpc session_id cd in
    let selected =
      List.hd (select_fields params [record] ["name-label"; "uuid"])
    in
    List.map print_field selected
  in
  printer (Cli_printer.PTable (List.map table cd_vdis))

let validate_and_get_vlan params =
  try Int64.of_string (Cli_args.get "vlan" params)
  with _ -> failwith "Failed to parse parameter 'vlan': expecting an integer"

let vlan_create printer rpc session_id params =
  let network =
    Client.Network.get_by_uuid ~rpc ~session_id
      ~uuid:(Cli_args.get "network-uuid" params)
  in
  let tagged_PIF =
    Client.PIF.get_by_uuid ~rpc ~session_id
      ~uuid:(Cli_args.get "pif-uuid" params)
  in
  let vLAN = validate_and_get_vlan params in
  let vlan =
    Client.VLAN.create ~rpc ~session_id ~tagged_PIF ~tag:vLAN ~network
  in
  let pif' = Client.VLAN.get_untagged_PIF ~rpc ~session_id ~self:vlan in
  let uuid = Client.PIF.get_uuid ~rpc ~session_id ~self:pif' in
  (* XXX: technically Rio displayed the PIF UUID here *)
  printer (Cli_printer.PList [uuid])

let pool_vlan_create printer rpc session_id params =
  let network =
    Client.Network.get_by_uuid ~rpc ~session_id
      ~uuid:(Cli_args.get "network-uuid" params)
  in
  let pif =
    Client.PIF.get_by_uuid ~rpc ~session_id
      ~uuid:(Cli_args.get "pif-uuid" params)
  in
  let vLAN = validate_and_get_vlan params in
  let vlan_pifs =
    Client.Pool.create_VLAN_from_PIF ~rpc ~session_id ~pif ~network ~vLAN
  in
  let vlan_pif_uuids =
    List.map (fun self -> Client.PIF.get_uuid ~rpc ~session_id ~self) vlan_pifs
  in
  (* XXX: technically Rio displayed the PIF UUID here *)
  printer (Cli_printer.PList vlan_pif_uuids)

let vlan_destroy _printer rpc session_id params =
  (* Rio allowed a PIF UUID to be provided; support this mechanism *)
  let uuid = Cli_args.get "uuid" params in
  try
    let vlan = Client.VLAN.get_by_uuid ~rpc ~session_id ~uuid in
    Client.VLAN.destroy ~rpc ~session_id ~self:vlan
  with
  | Api_errors.Server_error (s, _) as e
    when s = Api_errors.handle_invalid || s = Api_errors.host_offline ->
      raise e
  | e -> (
      let pif =
        try Some (Client.PIF.get_by_uuid ~rpc ~session_id ~uuid)
        with _ -> None
      in
      match pif with
      | Some pif ->
          Client.PIF.destroy ~rpc ~session_id ~self:pif
      | None ->
          raise e
    )

let tunnel_create printer rpc session_id params =
  let network =
    Client.Network.get_by_uuid ~rpc ~session_id
      ~uuid:(Cli_args.get "network-uuid" params)
  in
  let pif =
    Client.PIF.get_by_uuid ~rpc ~session_id
      ~uuid:(Cli_args.get "pif-uuid" params)
  in
  let protocol =
    Record_util.tunnel_protocol_of_string
      (Cli_args.get_default "protocol" params "gre")
  in
  let tunnel =
    Client.Tunnel.create ~rpc ~session_id ~transport_PIF:pif ~network ~protocol
  in
  let pif' = Client.Tunnel.get_access_PIF ~rpc ~session_id ~self:tunnel in
  let uuid = Client.PIF.get_uuid ~rpc ~session_id ~self:pif' in
  printer (Cli_printer.PList [uuid])

let tunnel_destroy _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let tunnel = Client.Tunnel.get_by_uuid ~rpc ~session_id ~uuid in
  Client.Tunnel.destroy ~rpc ~session_id ~self:tunnel

let diagnostic_compact _printer rpc session_id params =
  ignore
    (do_host_op rpc session_id ~multiple:false
       (fun _ host ->
         let host = host.getref () in
         Client.Diagnostics.gc_compact ~rpc ~session_id ~host
       )
       params []
    )

let diagnostic_gc_stats printer rpc session_id params =
  ignore
    (do_host_op rpc session_id ~multiple:false
       (fun _ host ->
         let host = host.getref () in
         printer
           ( Client.Diagnostics.gc_stats ~rpc ~session_id ~host |> fun x ->
             Cli_printer.PTable [x]
           )
       )
       params []
    )

let diagnostic_db_stats printer rpc session_id _params =
  let get_string_of_assoc_list values =
    List.map (fun (x, y) -> x ^ "=" ^ y) values |> String.concat " "
  in
  printer
    (Cli_printer.PMsg
       (Client.Diagnostics.db_stats ~rpc ~session_id
       |> get_string_of_assoc_list
       |> Printf.sprintf "DB lock stats: %s"
       )
    )

let diagnostic_net_stats printer rpc session_id params =
  let args_pass_to_api =
    ["method"; "uri"; "params"; "requests"; "connections"; "framed"]
  in
  let xapi_params =
    params
    |> Cli_args.filter (fun k -> List.mem k args_pass_to_api)
    |> map_contents
  in
  ignore
    (do_host_op rpc session_id ~multiple:false
       (fun _ host ->
         let host = host.getref () in
         let rows =
           Client.Diagnostics.network_stats ~rpc ~session_id ~host
             ~params:xapi_params
         in
         let widths = Table.compute_col_widths rows in
         let sll = List.map (List.map2 Table.right widths) rows in
         List.iter
           (fun line -> printer (Cli_printer.PMsg (String.concat " | " line)))
           sll
       )
       params []
    )

type host_license = {
    hostname: string
  ; uuid: string
  ; rstr: Features.feature list
  ; edition: string
  ; expiry: float
}

let license_of_host rpc session_id host =
  let params = Client.Host.get_license_params ~rpc ~session_id ~self:host in
  let edition = Client.Host.get_edition ~rpc ~session_id ~self:host in
  let hostname = Client.Host.get_hostname ~rpc ~session_id ~self:host in
  let uuid = Client.Host.get_uuid ~rpc ~session_id ~self:host in
  let rstr = Features.of_assoc_list params in
  let expiry =
    if List.mem_assoc "expiry" params then
      Date.to_unix_time (Date.of_iso8601 (List.assoc "expiry" params))
    else
      0.
  in
  {hostname; uuid; rstr; edition; expiry}

let diagnostic_license_status printer rpc session_id _params =
  let hosts = Client.Host.get_all_records ~rpc ~session_id in
  let heading =
    ["Hostname"; "UUID"; "Features"; "Edition"; "Expiry"; "Days left"]
  in
  let valid, invalid =
    List.partition
      (fun (host, _) ->
        try
          ignore (license_of_host rpc session_id host) ;
          true
        with _ -> false
      )
      hosts
  in
  let host_licenses =
    List.map (fun (host, _) -> license_of_host rpc session_id host) valid
    (* Sort licenses into nearest-expiry first *)
    |> List.sort (fun a b -> compare a.expiry b.expiry)
  in
  let now = Unix.gettimeofday () in
  let hosts =
    List.map
      (fun h ->
        [
          h.hostname
        ; String.sub h.uuid 0 8
        ; Features.to_compact_string h.rstr
        ; h.edition
        ; Date.to_rfc3339 (Date.of_unix_time h.expiry)
        ; Printf.sprintf "%.1f" ((h.expiry -. now) /. (24. *. 60. *. 60.))
        ]
      )
      host_licenses
  in
  let invalid_hosts =
    List.map
      (fun (host, _) ->
        [
          Client.Host.get_hostname ~rpc ~session_id ~self:host
        ; ( Client.Host.get_uuid ~rpc ~session_id ~self:host |> fun x ->
            String.sub x 0 8
          )
        ; "-"
        ; "-"
        ; "-"
        ; "-"
        ]
      )
      invalid
  in
  let pool_features =
    Client.Pool.get_all_records ~rpc ~session_id
    |> List.hd
    |> (fun (pool, _) ->
    Client.Pool.get_restrictions ~rpc ~session_id ~self:pool
    )
    |> Features.of_assoc_list
  in
  let divider = ["-"; "-"; "-"; "-"; "-"; "-"] in
  let pool =
    ["-"; "-"; Features.to_compact_string pool_features; "-"; "-"; "-"]
  in
  let table = (heading :: divider :: hosts) @ invalid_hosts @ [divider; pool] in
  (* Compute the required column widths *)
  let rec transpose x =
    if List.filter (fun x -> x <> []) x = [] then
      []
    else
      let heads = List.map List.hd x in
      let tails = List.map List.tl x in
      heads :: transpose tails
  in
  let map f x = List.map (List.map f) x in
  let column_sizes =
    List.map (List.fold_left max 0) (transpose (map String.length table))
  in
  List.iter
    (fun row ->
      List.combine row column_sizes
      |> List.map (fun (data, len) ->
          data ^ String.make (len - String.length data) ' '
      )
      |> String.concat " "
      |> (fun x -> Cli_printer.PMsg x)
      |> printer
    )
    table

module Network_sriov = struct
  let create printer rpc session_id params =
    let pif =
      Client.PIF.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "pif-uuid" params)
    in
    let network =
      Client.Network.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "network-uuid" params)
    in
    let sriov = Client.Network_sriov.create ~rpc ~session_id ~pif ~network in
    let uuid = Client.Network_sriov.get_uuid ~rpc ~session_id ~self:sriov in
    printer (Cli_printer.PList [uuid])

  let destroy _printer rpc session_id params =
    let sriov =
      Client.Network_sriov.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "uuid" params)
    in
    ignore (Client.Network_sriov.destroy ~rpc ~session_id ~self:sriov)
end

let pif_reconfigure_ip _printer rpc session_id params =
  let pif =
    Client.PIF.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  let mode =
    Record_util.ip_configuration_mode_of_string (Cli_args.get "mode" params)
  in
  let iP = Cli_args.assoc_default_ci "IP" params in
  let netmask = Cli_args.get_default "netmask" params "" in
  let gateway = Cli_args.get_default "gateway" params "" in
  let dNS = Cli_args.assoc_default_ci "DNS" params in
  let () =
    Client.PIF.reconfigure_ip ~rpc ~session_id ~self:pif ~mode ~iP ~netmask
      ~gateway ~dNS
  in
  ()

let pif_reconfigure_ipv6 _printer rpc session_id params =
  let pif =
    Client.PIF.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  let mode =
    Record_util.ipv6_configuration_mode_of_string (Cli_args.get "mode" params)
  in
  let iPv6 = Cli_args.assoc_default_ci "IPv6" params in
  let gateway = Cli_args.get_default "gateway" params "" in
  let dNS = Cli_args.assoc_default_ci "DNS" params in
  let () =
    Client.PIF.reconfigure_ipv6 ~rpc ~session_id ~self:pif ~mode ~iPv6 ~gateway
      ~dNS
  in
  ()

let pif_set_primary_address_type _printer rpc session_id params =
  let pif =
    Client.PIF.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  let primary_address_type =
    Record_util.primary_address_type_of_string
      (Cli_args.get "primary_address_type" params)
  in
  let () =
    Client.PIF.set_primary_address_type ~rpc ~session_id ~self:pif
      ~primary_address_type
  in
  ()

let pif_set_lldp_mode _printer rpc session_id params =
  let pif =
    Client.PIF.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  let value =
    Record_util.pif_lldp_mode_of_string (Cli_args.get "value" params)
  in
  let force = get_bool_param params "force" in
  Client.PIF.set_lldp_mode ~rpc ~session_id ~self:pif ~value ~force

let pif_unplug _printer rpc session_id params =
  let pif =
    Client.PIF.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  let () = Client.PIF.unplug ~rpc ~session_id ~self:pif in
  ()

let pif_plug _printer rpc session_id params =
  let pif =
    Client.PIF.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  let () = Client.PIF.plug ~rpc ~session_id ~self:pif in
  ()

let pif_scan _printer rpc session_id params =
  let host_uuid = Cli_args.get "host-uuid" params in
  let host = Client.Host.get_by_uuid ~rpc ~session_id ~uuid:host_uuid in
  let () = Client.PIF.scan ~rpc ~session_id ~host in
  ()

let pif_introduce printer rpc session_id params =
  let host_uuid = Cli_args.get "host-uuid" params in
  let host = Client.Host.get_by_uuid ~rpc ~session_id ~uuid:host_uuid in
  let mAC = Cli_args.get_default "mac" params "" in
  let device = Cli_args.get "device" params in
  let managed = get_bool_param params ~default:true "managed" in
  let pif = Client.PIF.introduce ~rpc ~session_id ~host ~mAC ~device ~managed in
  let uuid = Client.PIF.get_uuid ~rpc ~session_id ~self:pif in
  printer (Cli_printer.PList [uuid])

let pif_forget _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let pif = Client.PIF.get_by_uuid ~rpc ~session_id ~uuid in
  let () = Client.PIF.forget ~rpc ~session_id ~self:pif in
  ()

let pif_db_forget _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let pif = Client.PIF.get_by_uuid ~rpc ~session_id ~uuid in
  let () = Client.PIF.db_forget ~rpc ~session_id ~self:pif in
  ()

let bond_create printer rpc session_id params =
  let network_uuid = Cli_args.get "network-uuid" params in
  let mAC = Cli_args.get_default "mac" params "" in
  let network =
    Client.Network.get_by_uuid ~rpc ~session_id ~uuid:network_uuid
  in
  let pifs = Cli_args.get "pif-uuids" params in
  let uuids = String.split_on_char ',' pifs in
  let pifs =
    List.map (fun uuid -> Client.PIF.get_by_uuid ~rpc ~session_id ~uuid) uuids
  in
  let mode =
    Record_util.bond_mode_of_string (Cli_args.get_default "mode" params "")
  in
  let properties = map_contents (Cli_maps.properties params) in
  let bond =
    Client.Bond.create ~rpc ~session_id ~network ~members:pifs ~mAC ~mode
      ~properties
  in
  let uuid = Client.Bond.get_uuid ~rpc ~session_id ~self:bond in
  printer (Cli_printer.PList [uuid])

let bond_destroy _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let bond = Client.Bond.get_by_uuid ~rpc ~session_id ~uuid in
  Client.Bond.destroy ~rpc ~session_id ~self:bond

let bond_set_mode _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let bond = Client.Bond.get_by_uuid ~rpc ~session_id ~uuid in
  let mode =
    Record_util.bond_mode_of_string (Cli_args.get_default "mode" params "")
  in
  Client.Bond.set_mode ~rpc ~session_id ~self:bond ~value:mode

let host_disable _printer rpc session_id params =
  let auto_enable = get_bool_param ~default:true params "auto-enable" in
  ignore
    (do_host_op rpc session_id
       (fun _ host ->
         Client.Host.disable ~rpc ~session_id ~host:(host.getref ())
           ~auto_enable
       )
       params ["auto-enable"]
    )

let host_sync_data _printer rpc session_id params =
  ignore
    (do_host_op rpc session_id
       (fun _ host ->
         Client.Host.sync_data ~rpc ~session_id ~host:(host.getref ())
       )
       params []
    )

(*
  BAD BAD MAN
  We remove the GUI-specific maintenance mode key in other config here
  to stop the gui from re-disabling the host

  http://scale.ad.xensource.com/browse/CA-12656
  Host doesn't exit from maintenance mode through CLI.

  This should be cleaned up at some point.
 *)
let host_enable _printer rpc session_id params =
  ignore
    (do_host_op rpc session_id
       (fun _ host ->
         Client.Host.remove_from_other_config ~rpc ~session_id
           ~self:(host.getref ()) ~key:"MAINTENANCE_MODE" ;
         Client.Host.enable ~rpc ~session_id ~host:(host.getref ())
       )
       params []
    )

let host_shutdown _printer rpc session_id params =
  ignore
    (do_host_op rpc session_id
       (fun _ host ->
         Client.Host.shutdown ~rpc ~session_id ~host:(host.getref ())
       )
       params []
    )

let host_reboot _printer rpc session_id params =
  ignore
    (do_host_op rpc session_id
       (fun _ host -> Client.Host.reboot ~rpc ~session_id ~host:(host.getref ()))
       params []
    )

let host_power_on _printer rpc session_id params =
  ignore
    (do_host_op rpc session_id
       (fun _ host ->
         Client.Host.power_on ~rpc ~session_id ~host:(host.getref ())
       )
       params []
    )

let host_prepare_for_poweroff _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let host = Client.Host.get_by_uuid ~rpc ~session_id ~uuid in
  Client.Host.prepare_for_poweroff ~rpc ~session_id ~host

let host_dmesg printer rpc session_id params =
  let op _ host =
    let dmesg = Client.Host.dmesg ~rpc ~session_id ~host:(host.getref ()) in
    printer (Cli_printer.PList [dmesg])
  in
  ignore (do_host_op rpc session_id op params [])

let host_enable_local_storage_caching _printer rpc session_id params =
  ignore
    (do_host_op rpc session_id
       (fun _ host ->
         let sr_uuid = Cli_args.get "sr-uuid" params in
         let sr = Client.SR.get_by_uuid ~rpc ~session_id ~uuid:sr_uuid in
         Client.Host.enable_local_storage_caching ~rpc ~session_id
           ~host:(host.getref ()) ~sr
       )
       params ["sr-uuid"]
    )

let host_disable_local_storage_caching _printer rpc session_id params =
  ignore
    (do_host_op rpc session_id
       (fun _ host ->
         Client.Host.disable_local_storage_caching ~rpc ~session_id
           ~host:(host.getref ())
       )
       params []
    )

let pool_enable_local_storage_caching _printer rpc session_id _params =
  let pool = get_pool ~rpc ~session_id in
  Client.Pool.enable_local_storage_caching ~rpc ~session_id ~self:pool

let pool_disable_local_storage_caching _printer rpc session_id _params =
  let pool = get_pool ~rpc ~session_id in
  Client.Pool.disable_local_storage_caching ~rpc ~session_id ~self:pool

let pool_apply_edition printer rpc session_id params =
  let pool = get_pool_with_default rpc session_id params "uuid" in
  let edition = Cli_args.get "edition" params in
  let hosts = Client.Host.get_all ~rpc ~session_id in
  with_license_server_changes printer rpc session_id params hosts
    (fun rpc session_id ->
      Client.Pool.apply_edition ~rpc ~session_id ~self:pool ~edition
  )

let host_set_power_on_mode _printer rpc session_id params =
  let power_on_mode = Cli_args.get "power-on-mode" params in
  let power_on_config = map_contents (Cli_maps.power_on_config params) in
  ignore
    (do_host_op rpc session_id
       (fun _ host ->
         Client.Host.set_power_on_mode ~rpc ~session_id ~self:(host.getref ())
           ~power_on_mode ~power_on_config
       )
       params
       ["power-on-mode"; "power-on-config"]
    )

let host_crash_upload _printer rpc session_id params =
  let crash =
    Client.Host_crashdump.get_by_uuid ~rpc ~session_id
      ~uuid:(Cli_args.get "uuid" params)
  in
  let url = Cli_args.get_default "url" params "" in
  (* pass everything else in as an option *)
  let options =
    params
    |> Cli_args.filter_out (fun k -> k = "uuid" || k = "url")
    |> map_contents
  in
  Client.Host_crashdump.upload ~rpc ~session_id ~self:crash ~url ~options

let host_crash_destroy _printer rpc session_id params =
  let crash =
    Client.Host_crashdump.get_by_uuid ~rpc ~session_id
      ~uuid:(Cli_args.get "uuid" params)
  in
  Client.Host_crashdump.destroy ~rpc ~session_id ~self:crash

let host_bugreport_upload _printer rpc session_id params =
  let op _ host =
    let url = Cli_args.get_default "url" params "" in
    (* pass everything else in as an option *)
    let options =
      params
      |> Cli_args.filter_out (fun k -> k = "host" || k = "url")
      |> map_contents
    in
    Client.Host.bugreport_upload ~rpc ~session_id ~host:(host.getref ()) ~url
      ~options
  in
  ignore (do_host_op rpc session_id op params ["url"; "http_proxy"])

let host_backup fd _printer rpc session_id params =
  let op _ host =
    let filename = Cli_args.get "file-name" params in
    let prefix =
      let uuid = safe_get_field (field_lookup host.fields "uuid") in
      let someone =
        try SpecificHost (Client.Host.get_by_uuid ~rpc ~session_id ~uuid)
        with _ -> Master
      in
      uri_of_someone rpc session_id someone
    in
    let make_command task_id =
      let uri =
        Printf.sprintf "%s%s?session_id=%s&task_id=%s" prefix
          Constants.host_backup_uri (Ref.string_of session_id)
          (Ref.string_of task_id)
      in
      HttpGet (filename, uri)
    in
    ignore
      (track_http_operation fd rpc session_id make_command
         "host backup download"
      )
  in
  ignore (do_host_op rpc session_id op params ["file-name"] ~multiple:false)

let pool_dump_db fd _printer rpc session_id params =
  let filename = Cli_args.get "file-name" params in
  let make_command task_id =
    let master = get_master ~rpc ~session_id in
    let master_address =
      Client.Host.get_address ~rpc ~session_id ~self:master
    in
    let uri =
      Uri.(
        make ~scheme:"https" ~host:master_address
          ~path:Constants.pool_xml_db_sync
          ~query:
            [
              ("session_id", [Ref.string_of session_id])
            ; ("task_id", [Ref.string_of task_id])
            ]
          ()
        |> to_string
      )
    in
    debug "%s" uri ;
    HttpGet (filename, uri)
  in
  ignore (track_http_operation fd rpc session_id make_command "dump database")

let pool_restore_db fd printer rpc session_id params =
  let dry_run = Cli_args.exists "dry-run" params in
  if (not (Cli_args.exists "force" params)) && not dry_run then
    failwith
      "This operation will restore the database backup to this host, making it \
       the master. All slave hosts are assumed dead and they will be \
       forgotten. This operation must be forced (use --force)." ;
  let filename = Cli_args.get "file-name" params in
  let make_command task_id =
    let prefix = uri_of_someone rpc session_id Master in
    let uri =
      Printf.sprintf "%s%s?session_id=%s&task_id=%s&dry_run=%b" prefix
        Constants.pool_xml_db_sync (Ref.string_of session_id)
        (Ref.string_of task_id) dry_run
    in
    debug "%s" uri ;
    HttpPut (filename, uri)
  in
  ignore (track_http_operation fd rpc session_id make_command "restore database") ;
  if dry_run then
    printer (Cli_printer.PList ["Dry-run backup restore successful"])
  else
    printer
      (Cli_printer.PList
         [
           "Host will reboot with restored database in "
           ^ string_of_float !Constants.db_restore_fuse_time
           ^ " seconds..."
         ]
      )

let pool_enable_external_auth _printer rpc session_id params =
  let pool = get_pool_with_default rpc session_id params "uuid" in
  let auth_type = Cli_args.get "auth-type" params in
  let service_name = Cli_args.get "service-name" params in
  let config = map_contents (Cli_maps.config params) in
  Client.Pool.enable_external_auth ~rpc ~session_id ~pool ~config ~service_name
    ~auth_type

let pool_disable_external_auth _printer rpc session_id params =
  let pool = get_pool_with_default rpc session_id params "uuid" in
  let config = map_contents (Cli_maps.config params) in
  Client.Pool.disable_external_auth ~rpc ~session_id ~pool ~config

let pool_external_auth_set_ldaps _printer rpc session_id params =
  let pool = get_pool_with_default rpc session_id params "uuid" in
  let ldaps = get_bool_param params "ldaps" in
  let force = get_bool_param params ~default:false "force" in
  Client.Pool.external_auth_set_ldaps ~rpc ~session_id ~pool ~ldaps ~force

let pool_get_guest_secureboot_readiness printer rpc session_id params =
  let pool = get_pool_with_default rpc session_id params "uuid" in
  let result =
    Client.Pool.get_guest_secureboot_readiness ~rpc ~session_id ~self:pool
  in
  printer
    (Cli_printer.PMsg
       (Record_util.pool_guest_secureboot_readiness_to_string result)
    )

let cpu_info_features_of feature_keys cpu_info =
  let ( let* ) = Option.bind in
  List.filter_map
    (fun key ->
      let* features = List.assoc_opt key cpu_info in
      Some (key, features)
    )
    feature_keys

let pool_get_cpu_features printer rpc session_id params =
  let pool = get_pool_with_default rpc session_id params "uuid" in
  let cpu_info = Client.Pool.get_cpu_info ~rpc ~session_id ~self:pool in

  let feature_keys =
    [
      Constants.cpu_info_features_pv_host_key
    ; Constants.cpu_info_features_hvm_host_key
    ]
  in
  let features = cpu_info_features_of feature_keys cpu_info in
  printer (Cli_printer.PTable [features])

let pool_sync_bundle fd _printer rpc session_id params =
  let filename_opt = Cli_args.get_opt "filename" params in
  match filename_opt with
  | Some filename ->
      let make_command task_id =
        let master = get_master ~rpc ~session_id in
        let master_address =
          Client.Host.get_address ~rpc ~session_id ~self:master
        in
        let uri =
          Uri.(
            make ~scheme:"https" ~host:master_address
              ~path:Constants.put_bundle_uri
              ~query:
                [
                  ("session_id", [Ref.string_of session_id])
                ; ("task_id", [Ref.string_of task_id])
                ]
              ()
            |> to_string
          )
        in
        debug "%s: requesting HttpPut('%s','%s')" __FUNCTION__ filename uri ;
        HttpPut (filename, uri)
      in
      ignore
        (track_http_operation fd rpc session_id make_command "upload bundle")
  | None ->
      failwith "Required parameter not found: filename"

let pool_enable_ssh _printer rpc session_id params =
  let pool = get_pool_with_default rpc session_id params "uuid" in
  Client.Pool.enable_ssh ~rpc ~session_id ~self:pool

let pool_disable_ssh _printer rpc session_id params =
  let pool = get_pool_with_default rpc session_id params "uuid" in
  Client.Pool.disable_ssh ~rpc ~session_id ~self:pool

let host_restore fd _printer rpc session_id params =
  let filename = Cli_args.get "file-name" params in
  let op _ host =
    let prefix =
      let uuid = safe_get_field (field_lookup host.fields "uuid") in
      let someone =
        try SpecificHost (Client.Host.get_by_uuid ~rpc ~session_id ~uuid)
        with _ -> Master
      in
      uri_of_someone rpc session_id someone
    in
    let make_command task_id =
      let uri =
        Printf.sprintf "%s%s?session_id=%s&task_id=%s" prefix
          Constants.host_restore_uri (Ref.string_of session_id)
          (Ref.string_of task_id)
      in
      HttpPut (filename, uri)
    in
    ignore
      (track_http_operation fd rpc session_id make_command "host backup upload")
  in
  ignore (do_host_op rpc session_id op params ["file-name"] ~multiple:false)

let host_get_system_status_capabilities printer rpc session_id params =
  printer
    (Cli_printer.PList
       (do_host_op rpc session_id
          (fun _ host ->
            Client.Host.get_system_status_capabilities ~rpc ~session_id
              ~host:(host.getref ())
          )
          params []
       )
    )

let host_get_system_status fd _printer rpc session_id params =
  let filename = Cli_args.get "filename" params in
  let entries = Cli_args.get_default "entries" params "" in
  let output = try Cli_args.get "output" params with _ -> "tar.bz2" in
  ( match output with
  | "tar.bz2" | "tar" | "zip" ->
      ()
  | _ ->
      failwith "Invalid output format. Must be 'tar', 'zip' or 'tar.bz2'"
  ) ;
  let op _ host =
    let doit task_id =
      let uuid = safe_get_field (field_lookup host.fields "uuid") in
      let someone =
        try SpecificHost (Client.Host.get_by_uuid ~rpc ~session_id ~uuid)
        with _ -> Master
      in
      let prefix = uri_of_someone rpc session_id someone in
      let url =
        Printf.sprintf "%s%s?session_id=%s&entries=%s&output=%s&task_id=%s"
          prefix Constants.system_status_uri (Ref.string_of session_id) entries
          output (Ref.string_of task_id)
      in
      HttpGet (filename, url)
    in
    track_http_operation fd rpc session_id doit "system-status download"
  in
  ignore (do_host_op rpc session_id op params ["filename"; "entries"; "output"])

let host_set_hostname_live _printer rpc session_id params =
  let host_uuid = Cli_args.get "host-uuid" params in
  let host = Client.Host.get_by_uuid ~rpc ~session_id ~uuid:host_uuid in
  let hostname = Cli_args.get "host-name" params in
  Client.Host.set_hostname_live ~rpc ~session_id ~host ~hostname

let host_call_plugin fd printer rpc session_id params =
  let host_uuid = Cli_args.get "host-uuid" params in
  let host = Client.Host.get_by_uuid ~rpc ~session_id ~uuid:host_uuid in
  let plugin = Cli_args.get "plugin" params in
  let fn = Cli_args.get "fn" params in
  let args = map_contents (Cli_maps.args params) in
  let args = List.map (args_file fd) args in
  let result =
    Client.Host.call_plugin ~rpc ~session_id ~host ~plugin ~fn ~args
  in
  printer (Cli_printer.PList [result])

let host_enable_external_auth _printer rpc session_id params =
  if not (Cli_args.exists "force" params) then
    failwith
      "This operation is provided only to recover individual hosts that are \
       unable to access the external authentication service. This operation \
       must be forced (use --force)." ;
  let host_uuid = Cli_args.get "host-uuid" params in
  let auth_type = Cli_args.get "auth-type" params in
  let service_name = Cli_args.get "service-name" params in
  let config = map_contents (Cli_maps.config params) in
  let host = Client.Host.get_by_uuid ~rpc ~session_id ~uuid:host_uuid in
  Client.Host.enable_external_auth ~rpc ~session_id ~host ~config ~service_name
    ~auth_type

let host_disable_external_auth _printer rpc session_id params =
  if not (Cli_args.exists "force" params) then
    failwith
      "This operation is provided only to recover individual hosts that are \
       unable to access the external authentication service. This operation \
       must be forced (use --force)." ;
  let host_uuid = Cli_args.get "host-uuid" params in
  let host = Client.Host.get_by_uuid ~rpc ~session_id ~uuid:host_uuid in
  let config = map_contents (Cli_maps.config params) in
  Client.Host.disable_external_auth ~rpc ~session_id ~host ~config ~force:true

let host_external_auth_set_ldaps _printer rpc session_id params =
  let host_uuid = Cli_args.get "host-uuid" params in
  let host = Client.Host.get_by_uuid ~rpc ~session_id ~uuid:host_uuid in
  let ldaps = get_bool_param params "ldaps" in
  let force = get_bool_param params ~default:false "force" in
  Client.Host.external_auth_set_ldaps ~rpc ~session_id ~host ~ldaps ~force

let host_refresh_pack_info _printer rpc session_id params =
  let host_uuid = Cli_args.get "host-uuid" params in
  let host = Client.Host.get_by_uuid ~rpc ~session_id ~uuid:host_uuid in
  Client.Host.refresh_pack_info ~rpc ~session_id ~host

let host_cpu_info printer rpc session_id params =
  let host =
    if Cli_args.exists "uuid" params then
      Client.Host.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
    else
      get_host_from_session rpc session_id
  in
  let cpu_info = Client.Host.get_cpu_info ~rpc ~session_id ~self:host in
  printer (Cli_printer.PTable [cpu_info])

let host_get_cpu_features printer rpc session_id params =
  let host =
    if Cli_args.exists "uuid" params then
      Client.Host.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
    else
      get_host_from_session rpc session_id
  in
  let cpu_info = Client.Host.get_cpu_info ~rpc ~session_id ~self:host in

  let feature_keys =
    [
      Constants.cpu_info_features_pv_key
    ; Constants.cpu_info_features_hvm_key
    ; Constants.cpu_info_features_pv_host_key
    ; Constants.cpu_info_features_hvm_host_key
    ]
  in
  let features = cpu_info_features_of feature_keys cpu_info in
  printer (Cli_printer.PTable [features])

let host_enable_display printer rpc session_id params =
  let host =
    Client.Host.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  let result = Client.Host.enable_display ~rpc ~session_id ~host in
  printer (Cli_printer.PMsg (Record_util.host_display_to_string result))

let host_disable_display printer rpc session_id params =
  let host =
    Client.Host.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
  in
  let result = Client.Host.disable_display ~rpc ~session_id ~host in
  printer (Cli_printer.PMsg (Record_util.host_display_to_string result))

let set_update_vdi_name rpc session_id update_ref =
  let update_vdi =
    Client.Pool_update.get_vdi ~rpc ~session_id ~self:update_ref
  in
  let update_name =
    Client.Pool_update.get_name_label ~rpc ~session_id ~self:update_ref
  in
  Client.VDI.set_name_label ~rpc ~session_id ~self:update_vdi
    ~value:(Printf.sprintf "Update: %s" update_name)

let patch_upload fd _printer rpc session_id params =
  let filename = Cli_args.get "file-name" params in
  let make_command task_id =
    let prefix = uri_of_someone rpc session_id Master in
    let pools = Client.Pool.get_all ~rpc ~session_id in
    let default_sr =
      Client.Pool.get_default_SR ~rpc ~session_id ~self:(List.hd pools)
    in
    let uri =
      Printf.sprintf "%s%s?session_id=%s&sr_id=%s&task_id=%s" prefix
        Constants.pool_patch_upload_uri (Ref.string_of session_id)
        (Ref.string_of default_sr) (Ref.string_of task_id)
    in
    let _ = debug "trying to post patch to uri:%s" uri in
    HttpPut (filename, uri)
  in
  let result =
    track_http_operation fd rpc session_id make_command "host patch upload"
  in
  let patch_ref = Ref.of_string result in
  let patch_uuid =
    Client.Pool_patch.get_uuid ~rpc ~session_id ~self:patch_ref
  in
  let update_ref =
    Client.Pool_patch.get_pool_update ~rpc ~session_id ~self:patch_ref
  in
  set_update_vdi_name rpc session_id update_ref ;
  marshal fd (Command (Print patch_uuid))

let update_upload fd _printer rpc session_id params =
  let filename = Cli_args.get "file-name" params in
  let make_command task_id =
    let prefix = uri_of_someone rpc session_id Master in
    let sr =
      if Cli_args.exists "sr-uuid" params then
        Client.SR.get_by_uuid ~rpc ~session_id
          ~uuid:(Cli_args.get "sr-uuid" params)
      else
        match get_default_sr_uuid rpc session_id with
        | Some uuid ->
            Client.SR.get_by_uuid ~rpc ~session_id ~uuid
        | None ->
            failwith
              "No sr-uuid parameter was given, and the pool's default SR is \
               unspecified or invalid. Please explicitly specify the SR to use \
               in the sr-uuid parameter, or set the pool's default SR."
    in
    let uri =
      Printf.sprintf "%s%s?session_id=%s&sr_id=%s&task_id=%s" prefix
        Constants.import_raw_vdi_uri (Ref.string_of session_id)
        (Ref.string_of sr) (Ref.string_of task_id)
    in
    let _ = debug "trying to post patch to uri:%s" uri in
    HttpPut (filename, uri)
  in
  let result =
    track_http_operation fd rpc session_id make_command "host patch upload"
  in
  let vdi_ref = result |> Xmlrpc.of_string |> API.ref_VDI_of_rpc in
  let update_ref =
    try Client.Pool_update.introduce ~rpc ~session_id ~vdi:vdi_ref
    with e ->
      Client.VDI.destroy ~rpc ~session_id ~self:vdi_ref ;
      raise e
  in
  let update_uuid =
    Client.Pool_update.get_uuid ~rpc ~session_id ~self:update_ref
  in
  set_update_vdi_name rpc session_id update_ref ;
  marshal fd (Command (Print update_uuid))

let patch_clean _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let patch_ref = Client.Pool_patch.get_by_uuid ~rpc ~session_id ~uuid in
  Client.Pool_patch.clean ~rpc ~session_id ~self:patch_ref

let patch_pool_clean _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let patch_ref = Client.Pool_patch.get_by_uuid ~rpc ~session_id ~uuid in
  Client.Pool_patch.pool_clean ~rpc ~session_id ~self:patch_ref

let patch_destroy _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let patch_ref = Client.Pool_patch.get_by_uuid ~rpc ~session_id ~uuid in
  Client.Pool_patch.destroy ~rpc ~session_id ~self:patch_ref

let patch_apply printer rpc session_id params =
  let patch_uuid = Cli_args.get "uuid" params in
  let host_uuid = Cli_args.get "host-uuid" params in
  let patch_ref =
    Client.Pool_patch.get_by_uuid ~rpc ~session_id ~uuid:patch_uuid
  in
  let host_ref = Client.Host.get_by_uuid ~rpc ~session_id ~uuid:host_uuid in
  let result =
    Client.Pool_patch.apply ~rpc ~session_id ~self:patch_ref ~host:host_ref
  in
  printer (Cli_printer.PList [result])

let patch_precheck printer rpc session_id params =
  let patch_uuid = Cli_args.get "uuid" params in
  let host_uuid = Cli_args.get "host-uuid" params in
  let patch_ref =
    Client.Pool_patch.get_by_uuid ~rpc ~session_id ~uuid:patch_uuid
  in
  let host_ref = Client.Host.get_by_uuid ~rpc ~session_id ~uuid:host_uuid in
  let result =
    Client.Pool_patch.precheck ~rpc ~session_id ~self:patch_ref ~host:host_ref
  in
  printer (Cli_printer.PList [result])

let patch_pool_apply _printer rpc session_id params =
  let patch_uuid = Cli_args.get "uuid" params in
  let patch_ref =
    Client.Pool_patch.get_by_uuid ~rpc ~session_id ~uuid:patch_uuid
  in
  Client.Pool_patch.pool_apply ~rpc ~session_id ~self:patch_ref

let host_logs_download fd _printer rpc session_id params =
  let op n host =
    let filename =
      if Cli_args.exists "file-name" params then
        Cli_args.get "file-name" params
      else
        let tm = Unix.gmtime (Unix.time ()) in
        Printf.sprintf "logs-%d-%d-%dT%02d%02d%02dZ" (tm.Unix.tm_year + 1900)
          (tm.Unix.tm_mon + 1) tm.Unix.tm_mday tm.Unix.tm_hour tm.Unix.tm_min
          tm.Unix.tm_sec
    in
    let prefix =
      let uuid = safe_get_field (field_lookup host.fields "uuid") in
      let someone =
        try SpecificHost (Client.Host.get_by_uuid ~rpc ~session_id ~uuid)
        with _ -> Master
      in
      uri_of_someone rpc session_id someone
    in
    let filesuffix =
      if n = 1 then
        ""
      else
        "-" ^ safe_get_field (field_lookup host.fields "name-label")
    in
    let make_command task_id =
      let uri =
        Printf.sprintf "%s%s?session_id=%s&task_id=%s" prefix
          Constants.host_logs_download_uri (Ref.string_of session_id)
          (Ref.string_of task_id)
      in
      HttpGet (filename ^ filesuffix, uri)
    in
    ignore
      (track_http_operation fd rpc session_id make_command "host logs download")
  in
  ignore (do_host_op rpc session_id op params ["file-name"])

let host_is_in_emergency_mode printer rpc session_id _params =
  let mode = Client.Host.is_in_emergency_mode ~rpc ~session_id in
  printer (Cli_printer.PMsg (Printf.sprintf "%b" mode))

let host_emergency_management_reconfigure _printer rpc session_id params =
  let interface = Cli_args.get "interface" params in
  Client.Host.local_management_reconfigure ~rpc ~session_id ~interface

let host_emergency_ha_disable _printer rpc session_id params =
  let soft = get_bool_param params "soft" in
  fail_without_force params ;
  Client.Host.emergency_ha_disable ~rpc ~session_id ~soft

let host_emergency_reset_server_certificate _printer rpc session_id _params =
  Client.Host.emergency_reset_server_certificate ~rpc ~session_id

let host_emergency_disable_tls_verification _printer rpc session_id _params =
  Client.Host.emergency_disable_tls_verification ~rpc ~session_id

let host_emergency_reenable_tls_verification _printer rpc session_id _params =
  Client.Host.emergency_reenable_tls_verification ~rpc ~session_id

let host_emergency_disable_gpu_partitioning _printer rpc session_id _params =
  Client.Host.emergency_disable_gpu_partitioning ~rpc ~session_id

let host_emergency_reenable_gpu_partitioning _printer rpc session_id _params =
  Client.Host.emergency_reenable_gpu_partitioning ~rpc ~session_id

let host_reset_server_certificate _printer rpc session_id params =
  ignore
    (do_host_op rpc session_id ~multiple:false
       (fun _ host ->
         let host = host.getref () in
         Client.Host.reset_server_certificate ~rpc ~session_id ~host
       )
       params []
    )

let host_emergency_clear_mandatory_guidance _printer rpc session_id _params =
  Client.Host.emergency_clear_mandatory_guidance ~rpc ~session_id

let host_management_reconfigure _printer rpc session_id params =
  let pif =
    Client.PIF.get_by_uuid ~rpc ~session_id
      ~uuid:(Cli_args.get "pif-uuid" params)
  in
  Client.Host.management_reconfigure ~rpc ~session_id ~pif

let host_management_disable _printer rpc session_id _params =
  Client.Host.management_disable ~rpc ~session_id

let host_signal_networking_change _printer rpc session_id _params =
  Client.Host.signal_networking_change ~rpc ~session_id

let host_notify _printer rpc session_id params =
  let ty = Cli_args.get "type" params in
  let args = Cli_args.get_default "params" params "" in
  Client.Host.notify ~rpc ~session_id ~ty ~params:args

let host_syslog_reconfigure _printer rpc session_id params =
  let host =
    Client.Host.get_by_uuid ~rpc ~session_id
      ~uuid:(Cli_args.get "host-uuid" params)
  in
  Client.Host.syslog_reconfigure ~rpc ~session_id ~host

let host_send_debug_keys _printer rpc session_id params =
  let host =
    Client.Host.get_by_uuid ~rpc ~session_id
      ~uuid:(Cli_args.get "host-uuid" params)
  in
  let keys = Cli_args.get "keys" params in
  Client.Host.send_debug_keys ~rpc ~session_id ~host ~keys

let task_cancel _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let task = Client.Task.get_by_uuid ~rpc ~session_id ~uuid in
  Client.Task.cancel ~rpc ~session_id ~task

let subject_add printer rpc session_id params =
  let subject_name = Cli_args.get "subject-name" params in
  (* let's try to resolve the subject_name to a subject_id using the external directory *)
  let subject_identifier =
    Client.Auth.get_subject_identifier ~rpc ~session_id ~subject_name
  in
  (* now we've got enough information to create our new subject in the pool
   * Subject.create will query subject information basing on the subject identifier *)
  let subject_ref =
    Client.Subject.create ~rpc ~session_id ~subject_identifier ~other_config:[]
  in
  let subject_uuid =
    Client.Subject.get_uuid ~rpc ~session_id ~self:subject_ref
  in
  printer (Cli_printer.PList [subject_uuid])

let subject_remove _printer rpc session_id params =
  (* we are removing by subject-uuid *)
  let subject_uuid = Cli_args.get "subject-uuid" params in
  let subject =
    Client.Subject.get_by_uuid ~rpc ~session_id ~uuid:subject_uuid
  in
  Client.Subject.destroy ~rpc ~session_id ~self:subject

let subject_role_common rpc session_id params =
  let role_uuid = Cli_args.get_default "role-uuid" params "" in
  let role_name = Cli_args.get_default "role-name" params "" in
  if role_uuid = "" && role_name = "" then
    failwith "Required parameter not found: role-uuid or role-name"
  else if role_uuid <> "" && role_name <> "" then
    failwith "Parameters role-uuid and role-name cannot be used together"
  else
    let subject_uuid = Cli_args.get "uuid" params in
    let role =
      if role_uuid <> "" then
        Client.Role.get_by_uuid ~rpc ~session_id ~uuid:role_uuid
      else
        let roles =
          Client.Role.get_by_name_label ~rpc ~session_id ~label:role_name
        in
        if roles <> [] then
          List.hd roles (* names are unique, there's either 0 or 1*)
        else
          Ref.null
      (*role not found* raise (Api_errors.Server_error (Api_errors.role_not_found, []))*)
    in
    let subject =
      Client.Subject.get_by_uuid ~rpc ~session_id ~uuid:subject_uuid
    in
    (subject, role)

let subject_role_add _printer rpc session_id params =
  let subject, role = subject_role_common rpc session_id params in
  Client.Subject.add_to_roles ~rpc ~session_id ~self:subject ~role

let subject_role_remove _printer rpc session_id params =
  let subject, role = subject_role_common rpc session_id params in
  Client.Subject.remove_from_roles ~rpc ~session_id ~self:subject ~role

let audit_log_get fd _printer rpc session_id params =
  let filename = Cli_args.get "filename" params in
  let since =
    if Cli_args.exists "since" params then
      (* make sure since has a reasonable length *)
      let unsanitized_since = Cli_args.get "since" params in
      if String.length unsanitized_since > 255 then
        String.sub unsanitized_since 0 255
      else
        unsanitized_since
    else
      ""
  in
  let label =
    Printf.sprintf "audit-log-get%sinto file %s"
      ( if since = "" then
          " "
        else
          Printf.sprintf " (since \"%s\") " since
      )
      ( if String.length filename <= 255 then
          filename
        (* make sure filename has a reasonable length in the logs *)
        else
          String.sub filename 0 255
      )
  in
  let query =
    if since = "" then
      ""
    else
      Printf.sprintf "since=%s" (Http.urlencode since)
  in
  download_file_with_task fd rpc session_id filename Constants.audit_log_uri
    query label label

let session_subject_identifier_list printer rpc session_id _params =
  let subject_identifiers =
    Client.Session.get_all_subject_identifiers ~rpc ~session_id
  in
  let table_of_subject_identifiers subject_identifier =
    [("subject-identifier ( RO)", subject_identifier)]
  in
  let all = List.map table_of_subject_identifiers subject_identifiers in
  printer (Cli_printer.PTable all)

let session_subject_identifier_logout _printer rpc session_id params =
  let subject_identifier = Cli_args.get "subject-identifier" params in
  Client.Session.logout_subject_identifier ~rpc ~session_id ~subject_identifier

let session_subject_identifier_logout_all _printer rpc session_id _params =
  let subject_identifiers =
    Client.Session.get_all_subject_identifiers ~rpc ~session_id
  in
  List.iter
    (fun subject_identifier ->
      Client.Session.logout_subject_identifier ~rpc ~session_id
        ~subject_identifier
    )
    subject_identifiers

let secret_create printer rpc session_id params =
  let value = Cli_args.get "value" params in
  let other_config = map_contents (Cli_maps.other_config params) in
  let ref = Client.Secret.create ~rpc ~session_id ~value ~other_config in
  let uuid = Client.Secret.get_uuid ~rpc ~session_id ~self:ref in
  printer (Cli_printer.PList [uuid])

let secret_destroy _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let ref = Client.Secret.get_by_uuid ~rpc ~session_id ~uuid in
  Client.Secret.destroy ~rpc ~session_id ~self:ref

let vmss_create printer rpc session_id params =
  let get ?default param_name =
    if Cli_args.exists param_name params then
      Cli_args.get param_name params
    else
      match default with
      | Some default_value ->
          default_value
      | None ->
          failwith ("No default value for parameter " ^ param_name)
  in
  let name_label = Cli_args.get "name-label" params in
  let ty = Record_util.vmss_type_of_string (get "type") in
  let frequency = Record_util.vmss_frequency_of_string (get "frequency") in
  let schedule = map_contents (Cli_maps.schedule params) in
  (* optional parameters with default values *)
  let name_description = get "name-description" ~default:"" in
  let enabled = get_bool_param ~default:true params "enabled" in
  let retained_snapshots =
    Int64.of_string (get "retained-snapshots" ~default:"7")
  in
  let ref =
    Client.VMSS.create ~rpc ~session_id ~name_label ~name_description ~enabled
      ~_type:ty ~retained_snapshots ~frequency ~schedule
  in
  let uuid = Client.VMSS.get_uuid ~rpc ~session_id ~self:ref in
  printer (Cli_printer.PList [uuid])

let vmss_destroy _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let ref = Client.VMSS.get_by_uuid ~rpc ~session_id ~uuid in
  Client.VMSS.destroy ~rpc ~session_id ~self:ref

let vm_appliance_create printer rpc session_id params =
  let name_label = Cli_args.get "name-label" params in
  let name_description =
    if Cli_args.exists "name-description" params then
      Cli_args.get "name-description" params
    else
      ""
  in
  let ref =
    Client.VM_appliance.create ~rpc ~session_id ~name_label ~name_description
  in
  let uuid = Client.VM_appliance.get_uuid ~rpc ~session_id ~self:ref in
  printer (Cli_printer.PList [uuid])

let vm_appliance_destroy _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let ref = Client.VM_appliance.get_by_uuid ~rpc ~session_id ~uuid in
  Client.VM_appliance.destroy ~rpc ~session_id ~self:ref

let vm_appliance_start _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let paused = get_bool_param params "paused" in
  let ref = Client.VM_appliance.get_by_uuid ~rpc ~session_id ~uuid in
  Client.VM_appliance.start ~rpc ~session_id ~self:ref ~paused

let vm_appliance_shutdown _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let force = get_bool_param params "force" in
  let ref = Client.VM_appliance.get_by_uuid ~rpc ~session_id ~uuid in
  if force then
    Client.VM_appliance.hard_shutdown ~rpc ~session_id ~self:ref
  else
    Client.VM_appliance.clean_shutdown ~rpc ~session_id ~self:ref

let vm_appliance_recover _printer rpc session_id params =
  let force = get_bool_param params "force" in
  let uuid = Cli_args.get "uuid" params in
  with_database_vdi rpc session_id params (fun database_session ->
      let appliance =
        Client.VM_appliance.get_by_uuid ~rpc ~session_id:database_session ~uuid
      in
      Client.VM_appliance.recover ~rpc ~session_id:database_session
        ~self:appliance ~session_to:session_id ~force
  )

let vm_appliance_assert_can_be_recovered _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  with_database_vdi rpc session_id params (fun database_session ->
      let appliance =
        Client.VM_appliance.get_by_uuid ~rpc ~session_id:database_session ~uuid
      in
      Client.VM_appliance.assert_can_be_recovered ~rpc
        ~session_id:database_session ~self:appliance ~session_to:session_id
  )

let gpu_group_create printer rpc session_id params =
  let name_label = Cli_args.get "name-label" params in
  let name_description = Cli_args.get_default "name-description" params "" in
  let gpu_group =
    Client.GPU_group.create ~rpc ~session_id ~name_label ~name_description
      ~other_config:[]
  in
  let uuid = Client.GPU_group.get_uuid ~rpc ~session_id ~self:gpu_group in
  printer (Cli_printer.PList [uuid])

let gpu_group_destroy _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let gpu_group = Client.GPU_group.get_by_uuid ~rpc ~session_id ~uuid in
  Client.GPU_group.destroy ~rpc ~session_id ~self:gpu_group

let gpu_group_get_remaining_capacity printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let vgpu_type_uuid = Cli_args.get "vgpu-type-uuid" params in
  let gpu_group = Client.GPU_group.get_by_uuid ~rpc ~session_id ~uuid in
  let vgpu_type =
    Client.VGPU_type.get_by_uuid ~rpc ~session_id ~uuid:vgpu_type_uuid
  in
  let result =
    Client.GPU_group.get_remaining_capacity ~rpc ~session_id ~self:gpu_group
      ~vgpu_type
  in
  printer (Cli_printer.PMsg (Int64.to_string result))

let gpu_partition_create printer rpc session_id params =
  let pGPU =
    Client.PGPU.get_by_uuid ~rpc ~session_id
      ~uuid:(Cli_args.get "pgpu-uuid" params)
  in
  let profile = Cli_args.get "profile" params in
  (* -1 asks the server to choose the start, as the call's default does *)
  let placement_start =
    match Cli_args.get_opt "placement-start" params with
    | Some start ->
        Int64.of_string start
    | None ->
        -1L
  in
  let partition =
    Client.GPU_partition.create ~rpc ~session_id ~pGPU ~profile ~placement_start
  in
  printer
    (Cli_printer.PList
       [Client.GPU_partition.get_uuid ~rpc ~session_id ~self:partition]
    )

let gpu_partition_destroy _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let self = Client.GPU_partition.get_by_uuid ~rpc ~session_id ~uuid in
  Client.GPU_partition.destroy ~rpc ~session_id ~self

let vgpu_create printer rpc session_id params =
  let device =
    if Cli_args.exists "device" params then
      Cli_args.get "device" params
    else
      "0"
  in
  let gpu_group_uuid = Cli_args.get "gpu-group-uuid" params in
  let vm_uuid = Cli_args.get "vm-uuid" params in
  let vM = Client.VM.get_by_uuid ~rpc ~session_id ~uuid:vm_uuid in
  let gPU_group =
    Client.GPU_group.get_by_uuid ~rpc ~session_id ~uuid:gpu_group_uuid
  in
  let _type =
    if Cli_args.exists "vgpu-type-uuid" params then
      Client.VGPU_type.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "vgpu-type-uuid" params)
    else
      Ref.null
  in
  let vgpu =
    Client.VGPU.create ~rpc ~session_id ~device ~gPU_group ~vM ~other_config:[]
      ~_type
  in
  let uuid = Client.VGPU.get_uuid ~rpc ~session_id ~self:vgpu in
  printer (Cli_printer.PList [uuid])

let vgpu_destroy _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let vgpu = Client.VGPU.get_by_uuid ~rpc ~session_id ~uuid in
  Client.VGPU.destroy ~rpc ~session_id ~self:vgpu

let dr_task_create printer rpc session_id params =
  let _type = Cli_args.get "type" params in
  let device_config = map_contents (Cli_maps.device_config params) in
  let whitelist =
    if Cli_args.exists "sr-whitelist" params then
      String.split_on_char ',' (Cli_args.get "sr-whitelist" params)
    else
      []
  in
  let dr_task =
    Client.DR_task.create ~rpc ~session_id ~_type ~device_config ~whitelist
  in
  let uuid = Client.DR_task.get_uuid ~rpc ~session_id ~self:dr_task in
  printer (Cli_printer.PList [uuid])

let dr_task_destroy _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let ref = Client.DR_task.get_by_uuid ~rpc ~session_id ~uuid in
  Client.DR_task.destroy ~rpc ~session_id ~self:ref

let pgpu_enable_dom0_access printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let ref = Client.PGPU.get_by_uuid ~rpc ~session_id ~uuid in
  let result = Client.PGPU.enable_dom0_access ~rpc ~session_id ~self:ref in
  printer (Cli_printer.PMsg (Record_util.pci_dom0_access_to_string result))

let pgpu_disable_dom0_access printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let ref = Client.PGPU.get_by_uuid ~rpc ~session_id ~uuid in
  let result = Client.PGPU.disable_dom0_access ~rpc ~session_id ~self:ref in
  printer (Cli_printer.PMsg (Record_util.pci_dom0_access_to_string result))

let pgpu_scan _printer rpc session_id params =
  let host_uuid = Cli_args.get "host-uuid" params in
  let host = Client.Host.get_by_uuid ~rpc ~session_id ~uuid:host_uuid in
  let with_gpu_partitioning =
    Record_util.pgpu_scan_partitioning_of_string
      (Cli_args.get_default "with-gpu-partitioning" params "yes")
  in
  let pgpu =
    match Cli_args.get_opt "uuid" params with
    | Some uuid ->
        Client.PGPU.get_by_uuid ~rpc ~session_id ~uuid
    | None ->
        Ref.null
  in
  Client.PGPU.scan ~rpc ~session_id ~host ~with_gpu_partitioning ~pgpu

let lvhd_enable_thin_provisioning _printer rpc session_id params =
  let sr_uuid = Cli_args.get "sr-uuid" params in
  let initial_allocation =
    Record_util.bytes_of_string "initial-allocation"
      (Cli_args.get "initial-allocation" params)
  in
  let allocation_quantum =
    Record_util.bytes_of_string "allocation-quantum"
      (Cli_args.get "allocation-quantum" params)
  in
  ignore
    (do_host_op rpc session_id
       (fun _ host ->
         let host_ref = host.getref () in
         let sr_ref = Client.SR.get_by_uuid ~rpc ~session_id ~uuid:sr_uuid in
         Client.LVHD.enable_thin_provisioning ~rpc ~session_id ~host:host_ref
           ~sR:sr_ref ~initial_allocation ~allocation_quantum
       )
       params
       ["sr-uuid"; "initial-allocation"; "allocation-quantum"]
    )

let pci_enable_dom0_access printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let ref = Client.PCI.get_by_uuid ~rpc ~session_id ~uuid in
  let result = Client.PCI.enable_dom0_access ~rpc ~session_id ~self:ref in
  printer (Cli_printer.PMsg (Record_util.pci_dom0_access_to_string result))

let pci_disable_dom0_access printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let ref = Client.PCI.get_by_uuid ~rpc ~session_id ~uuid in
  let result = Client.PCI.disable_dom0_access ~rpc ~session_id ~self:ref in
  printer (Cli_printer.PMsg (Record_util.pci_dom0_access_to_string result))

let get_dom0_access_status printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let ref = Client.PCI.get_by_uuid ~rpc ~session_id ~uuid in
  let result = Client.PCI.get_dom0_access_status ~rpc ~session_id ~self:ref in
  printer (Cli_printer.PMsg (Record_util.pci_dom0_access_to_string result))

module PVS_site = struct
  let introduce printer rpc session_id params =
    let name_label = Cli_args.get "name-label" params in
    let name_description = Cli_args.get_default "name-description" params "" in
    let pVS_uuid = Cli_args.get_default "pvs-uuid" params "" in
    let ref =
      Client.PVS_site.introduce ~rpc ~session_id ~name_label ~name_description
        ~pVS_uuid
    in
    let uuid = Client.PVS_site.get_uuid ~rpc ~session_id ~self:ref in
    printer (Cli_printer.PList [uuid])

  let forget _printer rpc session_id params =
    let uuid = Cli_args.get "uuid" params in
    let ref = Client.PVS_site.get_by_uuid ~rpc ~session_id ~uuid in
    Client.PVS_site.forget ~rpc ~session_id ~self:ref
end

module PVS_server = struct
  let introduce printer rpc session_id params =
    let addresses =
      Cli_args.get "addresses" params |> String.split_on_char ','
    in
    let first_port = Cli_args.get "first-port" params |> Int64.of_string in
    let last_port = Cli_args.get "last-port" params |> Int64.of_string in
    let site_uuid = Cli_args.get "pvs-site-uuid" params in
    let site = Client.PVS_site.get_by_uuid ~rpc ~session_id ~uuid:site_uuid in
    let ref =
      Client.PVS_server.introduce ~rpc ~session_id ~addresses ~first_port
        ~last_port ~site
    in
    let uuid = Client.PVS_server.get_uuid ~rpc ~session_id ~self:ref in
    printer (Cli_printer.PList [uuid])

  let forget _printer rpc session_id params =
    let uuid = Cli_args.get "uuid" params in
    let ref = Client.PVS_server.get_by_uuid ~rpc ~session_id ~uuid in
    Client.PVS_server.forget ~rpc ~session_id ~self:ref
end

module PVS_proxy = struct
  let create printer rpc session_id params =
    let site_uuid = Cli_args.get "pvs-site-uuid" params in
    let site = Client.PVS_site.get_by_uuid ~rpc ~session_id ~uuid:site_uuid in
    let vif_uuid = Cli_args.get "vif-uuid" params in
    let vIF = Client.VIF.get_by_uuid ~rpc ~session_id ~uuid:vif_uuid in
    let ref = Client.PVS_proxy.create ~rpc ~session_id ~site ~vIF in
    let uuid = Client.PVS_proxy.get_uuid ~rpc ~session_id ~self:ref in
    printer (Cli_printer.PList [uuid])

  let destroy _printer rpc session_id params =
    let uuid = Cli_args.get "uuid" params in
    let ref = Client.PVS_proxy.get_by_uuid ~rpc ~session_id ~uuid in
    Client.PVS_proxy.destroy ~rpc ~session_id ~self:ref
end

module PVS_cache_storage = struct
  let create printer rpc session_id params =
    ignore
      (do_host_op rpc session_id ~multiple:false
         (fun _ host ->
           let sr_uuid = Cli_args.get "sr-uuid" params in
           let sR = Client.SR.get_by_uuid ~rpc ~session_id ~uuid:sr_uuid in
           let site_uuid = Cli_args.get "pvs-site-uuid" params in
           let site =
             Client.PVS_site.get_by_uuid ~rpc ~session_id ~uuid:site_uuid
           in
           let size =
             Record_util.bytes_of_string "size" (Cli_args.get "size" params)
           in
           let ref =
             Client.PVS_cache_storage.create ~rpc ~session_id
               ~host:(host.getref ()) ~sR ~site ~size
           in
           let uuid =
             Client.PVS_cache_storage.get_uuid ~rpc ~session_id ~self:ref
           in
           printer (Cli_printer.PList [uuid])
         )
         params
         ["sr-uuid"; "pvs-site-uuid"; "size"]
      )

  let destroy _printer rpc session_id params =
    let uuid = Cli_args.get "uuid" params in
    let ref = Client.PVS_cache_storage.get_by_uuid ~rpc ~session_id ~uuid in
    Client.PVS_cache_storage.destroy ~rpc ~session_id ~self:ref
end

let update_introduce printer rpc session_id params =
  let vdi_uuid = Cli_args.get "vdi-uuid" params in
  let vdi_ref = Client.VDI.get_by_uuid ~rpc ~session_id ~uuid:vdi_uuid in
  let update = Client.Pool_update.introduce ~rpc ~session_id ~vdi:vdi_ref in
  let uuid = Client.Pool_update.get_uuid ~rpc ~session_id ~self:update in
  printer (Cli_printer.PList [uuid])

let livepatch_status_to_string state =
  match state with
  | `ok ->
      "Ok."
  | `ok_livepatch_complete ->
      "Ok: Patch can be applied without reboot."
  | `ok_livepatch_incomplete ->
      "Ok: Patch can be applied, but a reboot will be required."

let update_precheck printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let result =
    do_host_op rpc session_id
      (fun _ host ->
        let host_ref = host.getref () in
        let ref = Client.Pool_update.get_by_uuid ~rpc ~session_id ~uuid in
        Client.Pool_update.precheck ~rpc ~session_id ~self:ref ~host:host_ref
      )
      params ["uuid"]
  in
  let result_msg = List.map livepatch_status_to_string result in
  printer (Cli_printer.PList result_msg)

let update_apply _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  ignore
    (do_host_op rpc session_id
       (fun _ host ->
         let host_ref = host.getref () in
         let ref = Client.Pool_update.get_by_uuid ~rpc ~session_id ~uuid in
         Client.Pool_update.apply ~rpc ~session_id ~self:ref ~host:host_ref
       )
       params ["uuid"]
    )

let update_pool_apply _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let ref = Client.Pool_update.get_by_uuid ~rpc ~session_id ~uuid in
  Client.Pool_update.pool_apply ~rpc ~session_id ~self:ref

let update_pool_clean _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let ref = Client.Pool_update.get_by_uuid ~rpc ~session_id ~uuid in
  Client.Pool_update.pool_clean ~rpc ~session_id ~self:ref

let update_destroy _printer rpc session_id params =
  let uuid = Cli_args.get "uuid" params in
  let ref = Client.Pool_update.get_by_uuid ~rpc ~session_id ~uuid in
  Client.Pool_update.destroy ~rpc ~session_id ~self:ref

let update_resync_host _printer rpc session_id params =
  let uuid = Cli_args.get "host-uuid" params in
  let host = Client.Host.get_by_uuid ~rpc ~session_id ~uuid in
  Client.Pool_update.resync_host ~rpc ~session_id ~host

let host_apply_updates _printer rpc session_id params =
  let hash = Cli_args.get "hash" params in
  ignore
    (do_host_op rpc session_id ~multiple:false
       (fun _ host ->
         let host = host.getref () in
         Client.Host.apply_updates ~rpc ~session_id ~self:host ~hash
         |> List.iter (fun l ->
             _printer (Cli_printer.PMsg (String.concat "; " l))
         )
       )
       params ["hash"]
    )

let host_enable_ssh _printer rpc session_id params =
  ignore
    (do_host_op rpc session_id
       (fun _ host ->
         let host = host.getref () in
         Client.Host.enable_ssh ~rpc ~session_id ~self:host
       )
       params []
    )

let host_disable_ssh _printer rpc session_id params =
  ignore
    (do_host_op rpc session_id
       (fun _ host ->
         let host = host.getref () in
         Client.Host.disable_ssh ~rpc ~session_id ~self:host
       )
       params []
    )

module SDN_controller = struct
  let introduce printer rpc session_id params =
    let port =
      if Cli_args.exists "tcp-port" params then
        try Int64.of_string (Cli_args.get "tcp-port" params)
        with _ -> failwith "port field should be an integer"
      else
        0L
    in
    let protocol =
      if Cli_args.exists "protocol" params then
        Record_util.sdn_controller_protocol_of_string
          (Cli_args.get "protocol" params)
      else
        `ssl
    in
    let address =
      if Cli_args.exists "address" params then
        Cli_args.get "address" params
      else
        ""
    in
    let sdn =
      Client.SDN_controller.introduce ~rpc ~session_id ~protocol ~address ~port
    in
    let uuid = Client.SDN_controller.get_uuid ~rpc ~session_id ~self:sdn in
    printer (Cli_printer.PList [uuid])

  let forget _printer rpc session_id params =
    let uuid = Cli_args.get "uuid" params in
    let ref = Client.SDN_controller.get_by_uuid ~rpc ~session_id ~uuid in
    Client.SDN_controller.forget ~rpc ~session_id ~self:ref
end

module PUSB = struct
  let scan _printer rpc session_id params =
    let host_uuid = Cli_args.get "host-uuid" params in
    let host = Client.Host.get_by_uuid ~rpc ~session_id ~uuid:host_uuid in
    Client.PUSB.scan ~rpc ~session_id ~host
end

module VUSB = struct
  let create printer rpc session_id params =
    let vM =
      Client.VM.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "vm-uuid" params)
    in
    let uSB_group =
      Client.USB_group.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "usb-group-uuid" params)
    in
    let vusb =
      Client.VUSB.create ~rpc ~session_id ~vM ~uSB_group ~other_config:[]
    in
    let uuid = Client.VUSB.get_uuid ~rpc ~session_id ~self:vusb in
    printer (Cli_printer.PList [uuid])

  let unplug _printer rpc session_id params =
    let vusb =
      Client.VUSB.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
    in
    Client.VUSB.unplug ~rpc ~session_id ~self:vusb

  let destroy _printer rpc session_id params =
    let vusb =
      Client.VUSB.get_by_uuid ~rpc ~session_id ~uuid:(Cli_args.get "uuid" params)
    in
    ignore (Client.VUSB.destroy ~rpc ~session_id ~self:vusb)
end

module Cluster = struct
  let pool_create printer rpc session_id params =
    let network_uuid = Cli_args.get "network-uuid" params in
    let cluster_stack =
      get_param params "cluster-stack"
        ~default:Constants.default_smapiv3_cluster_stack
    in
    let network =
      Client.Network.get_by_uuid ~rpc ~session_id ~uuid:network_uuid
    in
    let token_timeout =
      get_float_param params "token-timeout"
        ~default:Constants.default_token_timeout_s
    in
    let token_timeout_coefficient =
      get_float_param params "token-timeout-coefficient"
        ~default:Constants.default_token_timeout_coefficient_s
    in
    let cluster =
      Client.Cluster.pool_create ~rpc ~session_id ~network ~cluster_stack
        ~token_timeout ~token_timeout_coefficient
    in
    let uuid = Client.Cluster.get_uuid ~rpc ~session_id ~self:cluster in
    printer (Cli_printer.PList [uuid])

  let pool_force_destroy _printer rpc session_id params =
    let cluster_uuid = Cli_args.get "cluster-uuid" params in
    let cluster_ref =
      Client.Cluster.get_by_uuid ~rpc ~session_id ~uuid:cluster_uuid
    in
    Client.Cluster.pool_force_destroy ~rpc ~session_id ~self:cluster_ref

  let pool_destroy _printer rpc session_id params =
    let cluster_uuid = Cli_args.get "cluster-uuid" params in
    let cluster_ref =
      Client.Cluster.get_by_uuid ~rpc ~session_id ~uuid:cluster_uuid
    in
    Client.Cluster.pool_destroy ~rpc ~session_id ~self:cluster_ref

  let pool_resync _printer rpc session_id params =
    let cluster_uuid = Cli_args.get "cluster-uuid" params in
    let cluster_ref =
      Client.Cluster.get_by_uuid ~rpc ~session_id ~uuid:cluster_uuid
    in
    Client.Cluster.pool_resync ~rpc ~session_id ~self:cluster_ref

  let create printer rpc session_id params =
    let pif_uuid = Cli_args.get "pif-uuid" params in
    let pIF = Client.PIF.get_by_uuid ~rpc ~session_id ~uuid:pif_uuid in
    let cluster_stack =
      get_param params "cluster-stack"
        ~default:Constants.default_smapiv3_cluster_stack
    in
    let pool_auto_join = get_bool_param params "pool-auto-join" ~default:true in
    let token_timeout =
      get_float_param params "token-timeout"
        ~default:Constants.default_token_timeout_s
    in
    let token_timeout_coefficient =
      get_float_param params "token-timeout-coefficient"
        ~default:Constants.default_token_timeout_coefficient_s
    in
    let cluster =
      Client.Cluster.create ~rpc ~session_id ~pIF ~cluster_stack ~pool_auto_join
        ~token_timeout ~token_timeout_coefficient
    in
    let uuid = Client.Cluster.get_uuid ~rpc ~session_id ~self:cluster in
    printer (Cli_printer.PList [uuid])

  let destroy _printer rpc session_id params =
    let uuid = Cli_args.get "uuid" params in
    let ref = Client.Cluster.get_by_uuid ~rpc ~session_id ~uuid in
    Client.Cluster.destroy ~rpc ~session_id ~self:ref
end

module Cluster_host = struct
  let create printer rpc session_id params =
    let cluster_uuid = Cli_args.get "cluster-uuid" params in
    let host_uuid = Cli_args.get "host-uuid" params in
    let pif_uuid = Cli_args.get "pif-uuid" params in
    let cluster =
      Client.Cluster.get_by_uuid ~rpc ~session_id ~uuid:cluster_uuid
    in
    let host = Client.Host.get_by_uuid ~rpc ~session_id ~uuid:host_uuid in
    let pif = Client.PIF.get_by_uuid ~rpc ~session_id ~uuid:pif_uuid in
    let cluster_host =
      Client.Cluster_host.create ~rpc ~session_id ~cluster ~host ~pif
    in
    let uuid =
      Client.Cluster_host.get_uuid ~rpc ~session_id ~self:cluster_host
    in
    printer (Cli_printer.PList [uuid])

  let enable _printer rpc session_id params =
    let uuid = Cli_args.get "uuid" params in
    let ref = Client.Cluster_host.get_by_uuid ~rpc ~session_id ~uuid in
    Client.Cluster_host.enable ~rpc ~session_id ~self:ref

  let disable _printer rpc session_id params =
    let uuid = Cli_args.get "uuid" params in
    let ref = Client.Cluster_host.get_by_uuid ~rpc ~session_id ~uuid in
    Client.Cluster_host.disable ~rpc ~session_id ~self:ref

  let destroy _printer rpc session_id params =
    let uuid = Cli_args.get "uuid" params in
    let ref = Client.Cluster_host.get_by_uuid ~rpc ~session_id ~uuid in
    Client.Cluster_host.destroy ~rpc ~session_id ~self:ref

  let force_destroy _printer rpc session_id params =
    let uuid = Cli_args.get "uuid" params in
    let ref = Client.Cluster_host.get_by_uuid ~rpc ~session_id ~uuid in
    Client.Cluster_host.force_destroy ~rpc ~session_id ~self:ref
end

module Repository = struct
  let introduce printer rpc session_id params =
    let name_label = Cli_args.get "name-label" params in
    let name_description = get_param params "name-description" ~default:"" in
    let binary_url = Cli_args.get "binary-url" params in
    let source_url = Cli_args.get "source-url" params in
    let update = get_bool_param params "update" in
    let gpgkey_path = get_param params "gpgkey-path" ~default:"" in
    let ref =
      Client.Repository.introduce ~rpc ~session_id ~name_label ~name_description
        ~binary_url ~source_url ~update ~gpgkey_path
    in
    let uuid = Client.Repository.get_uuid ~rpc ~session_id ~self:ref in
    printer (Cli_printer.PList [uuid])

  let introduce_bundle printer rpc session_id params =
    let name_label = Cli_args.get "name-label" params in
    let name_description = get_param params "name-description" ~default:"" in
    let ref =
      Client.Repository.introduce_bundle ~rpc ~session_id ~name_label
        ~name_description
    in
    let uuid = Client.Repository.get_uuid ~rpc ~session_id ~self:ref in
    printer (Cli_printer.PList [uuid])

  let introduce_remote_pool fd printer rpc session_id params =
    let name_label = Cli_args.get "name-label" params in
    let name_description = get_param params "name-description" ~default:"" in
    let binary_url = Cli_args.get "binary-url" params in
    let certificate =
      Cli_args.get "certificate-file" params
      |> get_file_or_fail fd "certificate file"
    in
    let ref =
      Client.Repository.introduce_remote_pool ~rpc ~session_id ~name_label
        ~name_description ~binary_url ~certificate
    in
    let uuid = Client.Repository.get_uuid ~rpc ~session_id ~self:ref in
    printer (Cli_printer.PList [uuid])

  let forget _printer rpc session_id params =
    let ref =
      Client.Repository.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "uuid" params)
    in
    Client.Repository.forget ~rpc ~session_id ~self:ref

  let set_gpgkey_path _printer rpc session_id params =
    let ref =
      Client.Repository.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "uuid" params)
    in
    let gpgkey_path = Cli_args.get "gpgkey-path" params in
    Client.Repository.set_gpgkey_path ~rpc ~session_id ~self:ref
      ~value:gpgkey_path
end

module Driver_variant = struct
  let select _ rpc session_id params =
    let uuid = Cli_args.get "uuid" params in
    let self = Client.Driver_variant.get_by_uuid ~rpc ~session_id ~uuid in
    Client.Driver_variant.select ~rpc ~session_id ~self
end

module Host_driver = struct
  let select _ rpc session_id params =
    let driver_uuid = Cli_args.get "uuid" params in
    let name = Cli_args.get "variant-name" params in
    let driver =
      Client.Host_driver.get_by_uuid ~rpc ~session_id ~uuid:driver_uuid
    in
    let by_name (_, variant) = variant.API.driver_variant_name = name in
    let variants =
      List.map
        (fun self ->
          (self, Client.Driver_variant.get_record ~rpc ~session_id ~self)
        )
        (Client.Host_driver.get_variants ~rpc ~session_id ~self:driver)
    in

    match List.find_opt by_name variants with
    | None ->
        failwithfmt "%s does not identify a variant of this driver" name
    | Some (variant, _) ->
        Client.Host_driver.select ~rpc ~session_id ~self:driver ~variant

  let deselect _ rpc session_id params =
    fail_without_force params ;
    let uuid = Cli_args.get "uuid" params in
    let self = Client.Host_driver.get_by_uuid ~rpc ~session_id ~uuid in
    Client.Host_driver.deselect ~rpc ~session_id ~self

  let rescan _printer rpc session_id params =
    ignore
      (do_host_op rpc session_id ~multiple:false
         (fun _ host ->
           let host = host.getref () in
           Client.Host_driver.rescan ~rpc ~session_id ~host
         )
         params []
      )
end

module VTPM = struct
  let create printer rpc session_id params =
    let vm_uuid = Cli_args.get "vm-uuid" params in
    let vM = Client.VM.get_by_uuid ~rpc ~session_id ~uuid:vm_uuid in
    let is_unique =
      get_bool_param params "is_unique" || get_bool_param params "is-unique"
    in
    let ref = Client.VTPM.create ~rpc ~session_id ~vM ~is_unique in
    let uuid = Client.VTPM.get_uuid ~rpc ~session_id ~self:ref in
    printer (Cli_printer.PList [uuid])

  let destroy _ rpc session_id params =
    let uuid = Cli_args.get "uuid" params in
    fail_without_force params ;
    let ref = Client.VTPM.get_by_uuid ~rpc ~session_id ~uuid in
    Client.VTPM.destroy ~rpc ~session_id ~self:ref
end

module Observer = struct
  let create printer rpc session_id params =
    let name_label = Cli_args.get "name-label" params in
    let hosts =
      get_set_param params "host-uuids"
      |> List.map (fun uuid -> Client.Host.get_by_uuid ~rpc ~session_id ~uuid)
    in
    let name_description = get_param ~default:"" params "name-description" in
    let enabled = get_bool_param params "enabled" in
    let attributes = get_map_param params "attributes" in
    let endpoints =
      Cli_args.get_opt "endpoints" params
      |> Option.fold ~none:[Tracing.bugtool_name]
           ~some:(String.split_on_char ',')
    in
    let components =
      Cli_args.get_opt "components" params
      |> Option.fold ~none:[] ~some:(String.split_on_char ',')
    in
    let purpose =
      Cli_args.get_opt "purpose" params
      |> Option.fold ~none:[] ~some:(String.split_on_char ',')
    in
    let observer =
      Client.Observer.create ~rpc ~session_id ~name_label ~name_description
        ~hosts ~attributes ~endpoints ~components ~purpose ~enabled
    in
    let uuid = Client.Observer.get_uuid ~rpc ~session_id ~self:observer in
    printer (Cli_printer.PList [uuid])

  let destroy _printer rpc session_id params =
    let uuid = Cli_args.get "uuid" params in
    let self = Client.Observer.get_by_uuid ~rpc ~session_id ~uuid in
    Client.Observer.destroy ~rpc ~session_id ~self
end

module VM_group = struct
  let create printer rpc session_id params =
    let name_label = Cli_args.get "name-label" params in
    let name_description = Cli_args.get_default "name-description" params "" in
    let placement =
      Record_util.vm_placement_policy_of_string (Cli_args.get "placement" params)
    in
    let ref =
      Client.VM_group.create ~rpc ~session_id ~name_label ~name_description
        ~placement
    in
    let uuid = Client.VM_group.get_uuid ~rpc ~session_id ~self:ref in
    printer (Cli_printer.PList [uuid])

  let destroy _printer rpc session_id params =
    let ref =
      Client.VM_group.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "uuid" params)
    in
    Client.VM_group.destroy ~rpc ~session_id ~self:ref
end

module Caller = struct
  let create printer rpc session_id params =
    let user_agent = get_param params "user-agent" ~default:"" in
    let client_ip = get_param params "client-ip" ~default:"" in

    if user_agent = "" && client_ip = "" then
      failwith "Either user-agent or client-ip must be specified" ;

    let name_label = get_param params "name-label" ~default:"" in
    let name_description = get_param params "name-description" ~default:"" in
    let ref =
      Client.Caller.create ~rpc ~session_id ~name_label ~name_description
        ~user_agent ~client_ip
    in
    let uuid = Client.Caller.get_uuid ~rpc ~session_id ~self:ref in
    printer (Cli_printer.PMsg uuid)

  let destroy _printer rpc session_id params =
    let ref =
      Client.Caller.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "uuid" params)
    in
    Client.Caller.destroy ~rpc ~session_id ~self:ref

  let query_usage printer rpc session_id params =
    let uuid = Cli_args.get_opt "uuid" params in
    let group = Cli_args.get_opt "group" params in
    let result =
      match (uuid, group) with
      | Some _, Some _ ->
          failwith "Specify exactly one of uuid= or group=, not both"
      | None, None ->
          failwith "Specify exactly one of uuid= or group="
      | Some uuid, None ->
          let self = Client.Caller.get_by_uuid ~rpc ~session_id ~uuid in
          let tokens = Client.Caller.query_token_usage ~rpc ~session_id ~self in
          let call_count =
            Client.Caller.query_call_count ~rpc ~session_id ~self
          in
          [
            ("tokens", Float.to_string tokens)
          ; ("call_count", Int64.to_string call_count)
          ]
      | None, Some group ->
          let tokens =
            Client.Caller.query_group_token_usage ~rpc ~session_id ~group
          in
          let call_count =
            Client.Caller.query_group_call_count ~rpc ~session_id ~group
          in
          [
            ("tokens", Float.to_string tokens)
          ; ("call_count", Int64.to_string call_count)
          ]
    in
    printer (Cli_printer.PTable [result])

  let list_usage printer rpc session_id _params =
    let rows = Client.Caller.query_all_usage ~rpc ~session_id in
    let headers = ["uuid"; "name-label"; "tokens"; "calls"] in
    let table =
      List.map
        (fun row ->
          try List.combine headers row
          with Invalid_argument _ ->
            (* Defensive: server schema mismatch *)
            List.mapi (fun i v -> (string_of_int i, v)) row
        )
        rows
    in
    printer (Cli_printer.PTable table)
end

module Rate_limit = struct
  let create printer rpc session_id params =
    let name_label = get_param params "name-label" ~default:"" in
    let name_description = get_param params "name-description" ~default:"" in
    let burst_size = float_of_string (Cli_args.get "burst-size" params) in
    let fill_rate = float_of_string (Cli_args.get "fill-rate" params) in
    let ref =
      Client.Rate_limit.create ~rpc ~session_id ~name_label ~name_description
        ~burst_size ~fill_rate
    in
    ( match Cli_args.get_opt "caller-uuids" params with
    | None | Some "" ->
        ()
    | Some uuids ->
        String.split_on_char ',' uuids
        |> List.map String.trim
        |> List.iter (fun uuid ->
            let caller = Client.Caller.get_by_uuid ~rpc ~session_id ~uuid in
            Client.Rate_limit.add_caller ~rpc ~session_id ~self:ref ~caller
        )
    ) ;
    let uuid = Client.Rate_limit.get_uuid ~rpc ~session_id ~self:ref in
    printer (Cli_printer.PMsg uuid)

  let destroy _printer rpc session_id params =
    let ref =
      Client.Rate_limit.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "uuid" params)
    in
    Client.Rate_limit.destroy ~rpc ~session_id ~self:ref

  let add_caller _printer rpc session_id params =
    let self =
      Client.Rate_limit.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "uuid" params)
    in
    let caller =
      Client.Caller.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "caller-uuid" params)
    in
    Client.Rate_limit.add_caller ~rpc ~session_id ~self ~caller

  let remove_caller _printer rpc session_id params =
    let self =
      Client.Rate_limit.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "uuid" params)
    in
    let caller =
      Client.Caller.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "caller-uuid" params)
    in
    Client.Rate_limit.remove_caller ~rpc ~session_id ~self ~caller

  let set_burst_size _printer rpc session_id params =
    let self =
      Client.Rate_limit.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "uuid" params)
    in
    let value = float_of_string (Cli_args.get "value" params) in
    Client.Rate_limit.set_burst_size ~rpc ~session_id ~self ~value

  let set_fill_rate _printer rpc session_id params =
    let self =
      Client.Rate_limit.get_by_uuid ~rpc ~session_id
        ~uuid:(Cli_args.get "uuid" params)
    in
    let value = float_of_string (Cli_args.get "value" params) in
    Client.Rate_limit.set_fill_rate ~rpc ~session_id ~self ~value
end
