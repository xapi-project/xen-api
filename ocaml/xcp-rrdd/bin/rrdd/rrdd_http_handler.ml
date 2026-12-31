module D = Debug.Make (struct let name = "rrdd_http_handler" end)

open D
open Rrdd_shared

type uuids_filter = All | Zero | Only of string list

let with_lock = Xapi_stdext_threads.Threadext.Mutex.execute

let content_hdr_of_mime mime =
  Printf.sprintf "%s: %s" Http.Hdr.content_type mime

let mime_json = "application/json"

let content_json = content_hdr_of_mime mime_json

let mime_xml = "text/xml"

let content_xml = content_hdr_of_mime mime_xml

let client_prefers_json req =
  let module Accept = Http.Accept in
  let ( let* ) = Option.bind in
  let map_head f lst = Xapi_stdext_std.Listext.List.head lst |> Option.map f in
  let prefers_json =
    let* accept = req.Http.Request.accept in
    let* accepted =
      try Some (Accept.of_string accept) with Accept.Parse_failure _ -> None
    in
    Accept.preferred ~from:[mime_json; mime_xml] accepted
    |> map_head (fun x -> String.equal x mime_json)
  in
  Option.value
    ~default:(List.mem_assoc "json" req.Http.Request.query)
    prefers_json

let content_type json =
  if json then
    content_json
  else
    content_xml

let rrd_handler (req : Http.Request.t) (s : Unix.file_descr) = function
  | None ->
      Http_svr.headers s (Http.http_404_missing ())
  | Some rrd ->
      let json = client_prefers_json req in
      let headers =
        List.concat
          [
            Http.http_200_ok ~version:"1.0" ~keep_alive:false ()
          ; [content_type json; "Access-Control-Allow-Origin: *"]
          ]
      in
      Http_svr.headers s headers ; Rrd_unix.to_fd ~json rrd s

(* A handler for unarchiving RRDs. Only called on pool master. *)
let unarchive_rrd_handler (req : Http.Request.t) (s : Unix.file_descr) _ =
  debug "unarchive_rrd_handler: start" ;
  let unarchive () =
    let ( let* ) = Option.bind in
    let* uuid = List.assoc_opt "uuid" req.Http.Request.query in
    let path = Rrdd_libs.Constants.rrd_location ^ "/" ^ uuid in
    rrd_of_gzip path
  in
  rrd_handler req s (unarchive ())

(* A handler for putting a VM's RRD data into the Http response. *)
let get_vm_rrd_handler (req : Http.Request.t) (s : Unix.file_descr) _ =
  let get () =
    let ( let* ) = Option.bind in
    let* vm_uuid = List.assoc_opt "uuid" req.Http.Request.query in
    (* The monitor thread updates RRDs in place: copy while holding the lock *)
    with_lock mutex (fun () ->
        Hashtbl.find_opt vm_rrds vm_uuid
        |> Option.map (fun rrdi -> Rrd.copy_rrd rrdi.rrd)
    )
  in
  rrd_handler req s (get ())

(* A handler for putting the host's RRD data into the Http response. *)
let get_host_rrd_handler (req : Http.Request.t) (s : Unix.file_descr) _ =
  let rrd =
    with_lock mutex (fun _ ->
        debug "Received request for Host RRD." ;
        Rrd.copy_rrd
          ( match !host_rrd with
          | Some rrdi ->
              rrdi.rrd
          | None ->
              failwith "No host RRD available!"
          )
    )
  in
  rrd_handler req s (Some rrd)

(* A handler for putting the SR's RRD data into the Http response. *)
let get_sr_rrd_handler (req : Http.Request.t) (s : Unix.file_descr) _ =
  debug "get_sr_rrd_handler: start" ;
  let query = req.Http.Request.query in
  let sr_uuid = List.assoc "uuid" query in
  let rrd =
    with_lock mutex (fun () ->
        let rrdi =
          match Hashtbl.find_opt sr_rrds sr_uuid with
          | Some x ->
              x
          | None ->
              failwith "No SR RRD available!"
        in
        Rrd.copy_rrd rrdi.rrd
    )
  in
  rrd_handler req s (Some rrd)

(* Lets one rrd_updates request at a time extract and serialise, without
   holding [mutex] during serialisation. Concurrent serialisations would
   interleave on the runtime lock and finish together, which keeps periodic
   pollers in step, and each would hold its own large intermediate heap.
   Always taken before [mutex], never while holding it. *)
let rrd_updates_m = Mutex.create ()

(* Get an XML/JSON document (as a string) representing the updates since the
   specified start time. Only the extraction of values needs the lock;
   serialising them dominates the cost and is done after releasing it. *)
let get_host_stats ?(json = false) ~(start : int64) ~(interval : int64)
    ~(cfopt : Rrd.cf_type option) ~(is_host : string) ~(vm_uuids : uuids_filter)
    ~(sr_uuids : uuids_filter) () =
  with_lock rrd_updates_m @@ fun () ->
  with_lock mutex (fun () ->
      let apply_uuids_filter filter seq =
        match filter with
        | All ->
            seq
        | Zero ->
            Seq.empty
        | Only uuids ->
            Seq.filter (fun (k, _) -> List.mem k uuids) seq
      in
      let prefixandrrds =
        let vm_rrds = Hashtbl.to_seq vm_rrds in
        let sr_rrds = Hashtbl.to_seq sr_rrds in
        let host_rrds =
          if is_host = "true" then
            match !host_rrd with
            | None ->
                []
            | Some rrdi ->
                [
                  ( "host:" ^ Inventory.lookup Inventory._installation_uuid ^ ":"
                  , rrdi.rrd
                  )
                ]
          else
            []
        in
        let vmsandrrds = apply_uuids_filter vm_uuids vm_rrds in
        let vm_rrds_altered =
          Seq.map (fun (k, v) -> ("vm:" ^ k ^ ":", v.rrd)) vmsandrrds
        in
        let srsandrrds = apply_uuids_filter sr_uuids sr_rrds in
        let sr_rrds_altered =
          Seq.map (fun (k, v) -> ("sr:" ^ k ^ ":", v.rrd)) srsandrrds
        in
        List.(concat [host_rrds; of_seq vm_rrds_altered; of_seq sr_rrds_altered])
      in
      Rrd_updates.create_multi prefixandrrds start interval cfopt
  )
  |> Rrd_updates.to_string ~json

(* Filter UUID of XAPI objet. If no object is passed in the query it returns EMPTY,
*)
(* Writes XML/JSON representing the updates since the specified start time to
   the file descriptor that corresponds to the client HTTP connection. *)
let get_rrd_updates_handler (req : Http.Request.t) (s : Unix.file_descr) _ =
  let query = req.Http.Request.query in
  let start = Int64.of_string (List.assoc "start" query) in
  let cfopt =
    try Some (Rrd.cf_type_of_string (List.assoc "cf" query)) with _ -> None
  in
  let interval =
    try Int64.of_string (List.assoc "interval" query) with _ -> 0L
  in
  let uuids_filter_of key query ~default =
    match
      List.filter_map
        (fun (k, v) ->
          if k = key then
            Some v
          else
            None
        )
        query
    with
    | [] ->
        default
    | uuids ->
        Only uuids
  in
  let is_host = Option.value (List.assoc_opt "host" query) ~default:"none" in
  let vm_uuids = uuids_filter_of "vm_uuid" query ~default:All in
  let sr_uuids = uuids_filter_of "sr_uuid" query ~default:Zero in
  let json = client_prefers_json req in
  let reply =
    get_host_stats ~json ~start ~interval ~cfopt ~is_host ~vm_uuids ~sr_uuids ()
  in
  let keep_alive = not req.Http.Request.close in
  let keep_alive_header =
    match req.Http.Request.keep_alive_timeout with
    | Some timeout when keep_alive ->
        [Printf.sprintf "Keep-Alive: timeout=%d" timeout]
    | _ ->
        []
  in
  let headers =
    List.concat
      [
        Http.http_200_ok_with_content
          (Int64.of_int (String.length reply))
          ~version:"1.1" ~keep_alive ()
      ; keep_alive_header
      ; [
          content_type json
        ; "Access-Control-Allow-Origin: *"
        ; "Access-Control-Allow-Headers: X-Requested-With"
        ]
      ]
  in
  Http_svr.headers s headers ;
  Unix.write s (Bytes.unsafe_of_string reply) 0 (String.length reply) |> ignore

(* Reads RRD information sent from the client over HTTP through the file
   descriptor. The handler either archives the data, or updates the relevant
   field in the memory. If archiving, it is guaranteed by rrdd_proxy to be
   called on the master, and that the uuid represents a VM, not a host. *)
let put_rrd_handler (req : Http.Request.t) (s : Unix.file_descr) _ =
  let query = req.Http.Request.query in
  let uuid = List.assoc "uuid" query in
  let is_host = bool_of_string (List.assoc "is_host" query) in
  (* Tell the client that we are ready to receive the data. *)
  Http_svr.headers s (Http.http_200_ok ()) ;
  let rrd = rrd_of_fd s in
  (* By now, we know that the data represents a valid RRD. *)
  if List.mem_assoc "archive" query then (
    debug "Receiving RRD on the master for archiving, type=%s."
      ( if is_host then
          "Host"
        else
          "VM uuid=" ^ uuid
      ) ;
    archive_rrd_internal ~uuid ~rrd ()
  ) else (
    debug "Receiving RRD for resident VM uuid=%s. Replacing in hashtable." uuid ;
    let domid = int_of_string (List.assoc "domid" query) in
    with_lock mutex (fun _ ->
        Hashtbl.replace vm_rrds uuid {rrd; dss= Rrd.StringMap.empty; domid}
    )
  )
