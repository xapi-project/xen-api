open Alcotest
open System_status_helpers

let time = Clock.Date.of_iso8601 "2026-11-10T16:35:18Z"

let uuid = "0b2b1a2e-7a4c-4b1e-9e55-3c5d8a7f6e21"

let outputs = Output.[Tar; TarBz2; Zip]

let make_filename ~hostname ~output =
  let host = host_identifier ~other_hostnames:[] ~hostname ~uuid in
  make_filename ~time ~host ~output

let filename () =
  check string __LOC__ "system_status-20261110T163518Z-host1.tar"
    (make_filename ~hostname:"host1" ~output:Output.Tar) ;
  check string __LOC__ "system_status-20261110T163518Z-host1.tar.bz2"
    (make_filename ~hostname:"host1" ~output:Output.TarBz2) ;
  check string __LOC__ "system_status-20261110T163518Z-host1.zip"
    (make_filename ~hostname:"host1" ~output:Output.Zip) ;
  check string __LOC__
    ("system_status-20261110T163518Z-" ^ uuid ^ ".tar")
    (make_filename ~hostname:"host_1" ~output:Output.Tar)

(* Every name that xapi gives to a system status report must be accepted by
   the xe client *)
let accepted_by_xe () =
  let hostnames =
    [
      "host1"
    ; "host-1.example.com"
    ; ""
    ; "-host1"
    ; "host_1"
    ; "h\195\180te"
    ; "host/1"
    ; String.make 65 'a'
    ]
  in
  List.iter
    (fun hostname ->
      List.iter
        (fun output ->
          let name = make_filename ~hostname ~output in
          check bool name true
            (Cli_protocol.is_server_filename_accepted
               ~command:"host-get-system-status" name
            )
        )
        outputs
    )
    hostnames

let shared_hostname () =
  let other_hostnames = ["host1"; "host2"] in
  let identifier hostname = host_identifier ~other_hostnames ~hostname ~uuid in
  check string "shared" uuid (identifier "host1") ;
  check string "not shared" "host3" (identifier "host3")

let tests =
  [
    test_case "filename" `Quick filename
  ; test_case "accepted by xe" `Quick accepted_by_xe
  ; test_case "shared host name" `Quick shared_hostname
  ]

let () = run __MODULE__ [(__MODULE__, tests)]
