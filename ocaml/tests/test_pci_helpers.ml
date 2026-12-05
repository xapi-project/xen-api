(*
 * Copyright (C) Citrix Systems Inc.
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

(* This test generates a lot of print which will now be output to a separate file *)

let test_print_host_pcis () =
  try
    print_string "===== Host PCIs =====\n\n" ;
    let pcis = Xapi_pci_helpers.get_host_pcis () in
    Alcotest.(check unit)
      "test_pci_helpers" ()
      (List.iter
         Xapi_pci_helpers.(
           fun p ->
             let x_to_str = Printf.sprintf "%04x" in
             Printf.printf "%s "
               (String.concat " "
                  [
                    p.address
                  ; x_to_str p.vendor.id
                  ; p.vendor.name
                  ; x_to_str p.device.id
                  ; p.device.name
                  ; x_to_str p.pci_class.id
                  ; p.pci_class.name
                  ]
               ) ;
             List.iter (fun s -> print_string (s ^ ", ")) p.related ;
             print_newline ()
         )
         pcis
      )
  with e -> Alcotest.fail (Printexc.to_string e)

(* Both updates read the PCI rows before either creates one: each reads the
   devices after the rows, and waits there for the other, for up to a second.
   With the mutex the second cannot get that far while the first waits, so the
   first goes on alone after the second; without it both see no row and both
   create one.
   Planted fault: update_pcis_using does not take update_pcis_m. *)
let test_two_update_pcis_at_once_create_one_pci_row_per_device () =
  let module T = Test_common in
  let __context = T.make_test_database () in
  let property id name = Xapi_pci_helpers.{id; name} in
  let device =
    Xapi_pci_helpers.
      {
        address= "0000:3b:00.0"
      ; vendor= property 0x10de "vendor"
      ; device= property 0x20b0 "device"
      ; pci_class= property 0x0302 "3D controller"
      ; subsystem_vendor= None
      ; subsystem_device= None
      ; related= []
      ; driver_name= None
      }
  in
  let arrived = Atomic.make 0 in
  let read_pcis () =
    Atomic.incr arrived ;
    let rec wait n =
      if Atomic.get arrived < 2 && n > 0 then (
        Thread.delay 0.01 ;
        wait (n - 1)
      )
    in
    wait 100 ; [device]
  in
  let failure = Atomic.make None in
  let update () =
    try Xapi_pci.update_pcis_using ~read_pcis ~__context
    with e -> Atomic.set failure (Some (Printexc.to_string e))
  in
  let threads = List.init 2 (fun _ -> Thread.create update ()) in
  List.iter Thread.join threads ;
  Alcotest.(check (option string)) "no update failed" None (Atomic.get failure) ;
  Alcotest.(check int)
    "one row for the device" 1
    (List.length
       (List.filter
          (fun self ->
            String.equal
              (Db.PCI.get_pci_id ~__context ~self)
              device.Xapi_pci_helpers.address
          )
          (Db.PCI.get_all ~__context)
       )
    )

let test =
  [
    ("test_print_host_pcis", `Quick, test_print_host_pcis)
  ; ( "two update_pcis at once create one PCI row per device"
    , `Quick
    , test_two_update_pcis_at_once_create_one_pci_row_per_device
    )
  ]
