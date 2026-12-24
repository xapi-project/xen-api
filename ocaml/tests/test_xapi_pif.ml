(*
 * Copyright (C) Cloud Software Group, Inc.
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

let interfaces = ["eth0"; "eth1"; "xenbr0"; "bond0"; "lo"]

let physical = ["eth0"; "eth1"]

let is_physical_nic device =
  Xapi_pif.is_physical_nic ~interfaces
    ~is_physical:(fun name -> List.mem name physical)
    device

let test_physical_nic () =
  Alcotest.(check bool) "physical NIC is accepted" true (is_physical_nic "eth0")

let test_missing_device () =
  Alcotest.(check bool)
    "device absent from the NIC list is rejected" false (is_physical_nic "eth2")

let test_virtual_interface () =
  Alcotest.(check bool)
    "bridge listed by networkd is rejected" false (is_physical_nic "xenbr0") ;
  Alcotest.(check bool)
    "bond listed by networkd is rejected" false (is_physical_nic "bond0")

let test =
  [
    ("test_physical_nic", `Quick, test_physical_nic)
  ; ("test_missing_device", `Quick, test_missing_device)
  ; ("test_virtual_interface", `Quick, test_virtual_interface)
  ]
