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

open Test_common

let tag = 3702L

(* A VLAN with [tag] on a physical PIF of the local host, whose network has
   [bridge] *)
let make_local_vlan ~__context ?(bridge = "xenbr0") ?(management = false) () =
  let host = Helpers.get_localhost ~__context in
  let network = make_network ~__context ~bridge () in
  let tagged_PIF = make_pif ~__context ~network ~host ~device:"eth0" () in
  let vlan_network = make_network ~__context ~bridge:"xapi1" () in
  let untagged_PIF =
    make_pif ~__context ~network:vlan_network ~host ~device:"eth0" ~vLAN:tag
      ~physical:false ~management ~ip_configuration_mode:`Static
      ~iP:"192.168.16.32" ~netmask:"255.255.248.0" ()
  in
  make_vlan ~__context ~tagged_PIF ~untagged_PIF ~tag ()

let vlans = Alcotest.list (Alcotest_comparators.ref ())

let test_matches_vlan_with_listed_bridge () =
  let __context = make_test_database () in
  let vlan = make_local_vlan ~__context () in
  Alcotest.check vlans "VLAN whose bridge is in the given list" [vlan]
    (Xapi_pool.find_cluster_vlans ~__context ~tag ~bridges:["xenbr0"; "xenbr1"])

let test_other_tag () =
  let __context = make_test_database () in
  let (_ : API.ref_VLAN) = make_local_vlan ~__context () in
  Alcotest.check vlans "VLAN with another tag" []
    (Xapi_pool.find_cluster_vlans ~__context ~tag:994L ~bridges:["xenbr0"])

let test_other_nic () =
  let __context = make_test_database () in
  let (_ : API.ref_VLAN) = make_local_vlan ~__context () in
  Alcotest.check vlans "VLAN on a NIC outside the pool's cluster PIF" []
    (Xapi_pool.find_cluster_vlans ~__context ~tag ~bridges:["xenbr2"])

let test_management_vlan () =
  let __context = make_test_database () in
  let (_ : API.ref_VLAN) = make_local_vlan ~__context ~management:true () in
  Alcotest.check vlans "management VLAN" []
    (Xapi_pool.find_cluster_vlans ~__context ~tag ~bridges:["xenbr0"])

let test_nic_without_position () =
  let __context = make_test_database () in
  let (_ : API.ref_VLAN) = make_local_vlan ~__context ~bridge:"custombr" () in
  Alcotest.check vlans "VLAN on a NIC whose bridge is not xenbrN" []
    (Xapi_pool.find_cluster_vlans ~__context ~tag ~bridges:["custombr"])

let test_vif_on_vlan_network () =
  let __context = make_test_database () in
  let vlan = make_local_vlan ~__context () in
  let network =
    Db.PIF.get_network ~__context
      ~self:(Db.VLAN.get_untagged_PIF ~__context ~self:vlan)
  in
  let vM = make_vm ~__context () in
  let (_ : API.ref_VIF) = make_vif ~__context ~vM ~network () in
  Alcotest.(check bool)
    "VIF on the VLAN network" true
    (Xapi_pool.has_vifs_on_vlan_network ~__context ~vlan)

let test_no_vif_on_vlan_network () =
  let __context = make_test_database () in
  let vlan = make_local_vlan ~__context () in
  Alcotest.(check bool)
    "no VIF on the VLAN network" false
    (Xapi_pool.has_vifs_on_vlan_network ~__context ~vlan)

let test_vif_on_other_network () =
  let __context = make_test_database () in
  let vlan = make_local_vlan ~__context () in
  let network = make_network ~__context ~bridge:"xapi5" () in
  let vM = make_vm ~__context () in
  let (_ : API.ref_VIF) = make_vif ~__context ~vM ~network () in
  Alcotest.(check bool)
    "VIF on another network" false
    (Xapi_pool.has_vifs_on_vlan_network ~__context ~vlan)

let test =
  [
    ( "Matches VLAN whose bridge is listed"
    , `Quick
    , test_matches_vlan_with_listed_bridge
    )
  ; ("Ignores other tag", `Quick, test_other_tag)
  ; ("Ignores other NIC", `Quick, test_other_nic)
  ; ("Ignores management VLAN", `Quick, test_management_vlan)
  ; ("Ignores NIC without position", `Quick, test_nic_without_position)
  ; ("Detects VIF on the VLAN network", `Quick, test_vif_on_vlan_network)
  ; ("Ignores VLAN network without VIF", `Quick, test_no_vif_on_vlan_network)
  ; ("Ignores VIF on another network", `Quick, test_vif_on_other_network)
  ]
