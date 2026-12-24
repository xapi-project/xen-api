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
module D = Debug.Make (struct let name = "xapi" end)

open D

module L = Debug.Make (struct let name = "license" end)

open Xapi_database.Db_filter_types
module Listext = Xapi_stdext_std.Listext.List
module Date = Clock.Date
open Network

let get_device_pci ~__context ~host ~device =
  let dbg = Context.string_of_task __context in
  let pci_bus_path = Net.Interface.get_pci_bus_path dbg device in
  let expr =
    And
      ( Eq (Field "pci_id", Literal pci_bus_path)
      , Eq (Field "host", Literal (Ref.string_of host))
      )
  in
  match Db.PCI.get_refs_where ~__context ~expr with
  | pci :: _ ->
      pci
  | _ ->
      Ref.null

let bridge_naming_convention (device : string) (pos_opt : int option) =
  match pos_opt with
  | Some index ->
      "xenbr" ^ string_of_int index
  | None ->
      "br" ^ device

type tables = {
    device_to_position_table: (string * int) list
  ; device_to_mac_table: (string * string) list
  ; pif_to_device_table: (API.ref_PIF * string) list
}

let get_physical_pif_device ~__context ~interface_tables ~pif_rec =
  let dbg = Context.string_of_task __context in
  let find_name_by_position position original_name =
    match
      List.find_map
        (fun (name, pos) ->
          if pos = position then
            Some name
          else
            None
        )
        interface_tables.device_to_position_table
    with
    | Some name ->
        if name <> original_name then
          info "PIF: device name changed from %s to %s" original_name name ;
        name
    | None -> (
        (* This clause should be unlikely to happen, if enter this, check the if
           we can get mac from networkd. If yes there may be a bug *)
        warn "PIF %s: no device found for position %d" original_name position ;
        try
          let mac = Net.Interface.get_mac dbg original_name in
          error
            "PIF %s: no device found for position %d, but get MAC address %s , \
             there may be a bug in networkd sorting."
            original_name position mac ;
          original_name
        with _ -> original_name
      )
  in
  if pif_rec.API.pIF_physical then (
    match Xapi_pif_helpers.get_pif_position ~__context ~pif_rec with
    | Some position ->
        find_name_by_position position pif_rec.API.pIF_device
    | None ->
        info "PIF %s: no position found for this device" pif_rec.API.pIF_device ;
        pif_rec.API.pIF_device
  ) else
    pif_rec.API.pIF_device

(* For different pif types, get the proper device name
   - Physical: maybe change, need to lookup device_to_position_table
   - VLAN_untagged: get the underlying physical PIF device
   - Network_sriov_logical: get the underlying physical PIF device
   - Tunnel_access: tunnel<N>, no need to change
   - Bond_master: bond<N>, no need to change
*)
let get_pif_device ~__context ~interface_tables ~pif_rec =
  match Xapi_pif_helpers.get_pif_topo ~__context ~pif_rec with
  | VLAN_untagged _ :: Network_sriov_logical _ :: Physical pif :: _
  | VLAN_untagged _ :: Physical pif :: _
  | Network_sriov_logical _ :: Physical pif :: _
  | Physical pif :: _ ->
      get_physical_pif_device ~__context ~interface_tables ~pif_rec:pif
  | _ ->
      pif_rec.API.pIF_device

let is_physical_nic ~interfaces ~is_physical device =
  List.mem device interfaces && is_physical device

let physical_nic_exists ~__context device =
  let dbg = Context.string_of_task __context in
  is_physical_nic
    ~interfaces:(Net.Interface.get_all dbg ())
    ~is_physical:(Net.Interface.is_physical dbg)
    device

let make_tables ~__context ~host =
  let dbg = Context.string_of_task __context in
  let device_to_position_table = Net.Interface.get_interface_positions dbg () in
  let device_to_mac_table =
    List.filter_map
      (fun name ->
        if Net.Interface.is_physical dbg name then
          Some (name, Net.Interface.get_mac dbg name)
        else
          None
      )
      (Net.Interface.get_all dbg ())
  in
  (* Get all PIFs on this host *)
  let pif_to_device_table =
    Db.PIF.get_records_where ~__context
      ~expr:
        (And
           ( Eq (Field "host", Literal (Ref.string_of host))
           , Eq (Field "physical", Literal "true")
           )
        )
    |> List.map (fun (pref, prec) -> (pref, prec.API.pIF_device))
  in
  debug "tables: device_to_position_table = %s"
    (String.concat "; "
       (List.map
          (fun (d, p) -> d ^ ":" ^ string_of_int p)
          device_to_position_table
       )
    ) ;
  debug "tables: device_to_mac_table = %s"
    (String.concat "; "
       (List.map (fun (d, m) -> d ^ ":" ^ m) device_to_mac_table)
    ) ;
  debug "tables: pif_to_device_table = %s"
    (String.concat "; " (List.map snd pif_to_device_table)) ;
  {device_to_position_table; device_to_mac_table; pif_to_device_table}

let refresh_internal ~__context ~interface_tables ~self =
  let dbg = Context.string_of_task __context in
  let pif = Db.PIF.get_record ~__context ~self in
  let network =
    if Db.is_valid_ref __context pif.API.pIF_bond_slave_of then
      let master =
        Db.Bond.get_master ~__context ~self:pif.API.pIF_bond_slave_of
      in
      Db.PIF.get_network ~__context ~self:master
    else
      pif.API.pIF_network
  in
  let bridge = Db.Network.get_bridge ~__context ~self:network in
  (* Pif device name maybe change. Look up device_to_position table to get the
     new device name. *)
  let pif_device_name =
    get_pif_device ~__context ~interface_tables ~pif_rec:pif
  in
  (* Update the specified PIF field in the database, if
   * and only if a corresponding value can be read from
   * the underlying network device and if that value is
   * different from the current field value.
   *)
  let maybe_update_database field_name db_value set_field get_value print_value
      =
    Option.iter
      (fun value ->
        if value <> db_value then (
          debug "PIF %s %s <- %s" (Ref.string_of self) field_name
            (print_value value) ;
          set_field ~__context ~self ~value
        )
      )
      (try Some (get_value ()) with _ -> None)
  in
  maybe_update_database "device" pif.API.pIF_device Db.PIF.set_device
    (fun () -> pif_device_name)
    Fun.id ;
  if pif.API.pIF_physical then (
    maybe_update_database "MAC" pif.API.pIF_MAC Db.PIF.set_MAC
      (fun () -> Net.Interface.get_mac dbg pif_device_name)
      Fun.id ;
    maybe_update_database "capabilities" pif.API.pIF_capabilities
      Db.PIF.set_capabilities
      (fun () -> Net.Interface.get_capabilities dbg pif_device_name)
      (String.concat "; ")
  ) ;
  if pif.API.pIF_physical || pif.API.pIF_currently_attached then (
    maybe_update_database "PCI" pif.API.pIF_PCI Db.PIF.set_PCI
      (fun () ->
        get_device_pci ~__context ~host:pif.API.pIF_host ~device:pif_device_name
      )
      Ref.string_of ;
    maybe_update_database "MTU" pif.API.pIF_MTU Db.PIF.set_MTU
      (fun () -> Int64.of_int (Net.Interface.get_mtu dbg bridge))
      Int64.to_string
  )

let refresh_all ~__context ~host =
  let localhost = Helpers.get_localhost ~__context in
  if not (host = localhost) then
    Helpers.internal_error "refresh_all: Host mismatch, expected %s but got %s"
      (Ref.string_of host) (Ref.string_of localhost) ;
  let pifs =
    Db.PIF.get_refs_where ~__context
      ~expr:(Eq (Field "host", Literal (Ref.string_of host)))
  in
  let interface_tables = make_tables ~__context ~host in
  List.iter
    (fun self -> refresh_internal ~__context ~interface_tables ~self)
    pifs

let read_bridges_from_inventory () =
  try
    String.split_on_char ' '
      (Xapi_inventory.lookup Xapi_inventory._current_interfaces)
  with _ -> []

(* Ensure the PIF is not a bond slave. *)
let assert_not_bond_slave_of ~__context ~self =
  if Db.PIF.get_bond_slave_of ~__context ~self <> Ref.null then
    raise
      (Api_errors.Server_error
         (Api_errors.cannot_plug_bond_slave, [Ref.string_of self])
      )

(* Ensure the PIF has valid IPv4 configuration mode. *)
let assert_valid_ip_configuration ~__context ~self =
  if Db.PIF.get_ip_configuration_mode ~__context ~self = `None then
    raise
      (Api_errors.Server_error
         (Api_errors.pif_has_no_network_configuration, [Ref.string_of self])
      )

(* Ensure the PIF has valid IPv6 configuration mode. *)
let assert_valid_ipv6_configuration ~__context ~self =
  if Db.PIF.get_ipv6_configuration_mode ~__context ~self = `None then
    raise
      (Api_errors.Server_error
         (Api_errors.pif_has_no_v6_network_configuration, [Ref.string_of self])
      )

let assert_usable_for_management ~__context ~primary_address_type ~self =
  assert_not_bond_slave_of ~__context ~self ;
  if primary_address_type = `IPv4 then
    assert_valid_ip_configuration ~__context ~self
  else if primary_address_type = `IPv6 then
    assert_valid_ipv6_configuration ~__context ~self
  else
    ()

let assert_not_in_bond ~__context ~self =
  (* Prevent bond slaves interfaces *)
  let bond = Db.PIF.get_bond_slave_of ~__context ~self in
  if
    try
      ignore (Db.Bond.get_uuid ~__context ~self:bond) ;
      true
    with _ -> false
  then
    raise
      (Api_errors.Server_error
         (Api_errors.pif_already_bonded, [Ref.string_of self])
      ) ;
  (* Disallow for bond masters *)
  if Db.PIF.get_bond_master_of ~__context ~self <> [] then
    raise
      (Api_errors.Server_error
         (Api_errors.pif_already_bonded, [Ref.string_of self])
      )

let assert_no_vlans ~__context ~self =
  (* Disallow if this is a base interface of any existing VLAN *)
  Xapi_pif_helpers.assert_not_vlan_slave ~__context ~self ;
  (* Disallow if this is a derived interface of a VLAN *)
  if
    Db.PIF.get_VLAN ~__context ~self <> -1L
    && not (Xapi_fist.allow_forget_of_vlan_pif ())
  then
    raise
      (Api_errors.Server_error
         (Api_errors.pif_vlan_still_exists, [Ref.string_of self])
      )

let assert_no_tunnels ~__context ~self =
  (* Disallow if this is a transport interface of any existing tunnel *)
  let tunnels = Db.PIF.get_tunnel_transport_PIF_of ~__context ~self in
  debug "PIF %s assert_no_tunnels = [ %s ]"
    (Db.PIF.get_uuid ~__context ~self)
    (String.concat "; " (List.map Ref.string_of tunnels)) ;
  if tunnels <> [] then (
    debug "PIF has associated tunnels: [ %s ]"
      (String.concat "; "
         (List.map (fun self -> Db.Tunnel.get_uuid ~__context ~self) tunnels)
      ) ;
    raise
      (Api_errors.Server_error
         (Api_errors.pif_tunnel_still_exists, [Ref.string_of self])
      )
  ) ;
  (* Disallow if this is an access interface of a tunnel *)
  if Db.PIF.get_tunnel_access_PIF_of ~__context ~self <> [] then
    raise
      (Api_errors.Server_error
         (Api_errors.pif_tunnel_still_exists, [Ref.string_of self])
      )

let assert_not_management_pif ~__context ~self =
  if Db.PIF.get_management ~__context ~self then
    raise
      (Api_errors.Server_error
         (Api_errors.pif_is_management_iface, [Ref.string_of self])
      )

let assert_not_slave_management_pif ~__context ~self =
  if
    true
    && Pool_role.is_slave ()
    && Db.PIF.get_currently_attached ~__context ~self
    && Db.PIF.get_management ~__context ~self
  then
    raise
      (Api_errors.Server_error
         (Api_errors.pif_is_management_iface, [Ref.string_of self])
      )

let assert_no_protection_enabled ~__context ~self =
  (* If HA or redo-log is enabled and PIF is attached
     	 * then refuse to reconfigure the interface at all *)
  if Db.PIF.get_currently_attached ~__context ~self then
    let pool = Helpers.get_pool ~__context in
    if Db.Pool.get_ha_enabled ~__context ~self:pool then
      raise (Api_errors.Server_error (Api_errors.ha_is_enabled, []))
    else if Db.Pool.get_redo_log_enabled ~__context ~self:pool then
      raise (Api_errors.Server_error (Api_errors.redo_log_is_enabled, []))

let assert_no_sriov ~__context ~self =
  let pif_rec = Db.PIF.get_record ~__context ~self in
  let topo = Xapi_pif_helpers.get_pif_topo ~__context ~pif_rec in
  match (topo, pif_rec.API.pIF_sriov_physical_PIF_of) with
  | Network_sriov_logical _ :: _, _ ->
      raise
        Api_errors.(
          Server_error (cannot_forget_sriov_logical, [Ref.string_of self])
        )
  | Physical _ :: _, _ :: _ ->
      raise
        Api_errors.(Server_error (pif_sriov_still_exists, [Ref.string_of self]))
  | _ ->
      ()

let abort_if_network_attached_to_protected_vms ~__context ~self =
  (* Abort a PIF.unplug if the Network
     	 * has VIFs connected to protected VMs *)
  let pool = Helpers.get_pool ~__context in
  if
    Db.Pool.get_ha_enabled ~__context ~self:pool
    && not (Db.Pool.get_ha_allow_overcommit ~__context ~self:pool)
  then
    let net = Db.PIF.get_network ~__context ~self in
    let vifs = Db.Network.get_VIFs ~__context ~self:net in
    let vms = List.map (fun vif -> Db.VIF.get_VM ~__context ~self:vif) vifs in
    List.iter
      (fun vm ->
        if Helpers.is_xha_protected ~__context ~self:vm then (
          let vm = Ref.string_of vm in
          let pif = Ref.string_of self in
          let net = Ref.string_of net in
          info
            "The protected VM %s must remain agile and blocked the operation. \
             PIF %s must be plugged this. This happened because network %s is \
             used by both the VM and the PIF"
            vm pif net ;
          raise
            Api_errors.(
              Server_error (ha_constraint_violation_network_not_shared, [net])
            )
        )
      )
      vms

let assert_no_other_local_pifs ~__context ~host ~network =
  let other_pifs =
    Db.PIF.get_refs_where ~__context
      ~expr:
        (And
           ( Eq (Field "network", Literal (Ref.string_of network))
           , Eq (Field "host", Literal (Ref.string_of host))
           )
        )
  in
  if other_pifs <> [] then
    raise
      (Api_errors.Server_error
         ( Api_errors.network_already_connected
         , [Ref.string_of host; Ref.string_of (List.hd other_pifs)]
         )
      )

let assert_fcoe_not_in_use ~__context ~self =
  match Sys.file_exists !Xapi_globs.fcoe_driver with
  | false ->
      (* Does not support FCoE from XS9, presuming not in use
       * Upgrade plugin will block upgrade with FCoE in use *)
      debug "%s not found, does not support FCoE" !Xapi_globs.fcoe_driver
  | true ->
      let interface = Db.PIF.get_device ~__context ~self in
      let output, _ =
        Forkhelpers.execute_command_get_output !Xapi_globs.fcoe_driver
          ["-t"; interface]
      in
      let output = String.trim output in
      debug "%s: SCSI ids on %s are: %s" __FUNCTION__ interface output ;
      let fcoe_scsids = Str.split (Str.regexp " ") output in
      Helpers.get_my_pbds __context
      |> List.iter (fun (_, pbd_rec) ->
          let sr = pbd_rec.API.pBD_SR in
          match Db.SR.get_type ~__context ~self:sr with
          | "lvmofcoe" -> (
            match List.assoc_opt "SCSIid" pbd_rec.API.pBD_device_config with
            | Some scsid ->
                if List.mem scsid fcoe_scsids then
                  raise
                    (Api_errors.Server_error
                       ( Api_errors.pif_has_fcoe_sr_in_use
                       , [Ref.string_of self; Ref.string_of sr]
                       )
                    )
            | None ->
                ()
          )
          | _ ->
              ()
      )

let find_or_create_network (bridge : string) (device : string)
    (pos_opt : int option) ~managed ~__context =
  let nets =
    Db.Network.get_refs_where ~__context
      ~expr:(Eq (Field "bridge", Literal bridge))
  in
  match nets with
  | [net] ->
      net
  | _ ->
      let net_ref = Ref.make ()
      and net_uuid = Uuidx.to_string (Uuidx.make ()) in
      let () =
        Db.Network.create ~__context ~ref:net_ref ~uuid:net_uuid
          ~current_operations:[] ~allowed_operations:[]
          ~name_label:(Helpers.choose_network_name_for_pif device pos_opt)
          ~name_description:"" ~mTU:1500L ~purpose:[] ~bridge ~managed
          ~other_config:[] ~blobs:[] ~tags:[] ~default_locking_mode:`unlocked
          ~assigned_ips:[]
      in
      net_ref

let is_my_management_pif ~__context ~self =
  let net = Db.PIF.get_network ~__context ~self in
  let management_if =
    Xapi_inventory.lookup Xapi_inventory._management_interface
  in
  Db.Network.get_bridge ~__context ~self:net = management_if

let make_pif_metrics ~__context =
  let metrics = Ref.make ()
  and metrics_uuid = Uuidx.to_string (Uuidx.make ()) in
  let () =
    Db.PIF_metrics.create ~__context ~ref:metrics ~uuid:metrics_uuid
      ~carrier:false ~device_name:"" ~vendor_name:"" ~device_id:"" ~vendor_id:""
      ~speed:0L ~duplex:false ~pci_bus_path:"" ~io_read_kbs:0. ~io_write_kbs:0.
      ~last_updated:Date.epoch ~other_config:[] ~lldp_neighbor:[]
  in
  metrics

let property_names_and_values = [("gro", ["on"; "off"])]

let default_properties = [("gro", "on")]

let pif_has_properties ~__context ~self =
  (* Only bond masters and physical PIFs *)
  Db.PIF.get_bond_master_of ~__context ~self <> []
  || Db.PIF.get_physical ~__context ~self

let set_default_properties ~__context ~self =
  if pif_has_properties ~__context ~self then
    Db.PIF.set_properties ~__context ~self ~value:default_properties
  else
    Db.PIF.set_properties ~__context ~self ~value:[]

let pool_introduce ~__context ~device ~network ~host ~mAC ~mTU ~vLAN ~physical
    ~ip_configuration_mode ~iP ~netmask ~gateway ~dNS ~bond_slave_of:_
    ~vLAN_master_of ~management ~other_config ~disallow_unplug
    ~ipv6_configuration_mode ~iPv6 ~ipv6_gateway ~primary_address_type ~managed
    ~properties =
  (* Check we introduce PIF on compatible network (no VIF using trunks) *)
  if vLAN <> -1L then
    Xapi_pif_helpers.assert_network_compatible_with_trunks_on_vif ~__context
      ~network ;
  let pif_ref = Ref.make () in
  let metrics = make_pif_metrics ~__context in
  let () =
    Db.PIF.create ~__context ~ref:pif_ref
      ~uuid:(Uuidx.to_string (Uuidx.make ()))
      ~device ~device_name:device ~network ~host ~mAC ~mTU ~vLAN ~metrics
      ~physical ~currently_attached:false ~igmp_snooping_status:`unknown
      ~ip_configuration_mode ~iP ~netmask ~gateway ~dNS ~bond_slave_of:Ref.null
      ~vLAN_master_of ~management ~other_config ~disallow_unplug
      ~ipv6_configuration_mode ~iPv6 ~ipv6_gateway ~primary_address_type
      ~managed ~properties ~capabilities:[] ~pCI:Ref.null ~lldp_mode:`inherited
  in
  pif_ref

let db_introduce = pool_introduce

let db_forget ~__context ~self = Db.PIF.destroy ~__context ~self

(* Internal [introduce] is passed a pre-built table [t] *)
let introduce_internal ?network ?(physical = true) ~t ~__context ~host ~mAC ~mTU
    ~device ~vLAN ~vLAN_master_of ?metrics ~managed ?(disallow_unplug = false)
    () =
  let pos_opt = List.assoc_opt device t.device_to_position_table in
  let bridge =
    if managed then
      bridge_naming_convention device pos_opt
    else
      ""
  in
  (* If we are not told which network to use,
     	 * apply the default convention *)
  let net_ref =
    match network with
    | None ->
        find_or_create_network bridge device pos_opt ~managed ~__context
    | Some x ->
        x
  in
  (* Check we introduce PIF on compatible network (no VIF using trunks) *)
  if vLAN <> -1L then
    Xapi_pif_helpers.assert_network_compatible_with_trunks_on_vif ~__context
      ~network:net_ref ;
  let metrics =
    match metrics with None -> make_pif_metrics ~__context | Some m -> m
  in
  let dbg = Context.string_of_task __context in
  let capabilities = Net.Interface.get_capabilities dbg device in
  let pci = get_device_pci ~__context ~host ~device in
  let pif = Ref.make () in
  let primary_address_type =
    Record_util.primary_address_type_of_string
      (Xapi_inventory.lookup Xapi_inventory._management_address_type)
  in
  debug "Creating a new record for NIC: %s: %s" device (Ref.string_of pif) ;
  let () =
    Db.PIF.create ~__context ~ref:pif
      ~uuid:(Uuidx.to_string (Uuidx.make ()))
      ~device ~device_name:device ~network:net_ref ~host ~mAC ~mTU ~vLAN
      ~metrics ~physical ~currently_attached:false
      ~igmp_snooping_status:`unknown ~ip_configuration_mode:`None ~iP:""
      ~netmask:"" ~gateway:"" ~dNS:"" ~bond_slave_of:Ref.null ~vLAN_master_of
      ~management:false ~other_config:[] ~disallow_unplug
      ~ipv6_configuration_mode:`None ~iPv6:[] ~ipv6_gateway:""
      ~primary_address_type ~managed ~properties:default_properties
      ~capabilities ~pCI:pci ~lldp_mode:`inherited
  in
  (* If I'm a pool slave and this pif represents my management
     	 * interface then leave it alone: if the interface goes down
     	 * (through a call to "up") then I lose my connection to the
     	 * master's database and the call to "up" (which uses the API
     	 * and requires the database) blocks until the slave restarts
     	 * in emergency mode.
  *)
  (* Rob: nothing seems to be done with the pool slave case
     	 * mentioned in this comment...?
  *)
  if is_my_management_pif ~__context ~self:pif then (
    debug "NIC is the management interface" ;
    Db.PIF.set_management ~__context ~self:pif ~value:true ;
    Db.PIF.set_currently_attached ~__context ~self:pif ~value:true
  ) ;
  (* When a new PIF is introduced then we clear it from the cache w.r.t
     	 * the monitor thread; this ensures that the PIF metrics (including
     	 * carrier and vendor etc.) will eventually get updated [and that
     	 * subsequent changes to this PIFs' device's dom0 configuration
     	 * will be reflected accordingly]. *)
  Monitor_dbcalls_cache.clear_cache_for_pif ~pif_name:device ;
  (* return ref of newly created pif record *)
  pif

(* Assertion passes if PIF has clusters attached but host has disabled clustering *)
let assert_no_clustering_enabled_on ~__context ~self =
  let cluster_host_on_pif = Eq (Field "PIF", Literal (Ref.string_of self)) in
  match Db.Cluster_host.get_refs_where ~__context ~expr:cluster_host_on_pif with
  | [] ->
      ()
  | [cluster_host] ->
      if Db.Cluster_host.get_enabled ~__context ~self:cluster_host then
        raise
          Api_errors.(
            Server_error (clustering_enabled, [Ref.string_of cluster_host])
          )
  | _ ->
      failwith
        "Should never happen: there can only be one cluster host associated \
         with a PIF"

(* Internal [forget] is passed a pre-built table [t] *)
let forget_internal ~t ~__context ~self =
  assert_no_clustering_enabled_on ~__context ~self ;
  if Db.PIF.get_managed ~__context ~self = true then
    Nm.bring_pif_down ~__context self ;
  (* NB we are allowed to forget an interface which still exists *)
  let device = Db.PIF.get_device ~__context ~self in
  if List.mem_assoc device t.device_to_mac_table then
    warn "Forgetting PIF record even though device %s still exists" device ;
  ( try
      let metrics = Db.PIF.get_metrics ~__context ~self in
      Db.PIF_metrics.destroy ~__context ~self:metrics
    with _ -> ()
  ) ;
  Db.PIF.destroy ~__context ~self

let update_management_flags ~__context ~host =
  try
    let management_bridge =
      Xapi_inventory.lookup Xapi_inventory._management_interface
    in
    let management_networks =
      Db.Network.get_refs_where ~__context
        ~expr:(Eq (Field "bridge", Literal management_bridge))
    in
    let current_management_pifs =
      match management_networks with
      | [] ->
          []
      | net :: _ ->
          Db.PIF.get_refs_where ~__context
            ~expr:
              (And
                 ( Eq (Field "host", Literal (Ref.string_of host))
                 , Eq (Field "network", Literal (Ref.string_of net))
                 )
              )
    in
    let management_pifs_in_db =
      Db.PIF.get_refs_where ~__context
        ~expr:
          (And
             ( Eq (Field "host", Literal (Ref.string_of host))
             , Eq (Field "management", Literal "true")
             )
          )
    in
    let set_management value self =
      debug "PIF %s management <- %b" (Ref.string_of self) value ;
      Db.PIF.set_management ~__context ~self ~value
    in
    (* Set management flag of PIFs that are now management PIFs, and do not have this flag set *)
    List.iter (set_management true)
      (Listext.set_difference current_management_pifs management_pifs_in_db) ;
    (* Clear management flag of PIFs that are no longer management PIFs *)
    List.iter (set_management false)
      (Listext.set_difference management_pifs_in_db current_management_pifs)
  with Xapi_inventory.Missing_inventory_key _ ->
    error "Missing field MANAGEMENT_INTERFACE in inventory file"

let introduce ~__context ~host ~mAC ~device ~managed =
  let mAC = String.lowercase_ascii mAC in
  (* just a convention *)
  let t = make_tables ~__context ~host in
  let dbg = Context.string_of_task __context in
  (* Allow callers to omit the MAC address. Ideally, we should
     	 * use an option type (instead of treating the empty string
     	 * as a special value). However we must preserve the existing
     	 * function signature as it appears in the published API.
  *)
  let mAC =
    if mAC = "" then
      Listext.assoc_default device t.device_to_mac_table ""
    else
      mAC
  in
  if not (Helpers.is_valid_MAC mAC) then
    raise (Api_errors.Server_error (Api_errors.mac_invalid, [mAC])) ;
  (* Assert that a local PIF with the given device name does not already exist *)
  if List.mem device (List.map snd t.pif_to_device_table) then
    raise
      (Api_errors.Server_error (Api_errors.duplicate_pif_device_name, [device])) ;
  (* Assert that a network interface exists with *
     	 * the specified device name and MAC address. *)
  if not (List.mem (device, mAC) t.device_to_mac_table) then
    raise
      (Api_errors.Server_error
         ( Api_errors
           .could_not_find_network_interface_with_specified_device_name_and_mac_address
         , [device; mAC]
         )
      ) ;
  info "Introducing PIF: device = %s; MAC = %s" device mAC ;
  let mTU = Int64.of_int (Net.Interface.get_mtu dbg device) in
  introduce_internal ~t ~__context ~host ~mAC ~device ~mTU ~vLAN:(-1L)
    ~vLAN_master_of:Ref.null ~managed ()

let forget ~__context ~self =
  assert_not_management_pif ~__context ~self ;
  assert_not_in_bond ~__context ~self ;
  assert_no_vlans ~__context ~self ;
  assert_no_tunnels ~__context ~self ;
  assert_not_slave_management_pif ~__context ~self ;
  assert_no_protection_enabled ~__context ~self ;
  assert_no_sriov ~__context ~self ;
  let host = Db.PIF.get_host ~__context ~self in
  let t = make_tables ~__context ~host in
  forget_internal ~t ~__context ~self

let scan_m = Mutex.create ()

let fields_of = Astring.(String.fields ~empty:false ~is_sep:Char.Ascii.is_white)

let scan ~__context ~host =
  let dbg = Context.string_of_task __context in
  refresh_all ~__context ~host ;
  let non_managed_devices, disallow_unplug_devices =
    if Sys.file_exists !Xapi_globs.non_managed_pifs then (
      try
        let output, _ =
          Forkhelpers.execute_command_get_output !Xapi_globs.non_managed_pifs []
        in
        let dsplit = String.split_on_char '\n' output in
        match dsplit with
        | [] | [""] | "" :: "" :: _ ->
            debug "No boot from SAN interface found" ;
            ([], [])
        | m :: u :: _ ->
            (fields_of m, fields_of u)
        | m :: _ ->
            (fields_of m, [])
      with e ->
        warn "Error when executing script %s: %s; ignoring"
          !Xapi_globs.non_managed_pifs
          (Printexc.to_string e) ;
        ([], [])
    ) else (
      debug "Script %s not found; ignoring" !Xapi_globs.non_managed_pifs ;
      ([], [])
    )
  in
  debug "non-managed devices=%s" (String.concat "," non_managed_devices) ;
  debug "disallow-unplug devices=%s" (String.concat "," disallow_unplug_devices) ;
  Xapi_stdext_threads.Threadext.Mutex.execute scan_m (fun () ->
      let t = make_tables ~__context ~host in
      let devices_not_yet_represented_by_pifs =
        Listext.set_difference
          (List.map fst t.device_to_mac_table)
          (List.map snd t.pif_to_device_table)
      in
      (* Create PIF records for the new interfaces *)
      List.iter
        (fun device ->
          let mAC = List.assoc device t.device_to_mac_table in
          let mTU = Int64.of_int (Net.Interface.get_mtu dbg device) in
          let managed = not (List.mem device non_managed_devices) in
          let disallow_unplug = List.mem device disallow_unplug_devices in
          debug "About to introduce %s, managed=%b, disallow-unplug=%b" device
            managed disallow_unplug ;
          let (_ : API.ref_PIF) =
            introduce_internal ~t ~__context ~host ~mAC ~mTU ~vLAN:(-1L)
              ~vLAN_master_of:Ref.null ~device ~managed ~disallow_unplug ()
          in
          ()
        )
        devices_not_yet_represented_by_pifs
  ) ;
  (* Make sure the right PIF(s) are marked as management PIFs *)
  update_management_flags ~__context ~host

(* DEPRECATED! Rewritten to use VLAN.create. *)
let create_VLAN ~__context ~device ~network ~host ~vLAN =
  (* Find the "tagged PIF" (same device, no VLAN tag) *)
  let other_pifs = Db.Host.get_PIFs ~__context ~self:host in
  let base_pifs =
    List.filter
      (fun self ->
        Db.PIF.get_device ~__context ~self = device
        && Db.PIF.get_VLAN ~__context ~self = -1L
      )
      other_pifs
  in
  if base_pifs = [] then
    raise
      (Api_errors.Server_error (Api_errors.invalid_value, ["device"; device])) ;
  let tagged_PIF = List.hd base_pifs in
  let vlan =
    Helpers.call_api_functions ~__context (fun rpc session_id ->
        Client.Client.VLAN.create ~rpc ~session_id ~tagged_PIF ~tag:vLAN
          ~network
    )
  in
  Db.VLAN.get_untagged_PIF ~__context ~self:vlan

(* DEPRECATED! Rewritten to use VLAN.destroy. *)
let destroy ~__context ~self =
  if Db.PIF.get_VLAN ~__context ~self < 0L then
    raise (Api_errors.Server_error (Api_errors.pif_is_physical, [])) ;
  let vlan = Db.PIF.get_VLAN_master_of ~__context ~self in
  Helpers.call_api_functions ~__context (fun rpc session_id ->
      Client.Client.VLAN.destroy ~rpc ~session_id ~self:vlan
  )

let restrict_to ~domain dns =
  Astring.String.cuts ~sep:"," ~empty:false dns
  |> List.filter (fun addr ->
      Xapi_stdext_unix.Unixext.domain_of_addr addr = Some domain
  )

let reconfigure_ipv6 ~__context ~self ~mode ~iPv6 ~gateway ~dNS =
  Xapi_pif_helpers.assert_pif_is_managed ~__context ~self ;
  (* If HA or clustering is enabled, we are at risk of fencing if the IP
     address, netmask or gateway changes. This may happen if we switch to
     DHCP mode, or if we change a static configuration. Only changing DNS
     servers in static mode is allowed. *)
  let current = Db.PIF.get_record ~__context ~self in
  if
    not
      (mode = `Static
      && current.API.pIF_ipv6_configuration_mode = mode
      && current.API.pIF_IPv6 = [iPv6]
      && current.API.pIF_ipv6_gateway = gateway
      )
  then (
    assert_no_protection_enabled ~__context ~self ;
    assert_no_clustering_enabled_on ~__context ~self
  ) ;
  if gateway <> "" then Helpers.assert_is_valid_ip `ipv6 "gateway" gateway ;
  (* If we have an IPv6 address, check that it is valid and a prefix length is specified *)
  if iPv6 <> "" then Helpers.assert_is_valid_cidr `ipv6 "IPv6" iPv6 ;
  (* Only set IPv6 dNS *)
  let ipv6_dNS = restrict_to ~domain:Unix.PF_INET6 dNS in
  (* Management iface must have an address for the primary address type *)
  let management = Db.PIF.get_management ~__context ~self in
  let primary_address_type = Db.PIF.get_primary_address_type ~__context ~self in
  if management && mode = `None && primary_address_type = `IPv6 then
    raise
      (Api_errors.Server_error
         (Api_errors.pif_is_management_iface, [Ref.string_of self])
      ) ;
  (* Set the values in the DB *)
  Db.PIF.set_ipv6_configuration_mode ~__context ~self ~value:mode ;
  Db.PIF.set_ipv6_gateway ~__context ~self ~value:gateway ;
  Db.PIF.set_IPv6 ~__context ~self ~value:[iPv6] ;
  (* Only keep existing IPv4 entries *)
  let pif_ipv4_dNS =
    restrict_to ~domain:Unix.PF_INET (Db.PIF.get_DNS ~__context ~self)
  in
  Db.PIF.set_DNS ~__context ~self
    ~value:(String.concat "," (List.concat [ipv6_dNS; pif_ipv4_dNS])) ;
  if Db.PIF.get_currently_attached ~__context ~self then (
    debug
      "PIF %s is currently_attached and the configuration has changed; calling \
       out to reconfigure"
      (Db.PIF.get_uuid ~__context ~self) ;
    Db.PIF.set_currently_attached ~__context ~self ~value:false ;
    Nm.bring_pif_up ~__context ~management_interface:management self ;
    if mode = `DHCP || mode = `Autoconf then
      (* Refresh IP address fields in case dhclient was already running, and
         			 * we are not getting a host-signal-networking-change callback. *)
      Helpers.update_pif_address ~__context ~self
  ) ;
  Monitor_dbcalls_cache.clear_cache_for_pif
    ~pif_name:(Db.PIF.get_device ~__context ~self)

let reconfigure_ip ~__context ~self ~mode ~iP ~netmask ~gateway ~dNS =
  Xapi_pif_helpers.assert_pif_is_managed ~__context ~self ;
  (* If HA or clustering is enabled, we are at risk of fencing if the IP
     address, netmask or gateway changes. This may happen if we switch to
     DHCP mode, or if we change a static configuration. Only changing DNS
     servers in static mode is allowed. *)
  let current = Db.PIF.get_record ~__context ~self in
  if
    not
      (mode = `Static
      && current.API.pIF_ip_configuration_mode = mode
      && current.API.pIF_IP = iP
      && current.API.pIF_netmask = netmask
      && current.API.pIF_gateway = gateway
      )
  then (
    assert_no_protection_enabled ~__context ~self ;
    assert_no_clustering_enabled_on ~__context ~self
  ) ;
  if mode = `Static then (
    (* require these parameters if mode is static *)
    Helpers.assert_is_valid_ip `ipv4 "IP" iP ;
    Helpers.assert_is_valid_ip `ipv4 "netmask" netmask
  ) ;
  (* for all IP parameters, if they're not empty
        * then check they contain valid IP address *)
  List.iter
    (fun (param, value) ->
      if value <> "" then Helpers.assert_is_valid_ip `ipv4 param value
    )
    [("IP", iP); ("netmask", netmask); ("gateway", gateway)] ;
  (* Only set IPv4 dNS *)
  let ipv4_dNS = restrict_to ~domain:Unix.PF_INET dNS in
  (* If this is a management PIF, make sure the IP config mode isn't None *)
  let management = Db.PIF.get_management ~__context ~self in
  let primary_address_type = Db.PIF.get_primary_address_type ~__context ~self in
  if management && mode = `None && primary_address_type = `IPv4 then
    raise
      (Api_errors.Server_error
         (Api_errors.pif_is_management_iface, [Ref.string_of self])
      ) ;
  Db.PIF.set_ip_configuration_mode ~__context ~self ~value:mode ;
  Db.PIF.set_IP ~__context ~self ~value:iP ;
  Db.PIF.set_netmask ~__context ~self ~value:netmask ;
  Db.PIF.set_gateway ~__context ~self ~value:gateway ;
  (* Only keep existing IPv6 entries *)
  let pif_ipv6_dNS =
    restrict_to ~domain:Unix.PF_INET6 (Db.PIF.get_DNS ~__context ~self)
  in
  Db.PIF.set_DNS ~__context ~self
    ~value:(String.concat "," (List.concat [ipv4_dNS; pif_ipv6_dNS])) ;
  if Db.PIF.get_currently_attached ~__context ~self then (
    debug
      "PIF %s is currently_attached and the configuration has changed; calling \
       out to reconfigure"
      (Db.PIF.get_uuid ~__context ~self) ;
    Db.PIF.set_currently_attached ~__context ~self ~value:false ;
    Nm.bring_pif_up ~__context ~management_interface:management self ;
    if mode = `DHCP then
      (* Refresh IP address fields in case dhclient was already running, and
         			 * we are not getting a host-signal-networking-change callback. *)
      Helpers.update_pif_address ~__context ~self
  ) ;
  (* We clear the monitor thread's cache for the PIF to resync the dom0 device
     	 * state with the PIF db record; this fixes a race where the you do a
     	 * PIF.reconfigure_ip to set mode=dhcp, but you have already got an IP on
     	 * the dom0 device (e.g. because it's a management i/f that was brought up
     	 * independently by init scripts) *)
  Monitor_dbcalls_cache.clear_cache_for_pif
    ~pif_name:(Db.PIF.get_device ~__context ~self)

let set_primary_address_type ~__context ~self ~primary_address_type =
  assert_no_protection_enabled ~__context ~self ;
  let management = Db.PIF.get_management ~__context ~self in
  if management then
    raise
      (Api_errors.Server_error
         (Api_errors.pif_is_management_iface, [Ref.string_of self])
      ) ;
  Db.PIF.set_primary_address_type ~__context ~self ~value:primary_address_type ;
  Monitor_dbcalls_cache.clear_cache_for_pif
    ~pif_name:(Db.PIF.get_device ~__context ~self)

(* LLDP is configurable on any managed physical PIF, i.e. a standalone
   physical NIC or a bond member NIC. Bond masters, VLAN, tunnel and SR-IOV
   PIFs are excluded, as they do not represent a physical NIC. *)
let assert_lldp_configurable ~__context ~self =
  Xapi_pif_helpers.assert_pif_is_managed ~__context ~self ;
  let pif_rec = Db.PIF.get_record ~__context ~self in
  match Xapi_pif_helpers.get_pif_type pif_rec with
  | Xapi_pif_helpers.Physical _ ->
      ()
  | _ ->
      raise
        (Api_errors.Server_error
           (Api_errors.pif_is_not_physical, [Ref.string_of self])
        )

(* LLDP runs on the physical NIC. A standalone physical PIF is plugged
   directly; a bond member's configuration is applied by (re)plugging the
   bond master, which brings its member NICs up. *)
let pif_to_plug_for_lldp ~__context ~self =
  match Db.PIF.get_bond_slave_of ~__context ~self with
  | bond when bond <> Ref.null ->
      Db.Bond.get_master ~__context ~self:bond
  | _ ->
      self

let set_lldp_mode ~__context ~self ~value ~force =
  assert_lldp_configurable ~__context ~self ;
  if force || Db.PIF.get_lldp_mode ~__context ~self <> value then (
    Db.PIF.set_lldp_mode ~__context ~self ~value ;
    (* Re-apply to networkd only if the NIC is up; an unplugged PIF will pick
       up the new setting the next time it is brought up. *)
    let to_plug = pif_to_plug_for_lldp ~__context ~self in
    if Db.PIF.get_currently_attached ~__context ~self:to_plug then
      Helpers.call_api_functions ~__context (fun rpc session_id ->
          (* The LLDP configuration itself is applied best-effort inside
             networkd (a failure there is swallowed so it cannot block the
             plug); only a genuine re-plug failure can be reported here. Raise
             it as an error so the UI shows which PIF was not reconfigured. *)
          try Client.Client.PIF.plug ~rpc ~session_id ~self:to_plug
          with e ->
            let pif_str = Ref.string_of to_plug in
            error "%s: PIF.plug failed on %s: %s" __FUNCTION__ pif_str
              (ExnHelper.string_of_exn e) ;
            raise
              (Api_errors.Server_error
                 (Api_errors.lldp_pif_replug_failed, [pif_str])
              )
      )
  )

let set_property ~__context ~self ~name ~value =
  let fail () =
    raise
      (Api_errors.Server_error
         ( Api_errors.invalid_value
         , ["properties"; Printf.sprintf "%s = %s" name value]
         )
      )
  in
  if not (List.mem_assoc name property_names_and_values) then
    fail ()
  else if not (List.mem value (List.assoc name property_names_and_values)) then
    fail () ;
  (* Only bond masters and unbonded physical PIFs can be configured *)
  if
    (not (pif_has_properties ~__context ~self))
    || Db.PIF.get_bond_slave_of ~__context ~self <> Ref.null
  then
    raise
      (Api_errors.Server_error
         (Api_errors.cannot_change_pif_properties, [Ref.string_of self])
      ) ;
  (* Remove the existing property with this name, then add the new value. *)
  let properties =
    List.filter
      (fun (property_name, _) -> property_name <> name)
      (Db.PIF.get_properties ~__context ~self)
  in
  let properties = (name, value) :: properties in
  Db.PIF.set_properties ~__context ~self ~value:properties ;
  (* For a bond, also set the properties on the slaves *)
  let bond = Db.PIF.get_bond_master_of ~__context ~self in
  List.iter
    (fun bond ->
      List.iter
        (fun self -> Db.PIF.set_properties ~__context ~self ~value:properties)
        (Db.Bond.get_slaves ~__context ~self:bond)
    )
    bond ;
  (* Make it happen, also for VLANs that may be on top of the PIF *)
  let vlans = Db.PIF.get_VLAN_slave_of ~__context ~self in
  let vlan_pifs =
    List.map (fun self -> Db.VLAN.get_untagged_PIF ~__context ~self) vlans
  in
  List.iter
    (fun pif ->
      if Db.PIF.get_currently_attached ~__context ~self then
        Nm.bring_pif_up ~__context pif
    )
    (self :: vlan_pifs)

let assert_cluster_host_operation_not_in_progress ~__context =
  match Db.Cluster.get_all ~__context with
  | [] ->
      ()
  | cluster :: _ -> (
      let ops = Db.Cluster.get_current_operations ~__context ~self:cluster in
      match List.find_opt (fun (_, op) -> op = `enable || op = `add) ops with
      | Some (op_ref, op_type) ->
          raise
            Api_errors.(
              Server_error
                ( other_operation_in_progress
                , [
                    "Cluster"
                  ; Ref.string_of cluster
                  ; API.cluster_operation_to_string op_type
                  ; op_ref
                  ]
                )
            )
      | None ->
          ()
    )

(* Block allowing unplug if
   - a cluster host is enabled on this PIF
   - a cluster host is being created in this pool
   - a Cluster_host.enable is in progress on any PIF *)
let set_disallow_unplug ~__context ~self ~value =
  if Db.PIF.get_disallow_unplug ~__context ~self <> value then (
    if not value then (
      assert_no_clustering_enabled_on ~__context ~self ;
      assert_cluster_host_operation_not_in_progress ~__context
    ) ;
    Db.PIF.set_disallow_unplug ~__context ~self ~value
  )

let rec unplug ~__context ~self =
  let unplug_vlan_on_sriov ~__context ~self =
    Db.PIF.get_VLAN_slave_of ~__context ~self
    |> List.iter (fun vlan ->
        let untagged_pif = Db.VLAN.get_untagged_PIF ~__context ~self:vlan in
        unplug ~__context ~self:untagged_pif
    )
  in
  Xapi_pif_helpers.assert_pif_is_managed ~__context ~self ;
  assert_no_protection_enabled ~__context ~self ;
  assert_not_management_pif ~__context ~self ;
  let pif_rec = Db.PIF.get_record ~__context ~self in
  let network = Db.PIF.get_network ~__context ~self in
  Xapi_network_attach_helpers.assert_network_has_no_vifs_in_use_on_me ~__context
    ~host:(Helpers.get_localhost ~__context)
    ~network ;
  Xapi_network_attach_helpers.assert_pif_disallow_unplug_not_set ~__context self ;
  if Db.PIF.get_capabilities ~__context ~self |> List.mem "fcoe" then
    assert_fcoe_not_in_use ~__context ~self ;
  List.iter
    (fun tunnel ->
      debug "PIF is tunnel transport PIF... also bringing down access PIF" ;
      let access_PIF = Db.Tunnel.get_access_PIF ~__context ~self:tunnel in
      unplug ~__context ~self:access_PIF
    )
    pif_rec.API.pIF_tunnel_transport_PIF_of ;
  (* Only exclusive PIF types can be put into following pattern match *)
  ( match Xapi_pif_helpers.get_pif_topo ~__context ~pif_rec with
  | Bond_master bond :: _ ->
      List.iter
        (fun slave ->
          if Db.PIF.get_sriov_physical_PIF_of ~__context ~self:slave <> [] then (
            debug
              "PIF is bond master, one of its slaves is a network SRIOV \
               physical PIF, also bringing down the slave as network SRIOV \
               physical PIF" ;
            unplug ~__context ~self:slave
          )
        )
        (Db.Bond.get_slaves ~__context ~self:bond)
  | Network_sriov_logical _ :: _ ->
      debug
        "PIF is network SRIOV logical PIF, also bringing down vlan on top of it" ;
      unplug_vlan_on_sriov ~__context ~self
  | Physical pif_rec :: _ ->
      List.iter
        (fun sriov ->
          (* If this PIF is also a bond slave, it will be checked later to make sure that
              * this bond slave will not be brought down here *)
          debug
            "PIF is network SRIOV physical PIF, also bringing down SRIOV \
             logical PIF" ;
          let pif = Db.Network_sriov.get_logical_PIF ~__context ~self:sriov in
          unplug ~__context ~self:pif
        )
        pif_rec.API.pIF_sriov_physical_PIF_of
  | _ ->
      ()
  ) ;
  (* Don't bring down bond slave, as it will be handled with bond master *)
  if pif_rec.API.pIF_bond_slave_of = Ref.null then
    Nm.bring_pif_down ~__context self

let rec plug ~__context ~self =
  Xapi_pif_helpers.assert_pif_is_managed ~__context ~self ;
  let pif_rec = Db.PIF.get_record ~__context ~self in
  let () =
    match Xapi_pif_helpers.get_pif_type pif_rec with
    | Tunnel_access tunnel ->
        let transport_PIF =
          Db.Tunnel.get_transport_PIF ~__context ~self:tunnel
        in
        if
          Db.PIF.get_ip_configuration_mode ~__context ~self:transport_PIF
          = `None
        then
          raise
            Api_errors.(
              Server_error
                (transport_pif_not_configured, [Ref.string_of transport_PIF])
            )
        else (
          debug "PIF is tunnel access PIF... also bringing up transport PIF" ;
          plug ~__context ~self:transport_PIF
        )
    | VLAN_untagged vlan ->
        let tagged_pif = Db.VLAN.get_tagged_PIF ~__context ~self:vlan in
        if Db.PIF.get_sriov_logical_PIF_of ~__context ~self:tagged_pif <> []
        then (
          debug
            "PIF is VLAN master on top of SRIOV logical PIF, also bringing up \
             SRIOV logical PIF" ;
          plug ~__context ~self:tagged_pif
        )
    | Network_sriov_logical sriov ->
        let phy_pif =
          Db.Network_sriov.get_physical_PIF ~__context ~self:sriov
        in
        debug "PIF is SRIOV logical PIF, also bringing up SRIOV physical PIF" ;
        plug ~__context ~self:phy_pif
    | Physical pif_rec ->
        let bond = pif_rec.API.pIF_bond_slave_of in
        if bond <> Ref.null then
          if pif_rec.API.pIF_sriov_physical_PIF_of <> [] then (
            (* It's a bond slave and SR-IOV physical *)
            let bond_master_pif = Db.Bond.get_master ~__context ~self:bond in
            debug
              "PIF is SRIOV physical PIF and bond slave, also bringing up bond \
               master PIF" ;
            plug ~__context ~self:bond_master_pif
            (* It will be checked later to make sure that bond slave will not be brought up *)
          ) else
            raise
              Api_errors.(
                Server_error (cannot_plug_bond_slave, [Ref.string_of self])
              )
        else
          ()
    | _ ->
        ()
  in
  (* Don't bring up bond slave, as it has been up with bond master *)
  if pif_rec.API.pIF_bond_slave_of = Ref.null then
    Nm.bring_pif_up ~__context ~management_interface:false self

let calculate_pifs_required_at_start_of_day ~__context =
  let localhost = Helpers.get_localhost ~__context in
  (* Select all PIFs on the host that are not bond slaves, and are physical, or bond master, or
     	 * have IP configuration. The latter means that any VLAN or tunnel PIFs without IP address
     	 * are excluded. *)
  let pifs =
    Db.PIF.get_records_where ~__context
      ~expr:
        (And
           ( Eq (Field "managed", Literal "true")
           , And
               ( And
                   ( Eq (Field "host", Literal (Ref.string_of localhost))
                   , Eq (Field "bond_slave_of", Literal (Ref.string_of Ref.null))
                   )
               , Or
                   ( Or
                       ( Not (Eq (Field "bond_master_of", Literal "()"))
                       , Eq (Field "physical", Literal "true")
                       )
                   , Not
                       (And
                          ( Eq (Field "ip_configuration_mode", Literal "None")
                          , Eq (Field "ipv6_configuration_mode", Literal "None")
                          )
                       )
                   )
               )
           )
        )
  in
  let sriov_pifs =
    Db.PIF.get_records_where ~__context
      ~expr:
        (And
           ( Eq (Field "host", Literal (Ref.string_of localhost))
           , Not (Eq (Field "sriov_logical_PIF_of", Literal "()"))
           )
        )
  in
  pifs @ sriov_pifs

let start_of_day_best_effort_bring_up ~__context () =
  let dbg = Context.string_of_task __context in
  debug "Configured network backend: %s"
    (Network_interface.string_of_kind (Net.Bridge.get_kind dbg ())) ;
  (* Clear the state of the network daemon, before refreshing it by plugging
   * the most important PIFs (see above). *)
  Net.clear_state () ;
  List.iter
    (fun (pif, pifr) ->
      Helpers.log_exn_continue
        (Printf.sprintf "error trying to bring up pif: %s" pifr.API.pIF_uuid)
        (fun pif ->
          debug "Best effort attempt to bring up PIF: %s" pifr.API.pIF_uuid ;
          plug ~__context ~self:pif
        )
        pif
    )
    (calculate_pifs_required_at_start_of_day ~__context) ;
  Net.sync_state ()
