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

module Identifier : sig
  type nvidia_id = {
      pdev_id: int
    ; psubdev_id: int option
    ; vdev_id: int
    ; vsubdev_id: int
    ; sriov: bool
    ; vclass: string
  }

  type gvt_g_id = {
      pdev_id: int
    ; low_gm_sz: int64
    ; high_gm_sz: int64
    ; fence_sz: int64
  }

  type mxgpu_id = {pdev_id: int; framebufferbytes: int64}

  type t =
    | Passthrough
    | Nvidia of nvidia_id
    | GVT_g of gvt_g_id
    | MxGPU of mxgpu_id

  val to_string : t -> string
end

type vgpu_type = {
    vendor_name: string
  ; model_name: string
  ; framebuffer_size: int64
  ; max_heads: int64
  ; max_resolution_x: int64
  ; max_resolution_y: int64
  ; size: int64
  ; internal_config: (string * string) list
  ; identifier: Identifier.t
  ; experimental: bool
  ; compatible_model_names_in_vm: string list
  ; compatible_model_names_on_pgpu: string list
  ; partition_slices: int64 option
  ; partition_max_vgpus: int64 option
}

val passthrough_gpu : vgpu_type

val partition_slices :
  __context:Context.t -> self:[`VGPU_type] Ref.t -> int64 option

val partition_max_vgpus :
  __context:Context.t -> self:[`VGPU_type] Ref.t -> int64 option

val is_mig_backed : __context:Context.t -> self:[`VGPU_type] Ref.t -> bool

val create :
     __context:Context.t
  -> vendor_name:string
  -> model_name:string
  -> framebuffer_size:int64
  -> max_heads:int64
  -> max_resolution_x:int64
  -> max_resolution_y:int64
  -> size:int64
  -> internal_config:(string * string) list
  -> implementation:[< `gvt_g | `mxgpu | `nvidia | `nvidia_sriov | `passthrough]
  -> identifier:string
  -> experimental:bool
  -> compatible_model_names_in_vm:'a list
  -> compatible_model_names_on_pgpu:'b list
  -> partition_slices:int64 option
  -> partition_max_vgpus:int64 option
  -> [`VGPU_type] Ref.t

val find_or_create : __context:Context.t -> vgpu_type -> [`VGPU_type] Ref.t

module Vendor_nvidia : sig
  type vgpu_conf = {
      identifier: Identifier.nvidia_id
    ; framebufferlength: int64
    ; num_heads: int64
    ; max_instance: int64
    ; max_x: int64
    ; max_y: int64
    ; file_path: string
    ; type_id: string
    ; type_name: string
    ; compatible_model_names_in_vm: string list
    ; compatible_model_names_on_pgpu: string list
    ; partition_slices: int64 option
    ; partition_max_vgpus: int64 option
  }

  type gpu = {device_id: int; subsys_id: int}

  val host_driver_supports_multi_vgpu :
    host_driver_version:string -> supported_versions:string list -> bool

  val read_whitelist : whitelist:string -> id:gpu -> vgpu_conf list

  val model_name_of :
    vsubdev_id:int -> type_name:string -> string option -> string
end

module Vendor_intel : sig
  type vgpu_conf = {
      identifier: Identifier.gvt_g_id
    ; experimental: bool
    ; model_name: string
    ; framebufferlength: int64
    ; num_heads: int64
    ; max_x: int64
    ; max_y: int64
  }

  val read_whitelist_line : line:string -> vgpu_conf option

  val read_whitelist : whitelist:string -> id:int -> vgpu_conf list
end

module Vendor_amd : sig
  type vgpu_conf = {
      identifier: Identifier.mxgpu_id
    ; experimental: bool
    ; model_name: string
    ; vgpus_per_pgpu: int64
  }

  val read_whitelist_line : line:string -> vgpu_conf option

  val read_whitelist : whitelist:string -> id:int -> vgpu_conf list
end

module Nvidia : sig val vendor_id : int end

module Nvidia_compat : sig val create_compat_config_file : Context.t -> unit end

val find_or_create_supported_types :
     __context:Context.t
  -> pci:[`PCI] Ref.t
  -> is_system_display_device:bool
  -> is_host_display_enabled:bool
  -> is_pci_hidden:bool
  -> [`VGPU_type] Ref.t list

val requires_passthrough :
  __context:Context.t -> self:[`VGPU_type] Ref.t -> [> `PF | `VF] option

val assert_not_legacy : __context:Context.t -> self:[`VGPU_type] Ref.t -> unit
