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

open Xenops_interface
open Xenops_utils
open Xenops_task

type domain_action_request =
  | Needs_poweroff
  | Needs_reboot
  | Needs_suspend
  | Needs_crashdump
  | Needs_softreset
[@@deriving rpcty]

type device_action_request = Needs_unplug | Needs_set_qos

type shutdown_request = Halt | Reboot | PowerOff | S3Suspend | Suspend
[@@deriving rpcty]

type rename_when = Pre_migration | Post_migration [@@deriving rpcty]

let rpc_of : type x. x Rpc.Types.def -> x -> Rpc.t =
 fun def x -> Rpcmarshal.marshal def.Rpc.Types.ty x

let string_of_shutdown_request x =
  x |> rpc_of shutdown_request |> Jsonrpc.to_string

let test = Updates.empty

let string_of_disk d = d |> rpc_of disk |> Jsonrpc.to_string

type data = Disk of disk | FD of Unix.file_descr [@@deriving rpcty]

let string_of_data x = x |> rpc_of data |> Jsonrpc.to_string

type flag = Live | Compress [@@deriving rpcty]

let string_of_flag = function Live -> "Live" | Compress -> "Compress"

type progress_cb = float -> unit

module type S = sig
  val init : unit -> unit

  module HOST : sig
    val stat : unit -> Host.t

    val get_console_data : unit -> string

    val get_total_memory_mib : unit -> int64

    val send_debug_keys : string -> unit

    val update_guest_agent_features : Host.guest_agent_feature list -> unit

    val combine_cpu_policies :
      [`host] CPU_policy.t -> [`host] CPU_policy.t -> [`host] CPU_policy.t

    val is_compatible : [`vm] CPU_policy.t -> [`host] CPU_policy.t -> bool
  end

  module VM : sig
    val add : Vm.t -> unit

    val remove : Vm.t -> unit

    val rename : Vm.id -> Vm.id -> rename_when -> unit

    val create :
         Xenops_task.task_handle
      -> int64 option
      -> int64 option
      -> Vm.t
      -> Vm.id option
      -> bool (* no_sharept*)
      -> int (* num_of_vbds *)
      -> int (* num_of_vifs *)
      -> unit

    val build :
         ?restore_fd:Unix.file_descr
      -> Xenops_task.task_handle
      -> Vm.t
      -> Vbd.t list
      -> Vif.t list
      -> Vgpu.t list
      -> Vusb.t list
      -> string list
      -> bool
      -> unit

    (* XXX cancel *)

    val create_device_model :
         Xenops_task.task_handle
      -> Vm.t
      -> Vbd.t list
      -> Vif.t list
      -> Vgpu.t list
      -> Vusb.t list
      -> bool
      -> unit

    val destroy_device_model : Xenops_task.task_handle -> Vm.t -> unit

    val destroy : Xenops_task.task_handle -> Vm.t -> unit

    val pause : Xenops_task.task_handle -> Vm.t -> unit

    val unpause : Xenops_task.task_handle -> Vm.t -> unit

    val set_xsdata :
      Xenops_task.task_handle -> Vm.t -> (string * string) list -> unit

    val set_vcpus : Xenops_task.task_handle -> Vm.t -> int -> unit

    val set_shadow_multiplier : Xenops_task.task_handle -> Vm.t -> float -> unit

    val set_memory_dynamic_range :
      Xenops_task.task_handle -> Vm.t -> int64 -> int64 -> unit

    val request_shutdown :
      Xenops_task.task_handle -> Vm.t -> shutdown_request -> float -> bool

    val wait_shutdown :
      Xenops_task.task_handle -> Vm.t -> shutdown_request -> float -> bool

    val assert_can_save : Vm.t -> unit

    val save :
         Xenops_task.task_handle
      -> progress_cb
      -> Vm.t
      -> flag list
      -> data
      -> data option
      -> (Xenops_task.task_handle -> unit)
      -> unit

    val restore :
         Xenops_task.task_handle
      -> progress_cb
      -> Vm.t
      -> Vbd.t list
      -> Vif.t list
      -> data
      -> data option
      -> string list
      -> unit

    val resume : Xenops_task.task_handle -> Vm.t -> unit

    val s3suspend : Xenops_task.task_handle -> Vm.t -> unit

    val s3resume : Xenops_task.task_handle -> Vm.t -> unit

    val soft_reset : Xenops_task.task_handle -> Vm.t -> unit

    val get_state : Vm.t -> Vm.state

    val get_memory_offset : Vm.t -> int64
    (** The memory, in bytes, that [get_state] counts in [memory_actual] but
        the guest does not see (squeezed's memory-offset), 0 if unknown *)

    val request_rdp : Vm.t -> bool -> unit

    val run_script : Xenops_task.task_handle -> Vm.t -> string -> Rpc.t

    val set_domain_action_request : Vm.t -> domain_action_request option -> unit

    val get_domain_action_request : Vm.t -> domain_action_request option

    val get_hook_args : Vm.id -> string list

    val generate_state_string : Vm.t -> string

    val get_internal_state :
      (string * string) list -> (string * Network.t) list -> Vm.t -> string

    val set_internal_state : Vm.t -> string -> unit

    val balloon_driver_active : Vm.t -> bool
    (** Whether the balloon driver of the VM reports itself active
        (control/balloon-active), false if it does not report *)

    val wait_ballooning :
         ?timeout:float
      -> ?stall_timeout:float
      -> ?may_end_early:(unit -> bool)
      -> Xenops_task.task_handle
      -> Vm.t
      -> unit
    (** Wait while the balloon driver of the VM reports itself active, for at
        most [timeout] seconds, by default additional-ballooning-timeout.
        With [stall_timeout], also end the wait once the memory of the domain
        has not changed for that many seconds, if [may_end_early ()], true by
        default, called only then, returns true.
        Raise Ballooning_timeout_before_migration if it is still active. *)

    val minimum_reboot_delay : float
  end

  module PCI : sig
    val get_state : Vm.id -> Pci.t -> Pci.state

    val plug : Xenops_task.task_handle -> Vm.id -> Pci.t -> bool -> unit

    val unplug : Xenops_task.task_handle -> Vm.id -> Pci.t -> unit

    val get_device_action_request :
      Vm.id -> Pci.t -> device_action_request option

    val dequarantine : Pci.address -> unit
  end

  module VBD : sig
    val set_active : Xenops_task.task_handle -> Vm.id -> Vbd.t -> bool -> unit

    val epoch_begin : Xenops_task.task_handle -> Vm.id -> disk -> bool -> unit

    val epoch_end : Xenops_task.task_handle -> Vm.id -> disk -> unit

    val attach : Xenops_task.task_handle -> Vm.id -> Vbd.t -> unit

    val activate : Xenops_task.task_handle -> Vm.id -> Vbd.t -> unit

    val unplug : Xenops_task.task_handle -> Vm.id -> Vbd.t -> bool -> unit

    val deactivate : Xenops_task.task_handle -> Vm.id -> Vbd.t -> bool -> unit

    val detach : Xenops_task.task_handle -> Vm.id -> Vbd.t -> unit

    val insert : Xenops_task.task_handle -> Vm.id -> Vbd.t -> disk -> unit

    val eject : Xenops_task.task_handle -> Vm.id -> Vbd.t -> unit

    val set_qos : Xenops_task.task_handle -> Vm.id -> Vbd.t -> unit

    val get_state : Vm.id -> Vbd.t -> Vbd.state

    val get_device_action_request :
      Vm.id -> Vbd.t -> device_action_request option
  end

  module VIF : sig
    val set_active : Xenops_task.task_handle -> Vm.id -> Vif.t -> bool -> unit

    val plug : Xenops_task.task_handle -> Vm.id -> Vif.t -> unit

    val unplug : Xenops_task.task_handle -> Vm.id -> Vif.t -> bool -> unit

    val move : Xenops_task.task_handle -> Vm.id -> Vif.t -> Network.t -> unit

    val set_carrier : Xenops_task.task_handle -> Vm.id -> Vif.t -> bool -> unit

    val set_locking_mode :
      Xenops_task.task_handle -> Vm.id -> Vif.t -> Vif.locking_mode -> unit

    val set_ipv4_configuration :
         Xenops_task.task_handle
      -> Vm.id
      -> Vif.t
      -> Vif.ipv4_configuration
      -> unit

    val set_ipv6_configuration :
         Xenops_task.task_handle
      -> Vm.id
      -> Vif.t
      -> Vif.ipv6_configuration
      -> unit

    val set_pvs_proxy :
         Xenops_task.task_handle
      -> Vm.id
      -> Vif.t
      -> Vif.PVS_proxy.t option
      -> unit

    val get_state : Vm.id -> Vif.t -> Vif.state

    val get_device_action_request :
      Vm.id -> Vif.t -> device_action_request option

    val set_trunks :
      Xenops_task.task_handle -> Vm.id -> Vif.t -> Vif.trunks -> unit
  end

  module VGPU : sig
    val start : Xenops_task.task_handle -> Vm.id -> Vgpu.t list -> bool -> unit

    val set_active : Xenops_task.task_handle -> Vm.id -> Vgpu.t -> bool -> unit

    val get_state : Vm.id -> Vgpu.t -> Vgpu.state
  end

  module VUSB : sig
    val plug : Xenops_task.task_handle -> Vm.id -> Vusb.t -> unit

    val unplug : Xenops_task.task_handle -> Vm.id -> Vusb.t -> unit

    val get_state : Vm.id -> Vusb.t -> Vusb.state

    val get_device_action_request :
      Vm.id -> Vusb.t -> device_action_request option
  end

  module UPDATES : sig
    val get : Updates.id option -> int option -> Updates.get_result end

  module DEBUG : sig val trigger : string -> string list -> unit end
end
