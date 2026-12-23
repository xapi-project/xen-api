(*
 * Copyright (C) 2006-2011 Citrix Systems Inc.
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

open Storage_interface

val vdi_read_write_m : Mutex.t

val vdi_read_write : (Sr.t * Vdi.t, bool) Hashtbl.t

val vdi_info_of_vdi_rec : Context.t -> API.vDI_t -> Storage_interface.vdi_info

module SMAPIv1 : Server_impl

(** The implementation of DATA.import_activate and DATA.get_nbd_server for
    SMAPIv1, given the datapath's attach info, which only the wrapper holds. *)
module Datapath (Impl : Server_impl) : sig
  val import_activate :
       Impl.context
    -> dbg:debug_info
    -> dp:dp
    -> sr:sr
    -> vdi:vdi
    -> vm:vm
    -> backend
    -> sock_path
  (** [import_activate context ~dbg ~dp ~sr ~vdi ~vm attach_info] is the
      socket that receives the data written into [vdi]: its tapdisk, or the
      SM backend when that mirrors [vdi] itself. *)

  val get_nbd_server :
    Impl.context -> dbg:debug_info -> sr:sr -> vdi:vdi -> backend -> sock_path
  (** [get_nbd_server context ~dbg ~sr ~vdi attach_info] is the NBD server of
      [vdi]: its tapdisk, or the one in [attach_info] when the SM backend
      mirrors [vdi] itself. *)
end
