(*
 * Copyright (C) 2026 Cloud Software Group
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

type t =
  [`inherited | `enabled | `disabled | `adopted | `not_checked | `_external]

type effective = [`enabled | `disabled | `adopted | `not_checked | `_external]

let default = `disabled

let effective ~(own : t) ~holds_partition ~(group : t) : effective =
  match (own, holds_partition, group) with
  | (#effective as own), _, _ ->
      own
  | `inherited, true, _ ->
      `enabled
  | `inherited, false, (#effective as group) ->
      group
  | `inherited, false, `inherited ->
      default
