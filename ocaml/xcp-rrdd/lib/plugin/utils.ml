(*
 * Copyright (C) 2013 Citrix Systems Inc.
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

let now () = Unix.gettimeofday ()

let cut str =
  Astring.String.fields ~empty:false ~is_sep:(fun c -> c = ' ' || c = '\t') str

let list_directory_unsafe name =
  let handle = Unix.opendir name in
  let rec read_directory_contents acc handle =
    try
      let next_entry = Unix.readdir handle in
      read_directory_contents (next_entry :: acc) handle
    with End_of_file -> List.rev acc
  in
  Xapi_stdext_pervasives.Pervasiveext.finally
    (fun () -> read_directory_contents [] handle)
    (fun () -> Unix.closedir handle)

let list_directory_entries_unsafe dir =
  let dirlist = list_directory_unsafe dir in
  List.filter (fun x -> x <> "." && x <> "..") dirlist
