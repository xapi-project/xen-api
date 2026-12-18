(*
 * Copyright (C) 2010-2011 Citrix Systems Inc.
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
module Sexp = Sexplib0.Sexp
open Sexplib0.Sexp_conv

module Type = struct
  type t = String | Set  (** of strings *) | Pairs  (** of strings *)
  [@@deriving sexp_of]

  exception Error of t * t

  let _ =
    Printexc.register_printer (function
      | Error (expected, actual) ->
          Some
            (Printf.sprintf "Schema.Type.Error: expected %s; received %s"
               (Sexp.to_string_hum (sexp_of_t expected))
               (Sexp.to_string_hum (sexp_of_t actual))
            )
      | _ ->
          None
      )
end

module Value = struct
  type t =
    | String of string
    | Set of string list
    | Pairs of (string * string) list
  [@@deriving sexp_of]

  let string s = String s

  let set xs = Set xs

  let pairs xs = Pairs xs

  let marshal = function
    | String x ->
        x
    | Set xs ->
        String_marshall_helper.set (fun x -> x) xs
    | Pairs xs ->
        String_marshall_helper.map (fun x -> x) (fun x -> x) xs

  let unmarshal ty x =
    match ty with
    | Type.String ->
        String x
    | Type.Set ->
        Set (String_unmarshall_helper.set (fun x -> x) x)
    | Type.Pairs ->
        Pairs (String_unmarshall_helper.map (fun x -> x) (fun x -> x) x)

  module Unsafe_cast = struct
    let string = function
      | String x ->
          x
      | Set _ ->
          raise (Type.Error (Type.String, Type.Set))
      | Pairs _ ->
          raise (Type.Error (Type.String, Type.Pairs))

    let set = function
      | Set xs ->
          xs
      | String _ ->
          raise (Type.Error (Type.Set, Type.String))
      | Pairs _ ->
          raise (Type.Error (Type.Set, Type.Pairs))

    let pairs = function
      | Pairs x ->
          x
      | String _ ->
          raise (Type.Error (Type.Pairs, Type.String))
      | Set _ ->
          raise (Type.Error (Type.Pairs, Type.Set))
  end
end

(** We have a Value.t *)
type present = [`Present of Value.t]

(** We don't have a Value.t. For backwards compatibility with DB RPC protocols. *)
type absent = [`Absent]

type maybe = [present | absent]

module CachedValue = struct
  type marshalled = Marshalled of string | Not_yet of Value.t

  (* Concurrent first reads may both marshal, but they store equal strings,
     so a plain get and set is enough. *)
  type !+'a t = {v: 'a; marshalled: marshalled Atomic.t}

  (* Maps must be marshalled on write to reject empty keys. *)
  let v v =
    let marshalled =
      match v with
      | Value.Set _ ->
          Not_yet v
      | Value.String _ | Value.Pairs _ ->
          Marshalled (Value.marshal v)
    in
    {v= `Present v; marshalled= Atomic.make marshalled}

  let of_string marshalled =
    {v= `Absent; marshalled= Atomic.make (Marshalled marshalled)}

  let string_of t =
    match Atomic.get t.marshalled with
    | Marshalled s ->
        s
    | Not_yet v ->
        let s = Value.marshal v in
        Atomic.set t.marshalled (Marshalled s) ;
        s

  let value_of {v= `Present v; _} = v

  let unmarshal ty t =
    match t.v with
    | `Present v ->
        v
    | `Absent ->
        Value.unmarshal ty (string_of t)

  let of_typed_string ty marshalled =
    let v = Value.unmarshal ty marshalled in
    {v= `Present v; marshalled= Atomic.make (Marshalled marshalled)}

  let maybe_unmarshal ty = function
    | {v= `Present _; _} as p ->
        p
    | {v= `Absent; _} as t ->
        of_typed_string ty (string_of t)

  let open_present ({v= `Present _; _} as t) = t
end

type cached_value = present CachedValue.t

type maybe_cached_value = maybe CachedValue.t

module Column = struct
  type t = {
      name: string
    ; persistent: bool  (** see is_field_persistent *)
    ; empty: Value.t  (** fresh value used when loading non-persistent fields *)
    ; default: Value.t option
          (** if column is missing, this is default value is used *)
    ; ty: Type.t  (** the type of the value in the column *)
    ; issetref: bool
          (** only so we can special case set refs in the interface *)
  }
  [@@deriving sexp_of]

  let name_of t = t.name
end

let tabulate ks ~key_fn =
  let tbl = Hashtbl.create 64 in
  List.iter (fun c -> Hashtbl.replace tbl (key_fn c) c) ks ;
  tbl

let values_of_table tbl = Hashtbl.fold (fun _ v vs -> v :: vs) tbl []

module Table = struct
  type t' = {name: string; columns: Column.t list; persistent: bool}
  [@@deriving sexp_of]

  type t = {
      name: string
    ; columns: (string, Column.t) Hashtbl.t
    ; persistent: bool
  }

  let t'_of_t : t -> t' =
   fun (t : t) ->
    let ({name; columns; persistent} : t) = t in
    let columns = values_of_table columns in
    {name; columns; persistent}

  let t_of_t' : t' -> t =
   fun (t' : t') ->
    let ({name; columns; persistent} : t') = t' in
    let columns = tabulate columns ~key_fn:Column.name_of in
    {name; columns; persistent}

  let sexp_of_t t =
    let t' = t'_of_t t in
    sexp_of_t' t'

  let find name (t : t) =
    match Hashtbl.find_opt t.columns name with
    | Some c ->
        c
    | _ ->
        raise (Db_exn.DBCache_NotFound ("missing column", t.name, name))

  let create ~name ~columns ~persistent : t =
    let columns =
      let tbl = Hashtbl.create 64 in
      List.iter (fun c -> Hashtbl.add tbl c.Column.name c) columns ;
      tbl
    in
    {name; columns; persistent}

  let name_of t = t.name
end

type relationship = OneToMany of string * string * string * string
[@@deriving sexp_of]

module Database = struct
  type t' = {tables: Table.t list} [@@deriving sexp_of]

  type t = {tables: (string, Table.t) Hashtbl.t}

  let t_of_t' : t' -> t =
   fun (t' : t') ->
    let ({tables} : t') = t' in
    let tables = tabulate tables ~key_fn:Table.name_of in
    {tables}

  let t'_of_t : t -> t' =
   fun (t : t) ->
    let ({tables} : t) = t in
    let tables = values_of_table tables in
    {tables}

  let sexp_of_t t =
    let t' = t'_of_t t in
    sexp_of_t' t'

  let find name t =
    match Hashtbl.find_opt t.tables name with
    | Some tbl ->
        tbl
    | _ ->
        raise (Db_exn.DBCache_NotFound ("missing table", name, ""))

  let of_tables tables =
    let tables = tabulate tables ~key_fn:Table.name_of in
    {tables}
end

(** indexed by table name, a list of (this field, foreign table, foreign field) *)
type foreign = (string * string * string) list [@@deriving sexp_of]

module ForeignMap = struct
  include Map.Make (struct
    type t = string

    let compare = Stdlib.compare
  end)

  type t' = (string * foreign) list [@@deriving sexp_of]

  type m = foreign t

  let sexp_of_m t : Sexp.t =
    let t' = fold (fun key foreign acc -> (key, foreign) :: acc) t [] in
    sexp_of_t' t'
end

type t = {
    major_vsn: int
  ; minor_vsn: int
  ; database: Database.t
        (** indexed by table name, a list of (this field, foreign table, foreign field) *)
  ; one_to_many: ForeignMap.m
  ; many_to_many: ForeignMap.m
}
[@@deriving sexp_of]

let database x = x.database

let table tblname x = Database.find tblname (database x)

let empty =
  {
    major_vsn= 0
  ; minor_vsn= 0
  ; database= {Database.tables= Hashtbl.create 64}
  ; one_to_many= ForeignMap.empty
  ; many_to_many= ForeignMap.empty
  }

let is_table_persistent schema tblname = (table tblname schema).Table.persistent

let is_field_persistent schema tblname fldname =
  let tbl = table tblname schema in
  let col = Table.find fldname tbl in
  tbl.Table.persistent && col.Column.persistent

let table_names schema =
  let tables = (database schema).Database.tables in
  Hashtbl.fold (fun k _ ks -> k :: ks) tables []

let one_to_many tblname schema =
  (* If there is no entry in the map it means that the table has no one-to-many relationships *)
  try ForeignMap.find tblname schema.one_to_many with Not_found -> []

let many_to_many tblname schema =
  (* If there is no entry in the map it means that the table has no many-to-many relationships *)
  try ForeignMap.find tblname schema.many_to_many with Not_found -> []
