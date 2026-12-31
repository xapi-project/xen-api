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

(* Be careful when adding, removing or modifying commands. The CLI interface
   is expected to be extremely stable. Please keep the following in mind when
   making changes:
     1. backwards compatibility support. E.g. a very old CLI client may need to
        be supported still,
     2. a new command should be one for general purpose only rather than for a
        specific usage. *)

(** Command sent by the server to the client. *)
type command =
  | Print of string
  | Debug of string  (** debug message to optionally display *)
  | Load of string  (** filename *)
  | HttpGet of string * string  (** filename, URL *)
  | HttpPut of string * string  (** filename, URL *)
  | HttpConnect of string  (** URL *)
  | Prompt  (** request the user enter some text *)
  | Exit of int  (** exit with a success or failure code *)
  | Error of string * string list  (** code, params *)
  | PrintStderr of string  (** print something to stderr *)

(** In response to a server command, the client sends one of these.
    If the command was "Load" or "Prompt" then the client sends a list
    of data chunks. *)
type response = OK | Wait | Failed

(** When streaming binary data, send in chunks with a known length and a
    special End marker at the end. *)
type blob_header = Chunk of int32 | End

type message = Command of command | Response of response | Blob of blob_header

val major : int
(** Major version of the protocol, which must be the same on the client and on
    the server *)

val minor : int

val string_of_message : message -> string

val marshal_message : message -> string

(** A string being unmarshalled, and the offset of the next value in it *)
type context = string * int

val unmarshal_message : context -> message * context

val marshal : Unix.file_descr -> message -> unit
(** Marshal a message to a file descriptor prefixing it with total header length *)

exception Unmarshal_failure of exn * string

val unmarshal : Unix.file_descr -> message
(** Unmarshal a message from a file descriptor *)

val marshal_protocol : Unix.file_descr -> unit

exception Not_a_cli_server

val unmarshal_protocol : Unix.file_descr -> int * int

(** {2 Names of downloaded files chosen by the server}

    The xe client writes a downloaded file only if its name appears on its
    command line, or if [is_server_filename_accepted] accepts it. *)

val is_valid_hostname : string -> bool
(** [is_valid_hostname s] holds if [s] is made of ASCII letters, digits, '-'
    and '.', does not start or end with '-', and is 1 to 64 characters long. *)

val is_server_filename_accepted : command:string -> string -> bool
(** [is_server_filename_accepted ~command name] holds if the xe client may
    write a file called [name], chosen by the server, while running [command].
    For host-get-system-status, [name] must be of the form
    system_status-<timestamp>-<hostname>.<tar|tar.bz2|zip>, with a UTC
    timestamp in the ISO 8601 basic format (20261110T163518Z) and a host name
    accepted by [is_valid_hostname]. Such a name contains no '/' and does not
    start with a dot, so the file is created in the current directory and is
    not hidden. *)
