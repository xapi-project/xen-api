(*
 * Copyright (C) 2026 Vates.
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

module type S = sig
  module Fixed : sig
    type t

    val create : description:string -> program:string -> args:string list -> t

    val run :
         t
      -> read_out_line:(string -> 'a option)
      -> read_err_line:(string -> 'b option)
      -> 'a list * 'b list
  end

  module Varying : sig
    type t

    val create : description:string -> program:string -> t

    val run :
         t
      -> args:string list
      -> read_out_line:(string -> 'a option)
      -> read_err_line:(string -> 'b option)
      -> 'a list * 'b list
  end
end

module Make (D : Debug.DEBUG) = struct
  let command_line program args = String.concat " " (program :: args)

  let log_command ~description ~program ~args =
    D.debug "%s: running %s" description (command_line program args)

  let exec ~description ~program ~args ~read_out_line ~read_err_line =
    (* create pipes for reading from the command's output *)
    let out_readme, out_writeme = Unix.pipe () in
    let err_readme, err_writeme = Unix.pipe () in
    let pid =
      Forkhelpers.safe_close_and_exec None (Some out_writeme) (Some err_writeme)
        [] program args
    in
    Unix.close out_writeme ;
    Unix.close err_writeme ;
    let read_and_close f fd =
      let in_channel = Unix.in_channel_of_descr fd in
      let f acc line = match f line with None -> acc | Some v -> v :: acc in
      Xapi_stdext_pervasives.Pervasiveext.finally
        (fun () ->
          Xapi_stdext_unix.Unixext.lines_fold f [] in_channel |> List.rev
        )
        (fun () -> Unix.close fd)
    in
    let stdout = read_and_close read_out_line out_readme in
    let stderr = read_and_close read_err_line err_readme in
    let pid, status = Forkhelpers.waitpid pid in
    let cmd = command_line program args in
    ( match status with
    | Unix.WEXITED 0 ->
        ()
    | Unix.WEXITED n ->
        D.debug "%s: %s (process %d) exited with code %d" description cmd pid n
    | Unix.WSIGNALED s ->
        D.debug "%s: %s (process %d) was killed by signal %a" description cmd
          pid Debug.Pp.signal s
    | Unix.WSTOPPED s ->
        D.debug "%s: %s (process %d) was stopped by signal %a" description cmd
          pid Debug.Pp.signal s
    ) ;
    (stdout, stderr)

  module Fixed = struct
    type t = {
        description: string
      ; program: string
      ; args: string list
      ; mutable logged: bool
    }

    let create ~description ~program ~args =
      {description; program; args; logged= false}

    let run t ~read_out_line ~read_err_line =
      let {description; program; args; _} = t in
      if not t.logged then (
        log_command ~description ~program ~args ;
        t.logged <- true
      ) ;
      exec ~description ~program ~args ~read_out_line ~read_err_line
  end

  module Varying = struct
    type t = {
        description: string
      ; program: string
      ; mutable last_args: string list option
            (** Arguments of the previous run; [None] before the first run *)
    }

    let create ~description ~program = {description; program; last_args= None}

    let run t ~args ~read_out_line ~read_err_line =
      let {description; program; _} = t in
      if t.last_args <> Some args then (
        log_command ~description ~program ~args ;
        t.last_args <- Some args
      ) ;
      exec ~description ~program ~args ~read_out_line ~read_err_line
  end
end
