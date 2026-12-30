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
(* Copyright (C) 2007 XenSource Inc *)

module D = Debug.Make (struct let name = "stunnel" end)

open Printf
open Xapi_stdext_unix
open Safe_resources

exception Stunnel_binary_missing

exception Stunnel_error of string

exception Stunnel_verify_error of string

let crl_path = "/etc/stunnel/crls"

let cached_stunnel_path = ref None

let stunnel_logger = ref ignore

let timeoutidle = ref None

let init_stunnel_path () =
  cached_stunnel_path :=
    Some
      ( match Sys.getenv_opt "XE_STUNNEL" with
      | Some x ->
          x
      | None ->
          let choices =
            [
              "/opt/xensource/libexec/stunnel/stunnel"
            ; "/usr/sbin/stunnel4"
            ; "/usr/sbin/stunnel"
            ; "/usr/bin/stunnel4"
            ; "/usr/bin/stunnel"
            ]
          in

          let choose l =
            match
              List.find_opt
                (fun el ->
                  try Unix.access el [Unix.X_OK] ; true with _ -> false
                )
                l
            with
            | Some p ->
                p
            | None ->
                raise Stunnel_binary_missing
          in
          let path = choose choices in
          path
      )

let stunnel_path () =
  if Option.is_none !cached_stunnel_path then init_stunnel_path () ;
  Option.get !cached_stunnel_path

module Unsafe = struct
  (** These functions are not safe in a multithreaded program *)

  (* Low-level (unsafe) function which forks, runs a 'pre_exec' function and
     	 then executes some other binary. It makes sure to catch any exception thrown by
     	 exec* so that we don't end up with two ocaml processes. *)
  let fork_and_exec ?(pre_exec = fun () -> ()) ?env argv0 (args : string list) =
    let args = Array.of_list (argv0 :: args) in
    let pid = Unix.fork () in
    if pid = 0 then
      try
        pre_exec () ;
        (* CA-18955: xapi now runs with priority -3. We then set his sons priority to 0. *)
        ignore (Unix.nice (-Unix.nice 0) : int) ;
        ignore (Unix.setsid () : int) ;
        match env with
        | None ->
            Unix.execv argv0 args
        | Some env ->
            Unix.execve argv0 args env
      with _ -> exit 1
    else
      pid

  (* File descriptor operations to be performed after a fork.
   * These are all safe in the presence of threads *)
  type fd_operation = Dup2 of Unix.file_descr * Unix.file_descr

  let do_fd_operation = function Dup2 (a, b) -> Unix.dup2 a b
end

type pid =
  | StdFork of int  (** we forked and exec'ed. This is the pid *)
  | FEFork of Forkhelpers.pidty  (** the forkhelpers module did it for us. *)
  | Nopid

let getpid ty =
  match ty with
  | StdFork pid ->
      pid
  | FEFork pid ->
      Forkhelpers.getpid pid
  | Nopid ->
      failwith "No pid!"

type verify = VerifyPeer | CheckHost

type verification_config = {
    sni: string option
  ; verify: verify
  ; cert_bundle_path: string
  ; crl_dir: string option
}

type t = {
    mutable pid: pid
  ; fd: Unixfd.t
  ; host: string
  ; port: int
  ; connected_time: float
  ; unique_id: int option
  ; mutable logfile: string
  ; verified: verification_config option
}

let appliance =
  {
    sni= None
  ; verify= CheckHost
  ; cert_bundle_path= "/etc/stunnel/xapi-stunnel-ca-bundle.pem"
  ; crl_dir= Some crl_path
  }

let pool =
  {
    sni= Some "pool"
  ; verify= VerifyPeer
  ; cert_bundle_path= "/etc/stunnel/xapi-pool-ca-bundle.pem"
  ; crl_dir= None
  }

let world = {appliance with cert_bundle_path= "/etc/ssl/certs/ca-bundle.crt"}

let external_host ext_host_cert_file =
  {
    sni= None
  ; verify= VerifyPeer
  ; cert_bundle_path= ext_host_cert_file
  ; crl_dir= None
  }

let debug_conf_of_bool verbose : string =
  if verbose then
    "debug=authpriv.7"
  else
    "debug=authpriv.5"

let debug_conf_of_env () : string =
  Option.value (Sys.getenv_opt "debug_stunnel") ~default:""
  |> String.lowercase_ascii
  |> fun x -> List.mem x ["yes"; "true"; "1"] |> debug_conf_of_bool

module Openssl = struct
  (* The OpenSSL-rendered cipher list and ECDHE curve the stunnel client
     negotiates, re-exported from the single source of truth in Tls_policy so
     callers that must match it (the ktls-helper, which replaces the
     per-migration stunnel client) share one definition instead of keeping a
     second copy that can drift. *)
  let default_ciphers = Tls_policy.Openssl.default_ciphers

  let default_curve = Tls_policy.Openssl.default_curve
end

let config_file ?(accept = None) config host port =
  ( match config with
  | None ->
      D.debug "client cert verification %s:%d: None" host port
  | Some {sni= Some x; cert_bundle_path; _} ->
      D.debug "client cert verification %s:%d: SNI=%s path=%s" host port x
        cert_bundle_path
  | Some {sni= None; cert_bundle_path; _} ->
      D.debug "client cert verification %s:%d: path=%s" host port
        cert_bundle_path
  ) ;
  let is_fips =
    Inventory.inventory_filename := "/etc/xensource-inventory" ;
    try bool_of_string (Inventory.lookup ~default:"false" "CC_PREPARATIONS")
    with _ -> false
  in
  String.concat "\n"
  @@ List.concat
       [
         [
           "client=yes"
         ; "foreground=yes"
         ; "socket = r:TCP_NODELAY=1"
         ; "socket = r:SO_KEEPALIVE=1"
         ; "socket = a:SO_KEEPALIVE=1"
         ; ( match !timeoutidle with
           | None ->
               ""
           | Some x ->
               Printf.sprintf "TIMEOUTidle = %d" x
           )
         ]
       ; ( if is_fips then
             ["fips=yes"]
           else
             ["fips=no"]
         )
       ; [debug_conf_of_env ()]
       ; ( match accept with
         | Some (`Local_host_port (h, p)) ->
             [
               "[client-proxy]"
             ; Printf.sprintf "accept=%s:%s" h (string_of_int p)
             ]
         | Some (`Unix_socket_path path) ->
             ["[client-proxy]"; Printf.sprintf "accept=%s" path]
         | None ->
             []
         )
       ; [Printf.sprintf "connect=%s:%d" host port]
       ; [
           Printf.sprintf "sslVersion = %s" Tls_policy.Openssl.default_version
         ; Printf.sprintf "ciphers = %s" Tls_policy.Openssl.default_ciphers
         ; Printf.sprintf "curve = %s" Tls_policy.Openssl.default_curve
         ]
       ; ( match config with
         | None ->
             []
         | Some {sni; verify; cert_bundle_path; crl_dir} ->
             List.rev_append
               ( match verify with
               | VerifyPeer ->
                   ["verifyPeer=yes"]
               | CheckHost ->
                   [sprintf "checkHost=%s" host; "verifyChain=yes"]
               )
               [
                 ""
               ; "# use SNI to request a specific cert. CAfile contains"
               ; "# public certs of all hosts in the pool and must contain"
               ; "# the cert of the server we connect to"
               ; (match sni with None -> "" | Some s -> sprintf "sni = %s" s)
               ; sprintf "CAfile=%s" cert_bundle_path
               ; Option.fold ~none:""
                   ~some:(fun crl_dir ->
                     match Sys.readdir crl_dir with
                     | [||] ->
                         ""
                     | _ ->
                         sprintf "CRLpath=%s" crl_dir
                     | exception _ ->
                         ""
                   )
                   crl_dir
               ]
         )
       ; [""]
       ]

let ignore_exn f x = try f x with _ -> ()

(* How long to wait for a disconnected stunnel child *)
let disconnect_wait_timeout = Mtime.Span.(30 * s)

(* [reap_within nohang duration] polls [nohang] until the child is reaped or
   [duration] elapses. Returns exit status if exited, 0 otherwise *)
let reap_within nohang duration =
  let timer = Clock.Timer.start ~duration in
  let rec poll delay =
    match nohang () with
    | 0, _ when not (Clock.Timer.has_expired timer) ->
        Unix.sleepf delay ;
        poll (Float.min (delay *. 2.) 0.1)
    | res ->
        res
  in
  poll 0.001

(** State of child after [disconnect_with_pid] *)
type reaped = Exited | Killed | Running

let disconnect_with_pid ?(wait = true) ?(force = false) pid =
  let do_disc ~nohang ~blocking pid =
    let nohang () =
      try nohang ()
      with Unix.Unix_error (Unix.ECHILD, _, _) -> (pid, Unix.WEXITED 0)
    in
    let waited =
      if wait then
        reap_within nohang disconnect_wait_timeout
      else
        nohang ()
    in
    match waited with
    | 0, _ ->
        (* Still running *)
        if force || wait then (
          ignore_exn (Unix.kill pid) Sys.sigkill ;
          ( try ignore (blocking () : int * Unix.process_status)
            with Unix.Unix_error (Unix.ECHILD, _, _) -> ()
          ) ;
          Killed
        ) else
          Running
    | _ ->
        Exited
  in
  match pid with
  | FEFork fpid ->
      do_disc
        ~nohang:(fun () -> Forkhelpers.waitpid_nohang fpid)
        ~blocking:(fun () -> Forkhelpers.waitpid fpid)
        (Forkhelpers.getpid fpid)
  | StdFork pid ->
      do_disc
        ~nohang:(fun () -> Unix.waitpid [Unix.WNOHANG] pid)
        ~blocking:(fun () -> Unix.waitpid [] pid)
        pid
  | Nopid ->
      Exited

let disconnect ?(wait = true) ?(force = false) x =
  ignore_exn Unixfd.safe_close x.fd ;
  ( match x.pid with
  | Nopid ->
      (* already disconnected, or moved *)
      ()
  | StdFork _ | FEFork _ -> (
    match disconnect_with_pid ~wait ~force x.pid with
    | Killed ->
        D.warn "stunnel %d had to be killed: a peer still held its stdio"
          (getpid x.pid)
    | Exited ->
        D.debug "stunnel disconnect: peer exited"
    | Running ->
        D.debug "stunnel disconnect: peer still running"
  )
  ) ;
  (* make disconnect idempotent, need to do it here,
     due to the recursive call *)
  x.pid <- Nopid

(* With some probability, stunnel fails during its startup code before it reads
   the config data from us. Therefore we get a SIGPIPE writing the config data.
   Assuming SIGPIPE has been ignored, catch the failing write and throw this
   exception instead *)
exception Stunnel_initialisation_failed

(* Internal function which may throw Stunnel_initialisation_failed *)
let attempt_one_connect ?(use_fork_exec_helper = true)
    ?(write_to_log = fun _ -> ()) ?(extended_diagnosis = false) data_channel
    verify_cert host port =
  Unixfd.with_pipe () ~loc:__LOC__ @@ fun config_out config_in ->
  let config_out_uuid = Uuidx.(to_string (make ())) in
  let config_out_fd =
    string_of_int (Unixext.int_of_file_descr Unixfd.(!config_out))
  in
  let configs = [(config_out_uuid, Unixfd.(!config_out))] in
  let args =
    [
      "-fd"
    ; ( if use_fork_exec_helper then
          config_out_uuid
        else
          config_out_fd
      )
    ]
  in
  let start sock_of_stunnel config =
    Forkhelpers.with_logfile_fd "stunnel" ~delete:(not extended_diagnosis)
      (fun logfd ->
        let path = stunnel_path () in
        let fds_needed, fdops, sock =
          match sock_of_stunnel with
          | Some s ->
              ( [Unixfd.(!config_out); Unix.stdin; Unix.stdout; Unix.stderr]
              , [
                  Unsafe.Dup2 (Unixfd.(!s), Unix.stdin)
                ; Unsafe.Dup2 (Unixfd.(!s), Unix.stdout)
                ; Unsafe.Dup2 (logfd, Unix.stderr)
                ]
              , Some Unixfd.(!s)
              )
          | None ->
              ([], [], None)
        in
        let pid =
          if use_fork_exec_helper || Option.is_none sock_of_stunnel then
            FEFork
              (Forkhelpers.safe_close_and_exec sock sock (Some logfd) configs
                 path args
              )
          else
            StdFork
              (Unsafe.fork_and_exec
                 ~pre_exec:(fun _ ->
                   List.iter Unsafe.do_fd_operation fdops ;
                   Unixext.close_all_fds_except fds_needed
                 )
                 path args
              )
        in
        Unixfd.safe_close config_out ;
        (* The sock_of_stunnel has been passed to stunnel process. Close it in XAPI *)
        Option.iter (fun s -> Unixfd.safe_close s) sock_of_stunnel ;
        (* Catch the occasional initialisation failure of stunnel: *)
        try
          let len = String.length config in
          let n =
            Unix.write Unixfd.(!config_in) (Bytes.of_string config) 0 len
          in
          if n < len then (
            ignore (disconnect_with_pid ~wait:false ~force:true pid : reaped) ;
            raise Stunnel_initialisation_failed
          ) ;
          Unixfd.safe_close config_in ;
          pid
        with Unix.Unix_error (err, fn, arg) ->
          write_to_log
            (Printf.sprintf
               "Caught Unix.Unix_error(%s, %s, %s); raising \
                Stunnel_initialisation_failed"
               (Unix.error_message err) fn arg
            ) ;
          ignore (disconnect_with_pid ~wait:false ~force:true pid : reaped) ;
          raise Stunnel_initialisation_failed
    )
  in
  let result =
    match data_channel with
    | `Local_host_port (h, p) ->
        (* The stunnel will listen on a local host and port *)
        let config =
          config_file
            ~accept:(Some (`Local_host_port (h, p)))
            verify_cert host port
        in
        start None config
    | `Unix_socket s ->
        (* The stunnel will listen on a UNIX socket *)
        let config = config_file verify_cert host port in
        start (Some s) config
    | `Unix_socket_path path ->
        (* The stunnel will listen on a UNIX socket path *)
        let config =
          config_file
            ~accept:(Some (`Unix_socket_path path))
            verify_cert host port
        in
        start None config
  in
  (* Tidy up any remaining unclosed fds *)
  match result with
  | Forkhelpers.Success (log, pid) ->
      if extended_diagnosis then write_to_log "stunnel start" ;
      (pid, log)
  | Forkhelpers.Failure (log, exn) ->
      write_to_log ("stunnel abort: Log from stunnel: [" ^ log ^ "]") ;
      raise exn

(** To cope with a slightly unreliable stunnel, attempt to retry to make
    the connection a number of times. *)
let rec retry f = function
  | 0 ->
      raise Stunnel_initialisation_failed
  | n -> (
    try f ()
    with Stunnel_initialisation_failed ->
      (* Leave a few seconds between each attempt *)
      Thread.delay 3. ;
      retry f (n - 1)
  )

(** Establish a fresh stunnel to a (host, port)
    @param extended_diagnosis If true, the stunnel log file will not be
    deleted.  Instead, it is the caller's responsibility to delete it.  This
    allows the caller to use diagnose_failure below if stunnel fails.  *)
let with_connect ?unique_id ?use_fork_exec_helper ?write_to_log ~verify_cert
    ?(extended_diagnosis = false) host port f =
  let _ =
    match write_to_log with
    | Some logger ->
        stunnel_logger := logger
    | None ->
        ()
  in
  retry
    (fun () ->
      Unixfd.with_socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 ~loc:__LOC__
      @@ fun sock_of_stunnel sock_of_xapi ->
      let pid, logfile =
        attempt_one_connect ?use_fork_exec_helper ?write_to_log
          ~extended_diagnosis (`Unix_socket sock_of_stunnel) verify_cert host
          port
      in
      D.debug "Started a client (pid:%s): -> %s:%s"
        (string_of_int (getpid pid))
        host (string_of_int port) ;
      let t =
        {
          pid
        ; fd= sock_of_xapi
        ; host
        ; port
        ; connected_time= Unix.gettimeofday ()
        ; unique_id
        ; logfile
        ; verified= verify_cert
        }
      in
      Xapi_stdext_pervasives.Pervasiveext.finally
        (fun () -> f t)
        (fun () -> disconnect t)
    )
    5

let with_client_proxy_systemd_service ~verify_cert ~remote_host ~remote_port
    ~local_host ~local_port ~service f =
  let cmd_path = stunnel_path () in
  let config =
    config_file
      ~accept:(Some (`Local_host_port (local_host, local_port)))
      verify_cert remote_host remote_port
  in
  let stop () = ignore (Fe_systemctl.stop ~service) in
  (* Try stopping anyway before starting it. *)
  ignore_exn stop () ;
  let conf_path, out = Filename.open_temp_file service ".conf" in
  let finally = Xapi_stdext_pervasives.Pervasiveext.finally in
  finally
    (fun () ->
      finally (fun () -> output_string out config) (fun () -> close_out out) ;
      finally
        (fun () ->
          Fe_systemctl.start_transient ~service cmd_path [conf_path] ;
          f ()
        )
        (fun () -> ignore_exn stop ())
    )
    (fun () -> Unixext.unlink_safe conf_path)

let diagnose_failure st_proc =
  Unixext.with_input_channel st_proc.logfile @@ fun ic ->
  match Stunnel_log_scanner.check_stunnel_logfile ~ic !stunnel_logger with
  | Error (Stunnel_error.Certificate_verify reason) ->
      raise (Stunnel_verify_error reason)
  | Error (Stunnel_error.Stunnel reason) ->
      raise (Stunnel_error reason)
  | _ ->
      ()

module UnixSocketProxy = struct
  (** Handle for a long-running stunnel proxy *)
  type t = {
      proxy_pid: pid
    ; proxy_socket_path: string
    ; proxy_logfile: string
    ; proxy_log_ic: in_channel
  }

  let socket_path handle = handle.proxy_socket_path

  (** Generate a unique UNIX socket path for the stunnel proxy *)
  let generate_socket_path ~remote_host ~remote_port =
    let uuid = Uuidx.(to_string (make ())) in
    Printf.sprintf "/tmp/stunnel-proxy-%s-%d-%s.sock" remote_host remote_port
      uuid

  let kill pid =
    match pid with
    | StdFork _ | FEFork _ -> (
      try Unix.kill (getpid pid) Sys.sigkill
      with Unix.Unix_error (Unix.ESRCH, _, _) -> ()
    )
    | Nopid ->
        ()

  let diagnose handle =
    let ic = handle.proxy_log_ic in
    Stunnel_log_scanner.check_stunnel_logfile ~ic (fun s -> !stunnel_logger s)

  let start ~verify_cert ~remote_host ~remote_port ?unix_socket_path
      ?socket_mode () =
    let ( let* ) = Result.bind in
    let open Stunnel_error in
    let unix_socket_path =
      match unix_socket_path with
      | Some path ->
          path
      | None ->
          generate_socket_path ~remote_host ~remote_port
    in
    Unixext.unlink_safe unix_socket_path ;
    let write_to_log = D.debug "%s: %s" __FUNCTION__ in
    let* pid, logfile =
      try
        attempt_one_connect ~write_to_log ~extended_diagnosis:true
          (`Unix_socket_path unix_socket_path) verify_cert remote_host
          remote_port
        |> Result.ok
      with
      | Stunnel_initialisation_failed ->
          Error (Stunnel "stunnel initialisation failed")
      | Stunnel_error reason ->
          Error (Stunnel reason)
      | Stunnel_verify_error reason ->
          Error (Certificate_verify reason)
      | exn ->
          Error (Certificate_verify (Printexc.to_string exn))
    in
    let ic = open_in logfile in
    let clean_up () =
      close_in ic ;
      kill pid ;
      ignore (disconnect_with_pid pid : reaped) ;
      Unixext.unlink_safe unix_socket_path ;
      Unixext.unlink_safe logfile
    in
    let* _ =
      Stunnel_log_scanner.wait_for_configuration_success ~ic
      |> Result.map_error (fun e ->
          D.error "%s: stunnel init failed" __FUNCTION__ ;
          clean_up () ;
          e
      )
    in
    let* () =
      if Sys.file_exists unix_socket_path then (
        D.debug "%s: unix socket %s created" __FUNCTION__ unix_socket_path ;
        Ok ()
      ) else (
        D.error "%s: unix socket %s not created" __FUNCTION__ unix_socket_path ;
        clean_up () ;
        Error (Stunnel "stunnel failed to create unix socket")
      )
    in
    Option.iter
      (fun mode ->
        D.debug "chmod %s to %o" unix_socket_path mode ;
        Unix.chmod unix_socket_path mode
      )
      socket_mode ;
    D.debug "%s: started stunnel proxy (pid:%d):%s -> %s:%d log: %s"
      __FUNCTION__ (getpid pid) unix_socket_path remote_host remote_port logfile ;

    let handle =
      {
        proxy_pid= pid
      ; proxy_socket_path= unix_socket_path
      ; proxy_logfile= logfile
      ; proxy_log_ic= ic
      }
    in
    Ok handle

  let stop handle =
    kill handle.proxy_pid ;
    ignore (disconnect_with_pid handle.proxy_pid : reaped) ;
    Unixext.unlink_safe handle.proxy_socket_path ;
    close_in handle.proxy_log_ic ;
    Unixext.unlink_safe handle.proxy_logfile ;
    D.debug "%s: stopped stunnel proxy (pid:%d):%s" __FUNCTION__
      (getpid handle.proxy_pid) handle.proxy_socket_path

  let with_proxy ~verify_cert ~remote_host ~remote_port ?unix_socket_path
      ?socket_mode f =
    match
      start ~verify_cert ~remote_host ~remote_port ?unix_socket_path
        ?socket_mode ()
    with
    | Error _ as e ->
        e
    | Ok handle ->
        let finally = Xapi_stdext_pervasives.Pervasiveext.finally in
        finally (fun () -> f handle) (fun () -> stop handle)
end

(** Fetch the server certificate from a remote host.
    Uses openssl s_client to connect and retrieve the certificate in PEM format.
    This is useful for TOFU (Trust-On-First-Use) scenarios. *)
let fetch_server_cert ~remote_host ~remote_port =
  try
    let timeout = Mtime.Span.(30 * s) in
    let openssl = !Constants.openssl_path in
    (* First get the certificate with s_client *)
    let s_client_args =
      [
        "s_client"
      ; "-connect"
      ; Printf.sprintf "%s:%d" remote_host remote_port
      ; "-showcerts"
      ]
    in
    let cert_output, _ =
      Forkhelpers.execute_command_get_output_send_stdin ~timeout openssl
        s_client_args ""
    in
    (* Then parse it with x509 to get PEM format *)
    let x509_args = ["x509"; "-outform"; "PEM"] in
    let pem_output, _ =
      Forkhelpers.execute_command_get_output_send_stdin ~timeout openssl
        x509_args cert_output
    in
    if
      String.length pem_output > 0
      && Astring.String.is_infix ~affix:"BEGIN CERTIFICATE" pem_output
    then
      Some (String.trim pem_output)
    else
      None
  with _ -> None

(* If we reach here the whole stunnel log should have been gone through
   (possibly printed/logged somewhere. No necessity to raise an exception,
   since when this function being called, there is usually some exception
   already existing in the caller's context, and it's not necessary always a
   stunnel error.
*)

let test host port =
  let counter = ref 0 in
  while true do
    with_connect ~write_to_log:print_endline host ~verify_cert:None port
      disconnect ;
    incr counter ;
    if !counter mod 100 = 0 then (
      Printf.printf "Ran stunnel %d times\n" !counter ;
      flush stdout
    )
  done

let move_out_exn t =
  let moved = {t with fd= Safe.move_exn t.fd} in
  t.pid <- Nopid ;
  moved

let with_moved_exn t f =
  Safe.within (Safe.move_exn t.fd) @@ fun fd -> f {t with fd}

let safe_release t = disconnect ~wait:false ~force:true t
