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

(* Unprivileged tests; what the types guarantee is not tested *)
module Unixext = Xapi_stdext_unix.Unixext
module L = Gpu_lock

let ms n = Mtime.Span.(n * ms)

let card = Xcp_pci.address_of_string "0000:3b:00.0"

(* The census counts a holder whose descriptors it cannot read (the product runs
   as root), so tests use a file system where other users hold no flock; two
   runs at once on one host may refuse each other, as the magic is fixed *)
let base = List.find Sys.file_exists ["/dev/shm"; Filename.get_temp_dir_name ()]

let world ?(engaged = true) () =
  let dir =
    Filename.concat base
      (Printf.sprintf "gpu-lock-%d-%d" (Unix.getpid ()) (Random.bits ()))
  in
  Unix.mkdir dir 0o700 ;
  at_exit (fun () -> Unixext.rm_rec dir) ;
  let dir = Unix.realpath dir ^ "/lock" in
  (dir ^ "/host.lock", L.create ~dir ~engaged:(fun () -> engaged) ())

let run ?(timeout = ms 300) lock =
  let count ~keep_fds ~bounds:_ = List.length keep_fds in
  try Ok (L.with_lock lock (Vf_enable card) ~timeout count)
  with L.Refused r -> Error r

let bounds_seen lock =
  let hangs = Option.iter (fun _ -> raise Forkhelpers.Subprocess_timeout) in
  let body ~keep_fds ~bounds =
    let report =
      try
        L.sriov_manage bounds ~enable:false card hangs ;
        "ended"
      with e -> Printexc.to_string e
    in
    (List.length keep_fds, L.timeout bounds (ms 1), report)
  in
  L.with_lock lock (Unbind card) ~timeout:(ms 300) body

let check = Alcotest.(check bool)

let refused ~busy msg result =
  check msg true (Result.map_error L.transient result = Error busy)

let says affix = function
  | Ok _ ->
      false
  | Error r ->
      Astring.String.is_infix ~affix (Printexc.to_string (L.Refused r))

(* holds the lock file as another holder would: flock(2) locks on two open
   files conflict also within one process *)
let hold path =
  let fd = Unix.openfile path [O_RDONLY; O_CLOEXEC] 0 in
  assert (Unixext.flock_try fd ~exclusive:true) ;
  fd

let hold_shared path =
  let fd = Unix.openfile path [O_RDONLY; O_CLOEXEC] 0 in
  assert (Unixext.flock_try fd ~exclusive:false) ;
  fd

let hold_elsewhere ~span path =
  let ready, held = Unix.pipe () in
  match Unix.fork () with
  | 0 ->
      (* the child never returns to the tests *)
      (try ignore (hold path : Unix.file_descr) with _ -> Unix._exit 1) ;
      Unix.close held ;
      Unix.sleepf (Clock.Timer.span_to_s span) ;
      Unix._exit 0
  | child ->
      Unix.close held ;
      ignore (Unix.read ready (Bytes.create 1) 0 1 : int) ;
      Unix.close ready ;
      fun () ->
        Unix.kill child Sys.sigkill ;
        ignore (Unix.waitpid [] child : int * Unix.process_status)

let inode path = (Unix.stat path).st_ino

let not_engaged () =
  let path, lock = world ~engaged:false () in
  check "ran unlocked, unbounded" true (bounds_seen lock = (0, None, "ended")) ;
  let helper ~lock_args:_ = Alcotest.fail "a helper ran" in
  check "no helper: refused" true
    (says "not in use" (L.delegate lock (Read card) ~timeout:(ms 0) helper)) ;
  check "nothing made" false (Sys.file_exists (Filename.dirname path))

let bounds_where_engaged () =
  let _, lock = world () in
  let killed =
    "sriov-manage -d 0000:3b:00.0 did not end within 4min and was killed: the \
     card may be left without its driver or with its driver_override set, and \
     the GPU monitoring services stopped"
  in
  check "bounded" true (bounds_seen lock = (1, Some (ms 1), killed))

let busy_then_free () =
  let path, lock = world () in
  Unix.mkdir (Filename.dirname path) 0o700 ;
  Unixext.write_string_to_file ~perms:0o600 path "" ;
  check "ran" true (run lock = Ok 1) ;
  check "marked" true
    (Astring.String.is_prefix ~affix:"xapi-gpu-lock v=1.0 id=host "
       (Unixext.string_of_file path)
    ) ;
  let other = hold path in
  refused ~busy:true "busy" (run lock) ;
  Unix.close other ;
  check "free, one descriptor" true (run lock = Ok 1)

(* after one whole wait behind another process's holder, refused at once
   while it holds; the caller's own holds never fail fast, and a try alone
   records no holder *)
let same_blocker_fails_fast () =
  let path, lock = world () in
  check "ran" true (run lock = Ok 1) ;
  let waited ?(timeout = ms 300) span =
    let timer = Clock.Timer.start ~duration:span in
    refused ~busy:true "refused" (run ~timeout lock) ;
    Clock.Timer.has_expired timer
  in
  let own = hold path in
  refused ~busy:true "behind its own hold" (run lock) ;
  check "own: waited again" true (waited (ms 250)) ;
  Unix.close own ;
  Fun.protect
    ~finally:(hold_elsewhere ~span:(ms 60_000) path)
    (fun () ->
      refused ~busy:true "a try" (run ~timeout:(ms 0) lock) ;
      check "waited" true (waited (ms 250)) ;
      check "at once" false (waited ~timeout:(ms 5000) (ms 2500))
    )

let no_mark_while_old_held () =
  let path, lock = world () in
  check "ran" true (run lock = Ok 1) ;
  let old = hold path in
  Unix.unlink path ;
  let refusal = run lock in
  let unattested = inode path in
  Unix.close old ;
  refused ~busy:false "older lock held" refusal ;
  check "says why" true (says "1 hold(s) on an older lock file" refusal) ;
  check "repaired" true (run lock = Ok 1) ;
  check "adopted in place" true (inode path = unattested)

let refusal_counts_holders () =
  let path, lock = world () in
  check "ran" true (run lock = Ok 1) ;
  let other = hold path in
  let refusal = run ~timeout:(ms 0) lock in
  Unix.close other ;
  check "counted" true (says "; holders: 1 " refusal)

let described r = Result.map_error L.describe r

(* A helper given these replies in turn, run through the lock: the options of
   each run, the outcome (a refusal as its text), and whether a lock object
   was made *)
let delegated (path, lock) replies =
  let replies = Queue.of_seq (List.to_seq replies) in
  let runs = ref [] in
  let helper ~lock_args =
    runs := lock_args :: !runs ;
    Queue.pop replies
  in
  let outcome = L.delegate lock (Read card) ~timeout:(ms 250) helper in
  (List.rev !runs, described outcome, Sys.file_exists path)

(* a helper takes the lock itself, given the lock file and the wait in ms; a
   lock object it finds unsafe is repaired once, then it runs again; a busy
   refusal does not count the holders (the lock's directory is made first, so
   that a census could) *)
let delegation_rows =
  let row (name, replies, runs, outcome, made) =
    Alcotest.test_case name `Quick @@ fun () ->
    let path, lock = world () in
    Unix.mkdir (Filename.dirname path) 0o700 ;
    let options = ["--lock-file=" ^ path; "--lock-timeout=250"] in
    Alcotest.(check (triple (list (list string)) (result unit string) bool))
      "the options of each run, the outcome, a lock object made"
      (List.init runs (Fun.const options), outcome, made)
      (delegated (path, lock) replies)
  in
  List.map row
    [
      ( "a helper takes the lock itself, repaired once if unsafe"
      , [Error `Lock_unsafe; Ok ()]
      , 2
      , Ok ()
      , true
      )
    ; ( "a helper that finds the lock unsafe twice is refused"
      , [Error `Lock_unsafe; Error `Lock_unsafe]
      , 2
      , Error
          "the GPU lock is unusable: the helper found it unsafe twice; \
           holders: 0 (see the host's log or gpu-lock-cli status)"
      , true
      )
    ; ( "a helper's lock timeout is a busy refusal, holders not counted"
      , [Error `Lock_timeout]
      , 1
      , Error
          "the GPU lock stayed busy: read 0000:3b:00.0; holders: unknown (see \
           the host's log or gpu-lock-cli status)"
      , false
      )
    ]

let comm () = String.trim (Unixext.string_of_file "/proc/self/comm")

let rename name =
  Out_channel.with_open_bin "/proc/self/comm" (Fun.flip output_string name)

(* whether the holders of [lock] list this process under [name] *)
let listed lock name =
  let me = Printf.sprintf {|{"pid":%d,"name":"%s"|} (Unix.getpid ()) name in
  Result.map (List.exists (String.starts_with ~prefix:me)) (L.Gate.holders lock)
  = Ok true

(* a holder's name that a terminal may act on is listed escaped *)
let escaped_name () =
  let path, lock = world () in
  check "ensured" true (L.Gate.ensure lock ~timeout:(ms 300) = Ok ()) ;
  let reader = hold_shared path in
  let name = comm () in
  Fun.protect
    ~finally:(fun () -> rename name ; Unix.close reader)
    (fun () ->
      rename "\xc2\x9b8m" ;
      check "printed escaped" true (listed lock {|\\194\\1558m|})
    )

let read_key_now lock = L.Gate.read_key lock ~timeout:(ms 0)

(* the operator's view: no lock object until ensured, then the key pending,
   read beside a shared holder, who is listed *)
let key_view () =
  let path, lock = world () in
  check "none, nothing made" true
    (read_key_now lock = Ok None && not (Sys.file_exists path)) ;
  check "ensured" true (L.Gate.ensure lock ~timeout:(ms 300) = Ok ()) ;
  let reader = hold_shared path in
  Fun.protect
    ~finally:(fun () -> Unix.close reader)
    (fun () ->
      check "pending, listed" true
        (read_key_now lock = Ok (Some L.Pending) && listed lock (comm ()))
    )

(* a key read behind a writer waits its whole timeout, then is refused as
   busy, as xapi's release_gpu_lock is when a VF enable outlasts its wait *)
let key_read_waits () =
  let path, lock = world () in
  check "ensured" true (L.Gate.ensure lock ~timeout:(ms 300) = Ok ()) ;
  let writer = hold path in
  let timer = Clock.Timer.start ~duration:(ms 300) in
  let read = L.Gate.read_key lock ~timeout:(ms 300) in
  Unix.close writer ;
  refused ~busy:true "refused, busy" read ;
  check "waited it all" true (Clock.Timer.has_expired timer)

(* and it reads the key once a writer of another process leaves within it *)
let key_read_after_wait () =
  let path, lock = world () in
  check "ensured" true (L.Gate.ensure lock ~timeout:(ms 300) = Ok ()) ;
  Fun.protect ~finally:(hold_elsewhere ~span:(ms 200) path) @@ fun () ->
  check "read" true
    (L.Gate.read_key lock ~timeout:(ms 5000) = Ok (Some L.Pending))

let busy n = Printf.sprintf "busy, tries: %d" n

let text = function
  | L.Set_by_us ->
      "set by us"
  | Already_set ->
      "already set"
  | Busy {tries} ->
      Option.fold ~none:"busy" ~some:busy tries

(* An unbind's grab with 2 tries in [span] of a flag whose reads give [reads],
   then "0" (writes never change it), then the release as after a failed
   unbind: the grab, and all it wrote *)
let grab_then_release ~engaged reads span =
  let _, lock = world ~engaged () in
  let reads = Queue.of_seq (String.to_seq reads) in
  let written = ref "" in
  let read () =
    Printf.sprintf "%c\n" (Option.value (Queue.take_opt reads) ~default:'0')
  in
  let write s = written := !written ^ s in
  L.with_lock lock (Unbind card) ~timeout:(ms 300) @@ fun ~keep_fds:_ ~bounds ->
  let grab = L.grab_unbind_lock bounds card span ~tries:2 ~read ~write in
  L.release_unbind_lock grab ~write ;
  (text grab, !written)

(* An unbind clears only a flag it set, and gives up after its tries or its
   time where the lock is engaged; elsewhere it writes and reads once *)
let unbind_lock_rows =
  let row (name, engaged, reads, span, grab, written) =
    Alcotest.test_case name `Quick @@ fun () ->
    Alcotest.(check (pair string string))
      name (grab, written)
      (grab_then_release ~engaged reads span)
  in
  List.map row
    [
      ("set by us, cleared", true, "01", ms 1000, "set by us", "1\n0\n")
    ; ("set before, kept", true, "11", ms 1000, "already set", "1\n")
    ; ("set by another, kept", true, "0011", ms 1000, "already set", "1\n1\n")
    ; ("busy: 2 tries", true, "", ms 1000, busy 2, "1\n1\n")
    ; ("busy: time out", true, "", ms 0, busy 1, "1\n")
    ; ("not engaged: once", false, "", ms 1000, "busy", "1\n")
    ; ("not engaged: not read first", false, "1", ms 1000, "already set", "1\n")
    ]

(* the key read back is the one written last, over another one *)
let key_written (before, key) () =
  let _, lock = world () in
  let set key = L.Gate.set_key lock ~timeout:(ms 300) key in
  check "written, read back" true
    (set before = Ok () && set key = Ok () && read_key_now lock = Ok (Some key))

(* with one descriptor free, a step's check of the lock it took cannot open a
   file: refused, the step must hold nothing, so the key reads at once after
   it. Skipped where the open-file limit is too high to fill *)
let at_the_file_limit step () =
  let _, lock = world () in
  check "pending" true (L.Gate.set_key lock ~timeout:(ms 300) L.Pending = Ok ()) ;
  let null () = Unix.openfile "/dev/null" [O_RDONLY; O_CLOEXEC] 0 in
  let spare = null () in
  let rec fill n fds =
    match null () with
    | fd when n > 0 ->
        fill (n - 1) (fd :: fds)
    | fd ->
        List.iter Unix.close (spare :: fd :: fds) ;
        Alcotest.skip ()
    | exception Unix.(Unix_error (EMFILE, _, _)) ->
        fds
  in
  let fds = fill 65536 [] in
  Unix.close spare ;
  let finally () = List.iter Unix.close fds in
  let refused = Fun.protect ~finally (fun () -> step lock) in
  Alcotest.(check (pair bool (result (option pass) string)))
    "refused, naming the open, then the key read at once"
    (true, Ok (Some L.Pending))
    (says "unusable: open: " refused, described (read_key_now lock))

(* the steps that refuse there: the key's write and read, an ensure, and the
   repair after a helper finds the lock unsafe *)
let file_limit_rows =
  let row name step = Alcotest.test_case name `Quick (at_the_file_limit step) in
  let unsafe ~lock_args:_ = Error `Lock_unsafe in
  [
    row "the key's write" (fun l -> L.Gate.set_key l ~timeout:(ms 300) L.On)
  ; row "the key's read" read_key_now
  ; row "an ensure" (L.Gate.ensure ~timeout:(ms 300))
  ; row "a helper's repair" (fun l ->
        L.delegate l (Read card) ~timeout:(ms 300) unsafe
    )
  ]

let pci = Xcp_pci.string_of_address card

(* a sysfs in a new world's directory where the count file of the device named
   [pci] holds the text, if any *)
let sysfs_with text =
  let sysfs = Filename.dirname (fst (world ())) in
  let dir = Filename.concat sysfs pci in
  Unixext.mkdir_rec dir 0o700 ;
  Option.iter (Unixext.write_string_to_file (dir ^ "/sriov_numvfs")) text ;
  sysfs

(* the device's VF count; an [Error]'s reason, for logs, is not compared *)
let num_vfs_rows =
  let row (name, text, count) =
    Alcotest.test_case name `Quick @@ fun () ->
    Alcotest.(check (result (option int) pass))
      name count
      (L.num_vfs ~sysfs:(sysfs_with text) pci)
  in
  List.map row
    [
      ("a count is read", Some "4\n", Ok (Some 4))
    ; ("no file reads as no SR-IOV", None, Ok None)
    ; ("text that is not a count is an error", Some "four\n", Error "")
    ]

(* a caller's message for the count file starts the error, and the exception
   follows it *)
let num_vfs_err =
  Alcotest.test_case "a caller's message starts the error" `Quick @@ fun () ->
  let sysfs = sysfs_with (Some "four\n") in
  let err path = "Can't count the VFs in " ^ path in
  let path = Printf.sprintf "%s/%s/sriov_numvfs" sysfs pci in
  Alcotest.(check (result (option int) string))
    "the caller's message, then the exception"
    (Error (err path ^ ": " ^ Printexc.to_string (Failure "int_of_string")))
    (L.num_vfs ~sysfs ~err pci)

let () =
  Alcotest.run "gpu_lock"
    [
      ( "gpu_lock"
      , List.map
          (fun (name, f) -> Alcotest.test_case name `Quick f)
          [
            ("not engaged: no lock, directory, bounds or helper", not_engaged)
          ; ("engaged: bounded work", bounds_where_engaged)
          ; ("busy until the wait ends, then free", busy_then_free)
          ; ("the same blocker fails fast", same_blocker_fails_fast)
          ; ("older lock held: refused, then adopted", no_mark_while_old_held)
          ; ("a refusal counts holders, names none", refusal_counts_holders)
          ; ("a name with C1 control characters is listed escaped", escaped_name)
          ; ("the operator's view", key_view)
          ; ("a key read waits for a writer, then refuses", key_read_waits)
          ; ("a key read waits until a writer leaves", key_read_after_wait)
          ; ("key on written over pending", key_written (L.Pending, L.On))
          ; ("key off written over on", key_written (L.On, L.Off))
          ; ("key pending written over off", key_written (L.Off, L.Pending))
          ]
      )
    ; ("refused at the open-file limit", file_limit_rows)
    ; ("delegate", delegation_rows)
    ; ("unbind lock", unbind_lock_rows)
    ; ("num_vfs", num_vfs_rows @ [num_vfs_err])
    ]
