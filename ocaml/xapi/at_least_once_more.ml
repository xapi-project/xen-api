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

(* A common requirement is to execute an idempotent operation in a background thread when 'something' changes but
   to minimise the number of times we run the operation i.e. if a large set of changes happen we'd ideally like to
   just execute the function once or twice but not once per thing that changed. *)

module D = Debug.Make (struct let name = "at_least_once_more" end)

open D

let with_lock = Xapi_stdext_threads.Threadext.Mutex.execute

(** Type of the function executed in the background *)
type operation = unit -> unit

type manager = {
    f: operation  (** called in a background thread when 'something' changes *)
  ; name: string  (** human-readable name for logging *)
  ; m: Mutex.t
  ; mutable needs_doing_again: bool
        (** if true a further request arrived during an execution *)
  ; mutable in_progress: bool  (** thread is currently servicing a request *)
}

let name_of_t (x : manager) = x.name

(** Make an instance of this kind of background operation *)
let make name f =
  {f; name; m= Mutex.create (); needs_doing_again= false; in_progress= false}

(** Signal that 'something' has changed and so the operation needs re-executed. *)
let again (x : manager) =
  with_lock x.m (fun () ->
      if x.in_progress then
        x.needs_doing_again <- true
      (* existing thread will go around the loop again *)
      else (
        (* no existing thread so we need to start one off *)
        x.in_progress <- true ;
        x.needs_doing_again <- false ;
        let (_ : Thread.t) =
          Thread.create
            (fun () ->
              (* Always do the operation immediately: thread is only created when work needs doing *)
              log_and_ignore_exn x.f ;
              while
                with_lock x.m (fun () ->
                    if x.needs_doing_again then (
                      x.needs_doing_again <- false ;
                      true
                      (* another request came in while we were processing *)
                    ) else (
                      x.in_progress <- false ;
                      false (* no more requests: thread will shutdown *)
                    )
                )
              do
                log_and_ignore_exn x.f
              done
            )
            ()
        in
        ()
      )
  )

type waited =
  | Not_finished
  | Finished of (unit, exn * Printexc.raw_backtrace) result

type waitable = {
    f: operation
  ; name: string
  ; lock: Mutex.t  (** held by each run *)
  ; m: Mutex.t  (** protects the fields below; never held to take [lock] *)
  ; mutable requested: int  (** the newest request's number *)
  ; mutable finished: int  (** the newest request that an ended run covers *)
  ; mutable outcome: (unit, exn * Printexc.raw_backtrace) result
        (** the outcome of that run *)
  ; mutable runner: int option  (** the thread serving the requests, if any *)
  ; delayed: bool Atomic.t  (** a delayed request is queued *)
}

let make_waitable ~lock name f =
  {
    f
  ; name
  ; lock
  ; m= Mutex.create ()
  ; requested= 0
  ; finished= 0
  ; outcome= Ok ()
  ; runner= None
  ; delayed= Atomic.make false
  }

(* A run reads the newest request's number once it holds [x.lock], before the
   operation reads anything, so it covers every request made before *)
let rec serve x =
  let fn = __FUNCTION__ in
  let covered, outcome =
    with_lock x.lock @@ fun () ->
    let covered = with_lock x.m (fun () -> x.requested) in
    debug "%s: %s covers requests up to %d" fn x.name covered ;
    match x.f () with
    | () ->
        (covered, Ok ())
    | exception e ->
        let bt = Printexc.get_raw_backtrace () in
        warn "%s: %s raised %s" fn x.name (Printexc.to_string e) ;
        (covered, Error (e, bt))
  in
  let more =
    with_lock x.m (fun () ->
        x.finished <- covered ;
        x.outcome <- outcome ;
        let pending = x.requested > covered in
        if not pending then x.runner <- None ;
        pending
    )
  in
  if more then serve x

let request x =
  with_lock x.m (fun () ->
      x.requested <- x.requested + 1 ;
      ( match x.runner with
      | Some (_ : int) ->
          ()
      | None ->
          (* set once the thread exists: if it cannot start, the next request
             starts one *)
          x.runner <- Some (Thread.id (Thread.create serve x))
      ) ;
      x.requested
  )

let await ~timeout x n =
  let self = Some (Thread.id (Thread.self ())) in
  if with_lock x.m (fun () -> Option.equal Int.equal x.runner self) then
    invalid_arg (x.name ^ ": a run cannot wait for itself") ;
  let stop =
    match timeout with
    | None ->
        Fun.const false
    | Some duration ->
        let timer = Clock.Timer.start ~duration in
        fun () -> Clock.Timer.has_expired timer
  in
  let ended () =
    with_lock x.m (fun () ->
        if x.finished >= n then
          Ok x.outcome
        else
          Error ()
    )
  in
  match Xapi_stdext_threads.Threadext.retry ~stop ended with
  | Ok outcome ->
      Finished outcome
  | Error () ->
      Not_finished

let rec again_after x delay =
  let module Scheduler = Xapi_stdext_threads_scheduler.Scheduler in
  if Atomic.compare_and_set x.delayed false true then
    Scheduler.add_to_queue_span (x.name ^ ", delayed") Scheduler.OneShot delay
      (fun () ->
        (* first: a request made from now on queues the next one *)
        Atomic.set x.delayed false ;
        match request x with
        | (_ : int) ->
            ()
        | exception e ->
            warn
              "%s: its delayed run did not start, so it is asked for again: %s"
              x.name (Printexc.to_string e) ;
            again_after x delay
    )
