(*
 * Copyright (C) Cloud Software Group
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

module D = Debug.Make (struct let name = __MODULE__ end)

type event = Partition_create | Partition_destroy | Partition_mode_change

let span_name = function
  | Partition_create ->
      "gpu_partition.create"
  | Partition_destroy ->
      "gpu_partition.destroy"
  | Partition_mode_change ->
      "pgpu.partition_mode_change"

(* The attributes, read when the span opens: [with_span] forces them before
   it runs the body, and only when the gate is on *)
type subject = (string * string) list Lazy.t

let attributes_of_subject = Lazy.force

(* A span attribute's value is at most this long *)
let max_value_length = 4095

(* Cut at the start of a UTF-8 character, so that a long value stays valid
   UTF-8: back up over the continuation bytes (10xxxxxx) at the cut *)
let truncate value =
  if String.length value <= max_value_length then
    value
  else
    let rec boundary i =
      if i > 0 && Char.code value.[i] land 0xC0 = 0x80 then
        boundary (i - 1)
      else
        i
    in
    String.sub value 0 (boundary max_value_length)

(* One attribute, or none if it cannot be read: an audit record must never
   change how the operation it records ends *)
let read key f =
  match f () with
  | value ->
      [(key, truncate value)]
  | exception e ->
      D.debug "%s: %s not read: %s" __FUNCTION__ key (Printexc.to_string e) ;
      []

let purpose_attribute = ("xs.purpose", Xapi_observer_purpose.(to_string Audit))

let card_attributes ~__context card =
  List.concat
    [
      read "xs.pgpu.uuid" (fun () -> Db.PGPU.get_uuid ~__context ~self:card)
    ; read "xs.pgpu.pci_id" (fun () ->
          Db.PCI.get_pci_id ~__context
            ~self:(Db.PGPU.get_PCI ~__context ~self:card)
      )
    ]

let of_partition ~__context self =
  lazy
    (let module P = Db.GPU_partition in
    let field key f = read key (fun () -> f ~__context ~self) in
    let card = try P.get_PGPU ~__context ~self with _ -> Ref.null in
    List.concat
      [
        (* the durable identifier: it still names the partition after it and
         its card are gone *)
        field "xs.gpu_partition.uuid" P.get_uuid
        (* the identifier that the card and the vendor tool showed at this
         moment: not stable across a rebuild *)
      ; field "xs.gpu_partition.vendor_slot_id" (fun ~__context ~self ->
            Int64.to_string (P.get_vendor_slot_id ~__context ~self)
        )
      ; field "xs.gpu_partition.profile" P.get_profile
      ; field "xs.gpu_partition.placement" (fun ~__context ~self ->
            Printf.sprintf "%Ld:%Ld"
              (P.get_placement_start ~__context ~self)
              (P.get_placement_size ~__context ~self)
        )
      ; field "xs.gpu_partition.state" (fun ~__context ~self ->
            API.gpu_partition_state_to_string (P.get_state ~__context ~self)
        )
      ; card_attributes ~__context card
      ]
    )

let of_create ~__context ~card ~profile ~placement_start =
  lazy
    (List.concat
       [
         card_attributes ~__context card
       ; [
           ("xs.gpu_partition.profile", truncate profile)
         ; ("xs.gpu_partition.placement_start", Int64.to_string placement_start)
         ]
       ]
    )

let of_mode_change ~__context ~card ~requested =
  lazy
    (List.concat
       [
         card_attributes ~__context card
       ; read "xs.pgpu.partition_mode" (fun () ->
             API.partition_mode_to_string
               (Db.PGPU.get_partition_mode ~__context ~self:card)
         )
       ; read "xs.pgpu.partition_mode_intent" (fun () ->
             API.partition_mode_intent_to_string
               (Db.PGPU.get_partition_mode_intent ~__context ~self:card)
         )
       ; [
           ( "xs.pgpu.partition_mode_intent.requested"
           , API.partition_mode_intent_to_string requested
           )
         ]
       ]
    )

(* Who asked: the task, and the user of the session that created it. A call
   that the coordinator forwards runs on the host in a pool session, but under
   the caller's task, whose session is the caller's. A task with no session
   falls back to the context's session, which is said to be a pool session
   when it is one *)
let caller_attributes ~__context =
  let task () = Context.get_task_id __context in
  let session =
    lazy
      ( match Db.Task.get_session ~__context ~self:(task ()) with
      | session when Db.is_valid_ref __context session ->
          session
      | _ | (exception _) ->
          Context.get_session_id __context
      )
  in
  let of_session f () = f ~__context ~self:(Lazy.force session) in
  List.concat
    [
      read "xs.xapi.task.uuid" (fun () ->
          Db.Task.get_uuid ~__context ~self:(task ())
      )
    ; read "xs.xapi.session.user" (of_session Db.Session.get_auth_user_name)
    ; read "xs.xapi.session.user_sid" (of_session Db.Session.get_auth_user_sid)
    ; read "xs.xapi.session.pool" (fun () ->
          string_of_bool (of_session Db.Session.get_pool ())
      )
    ]

type outcome =
  | Succeeded of (string * string) list
  | Api_error of string * string list
  | Failed of string

(* The OpenTelemetry way: a failure is the span's Error status, which the
   tracing library sets with the exception's [exception.*] attributes, and the
   kind of failure in the standard [error.type]: the API error's code, or the
   exception's type. The API error's parameters, which carry a refusal's
   reason, are xapi's own attribute. A success adds only what [result] read *)
let attributes_of_outcome = function
  | Succeeded attributes ->
      attributes
  | Api_error (code, params) ->
      [
        ("error.type", code)
      ; ("xs.xapi.error.params", truncate (String.concat "; " params))
      ]
  | Failed type_name ->
      [("error.type", type_name)]

let outcome_of_exn = function
  | Api_errors.Server_error (code, params) ->
      Api_error (code, params)
  | e ->
      Failed (Printexc.exn_slot_name e)

let audit_enabled ~__context =
  match Db.Observer.get_all_records ~__context with
  | records ->
      Xapi_observer_purpose.is_enabled
        ~observers:(Xapi_observer_purpose.observers_of_records records)
        ~purpose:Audit
  | exception e ->
      D.warn "%s: the observers were not read, no audit span: %s" __FUNCTION__
        (Printexc.to_string e) ;
      false

(* Where a span goes: [start] is called before the body, and gives what to call
   when it ends *)
type sink = {
    start:
         event
      -> (string * string) list
      -> parent:Tracing.Span.t option
      -> outcome
      -> (exn * Printexc.raw_backtrace) option
      -> unit
}

let tracing_sink =
  let start event attributes ~parent =
    let open Tracing in
    let name = span_name event in
    let tracer = Tracer.get_tracer ~name in
    match Tracer.start ~tracer ~attributes ~name ~parent () with
    | Ok (Some span) ->
        fun outcome error ->
          ignore
            (Tracer.finish ?error
               ~attributes:(attributes_of_outcome outcome)
               (Some span)
            )
    | Ok None ->
        fun _ _ -> ()
    | Error e ->
        D.warn "%s: %s not started: %s" __FUNCTION__ name (Printexc.to_string e) ;
        fun _ _ -> ()
  in
  {start}

let sink = Atomic.make tracing_sink

let with_span ~__context event subject ?(result = fun _ -> []) f =
  if not (audit_enabled ~__context) then
    f ()
  else
    let attributes =
      (purpose_attribute :: Lazy.force subject) @ caller_attributes ~__context
    in
    (* neither end of the span may change how the call ends *)
    let warn what e =
      D.warn "%s: %s not %s: %s" __FUNCTION__ (span_name event) what
        (Printexc.to_string e)
    in
    let finish =
      match
        (Atomic.get sink).start event attributes
          ~parent:(Context.tracing_of __context)
      with
      | finish ->
          finish
      | exception e ->
          warn "started" e ;
          fun _ _ -> ()
    in
    let finish outcome error =
      try finish outcome error with e -> warn "finished" e
    in
    match f () with
    | value ->
        let attributes = try result value with _ -> [] in
        finish (Succeeded attributes) None ;
        value
    | exception e ->
        let backtrace = Printexc.get_raw_backtrace () in
        finish (outcome_of_exn e) (Some (e, backtrace)) ;
        Printexc.raise_with_backtrace e backtrace

module For_test = struct
  type record = {
      event: event
    ; attributes: (string * string) list
    ; outcome: outcome
  }

  let capture f =
    let records = ref [] in
    let start event attributes ~parent:_ outcome _ =
      records := {event; attributes; outcome} :: !records
    in
    let previous = Atomic.exchange sink {start} in
    let ended =
      Fun.protect
        ~finally:(fun () -> Atomic.set sink previous)
        (fun () -> try Ok (f ()) with e -> Error e)
    in
    (ended, List.rev !records)

  let is_read = Lazy.is_val

  let with_failing_sink at f =
    let start _ _ ~parent:_ =
      match at with
      | `Start ->
          failwith "the sink failed to start"
      | `Finish ->
          fun _ _ -> failwith "the sink failed to finish"
    in
    let previous = Atomic.exchange sink {start} in
    Fun.protect ~finally:(fun () -> Atomic.set sink previous) f
end
