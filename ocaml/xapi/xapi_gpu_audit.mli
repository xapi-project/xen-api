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

(** Audit spans for changes to how a GPU is divided: one span per change,
    labelled with the [audit] observer purpose, emitted whether the change
    succeeds or fails.

    A span is best effort: the tracing library may drop it, and its
    destination is wherever the observers export to. It is not a durable
    audit log.

    The subject of a span is read when the span opens, {e before} the change
    runs. A [subject] can only be built by the functions below, and
    {!with_span} reads it, when the gate is on, before it calls the body: so
    the subject is always the state before the body ran, never the state that
    a destroy has already erased. Build it outside the body. *)

(** The closed set of audited events. *)
type event =
  | Partition_create  (** [GPU_partition.create] on the card's host *)
  | Partition_destroy  (** [GPU_partition.destroy] on the card's host *)
  | Partition_mode_change
      (** [Host.apply_partition_mode_intent]: a GPU's partitioning mode
          request, stored and carried out on its host *)

val span_name : event -> string

(** What an event is about. Its fields are read once, by {!with_span} before
    the body runs, or by {!attributes_of_subject}. *)
type subject

val of_partition : __context:Context.t -> API.ref_GPU_partition -> subject
(** The partition row and its card. A field that cannot be read is left out:
    building a subject never raises. The state recorded is the row's when the
    span opens: a destroy that the coordinator forwards finds it [destroying],
    for the coordinator marks the row before it forwards the call. *)

val of_create :
     __context:Context.t
  -> card:API.ref_PGPU
  -> profile:string
  -> placement_start:int64
  -> subject
(** The card and what the caller asked for. *)

val of_mode_change :
     __context:Context.t
  -> card:API.ref_PGPU
  -> requested:API.partition_mode_intent
  -> subject
(** The card, its mode and stored request before the change, and the
    requested value. *)

val attributes_of_subject : subject -> (string * string) list

(** How the body of {!with_span} ended. *)
type outcome =
  | Succeeded of (string * string) list
      (** with the attributes that [result] read from the result *)
  | Api_error of string * string list  (** the error's code and parameters *)
  | Failed of string  (** any other exception: its type *)

val attributes_of_outcome : outcome -> (string * string) list
(** The attributes that the span takes when it finishes. A failure also sets
    the span's status to Error: its kind is the standard [error.type] (the
    API error's code, or the exception's type), and an API error's parameters
    are [xs.xapi.error.params]. A success adds only the result's attributes *)

val audit_enabled : __context:Context.t -> bool
(** Whether some enabled observer is labelled for the [audit] purpose (an
    empty purpose list means every purpose). Reads every Observer record. *)

val with_span :
     __context:Context.t
  -> event
  -> subject
  -> ?result:('a -> (string * string) list)
  -> (unit -> 'a)
  -> 'a
(** [with_span ~__context event subject ?result f] runs [f ()] and, when
    {!audit_enabled}, records it as one span named [span_name event], a child
    of the context's span, carrying the subject, the caller and the outcome.
    The span finishes whether [f] returns or raises; an exception is re-raised
    with its backtrace. [result] is called only on success, after [f]. *)

module For_test : sig
  type record = {
      event: event
    ; attributes: (string * string) list
          (** the span's attributes at its start *)
    ; outcome: outcome
  }

  val capture : (unit -> 'a) -> ('a, exn) result * record list
  (** [capture f] runs [f] with every span recorded in a list instead of being
      traced, and gives how [f] ended and the list in order. The gate
      {!audit_enabled} is not changed. *)

  val is_read : subject -> bool
  (** Whether the subject's fields have been read. *)

  val with_failing_sink : [`Start | `Finish] -> (unit -> 'a) -> 'a
  (** [with_failing_sink at f] runs [f] with a sink that raises when a span
      starts, or when it finishes. *)
end
