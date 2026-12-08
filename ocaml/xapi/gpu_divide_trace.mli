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

(** The spans that time the divide of one GPU: a span around the whole
    converge toward its MIG mode on, and a child span around each of its two
    steps, turning the mode on and creating GPU instances. The parent's time
    that its children do not account for is xapi's own: the reads, the
    database and the locks.

    Every span is finished whatever the outcome. One whose work failed has
    the status Error and an [error.type] attribute that names the failure,
    whether the failure was raised or returned as a value. The names below
    are what the budgets file and the tools that read the exported spans
    match on. *)

val span_name : string

val mode_on_span_name : string

val create_instances_span_name : string

(** The two steps, each wrapped in its span *)
type steps = {
    mode_on:
         (unit -> Gpu_partition_probe.mode_outcome)
      -> unit
      -> Gpu_partition_probe.mode_outcome
  ; create_instances:
         ((int * int) list -> Gpu_partition_probe.create_outcome)
      -> (int * int) list
      -> Gpu_partition_probe.create_outcome
        (** the pairs are of profile id and placement start *)
  ; vf_enable:
         (unit -> (unit, Xapi_gpu_converge.vf_failure) result)
      -> unit
      -> (unit, Xapi_gpu_converge.vf_failure) result
        (** counted as a step, as it changes the card, but given no span of
            its own: its time is in the parent's rest *)
}

val with_divide :
     __context:Context.t
  -> host:API.ref_host
  -> pgpu:API.ref_PGPU
  -> (steps -> Xapi_gpu_converge.answer)
  -> Xapi_gpu_converge.answer
(** [with_divide ~__context ~host ~pgpu converge] runs [converge] inside the
    GPU's divide span, a child of the context's span, and gives it the steps
    to wrap. The span records the answer, and how many steps that change the
    card ran: a span with none had nothing to do. With tracing off, no span is
    made and the steps run as they are *)
