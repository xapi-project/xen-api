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

module D = Debug.Make (struct let name = __MODULE__ end)

module C = Xapi_gpu_converge
module Probe = Gpu_partition_probe
module Tracer = Tracing.Tracer

let span_name = "gpu.divide"

let mode_on_span_name = "gpu.divide.mode_on"

let create_instances_span_name = "gpu.divide.create_instances"

(* The exception that a step's span records when the step returned its
   failure as a value *)
exception Step_failed of string

let () =
  Printexc.register_printer (function
    | Step_failed message ->
        Some message
    | _ ->
        None
    )

type steps = {
    mode_on: (unit -> Probe.mode_outcome) -> unit -> Probe.mode_outcome
  ; create_instances:
         ((int * int) list -> Probe.create_outcome)
      -> (int * int) list
      -> Probe.create_outcome
  ; vf_enable:
         (unit -> (unit, C.vf_failure) result)
      -> unit
      -> (unit, C.vf_failure) result
}

let outcome = "xs.gpu.divide.outcome"

(* How a span's work ended: the attributes of a success, or the type, the
   exception and the attributes of a failure *)
type ended =
  | Succeeded of (string * string) list
  | Failed of string * exn * (string * string) list

let start ~parent ~attributes name =
  match
    Tracer.start ~tracer:(Tracer.get_tracer ~name) ~attributes ~name ~parent ()
  with
  | Ok span ->
      span
  | Error e ->
      D.warn "%s: span %s not started: %s" __FUNCTION__ name
        (Printexc.to_string e) ;
      None

let finish ?error ~attributes span =
  match Tracer.finish ?error ~attributes span with
  | Ok _ ->
      ()
  | Error e ->
      D.warn "%s: a span did not finish: %s" __FUNCTION__ (Printexc.to_string e)

(* [f ()] inside [span], which is finished with what [judge] makes of the
   result, or with the exception that [f] raised, which is raised again *)
let within span ~judge f =
  match f () with
  | result ->
      ( match judge result with
      | Succeeded attributes ->
          finish ~attributes span
      | Failed (error_type, exn, attributes) ->
          finish
            ~error:(exn, Printexc.get_callstack 20)
            ~attributes:(("error.type", error_type) :: attributes)
            span
      ) ;
      result
  | exception e ->
      let backtrace = Printexc.get_raw_backtrace () in
      finish ~error:(e, backtrace)
        ~attributes:[("error.type", Printexc.exn_slot_name e)]
        span ;
      Printexc.raise_with_backtrace e backtrace

let step_failed error_type message = Failed (error_type, Step_failed message, [])

let judge_mode = function
  | Probe.Mode_set _ | Probe.Mode_already _ | Probe.Mode_pending _ ->
      Succeeded []
  | Probe.Mode_refused refusal ->
      step_failed "refused" (Probe.refusal_message refusal)
  | Probe.Mode_instances_present message ->
      step_failed "instances_present" message
  | Probe.Mode_unknown message ->
      step_failed "outcome_unknown" message

let judge_create = function
  | Probe.Create_done ->
      Succeeded []
  | Probe.Create_refused refusal ->
      step_failed "refused" (Probe.refusal_message refusal)
  | Probe.Create_partly message ->
      step_failed "partly" message
  | Probe.Create_unknown message ->
      step_failed "outcome_unknown" message

let owed_type = function
  | C.Occupied ->
      "occupied"
  | C.Gate_closed _ ->
      "gate_closed"
  | C.Reset_needed _ ->
      "reset_needed"
  | C.Reset_needed_off _ ->
      "reset_needed_off"
  | C.Driver_too_old _ ->
      "driver_too_old"
  | C.Host_behind ->
      "host_behind"
  | C.Update_running ->
      "update_running"

let failure_type = function
  | C.Not_read _ ->
      "not_read"
  | C.Refused _ ->
      "refused"
  | C.Step_declined _ ->
      "step_declined"
  | C.Incomplete _ ->
      "incomplete"
  | C.Drain_unsettled _ ->
      "drain_unsettled"
  | C.Drain_stuck _ ->
      "drain_stuck"
  | C.Drain_partly _ ->
      "drain_partly"
  | C.Rows_not_restored _ ->
      "rows_not_restored"
  | C.Vfs_not_enabled _ ->
      "vfs_not_enabled"

let untraced = {mode_on= Fun.id; create_instances= Fun.id; vf_enable= Fun.id}

(* The GPU's uuid for its span. A GPU whose row cannot be read is named by
   its reference: the span must not change what the converge does, and the
   converge answers for a missing row itself *)
let uuid_of ~__context pgpu =
  match Db.PGPU.get_uuid ~__context ~self:pgpu with
  | uuid ->
      uuid
  | exception ((Out_of_memory | Stack_overflow | Sys.Break) as fatal) ->
      raise fatal
  | exception e ->
      D.debug "%s: GPU %s: no uuid for its span: %s" __FUNCTION__
        (Ref.string_of pgpu) (Printexc.to_string e) ;
      Ref.string_of pgpu

let with_divide ~__context ~host ~pgpu converge =
  if not (Tracing.get_observe ()) then
    converge untraced
  else
    let parent =
      start
        ~parent:(Context.tracing_of __context)
        ~attributes:[("xs.pgpu.uuid", uuid_of ~__context pgpu)]
        span_name
    in
    let steps = ref 0 in
    let child name ~attributes ~judge f =
      incr steps ;
      within (start ~parent ~attributes name) ~judge f
    in
    let traced =
      {
        mode_on=
          (fun mode_on () ->
            child mode_on_span_name ~attributes:[] ~judge:judge_mode mode_on
          )
      ; create_instances=
          (fun create instances ->
            let named =
              String.concat ","
                (List.map
                   (fun (profile_id, start) ->
                     Printf.sprintf "%d:%d" profile_id start
                   )
                   instances
                )
            in
            child create_instances_span_name
              ~attributes:[("xs.gpu.divide.instances", named)]
              ~judge:judge_create
              (fun () -> create instances)
          )
      ; vf_enable= (fun vf_enable () -> incr steps ; vf_enable ())
      }
    in
    let judge answer =
      let ran = ("xs.gpu.divide.steps", string_of_int !steps) in
      match answer with
      | C.Done ->
          Succeeded [ran; (outcome, "done")]
      | C.Owed owed ->
          Succeeded
            [ran; (outcome, "owed"); ("xs.gpu.divide.owed", owed_type owed)]
      | C.Failed failure ->
          Failed
            ( failure_type failure
            , C.failure_error ~card:pgpu ~host failure
            , [ran; (outcome, "failed")]
            )
    in
    within parent ~judge (fun () -> converge traced)
