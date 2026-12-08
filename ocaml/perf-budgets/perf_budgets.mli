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

(** Timing budgets, and the verdict of a set of measurements against one.

    A budget is one of three kinds of promise, and each has its own verdict:
    an absolute limit on the wall-clock time of an operation, a limit on the
    difference between two arms of the same measurement, and a limit on the
    longest gap between the samples of a metric. Every figure that a verdict
    reports carries the number of samples behind it, and no input is a pass
    when nothing was measured. *)

(** Summary statistics of a set of durations, in seconds *)
module Stats : sig
  type t = {n: int; p50: float; p95: float; max: float}

  val percentile : float array -> float -> float
  (** [percentile sorted p] is the nearest-rank percentile [p] (between 0 and
      1) of [sorted], which is in ascending order and not empty: the smallest
      sample that at least [p] of the samples do not exceed *)

  val of_samples : float list -> t option
  (** [None] when there are no samples *)

  val to_string : t -> string
  (** The figures, with [n] first *)
end

(** The budgets file *)
module Budget : sig
  type statistic = Max  (** every sample is within the limit *) | P95

  (** A span whose [tag] has [value] is left out of an absolute budget's
      figures, and counted as [why]: an operation that had nothing to do, or
      one that did not finish its work and is still owed *)
  type exclusion = {tag: string; value: string; why: string}

  type absolute = {
      span: string  (** the name of the span that times the operation *)
    ; children: string list
          (** the names of the child spans that split its time *)
    ; limit: float  (** seconds *)
    ; statistic: statistic
    ; min_n: int
    ; exclude: exclusion list
          (** spans left out of the figures and counted, by the first of these
              that they match; a span that failed is never left out *)
  }

  type differential = {
      span: string
    ; arm_tag: string  (** the tag whose value names a span's arm *)
    ; subject_arm: string
    ; baseline_arm: string
    ; limit: float
          (** seconds by which the subject's median may exceed the baseline's *)
    ; min_n: int  (** in each arm; a span that failed is in neither *)
    ; boundary: string  (** where the measurement starts and ends, in words *)
  }

  type cadence = {
      max_gap: float
          (** seconds: the longest a series may go without a sample while its
              collector runs *)
    ; min_samples: int  (** in each series *)
    ; align_tolerance: float option
          (** when given, the record must have a reference series, and each
              other series' sampling period must be within this many seconds
              of the reference's *)
  }

  type shape =
    | Absolute of absolute
    | Differential of differential
    | Cadence of cadence

  type t = {
      key: string  (** the slug of [bullet] *)
    ; bullet: string  (** the requirement, in the requirement's own words *)
    ; local_id: string
          (** our own short name for the requirement; the requirement's
              authors do not use it *)
    ; shape: shape
  }

  val slug : string -> string
  (** Lower case, with each run of characters that are not ASCII letters or
      digits made one hyphen, and none at either end *)

  val of_string : string -> (t list, string) result
  (** The budgets of a budgets file's contents. A budget whose key is not the
      slug of its bullet is refused: the text was reworded, or the key was
      changed, and either may have moved the budget onto a different promise *)

  val find : t list -> string -> (t, string) result
  (** The budget with this key *)

  val describe : t -> string
  (** The bullet, quoted, with our name for it *)
end

(** Spans as they are exported in Zipkin v2 JSON *)
module Span : sig
  type t = {
      trace_id: string
    ; id: string
    ; parent_id: string option
    ; name: string
    ; timestamp: float  (** microseconds since the epoch *)
    ; duration: float option
          (** microseconds; [None] for a span that did not finish *)
    ; tags: (string * string) list
  }

  val parse : string -> (t list, string) result
  (** The spans of a file's contents: JSON values separated by white space,
      each a span or a list of spans, as the file exporter writes one list per
      line *)

  val failed : t -> bool
  (** Whether the span records an error *)

  val seconds : t -> float option
end

(** A record of when the series of a metric were sampled *)
module Cadence_record : sig
  type series = {
      name: string
    ; reference: bool
          (** an existing series that the others are to be aligned with *)
    ; samples: float list  (** seconds since the epoch *)
  }

  type t = {
      start: float
    ; finish: float
    ; collector_down: (float * float) list
          (** the intervals in which the collector was stopped *)
    ; series: series list
  }

  val parse : string -> (t, string) result
end

type verdict =
  | Pass
  | Breach  (** the measurements break the budget *)
  | Not_measured
      (** there were no measurements, too few, or ones that cannot be trusted *)

type reason =
  | No_samples of string
  | Too_few of {what: string; n: int; min_n: int}
  | Negative_durations of {what: string; n: int}
  | Invalid_record of string
  | Over_limit of {what: string; value: float; limit: float}
  | Gap_over_limit of {series: string; after: float; live: float; limit: float}
      (** [after] is the time at which the gap starts, and [live] the longest
          part of it in which the collector ran *)
  | Not_aligned of {series: string; period: float; reference_period: float}

type report = {
    verdict: verdict
  ; reasons: reason list
  ; excluded: (string * int) list
        (** what was left out of the figures and why, with each count *)
  ; dark: float option
        (** for a cadence, the seconds of the record's window in which the
            collector was stopped *)
  ; lines: string list  (** the report as a person reads it *)
}

val verdict_of_reasons : reason list -> verdict
(** A breach when any reason is one, otherwise not measured when there is any
    reason, otherwise a pass *)

val exit_code : verdict -> int
(** 0 for a pass, 1 for a breach and 2 when nothing usable was measured *)

val string_of_verdict : verdict -> string

val absolute : Budget.absolute -> Span.t list -> report

val differential : Budget.differential -> Span.t list -> report

val cadence : Budget.cadence -> Cadence_record.t -> report

(** The measurements a budget is judged on *)
type input = Spans of Span.t list | Record of Cadence_record.t

val evaluate : Budget.t -> input -> report
(** A budget judged on the wrong kind of input is not measured *)
