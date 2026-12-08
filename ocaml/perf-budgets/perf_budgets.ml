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

let ( let* ) = Result.bind

let seconds_to_string s = Printf.sprintf "%.3f s" s

(* Each element through [f], stopping at the first error *)
let map_result f l =
  List.fold_left
    (fun acc x ->
      let* acc = acc in
      let* y = f x in
      Ok (y :: acc)
    )
    (Ok []) l
  |> Result.map List.rev

module Json = struct
  let fields what = function
    | `Assoc fields ->
        Ok fields
    | _ ->
        Error (what ^ " is not a JSON object")

  let only what ~allowed fields =
    match List.find_opt (fun (k, _) -> not (List.mem k allowed)) fields with
    | Some (k, _) ->
        Error (Printf.sprintf "%s has an unknown field %S" what k)
    | None ->
        Ok ()

  let number what = function
    | `Int i ->
        Ok (float_of_int i)
    | `Intlit s -> (
      match float_of_string_opt s with
      | Some f ->
          Ok f
      | None ->
          Error (what ^ " is not a number")
    )
    | `Float f ->
        Ok f
    | _ ->
        Error (what ^ " is not a number")

  let string what = function
    | `String s ->
        Ok s
    | _ ->
        Error (what ^ " is not a string")

  let bool what = function
    | `Bool b ->
        Ok b
    | _ ->
        Error (what ^ " is not true or false")

  let list what = function
    | `List l ->
        Ok l
    | _ ->
        Error (what ^ " is not a list")

  (* A field that may be absent or null *)
  let optional fields k =
    match List.assoc_opt k fields with None | Some `Null -> None | v -> v

  let required what fields k conv =
    match optional fields k with
    | Some v ->
        conv (Printf.sprintf "%s: %s" what k) v
    | None ->
        Error (Printf.sprintf "%s has no field %S" what k)

  let with_default what fields k conv default =
    match optional fields k with
    | Some v ->
        conv (Printf.sprintf "%s: %s" what k) v
    | None ->
        Ok default

  let of_string what s =
    match Yojson.Safe.from_string s with
    | json ->
        Ok json
    | exception Yojson.Json_error message ->
        Error (Printf.sprintf "%s is not JSON: %s" what message)
end

module Stats = struct
  type t = {n: int; p50: float; p95: float; max: float}

  (* The rank is computed with a small allowance, so that a product such as
     0.95 * 20, which is not exactly 19 in floating point, gives rank 19 *)
  let percentile sorted p =
    let n = Array.length sorted in
    let rank = int_of_float (Float.ceil ((p *. float_of_int n) -. 1e-9)) in
    sorted.(Int.min n (Int.max 1 rank) - 1)

  let of_samples = function
    | [] ->
        None
    | samples ->
        let sorted = Array.of_list samples in
        Array.sort Float.compare sorted ;
        let n = Array.length sorted in
        Some
          {
            n
          ; p50= percentile sorted 0.5
          ; p95= percentile sorted 0.95
          ; max= sorted.(n - 1)
          }

  let to_string {n; p50; p95; max} =
    Printf.sprintf "n=%d p50=%s p95=%s max=%s" n (seconds_to_string p50)
      (seconds_to_string p95) (seconds_to_string max)
end

module Budget = struct
  type statistic = Max | P95

  type exclusion = {tag: string; value: string; why: string}

  type absolute = {
      span: string
    ; children: string list
    ; limit: float
    ; statistic: statistic
    ; min_n: int
    ; exclude: exclusion list
  }

  type differential = {
      span: string
    ; arm_tag: string
    ; subject_arm: string
    ; baseline_arm: string
    ; limit: float
    ; min_n: int
    ; boundary: string
  }

  type cadence = {
      max_gap: float
    ; min_samples: int
    ; align_tolerance: float option
  }

  type shape =
    | Absolute of absolute
    | Differential of differential
    | Cadence of cadence

  type t = {key: string; bullet: string; local_id: string; shape: shape}

  let slug text =
    let b = Buffer.create (String.length text) in
    let pending = ref false in
    String.iter
      (fun c ->
        let c = Char.lowercase_ascii c in
        match c with
        | 'a' .. 'z' | '0' .. '9' ->
            if !pending && Buffer.length b > 0 then Buffer.add_char b '-' ;
            pending := false ;
            Buffer.add_char b c
        | _ ->
            pending := true
      )
      text ;
    Buffer.contents b

  let common_fields = ["key"; "bullet"; "local_id"; "shape"]

  let positive what x =
    if Float.is_finite x && x > 0. then
      Ok x
    else
      Error (Printf.sprintf "%s must be a positive number of seconds" what)

  let at_least_one what n =
    if n >= 1 then
      Ok n
    else
      Error (Printf.sprintf "%s must be at least 1" what)

  let count what json =
    let* f = Json.number what json in
    if Float.is_integer f then
      Ok (int_of_float f)
    else
      Error (what ^ " is not a whole number")

  let absolute_of what fields =
    let* () =
      Json.only what
        ~allowed:
          (common_fields
          @ [
              "span"
            ; "children"
            ; "limit_seconds"
            ; "statistic"
            ; "min_samples"
            ; "exclude"
            ]
          )
        fields
    in
    let* span = Json.required what fields "span" Json.string in
    let* children =
      Json.with_default what fields "children"
        (fun what v ->
          let* l = Json.list what v in
          map_result (Json.string what) l
        )
        []
    in
    let* limit = Json.required what fields "limit_seconds" Json.number in
    let* limit = positive (what ^ ": limit_seconds") limit in
    let* statistic =
      Json.with_default what fields "statistic"
        (fun what v ->
          match v with
          | `String "max" ->
              Ok Max
          | `String "p95" ->
              Ok P95
          | _ ->
              Error (what ^ " is neither \"max\" nor \"p95\"")
        )
        Max
    in
    let* min_n = Json.with_default what fields "min_samples" count 1 in
    let* min_n = at_least_one (what ^ ": min_samples") min_n in
    let* exclude =
      Json.with_default what fields "exclude"
        (fun what v ->
          let* l = Json.list what v in
          map_result
            (fun v ->
              let* f = Json.fields what v in
              let* () = Json.only what ~allowed:["tag"; "value"; "as"] f in
              let* tag = Json.required what f "tag" Json.string in
              let* value = Json.required what f "value" Json.string in
              let* why = Json.required what f "as" Json.string in
              Ok {tag; value; why}
            )
            l
        )
        []
    in
    Ok (Absolute {span; children; limit; statistic; min_n; exclude})

  let differential_of what fields =
    let* () =
      Json.only what
        ~allowed:
          (common_fields
          @ [
              "span"
            ; "arm_tag"
            ; "subject_arm"
            ; "baseline_arm"
            ; "limit_seconds"
            ; "min_samples"
            ; "boundary"
            ]
          )
        fields
    in
    let* span = Json.required what fields "span" Json.string in
    let* arm_tag = Json.required what fields "arm_tag" Json.string in
    let* subject_arm = Json.required what fields "subject_arm" Json.string in
    let* baseline_arm = Json.required what fields "baseline_arm" Json.string in
    let* () =
      if String.equal subject_arm baseline_arm then
        Error (what ^ ": the subject and baseline arms are the same")
      else
        Ok ()
    in
    let* limit = Json.required what fields "limit_seconds" Json.number in
    let* limit = positive (what ^ ": limit_seconds") limit in
    let* min_n = Json.with_default what fields "min_samples" count 3 in
    let* min_n = at_least_one (what ^ ": min_samples") min_n in
    let* boundary = Json.required what fields "boundary" Json.string in
    Ok
      (Differential
         {span; arm_tag; subject_arm; baseline_arm; limit; min_n; boundary}
      )

  let cadence_of what fields =
    let* () =
      Json.only what
        ~allowed:
          (common_fields
          @ ["max_gap_seconds"; "min_samples"; "align_tolerance_seconds"]
          )
        fields
    in
    let* max_gap = Json.required what fields "max_gap_seconds" Json.number in
    let* max_gap = positive (what ^ ": max_gap_seconds") max_gap in
    let* min_samples = Json.with_default what fields "min_samples" count 2 in
    let* min_samples =
      if min_samples >= 2 then
        Ok min_samples
      else
        Error (what ^ ": min_samples must be at least 2 for a gap to exist")
    in
    let* align_tolerance =
      Json.with_default what fields "align_tolerance_seconds"
        (fun what v ->
          let* x = Json.number what v in
          if Float.is_finite x && x >= 0. then
            Ok (Some x)
          else
            Error (what ^ " must not be negative")
        )
        None
    in
    Ok (Cadence {max_gap; min_samples; align_tolerance})

  let budget_of index json =
    let what = Printf.sprintf "budget %d" (index + 1) in
    let* fields = Json.fields what json in
    let* key = Json.required what fields "key" Json.string in
    let what = Printf.sprintf "budget %S" key in
    let* bullet = Json.required what fields "bullet" Json.string in
    let* local_id = Json.required what fields "local_id" Json.string in
    let* () =
      let expected = slug bullet in
      if String.equal key expected then
        Ok ()
      else
        Error
          (Printf.sprintf
             "%s does not match its bullet, whose slug is %S: the bullet was \
              reworded or the key was changed. Check that the budget still \
              belongs to the requirement as it is written, then make the key \
              the slug"
             what expected
          )
    in
    let* shape =
      match Json.optional fields "shape" with
      | Some (`String "absolute") ->
          absolute_of what fields
      | Some (`String "differential") ->
          differential_of what fields
      | Some (`String "cadence") ->
          cadence_of what fields
      | Some _ | None ->
          Error
            (what
            ^ ": shape is not one of \"absolute\", \"differential\" or \
               \"cadence\""
            )
    in
    Ok {key; bullet; local_id; shape}

  let of_string s =
    let* json = Json.of_string "the budgets file" s in
    let* fields = Json.fields "the budgets file" json in
    let* () =
      Json.only "the budgets file" ~allowed:["about"; "budgets"] fields
    in
    let* budgets =
      Json.required "the budgets file" fields "budgets" Json.list
    in
    let* budgets = map_result Fun.id (List.mapi budget_of budgets) in
    let* () =
      if budgets = [] then
        Error "the budgets file has no budgets"
      else
        Ok ()
    in
    let rec duplicated = function
      | [] ->
          Ok budgets
      | b :: rest ->
          if List.exists (fun o -> String.equal o.key b.key) rest then
            Error (Printf.sprintf "budget %S is in the file twice" b.key)
          else if List.exists (fun o -> String.equal o.local_id b.local_id) rest
          then
            Error (Printf.sprintf "two budgets are named %S" b.local_id)
          else
            duplicated rest
    in
    duplicated budgets

  let find budgets key =
    match List.find_opt (fun b -> String.equal b.key key) budgets with
    | Some b ->
        Ok b
    | None ->
        Error
          (Printf.sprintf "no budget has the key %S; the keys are: %s" key
             (String.concat ", " (List.map (fun b -> b.key) budgets))
          )

  let describe b = Printf.sprintf "\"%s\" (our name: %s)" b.bullet b.local_id
end

module Span = struct
  type t = {
      trace_id: string
    ; id: string
    ; parent_id: string option
    ; name: string
    ; timestamp: float
    ; duration: float option
    ; tags: (string * string) list
  }

  let tags_of what = function
    | `Assoc fields ->
        map_result
          (fun (k, v) ->
            let* v = Json.string (what ^ ": tag " ^ k) v in
            Ok (k, v)
          )
          fields
    | `List pairs ->
        map_result
          (function
            | `List [`String k; `String v] ->
                Ok (k, v)
            | _ ->
                Error (what ^ ": a tag is not a pair of strings")
            )
          pairs
    | `Null ->
        Ok []
    | _ ->
        Error (what ^ ": tags is neither an object nor a list")

  let of_json json =
    let* fields = Json.fields "a span" json in
    let* id = Json.required "a span" fields "id" Json.string in
    let what = "span " ^ id in
    let* trace_id = Json.required what fields "traceId" Json.string in
    let* parent_id =
      Json.with_default what fields "parentId"
        (fun what v -> Result.map Option.some (Json.string what v))
        None
    in
    let* name = Json.required what fields "name" Json.string in
    let* timestamp = Json.required what fields "timestamp" Json.number in
    let* duration =
      Json.with_default what fields "duration"
        (fun what v -> Result.map Option.some (Json.number what v))
        None
    in
    let* tags = Json.with_default what fields "tags" tags_of [] in
    Ok {trace_id; id; parent_id; name; timestamp; duration; tags}

  let parse s =
    match List.of_seq (Yojson.Safe.seq_from_string s) with
    | values ->
        let* spans =
          map_result
            (function
              | `List l ->
                  map_result of_json l
              | json ->
                  map_result of_json [json]
              )
            values
        in
        Ok (List.concat spans)
    | exception Yojson.Json_error message ->
        Error ("the spans are not JSON: " ^ message)

  let tag span k = List.assoc_opt k span.tags

  let failed span =
    tag span "error" = Some "true" || Option.is_some (tag span "error.type")

  let seconds span = Option.map (fun d -> d /. 1e6) span.duration
end

module Cadence_record = struct
  type series = {name: string; reference: bool; samples: float list}

  type t = {
      start: float
    ; finish: float
    ; collector_down: (float * float) list
    ; series: series list
  }

  let interval what json =
    let* f = Json.fields what json in
    let* () = Json.only what ~allowed:["start"; "end"] f in
    let* s = Json.required what f "start" Json.number in
    let* e = Json.required what f "end" Json.number in
    if s < e then
      Ok (s, e)
    else
      Error (what ^ ": its start is not before its end")

  let series_of json =
    let* f = Json.fields "a series" json in
    let* name = Json.required "a series" f "name" Json.string in
    let what = "series " ^ name in
    let* () = Json.only what ~allowed:["name"; "reference"; "samples"] f in
    let* reference = Json.with_default what f "reference" Json.bool false in
    let* samples = Json.required what f "samples" Json.list in
    let* samples = map_result (Json.number (what ^ ": a sample")) samples in
    Ok {name; reference; samples}

  let parse s =
    let* json = Json.of_string "the cadence record" s in
    let what = "the cadence record" in
    let* f = Json.fields what json in
    let* () =
      Json.only what ~allowed:["about"; "window"; "collector_down"; "series"] f
    in
    let* start, finish = Json.required what f "window" interval in
    let* collector_down =
      Json.with_default what f "collector_down"
        (fun what v ->
          let* l = Json.list what v in
          map_result (interval what) l
        )
        []
    in
    let* series = Json.required what f "series" Json.list in
    let* series = map_result series_of series in
    Ok {start; finish; collector_down; series}
end

type verdict = Pass | Breach | Not_measured

type reason =
  | No_samples of string
  | Too_few of {what: string; n: int; min_n: int}
  | Negative_durations of {what: string; n: int}
  | Invalid_record of string
  | Over_limit of {what: string; value: float; limit: float}
  | Gap_over_limit of {series: string; after: float; live: float; limit: float}
  | Not_aligned of {series: string; period: float; reference_period: float}

type report = {
    verdict: verdict
  ; reasons: reason list
  ; excluded: (string * int) list
  ; dark: float option
  ; lines: string list
}

let is_breach = function
  | Over_limit _ | Gap_over_limit _ | Not_aligned _ ->
      true
  | No_samples _ | Too_few _ | Negative_durations _ | Invalid_record _ ->
      false

(* The verdict is a count of the reasons, never an assertion *)
let verdict_of_reasons reasons =
  let breaches = List.length (List.filter is_breach reasons) in
  if breaches > 0 then
    Breach
  else if reasons <> [] then
    Not_measured
  else
    Pass

let exit_code = function Pass -> 0 | Breach -> 1 | Not_measured -> 2

let string_of_verdict = function
  | Pass ->
      "PASS"
  | Breach ->
      "BREACH"
  | Not_measured ->
      "NOT MEASURED"

let string_of_reason = function
  | No_samples what ->
      Printf.sprintf "no samples of %s: nothing was measured" what
  | Too_few {what; n; min_n} ->
      Printf.sprintf "%s has n=%d, fewer than the %d the budget needs" what n
        min_n
  | Negative_durations {what; n} ->
      Printf.sprintf
        "%s has %d samples with a negative duration: the clocks cannot be \
         trusted"
        what n
  | Invalid_record message ->
      "the record is not usable: " ^ message
  | Over_limit {what; value; limit} ->
      Printf.sprintf "%s is %s, over the limit of %s" what
        (seconds_to_string value) (seconds_to_string limit)
  | Gap_over_limit {series; after; live; limit} ->
      Printf.sprintf
        "%s went %s without a sample while the collector ran, from %.3f; the \
         limit is %s"
        series (seconds_to_string live) after (seconds_to_string limit)
  | Not_aligned {series; period; reference_period} ->
      Printf.sprintf "%s is sampled every %s, but the reference series every %s"
        series (seconds_to_string period)
        (seconds_to_string reference_period)

let report ?dark ~excluded ~lines reasons =
  let verdict = verdict_of_reasons reasons in
  let lines =
    lines
    @ List.map (fun r -> "  " ^ string_of_reason r) reasons
    @ [Printf.sprintf "verdict: %s" (string_of_verdict verdict)]
  in
  {verdict; reasons; excluded; dark; lines}

let string_of_excluded excluded =
  "excluded: "
  ^ String.concat ", "
      (List.map (fun (why, n) -> Printf.sprintf "%s %d" why n) excluded)

(* The spans of one name, sorted into those that can be scored, those that
   did not finish, and those whose duration is negative *)
let finished_spans ~name spans =
  let named =
    List.filter (fun (s : Span.t) -> String.equal s.name name) spans
  in
  let unfinished, finished =
    List.partition (fun s -> Option.is_none (Span.seconds s)) named
  in
  let negative, usable =
    List.partition
      (fun s -> Option.fold ~none:false ~some:(fun d -> d < 0.) (Span.seconds s))
      finished
  in
  (usable, List.length unfinished, List.length negative)

let seconds_of s = Option.value ~default:0. (Span.seconds s)

let absolute (b : Budget.absolute) spans =
  let usable, unfinished, negative = finished_spans ~name:b.span spans in
  (* The first exclusion that a span matches; a failed span matches none *)
  let exclusion_of s =
    if Span.failed s then
      None
    else
      List.find_opt
        (fun (e : Budget.exclusion) -> Span.tag s e.tag = Some e.value)
        b.exclude
  in
  let used = List.filter (fun s -> Option.is_none (exclusion_of s)) usable in
  let whys =
    List.fold_left
      (fun acc (e : Budget.exclusion) ->
        if List.mem e.why acc then
          acc
        else
          acc @ [e.why]
      )
      [] b.exclude
  in
  let failed = List.length (List.filter Span.failed used) in
  let excluded =
    [("unfinished", unfinished); ("negative duration", negative)]
    @ List.map
        (fun why ->
          let excluded_as s =
            match exclusion_of s with
            | Some (e : Budget.exclusion) ->
                String.equal e.why why
            | None ->
                false
          in
          (why, List.length (List.filter excluded_as usable))
        )
        whys
  in
  let stats = Stats.of_samples (List.map seconds_of used) in
  let statistic, value_of =
    match b.statistic with
    | Max ->
        ("max", fun (s : Stats.t) -> s.max)
    | P95 ->
        ("p95", fun (s : Stats.t) -> s.p95)
  in
  let children_of (parent : Span.t) =
    List.filter
      (fun (s : Span.t) ->
        s.parent_id = Some parent.id
        && String.equal s.trace_id parent.trace_id
        && List.mem s.name b.children
      )
      spans
  in
  let child_stats =
    List.map
      (fun child ->
        let durations =
          List.concat_map
            (fun parent ->
              List.filter_map
                (fun (s : Span.t) ->
                  if String.equal s.name child then
                    Span.seconds s
                  else
                    None
                )
                (children_of parent)
            )
            used
        in
        (child, Stats.of_samples durations)
      )
      b.children
  in
  (* A span over the limit, with its time split between its children and the
     rest, and how it failed if it did *)
  let split (parent : Span.t) =
    let total = seconds_of parent in
    let parts =
      List.map
        (fun child ->
          let t =
            List.fold_left
              (fun acc (s : Span.t) ->
                if String.equal s.name child then
                  acc +. seconds_of s
                else
                  acc
              )
              0. (children_of parent)
          in
          (child, t)
        )
        b.children
    in
    let rest = List.fold_left (fun acc (_, t) -> acc -. t) total parts in
    let error =
      match Span.tag parent "error.type" with
      | Some kind ->
          Printf.sprintf " [failed: %s]" kind
      | None when Span.failed parent ->
          " [failed]"
      | None ->
          ""
    in
    Printf.sprintf "    span %s of trace %s: %s = %s + rest %s%s" parent.id
      parent.trace_id (seconds_to_string total)
      (String.concat " + "
         (List.map
            (fun (c, t) -> Printf.sprintf "%s %s" c (seconds_to_string t))
            parts
         )
      )
      (seconds_to_string rest) error
  in
  let over =
    List.filter (fun s -> seconds_of s > b.limit) used
    |> List.sort (fun x y -> Float.compare (seconds_of y) (seconds_of x))
  in
  let shown = 10 in
  let over_lines =
    match over with
    | [] ->
        []
    | _ ->
        Printf.sprintf "  over the limit, longest first (%d):" (List.length over)
        :: List.filteri (fun i _ -> i < shown) (List.map split over)
        @
        if List.length over > shown then
          [Printf.sprintf "    and %d more" (List.length over - shown)]
        else
          []
  in
  let lines =
    [
      Printf.sprintf "  %s: %s, failed %d; %s" b.span
        (Option.fold ~none:"n=0" ~some:Stats.to_string stats)
        failed
        (string_of_excluded excluded)
    ]
    @ List.map
        (fun (child, stats) ->
          Printf.sprintf "    child %s: %s" child
            (Option.fold ~none:"n=0" ~some:Stats.to_string stats)
        )
        child_stats
    @ over_lines
  in
  let reasons =
    ( if negative > 0 then
        [Negative_durations {what= b.span; n= negative}]
      else
        []
    )
    @
    match stats with
    | None ->
        [No_samples b.span]
    | Some s when s.n < b.min_n ->
        [Too_few {what= b.span; n= s.n; min_n= b.min_n}]
    | Some s ->
        let value = value_of s in
        if value > b.limit then
          [
            Over_limit
              {
                what= Printf.sprintf "the %s of %s (n=%d)" statistic b.span s.n
              ; value
              ; limit= b.limit
              }
          ]
        else
          []
  in
  report ~excluded ~lines reasons

let differential (b : Budget.differential) spans =
  let finished, unfinished, negative = finished_spans ~name:b.span spans in
  (* A start that failed is not a start of either arm *)
  let failed, usable = List.partition Span.failed finished in
  let arm name =
    List.filter (fun s -> Span.tag s b.arm_tag = Some name) usable
    |> List.map seconds_of
  in
  let subject = arm b.subject_arm and baseline = arm b.baseline_arm in
  let other = List.length usable - List.length subject - List.length baseline in
  let excluded =
    [
      ("unfinished", unfinished)
    ; ("negative duration", negative)
    ; ("failed", List.length failed)
    ; ("in no arm of the two", other)
    ]
  in
  let subject_stats = Stats.of_samples subject
  and baseline_stats = Stats.of_samples baseline in
  let n = function None -> 0 | Some (s : Stats.t) -> s.n in
  let arm_reasons name stats =
    let what = Printf.sprintf "arm %s of %s" name b.span in
    match stats with
    | None ->
        [No_samples what]
    | Some (s : Stats.t) when s.n < b.min_n ->
        [Too_few {what; n= s.n; min_n= b.min_n}]
    | Some _ ->
        []
  in
  let delta_lines, delta_reasons =
    match (subject_stats, baseline_stats) with
    | Some s, Some r when s.n >= b.min_n && r.n >= b.min_n ->
        let d50 = s.p50 -. r.p50 and d95 = s.p95 -. r.p95 in
        ( [
            Printf.sprintf
              "  %s minus %s: p50 %+.3f s, p95 %+.3f s (n=%d and n=%d)"
              b.subject_arm b.baseline_arm d50 d95 s.n r.n
          ]
        , if d50 > b.limit then
            [
              Over_limit
                {
                  what=
                    Printf.sprintf "the p50 of %s minus that of %s (n=%d, n=%d)"
                      b.subject_arm b.baseline_arm s.n r.n
                ; value= d50
                ; limit= b.limit
                }
            ]
          else
            []
        )
    | _ ->
        ([], [])
  in
  let lines =
    [
      Printf.sprintf "  %s, measured from %s: arm %s n=%d, arm %s n=%d; %s"
        b.span b.boundary b.subject_arm (n subject_stats) b.baseline_arm
        (n baseline_stats)
        (string_of_excluded excluded)
    ]
    @ delta_lines
  in
  let reasons =
    ( if negative > 0 then
        [Negative_durations {what= b.span; n= negative}]
      else
        []
    )
    @ arm_reasons b.subject_arm subject_stats
    @ arm_reasons b.baseline_arm baseline_stats
    @ delta_reasons
  in
  report ~excluded ~lines reasons

(* The intervals, clipped to [lo, hi], sorted and merged *)
let merged ~lo ~hi intervals =
  List.filter_map
    (fun (s, e) ->
      let s = Float.max s lo and e = Float.min e hi in
      if s < e then
        Some (s, e)
      else
        None
    )
    intervals
  |> List.sort compare
  |> List.fold_left
       (fun acc (s, e) ->
         match acc with
         | (ps, pe) :: rest when s <= pe ->
             (ps, Float.max pe e) :: rest
         | _ ->
             (s, e) :: acc
       )
       []
  |> List.rev

(* The longest part of [a, b] outside every dark interval *)
let longest_live ~dark (a, b) =
  let cur, longest =
    List.fold_left
      (fun (cur, longest) (s, e) ->
        if e <= cur || s >= b then
          (cur, longest)
        else
          (Float.max cur e, Float.max longest (Float.min s b -. cur))
      )
      (a, 0.) dark
  in
  Float.max longest (b -. cur)

let overlaps_dark ~dark (a, b) = List.exists (fun (s, e) -> s < b && e > a) dark

let rec consecutive = function
  | x :: (y :: _ as rest) ->
      (x, y) :: consecutive rest
  | [] | [_] ->
      []

(* The median of the gaps between samples that the collector ran through *)
let period ~dark samples =
  consecutive samples
  |> List.filter (fun gap -> not (overlaps_dark ~dark gap))
  |> List.map (fun (a, b) -> b -. a)
  |> Stats.of_samples
  |> Option.map (fun (s : Stats.t) -> s.p50)

(* A series whose period cannot be measured: every gap between two of its
   samples has the collector stopped in it *)
let no_live_gap what =
  No_samples
    (Printf.sprintf "a gap of %s that the collector ran through, for its period"
       what
    )

let cadence (b : Budget.cadence) (r : Cadence_record.t) =
  let invalid =
    ( if r.start < r.finish then
        []
      else
        ["the window does not end after it starts"]
    )
    @ List.filter_map
        (fun (s : Cadence_record.series) ->
          if List.exists (fun t -> t < r.start || t > r.finish) s.samples then
            Some
              (Printf.sprintf "series %s has samples outside the window" s.name)
          else
            None
        )
        r.series
    @
    let names = List.map (fun (s : Cadence_record.series) -> s.name) r.series in
    if List.length (List.sort_uniq String.compare names) <> List.length names
    then
      ["two series have the same name"]
    else
      []
  in
  match invalid with
  | _ :: _ ->
      report ~excluded:[] ~lines:[]
        (List.map (fun m -> Invalid_record m) invalid)
  | [] ->
      let dark = merged ~lo:r.start ~hi:r.finish r.collector_down in
      let dark_total =
        List.fold_left (fun acc (s, e) -> acc +. (e -. s)) 0. dark
      in
      let references, subjects =
        List.partition (fun (s : Cadence_record.series) -> s.reference) r.series
      in
      (* One series: its longest gap, its longest time without a sample while
         the collector ran, how many gaps over the limit the dark window
         accounts for, and its breaches *)
      let judge (s : Cadence_record.series) =
        let samples = List.sort Float.compare s.samples in
        let n = List.length samples in
        if n < b.min_samples then
          ( Printf.sprintf "  series %s: n=%d" s.name n
          , 0
          , [Too_few {what= "series " ^ s.name; n; min_n= b.min_samples}]
          )
        else
          let gaps = consecutive ((r.start :: samples) @ [r.finish]) in
          let longest =
            List.fold_left (fun m (a, c) -> Float.max m (c -. a)) 0. gaps
          in
          let judged =
            List.map (fun gap -> (gap, longest_live ~dark gap)) gaps
          in
          let longest_live =
            List.fold_left (fun m (_, l) -> Float.max m l) 0. judged
          in
          let breaches =
            List.filter_map
              (fun ((a, _), live) ->
                if live > b.max_gap then
                  Some
                    (Gap_over_limit
                       {series= s.name; after= a; live; limit= b.max_gap}
                    )
                else
                  None
              )
              judged
          in
          let in_dark =
            List.length
              (List.filter
                 (fun ((a, c), live) -> c -. a > b.max_gap && live <= b.max_gap)
                 judged
              )
          in
          ( Printf.sprintf
              "  series %s: n=%d, longest gap %s, longest while the collector \
               ran %s, gaps over the limit inside the dark window %d"
              s.name n
              (seconds_to_string longest)
              (seconds_to_string longest_live)
              in_dark
          , in_dark
          , breaches
          )
      in
      let judged = List.map judge subjects in
      let alignment_lines, alignment_reasons =
        match (b.align_tolerance, references) with
        | None, _ ->
            (["  alignment: not asked for by the budget"], [])
        | Some _, [] ->
            ([], [No_samples "a reference series to align with"])
        | Some _, _ :: _ :: _ ->
            ([], [Invalid_record "more than one reference series"])
        | Some tolerance, [reference] -> (
            let samples s = List.sort Float.compare s.Cadence_record.samples in
            match period ~dark (samples reference) with
            | None ->
                ([], [no_live_gap ("reference series " ^ reference.name)])
            | Some reference_period ->
                let each (s : Cadence_record.series) =
                  match period ~dark (samples s) with
                  | None ->
                      (None, [no_live_gap ("series " ^ s.name)])
                  | Some p when Float.abs (p -. reference_period) > tolerance ->
                      ( Some p
                      , [
                          Not_aligned
                            {series= s.name; period= p; reference_period}
                        ]
                      )
                  | Some p ->
                      (Some p, [])
                in
                let periods = List.map each subjects in
                ( Printf.sprintf "  reference %s: sampled every %s"
                    reference.name
                    (seconds_to_string reference_period)
                  :: List.map2
                       (fun (s : Cadence_record.series) (p, _) ->
                         Printf.sprintf "    %s: sampled every %s" s.name
                           (Option.fold
                              ~none:"(no gap the collector ran through)"
                              ~some:seconds_to_string p
                           )
                       )
                       subjects periods
                , List.concat_map snd periods
                )
          )
      in
      let in_dark = List.fold_left (fun acc (_, d, _) -> acc + d) 0 judged in
      let lines =
        [
          Printf.sprintf
            "  window %s, collector stopped %s in %d intervals; %d series"
            (seconds_to_string (r.finish -. r.start))
            (seconds_to_string dark_total)
            (List.length dark) (List.length subjects)
        ]
        @ List.map (fun (l, _, _) -> l) judged
        @ alignment_lines
      in
      let reasons =
        ( if subjects = [] then
            [No_samples "any series but the reference"]
          else
            []
        )
        @ List.concat_map (fun (_, _, r) -> r) judged
        @ alignment_reasons
      in
      report ~dark:dark_total
        ~excluded:[("gaps inside the dark window", in_dark)]
        ~lines reasons

type input = Spans of Span.t list | Record of Cadence_record.t

let evaluate (b : Budget.t) input =
  let header = Printf.sprintf "budget %s" (Budget.describe b) in
  let wrong expected =
    report ~excluded:[] ~lines:[header]
      [Invalid_record ("this budget is judged on " ^ expected)]
  in
  let with_header r = {r with lines= header :: r.lines} in
  match (b.shape, input) with
  | Absolute a, Spans spans ->
      with_header (absolute a spans)
  | Differential d, Spans spans ->
      with_header (differential d spans)
  | Cadence c, Record record ->
      with_header (cadence c record)
  | (Absolute _ | Differential _), Record _ ->
      wrong "spans"
  | Cadence _, Spans _ ->
      wrong "a cadence record"
