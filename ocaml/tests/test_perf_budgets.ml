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

module P = Perf_budgets
module B = Perf_budgets.Budget

let verdict =
  Alcotest.testable (Fmt.of_to_string P.string_of_verdict) (fun a b ->
      P.exit_code a = P.exit_code b
  )

let close = Alcotest.float 1e-9

let check_verdict name expected (r : P.report) =
  Alcotest.(check verdict) name expected r.verdict ;
  Alcotest.(check int)
    (name ^ ": exit status") (P.exit_code expected) (P.exit_code r.verdict)

let has_line r fragment =
  List.exists
    (fun line -> Astring.String.is_infix ~affix:fragment line)
    r.P.lines

let check_line name r fragment =
  if not (has_line r fragment) then
    Alcotest.failf "%s: no line contains %S in:\n%s" name fragment
      (String.concat "\n" r.P.lines)

let excluded r why =
  match List.assoc_opt why r.P.excluded with
  | Some n ->
      n
  | None ->
      Alcotest.failf "the report has no count of %S" why

(* Statistics *)

let stats samples =
  match P.Stats.of_samples samples with
  | Some s ->
      s
  | None ->
      Alcotest.fail "no statistics"

let test_known_distribution () =
  let s = stats (List.init 30 (fun i -> float_of_int (30 - i))) in
  Alcotest.(check int) "n" 30 s.n ;
  Alcotest.check close "p50 of 1..30" 15. s.p50 ;
  Alcotest.check close "p95 of 1..30" 29. s.p95 ;
  Alcotest.check close "max of 1..30" 30. s.max ;
  let s = stats (List.init 20 (fun i -> float_of_int (i + 1))) in
  Alcotest.check close "p95 of 1..20 is the 19th, not the 20th" 19. s.p95

let test_single_sample () =
  let s = stats [4.5] in
  Alcotest.(check int) "n" 1 s.n ;
  Alcotest.check close "p50" 4.5 s.p50 ;
  Alcotest.check close "p95" 4.5 s.p95 ;
  Alcotest.(check bool)
    "the figures say n=1" true
    (Astring.String.is_prefix ~affix:"n=1 " (P.Stats.to_string s))

let test_no_samples () =
  Alcotest.(check bool) "no statistics" true (P.Stats.of_samples [] = None)

(* The budgets file *)

let divide_bullet =
  "enabling partitioning mode plus creating the instances completes within 60 \
   s on one host"

let cadence_bullet =
  "per-slice metric polling interval \u{2264} 60 s, aligned with existing vGPU \
   polling"

(* A JSON string: the texts here hold no quote or backslash to escape *)
let q s = "\"" ^ s ^ "\""

let absolute_entry ?(key = B.slug divide_bullet) ?(bullet = divide_bullet)
    ?(local_id = "PERF-1") ?(extra = "") ?(limit = "60") () =
  Printf.sprintf
    {|{"key": %s, "bullet": %s, "local_id": %s, "shape": "absolute",
       "span": "gpu.divide", "children": ["a", "b"],
       "limit_seconds": %s %s}|}
    (q key) (q bullet) (q local_id) limit extra

let cadence_entry ?(local_id = "PERF-2") () =
  Printf.sprintf
    {|{"key": %s, "bullet": %s, "local_id": %s, "shape": "cadence",
       "max_gap_seconds": 60}|}
    (q (B.slug cadence_bullet))
    (q cadence_bullet) (q local_id)

let file entries =
  Printf.sprintf {|{"about": "a test", "budgets": [%s]}|}
    (String.concat ", " entries)

let load s =
  match B.of_string s with
  | Ok budgets ->
      budgets
  | Error message ->
      Alcotest.failf "the budgets were refused: %s" message

let refused name s =
  match B.of_string s with
  | Ok _ ->
      Alcotest.failf "%s: the budgets were accepted" name
  | Error _ ->
      ()

let test_slug () =
  Alcotest.(check string)
    "punctuation, case and symbols" "per-slice-metric-polling-interval-60-s"
    (B.slug "  Per-slice metric polling interval \u{2264} 60 s! ")

let test_budgets_load () =
  match
    load
      (file
         [
           absolute_entry
             ~extra:{|, "exclude": [{"tag": "t", "value": "0", "as": "none"}]|}
             ()
         ; cadence_entry ()
         ]
      )
  with
  | [{shape= Absolute a; local_id; _}; {shape= Cadence c; _}] ->
      Alcotest.(check (list string))
        "exclusions" ["none"]
        (List.map (fun (e : B.exclusion) -> e.why) a.exclude) ;
      Alcotest.(check string) "our name" "PERF-1" local_id ;
      Alcotest.check close "limit" 60. a.limit ;
      Alcotest.(check (list string)) "children" ["a"; "b"] a.children ;
      Alcotest.(check bool) "max by default" true (a.statistic = B.Max) ;
      Alcotest.(check int) "at least one sample by default" 1 a.min_n ;
      Alcotest.check close "gap" 60. c.max_gap ;
      Alcotest.(check int) "two samples by default" 2 c.min_samples
  | _ ->
      Alcotest.fail "the budgets were not read as written"

let test_budgets_refused () =
  refused "a bullet reworded under its key"
    (file
       [
         absolute_entry
           ~bullet:(divide_bullet ^ " and a half")
           ~key:(B.slug divide_bullet) ()
       ]
    ) ;
  refused "a key that is not the slug" (file [absolute_entry ~key:"perf-1" ()]) ;
  refused "a key twice"
    (file [absolute_entry (); absolute_entry ~local_id:"X" ()]) ;
  refused "a name twice"
    (file [absolute_entry (); cadence_entry ~local_id:"PERF-1" ()]) ;
  refused "an unknown field" (file [absolute_entry ~extra:{|, "limt": 3|} ()]) ;
  refused "a limit of zero" (file [absolute_entry ~limit:"0" ()]) ;
  refused "a negative limit" (file [absolute_entry ~limit:"-1" ()]) ;
  refused "no budgets" (file []) ;
  refused "not JSON" "budgets:" ;
  refused "an unknown shape"
    (file
       [
         Printf.sprintf
           {|{"key": %s, "bullet": %s, "local_id": "P", "shape": "mean"}|}
           (q (B.slug divide_bullet))
           (q divide_bullet)
       ]
    ) ;
  refused "an exclusion with no name"
    (file
       [absolute_entry ~extra:{|, "exclude": [{"tag": "a", "value": "b"}]|} ()]
    ) ;
  refused "an unknown statistic"
    (file [absolute_entry ~extra:{|, "statistic": "mean"|} ()])

(* Renumbering our names, or reordering the file, does not move a budget: it
   is found by the slug of its words *)
let test_lookup_by_text () =
  let before = load (file [absolute_entry (); cadence_entry ()]) in
  let after =
    load
      (file
         [
           cadence_entry ~local_id:"PERF-1" ()
         ; absolute_entry ~local_id:"PERF-2" ()
         ]
      )
  in
  let limit budgets =
    match B.find budgets (B.slug divide_bullet) with
    | Ok {shape= Absolute a; _} ->
        a.limit
    | Ok _ ->
        Alcotest.fail "the key found a budget of another shape"
    | Error message ->
        Alcotest.fail message
  in
  Alcotest.check close "same budget" (limit before) (limit after) ;
  match B.find before "perf-1" with
  | Ok _ ->
      Alcotest.fail "our name found a budget"
  | Error _ ->
      ()

(* Spans *)

let span ?(trace = "t") ?parent ?(tags = []) ?duration ~id name =
  {
    P.Span.trace_id= trace
  ; id
  ; parent_id= parent
  ; name
  ; timestamp= 1e15
  ; duration= Option.map (fun s -> s *. 1e6) duration
  ; tags
  }

let parsed s =
  match P.Span.parse s with
  | Ok spans ->
      spans
  | Error message ->
      Alcotest.failf "the spans were refused: %s" message

let test_span_parse () =
  let spans =
    parsed
      {|[{"traceId": "t", "id": "a", "name": "n", "timestamp": 10, "duration": 2000000, "parentId": null, "tags": {"error": "true"}}]
        {"traceId": "t", "id": "b", "parentId": "a", "name": "m", "timestamp": 11, "tags": [["k", "v"]]}
        []|}
  in
  match spans with
  | [a; b] ->
      Alcotest.(check (option close)) "seconds" (Some 2.) (P.Span.seconds a) ;
      Alcotest.(check bool) "failed" true (P.Span.failed a) ;
      Alcotest.(check (option string)) "no parent" None a.parent_id ;
      Alcotest.(check (option close)) "unfinished" None (P.Span.seconds b) ;
      Alcotest.(check (option string)) "parent" (Some "a") b.parent_id ;
      Alcotest.(check (list (pair string string))) "tags" [("k", "v")] b.tags
  | _ ->
      Alcotest.failf "expected two spans, got %d" (List.length spans)

let test_span_parse_refused () =
  List.iter
    (fun (name, s) ->
      match P.Span.parse s with
      | Ok _ ->
          Alcotest.failf "%s: accepted" name
      | Error _ ->
          ()
    )
    [
      ("not JSON", "{")
    ; ("no id", {|{"traceId": "t", "name": "n", "timestamp": 1}|})
    ; ( "a text duration"
      , {|{"traceId": "t", "id": "a", "name": "n", "timestamp": 1, "duration": "1"}|}
      )
    ]

let divide ?(limit = 60.) ?(statistic = B.Max) ?(min_n = 1) ?(exclude = []) () :
    B.absolute =
  {
    span= "divide"
  ; children= ["mode"; "create"]
  ; limit
  ; statistic
  ; min_n
  ; exclude
  }

let test_absolute_empty () =
  let r = P.absolute (divide ()) [] in
  check_verdict "no spans" P.Not_measured r ;
  check_line "no spans" r "n=0" ;
  let r = P.absolute (divide ()) [span ~id:"x" ~duration:1. "other"] in
  check_verdict "only spans of another name" P.Not_measured r

let test_absolute_single () =
  let r = P.absolute (divide ()) [span ~id:"a" ~duration:3. "divide"] in
  check_verdict "one span within" P.Pass r ;
  check_line "one span" r "divide: n=1 "

let test_absolute_known () =
  let spans =
    List.init 30 (fun i ->
        span ~id:(string_of_int i) ~duration:(float_of_int (i + 1)) "divide"
    )
  in
  let r = P.absolute (divide ~limit:29.5 ~statistic:B.P95 ()) spans in
  check_verdict "p95 29 within 29.5" P.Pass r ;
  check_line "known" r "n=30 p50=15.000 s p95=29.000 s max=30.000 s" ;
  let r = P.absolute (divide ~limit:29.5 ()) spans in
  check_verdict "the max, 30, is over 29.5" P.Breach r

(* A span that never finished is left out and counted, never scored as an
   instant: with one finished span over the limit beside it, the verdict is
   still a breach, and alone it is nothing measured *)
let test_absolute_unfinished () =
  let hung = span ~id:"h" "divide" in
  let r = P.absolute (divide ()) [hung; span ~id:"a" ~duration:61. "divide"] in
  check_verdict "a breach beside a hung span" P.Breach r ;
  Alcotest.(check int) "counted" 1 (excluded r "unfinished") ;
  check_line "not scored" r "n=1 " ;
  let r = P.absolute (divide ()) [hung] in
  check_verdict "only a hung span" P.Not_measured r

let test_absolute_negative () =
  let r =
    P.absolute (divide ())
      [
        span ~id:"n" ~duration:(-5.) "divide"; span ~id:"a" ~duration:2. "divide"
      ]
  in
  check_verdict "a negative duration is not absorbed" P.Not_measured r ;
  Alcotest.(check int) "counted" 1 (excluded r "negative duration") ;
  Alcotest.(check bool)
    "named" true
    (List.exists
       (function P.Negative_durations {n= 1; _} -> true | _ -> false)
       r.reasons
    )

let test_absolute_breach () =
  let r =
    P.absolute (divide ())
      [
        span ~id:"p" ~duration:72.4
          ~tags:[("error", "true"); ("error.type", "create_unknown")]
          "divide"
      ; span ~id:"m" ~parent:"p" ~duration:2.1 "mode"
      ; span ~id:"c" ~parent:"p" ~duration:65. "create"
      ; span ~id:"q" ~duration:10. "divide"
      ]
  in
  check_verdict "over the minute" P.Breach r ;
  Alcotest.(check int) "exit status" 1 (P.exit_code r.verdict) ;
  check_line "split" r
    "72.400 s = mode 2.100 s + create 65.000 s + rest 5.300 s [failed: \
     create_unknown]" ;
  check_line "failed ones count" r "failed 1" ;
  match r.reasons with
  | [P.Over_limit {value; limit; _}] ->
      Alcotest.check close "value" 72.4 value ;
      Alcotest.check close "limit" 60. limit
  | _ ->
      Alcotest.fail "expected one reason, over the limit"

(* A child of another trace, or of another name, is not part of the split *)
let test_absolute_children_matched () =
  let r =
    P.absolute (divide ())
      [
        span ~id:"p" ~duration:70. "divide"
      ; span ~id:"m" ~parent:"p" ~duration:5. "mode"
      ; span ~trace:"other" ~id:"x" ~parent:"p" ~duration:50. "mode"
      ; span ~id:"y" ~parent:"p" ~duration:50. "unrelated"
      ]
  in
  check_line "split" r
    "70.000 s = mode 5.000 s + create 0.000 s + rest 65.000 s"

let test_absolute_excluded () =
  let exclude =
    [
      {B.tag= "steps"; value= "0"; why= "nothing to do"}
    ; {B.tag= "outcome"; value= "owed"; why= "owed"}
    ]
  in
  let noop = ("steps", "0") and owed = ("outcome", "owed") in
  let r =
    P.absolute (divide ~exclude ())
      [
        span ~id:"a" ~duration:0.1 ~tags:[noop] "divide"
      ; span ~id:"o" ~duration:0.3 ~tags:[("steps", "1"); owed] "divide"
      ; span ~id:"b" ~duration:70.
          ~tags:[noop; owed; ("error.type", "not_read")]
          "divide"
      ]
  in
  check_verdict "a failure is never left out" P.Breach r ;
  Alcotest.(check int) "the no-op is counted" 1 (excluded r "nothing to do") ;
  Alcotest.(check int) "the owed one is counted" 1 (excluded r "owed") ;
  check_line "only the failure is scored" r "divide: n=1 " ;
  let r =
    P.absolute (divide ~exclude ())
      [
        span ~id:"a" ~duration:0.1 ~tags:[noop] "divide"
      ; span ~id:"o" ~duration:0.3 ~tags:[owed] "divide"
      ]
  in
  check_verdict "only spans left out" P.Not_measured r

let test_absolute_too_few () =
  let r =
    P.absolute (divide ~min_n:3 ()) [span ~id:"a" ~duration:1. "divide"]
  in
  check_verdict "one of three" P.Not_measured r

(* The differential budget: never an absolute figure *)

let arms ?(min_n = 3) () : B.differential =
  {
    span= "vm-start"
  ; arm_tag= "arm"
  ; subject_arm= "mig"
  ; baseline_arm= "vgpu"
  ; limit= 5.
  ; min_n
  ; boundary= "xe vm-start"
  }

let starts l =
  List.mapi
    (fun i (arm, d) ->
      span ~id:(string_of_int i) ~duration:d ~tags:[("arm", arm)] "vm-start"
    )
    l

let test_differential () =
  let slow =
    starts
      [
        ("mig", 300.)
      ; ("mig", 301.)
      ; ("mig", 302.)
      ; ("vgpu", 298.)
      ; ("vgpu", 299.)
      ; ("vgpu", 300.)
      ]
  in
  let r = P.differential (arms ()) slow in
  check_verdict "slow arms 2 s apart" P.Pass r ;
  check_line "a delta" r "p50 +2.000 s" ;
  Alcotest.(check bool)
    "no absolute figure" false
    (has_line r "300.000" || has_line r "301.000") ;
  let r =
    P.differential (arms ())
      (starts
         [
           ("mig", 37.)
         ; ("mig", 38.)
         ; ("mig", 39.)
         ; ("vgpu", 30.)
         ; ("vgpu", 31.)
         ; ("vgpu", 32.)
         ; ("other", 1.)
         ]
      )
  in
  check_verdict "7 s apart" P.Breach r ;
  Alcotest.(check int) "another arm" 1 (excluded r "in no arm of the two") ;
  let r =
    P.differential (arms ())
      (starts
         [("mig", 1.); ("mig", 1.); ("vgpu", 1.); ("vgpu", 1.); ("vgpu", 1.)]
      )
  in
  check_verdict "two of three" P.Not_measured r ;
  let failing (s : P.Span.t) = {s with tags= ("error", "true") :: s.tags} in
  let r =
    P.differential (arms ())
      (List.map failing (starts [("mig", 0.5); ("mig", 0.5); ("mig", 0.5)])
      @ starts
          [
            ("mig", 40.)
          ; ("mig", 40.)
          ; ("mig", 40.)
          ; ("vgpu", 30.)
          ; ("vgpu", 30.)
          ; ("vgpu", 30.)
          ]
      )
  in
  check_verdict "fast failed starts do not hide 10 s" P.Breach r ;
  Alcotest.(check int) "counted" 3 (excluded r "failed") ;
  check_verdict "nothing" P.Not_measured (P.differential (arms ()) [])

(* The cadence budget *)

let gap ?(align = None) () : B.cadence =
  {max_gap= 60.; min_samples= 2; align_tolerance= align}

let every ?(skip = fun _ -> false) step lo hi =
  let rec go t acc =
    if t > hi then
      List.rev acc
    else
      go (t +. step)
        ( if skip t then
            acc
          else
            t :: acc
        )
  in
  go lo []

let record ?(down = []) ?(start = 0.) ?(finish = 300.) series =
  {P.Cadence_record.start; finish; collector_down= down; series}

let series ?(reference = false) name samples =
  {P.Cadence_record.name; reference; samples}

let test_cadence_pass () =
  let r = P.cadence (gap ()) (record [series "s" (every 1. 1. 300.)]) in
  check_verdict "every second" P.Pass r ;
  check_line "the longest gap" r "longest gap 1.000 s"

let test_cadence_gap () =
  let r =
    P.cadence (gap ())
      (record
         [series "s" (every ~skip:(fun t -> t > 100. && t < 190.) 1. 1. 300.)]
      )
  in
  check_verdict "one gap of 90 s" P.Breach r ;
  match r.reasons with
  | [P.Gap_over_limit {series= "s"; after; live; _}] ->
      Alcotest.check close "starts at" 100. after ;
      Alcotest.check close "length" 90. live
  | _ ->
      Alcotest.fail "expected one gap over the limit"

(* The row that a check on the mean passes: the mean gap is near one second *)
let test_cadence_mean_hides_gap () =
  let samples = every ~skip:(fun t -> t > 1000. && t < 1090.) 1. 1. 3000. in
  let rec gaps = function
    | x :: (y :: _ as rest) ->
        (y -. x) :: gaps rest
    | [] | [_] ->
        []
  in
  let gaps = gaps samples in
  let mean = List.fold_left ( +. ) 0. gaps /. float_of_int (List.length gaps) in
  Alcotest.(check bool) "the mean is under 1.1 s" true (mean < 1.1) ;
  let r = P.cadence (gap ()) (record ~finish:3000. [series "s" samples]) in
  check_verdict "a 1 s mean with one 90 s gap" P.Breach r

let test_cadence_empty () =
  check_verdict "no series" P.Not_measured (P.cadence (gap ()) (record [])) ;
  check_verdict "one sample" P.Not_measured
    (P.cadence (gap ()) (record [series "s" [5.]])) ;
  check_verdict "a reference only" P.Not_measured
    (P.cadence (gap ()) (record [series ~reference:true "r" (every 1. 1. 300.)]))

let test_cadence_stops_early () =
  let r = P.cadence (gap ()) (record [series "s" (every 1. 1. 100.)]) in
  check_verdict "no sample in the last 200 s" P.Breach r

(* A gap while the collector is stopped is the dark window: measured and
   reported, not a breach. The time on either side of it still counts *)
let test_cadence_dark_window () =
  let down = [(120., 200.)] in
  let skip t = t > 120. && t < 200. in
  let r =
    P.cadence (gap ()) (record ~down [series "s" (every ~skip 5. 2. 300.)])
  in
  check_verdict "inside the dark window" P.Pass r ;
  Alcotest.(check (option close)) "dark time" (Some 80.) r.dark ;
  Alcotest.(check int) "attributed" 1 (excluded r "gaps inside the dark window") ;
  check_line "reported" r "collector stopped 80.000 s in 1 intervals" ;
  let skip t = t > 50. && t < 200. in
  let r =
    P.cadence (gap ()) (record ~down [series "s" (every ~skip 5. 2. 300.)])
  in
  check_verdict "70 s of the gap with the collector running" P.Breach r ;
  let r =
    P.cadence (gap ())
      (record ~down:[(100., 150.); (140., 400.)] [series "s" (every 5. 2. 100.)])
  in
  check_verdict "overlapping dark intervals, clipped to the window" P.Pass r ;
  Alcotest.(check (option close)) "merged" (Some 200.) r.dark

let test_cadence_alignment () =
  let align = Some 1. in
  let reference = series ~reference:true "whole card" (every 5. 1. 300.) in
  let r =
    P.cadence (gap ~align ())
      (record [reference; series "share" (every 5. 2. 300.)])
  in
  check_verdict "the same period" P.Pass r ;
  let r =
    P.cadence (gap ~align ())
      (record [reference; series "share" (every 30. 2. 300.)])
  in
  check_verdict "every 30 s beside every 5 s" P.Breach r ;
  Alcotest.(check bool)
    "not aligned" true
    (List.exists (function P.Not_aligned _ -> true | _ -> false) r.reasons) ;
  let r =
    P.cadence (gap ~align ()) (record [series "share" (every 5. 2. 300.)])
  in
  check_verdict "nothing to align with" P.Not_measured r ;
  let down = [(10., 50.); (60., 100.)] in
  let r =
    P.cadence (gap ~align ())
      (record ~down ~finish:110.
         [
           series ~reference:true "whole card" (every 5. 1. 106.)
         ; series "share" [5.; 55.; 105.]
         ]
      )
  in
  check_verdict "a share whose every gap is dark is not aligned unseen"
    P.Not_measured r ;
  let r =
    P.cadence (gap ~align ())
      (record
         ~down:[(0., 299.)]
         [
           series ~reference:true "whole card" [1.; 150.; 299.5]
         ; series "share" [2.; 299.6]
         ]
      )
  in
  check_verdict "a reference whose every gap is dark" P.Not_measured r ;
  check_line "says why" r
    "a gap of reference series whole card that the collector ran through"

let test_cadence_invalid () =
  check_verdict "a sample outside the window" P.Not_measured
    (P.cadence (gap ()) (record [series "s" [1.; 400.]])) ;
  check_verdict "a name twice" P.Not_measured
    (P.cadence (gap ()) (record [series "s" [1.; 2.]; series "s" [1.; 2.]])) ;
  check_verdict "an empty window" P.Not_measured
    (P.cadence (gap ()) (record ~finish:0. [series "s" []]))

let test_cadence_parse () =
  match
    P.Cadence_record.parse
      {|{"window": {"start": 0, "end": 10},
         "collector_down": [{"start": 2, "end": 3}],
         "series": [{"name": "s", "samples": [1, 2.5]},
                    {"name": "r", "reference": true, "samples": []}]}|}
  with
  | Ok r ->
      Alcotest.(check int) "series" 2 (List.length r.series) ;
      Alcotest.(check (list (pair close close)))
        "down"
        [(2., 3.)]
        r.collector_down
  | Error message ->
      Alcotest.fail message

let test_cadence_parse_refused () =
  List.iter
    (fun (name, s) ->
      match P.Cadence_record.parse s with
      | Ok _ ->
          Alcotest.failf "%s: accepted" name
      | Error _ ->
          ()
    )
    [
      ("no window", {|{"series": []}|})
    ; ("a backward window", {|{"window": {"start": 5, "end": 1}, "series": []}|})
    ; ( "a backward dark interval"
      , {|{"window": {"start": 0, "end": 9}, "collector_down": [{"start": 3, "end": 2}], "series": []}|}
      )
    ; ( "an unknown field"
      , {|{"window": {"start": 0, "end": 9}, "series": [], "mean": 1}|}
      )
    ]

let test_wrong_input () =
  let budgets = load (file [absolute_entry (); cadence_entry ()]) in
  let get key =
    match B.find budgets key with Ok b -> b | Error m -> Alcotest.fail m
  in
  check_verdict "spans for a cadence" P.Not_measured
    (P.evaluate (get (B.slug cadence_bullet)) (P.Spans [])) ;
  check_verdict "a record for an absolute budget" P.Not_measured
    (P.evaluate (get (B.slug divide_bullet)) (P.Record (record []))) ;
  let r =
    P.evaluate
      (get (B.slug divide_bullet))
      (P.Spans [span ~id:"a" ~duration:1. "gpu.divide"])
  in
  check_verdict "a pass" P.Pass r ;
  check_line "the words, not only our name" r divide_bullet

let test_exit_codes () =
  Alcotest.(check (list int))
    "pass, breach, not measured" [0; 1; 2]
    (List.map P.exit_code [P.Pass; P.Breach; P.Not_measured]) ;
  Alcotest.(check verdict) "no reason" P.Pass (P.verdict_of_reasons []) ;
  Alcotest.(check verdict)
    "a breach outranks too few" P.Breach
    (P.verdict_of_reasons
       [
         P.Too_few {what= "x"; n= 1; min_n= 3}
       ; P.Over_limit {what= "x"; value= 2.; limit= 1.}
       ]
    )

let test =
  List.map
    (fun (name, f) -> Alcotest.test_case name `Quick f)
    [
      ("percentiles of a known distribution", test_known_distribution)
    ; ("a single sample is reported with n=1", test_single_sample)
    ; ("no samples give no statistics", test_no_samples)
    ; ("a key is the slug of the words", test_slug)
    ; ("the budgets file is read", test_budgets_load)
    ; ("a bad budgets file is refused", test_budgets_refused)
    ; ("a budget is found by its words", test_lookup_by_text)
    ; ("spans are read as exported", test_span_parse)
    ; ("bad spans are refused", test_span_parse_refused)
    ; ("no spans are not a pass", test_absolute_empty)
    ; ("one span", test_absolute_single)
    ; ("max and p95 of a known distribution", test_absolute_known)
    ; ("an unfinished span is excluded and counted", test_absolute_unfinished)
    ; ("a negative duration is rejected", test_absolute_negative)
    ; ("a breach exits 1 and is split", test_absolute_breach)
    ; ("the split uses the span's own children", test_absolute_children_matched)
    ; ("spans with nothing done are left out", test_absolute_excluded)
    ; ("too few spans are not a pass", test_absolute_too_few)
    ; ("a difference between arms", test_differential)
    ; ("a cadence within the budget", test_cadence_pass)
    ; ("a gap over the budget", test_cadence_gap)
    ; ("a mean of 1 s hides a 90 s gap", test_cadence_mean_hides_gap)
    ; ("an empty record is not a pass", test_cadence_empty)
    ; ("samples that stop early", test_cadence_stops_early)
    ; ("the collector's dark window", test_cadence_dark_window)
    ; ("alignment with the existing series", test_cadence_alignment)
    ; ("an unusable record", test_cadence_invalid)
    ; ("a cadence record is read", test_cadence_parse)
    ; ("a bad cadence record is refused", test_cadence_parse_refused)
    ; ("a budget judged on the wrong input", test_wrong_input)
    ; ("exit status", test_exit_codes)
    ]
