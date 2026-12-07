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

let ( let* ) = Result.bind

let usage =
  "perf_spans_reduce --budgets FILE (--list | --budget KEY INPUT...)\n\n\
   Judges measurements against one budget of the budgets file and prints the \
   figures, each with its sample count. An absolute or differential budget \
   reads exported spans (Zipkin v2 JSON, one list per line or one list); a \
   cadence budget reads one cadence record.\n\n\
   Exit status: 0 the budget is met, 1 it is broken, 2 nothing usable was \
   measured, 3 the budgets file, the input or the command line is wrong.\n"

(* Exit status for an unusable budgets file, input or command line *)
let unusable = 3

let read_file path =
  match In_channel.with_open_bin path In_channel.input_all with
  | contents ->
      Ok contents
  | exception Sys_error message ->
      Error message

let input_of (budget : P.Budget.t) paths =
  let* contents =
    List.fold_left
      (fun acc path ->
        let* acc = acc in
        let* c = read_file path in
        Ok ((path, c) :: acc)
      )
      (Ok []) paths
    |> Result.map List.rev
  in
  let in_file path = Result.map_error (fun m -> path ^ ": " ^ m) in
  match (budget.shape, contents) with
  | (Absolute _ | Differential _), _ :: _ ->
      let* spans =
        List.fold_left
          (fun acc (path, c) ->
            let* acc = acc in
            let* spans = in_file path (P.Span.parse c) in
            Ok (acc @ spans)
          )
          (Ok []) contents
      in
      Ok (P.Spans spans)
  | Cadence _, [(path, c)] ->
      let* record = in_file path (P.Cadence_record.parse c) in
      Ok (P.Record record)
  | Cadence _, _ ->
      Error "a cadence budget reads exactly one record"
  | (Absolute _ | Differential _), [] ->
      Error "no span files were named"

let run ~budgets_path ~key ~list ~inputs =
  let* contents = read_file budgets_path in
  let* budgets =
    Result.map_error
      (fun m -> budgets_path ^ ": " ^ m)
      (P.Budget.of_string contents)
  in
  if list then (
    List.iter
      (fun (b : P.Budget.t) ->
        Printf.printf "%s\n  %s\n" b.key (P.Budget.describe b)
      )
      budgets ;
    Ok 0
  ) else
    let* key = Option.to_result ~none:"no --budget was given" key in
    let* budget = P.Budget.find budgets key in
    let* input = input_of budget inputs in
    let report = P.evaluate budget input in
    List.iter print_endline report.lines ;
    Ok (P.exit_code report.verdict)

let () =
  let budgets_path = ref None and key = ref None and list = ref false in
  let inputs = ref [] in
  let spec =
    [
      ( "--budgets"
      , Arg.String (fun s -> budgets_path := Some s)
      , "FILE the budgets file"
      )
    ; ( "--budget"
      , Arg.String (fun s -> key := Some s)
      , "KEY the budget to judge"
      )
    ; ("--list", Arg.Set list, " list the budgets")
    ]
  in
  let fail message =
    prerr_endline ("perf_spans_reduce: " ^ message) ;
    exit unusable
  in
  ( try Arg.parse_argv Sys.argv spec (fun s -> inputs := s :: !inputs) usage with
  | Arg.Help text ->
      print_string text ; exit 0
  | Arg.Bad text ->
      prerr_string text ; exit unusable
  ) ;
  match !budgets_path with
  | None ->
      fail "no --budgets was given"
  | Some budgets_path -> (
    match
      run ~budgets_path ~key:!key ~list:!list ~inputs:(List.rev !inputs)
    with
    | Ok code ->
        exit code
    | Error message ->
        fail message
  )
