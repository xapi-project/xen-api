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

module Intent = Gpu.Partition_mode_intent

let all : Intent.t list =
  [`inherited; `enabled; `disabled; `adopted; `not_checked; `_external]

let to_string : Intent.t -> string = function
  | `inherited ->
      "inherited"
  | `enabled ->
      "enabled"
  | `disabled ->
      "disabled"
  | `adopted ->
      "adopted"
  | `not_checked ->
      "not_checked"
  | `_external ->
      "external"

let resolves name ~own ~holds_partition ~group expected =
  Alcotest.test_case name `Quick @@ fun () ->
  Intent.effective ~own ~holds_partition ~group
  |> (fun e -> to_string (e :> Intent.t))
  |> Alcotest.(check string) name expected

let rules =
  [
    resolves "after an upgrade every GPU resolves to disabled" ~own:`inherited
      ~holds_partition:false ~group:`inherited "disabled"
  ; resolves "a GPU follows its group" ~own:`inherited ~holds_partition:false
      ~group:`adopted "adopted"
  ; resolves "a GPU's own value overrides its group" ~own:`disabled
      ~holds_partition:false ~group:`adopted "disabled"
  ; resolves "a GPU that holds a partition resolves to enabled" ~own:`inherited
      ~holds_partition:true ~group:`disabled "enabled"
  ; resolves "partitions win over an adopted group" ~own:`inherited
      ~holds_partition:true ~group:`adopted "enabled"
  ; resolves "a GPU's own value wins over its partitions" ~own:`disabled
      ~holds_partition:true ~group:`enabled "disabled"
  ; resolves "a GPU's own adopted value wins over its partitions" ~own:`adopted
      ~holds_partition:true ~group:`inherited "adopted"
  ]

(* Every combination, against the rule written out once more *)
let every_combination () =
  let expected ~own ~holds_partition ~group =
    if own <> `inherited then
      own
    else if holds_partition then
      `enabled
    else if group <> `inherited then
      group
    else
      `disabled
  in
  let count = ref 0 in
  List.iter
    (fun own ->
      List.iter
        (fun holds_partition ->
          List.iter
            (fun group ->
              incr count ;
              let got = Intent.effective ~own ~holds_partition ~group in
              Alcotest.(check string)
                (Printf.sprintf "%s %b %s" (to_string own) holds_partition
                   (to_string group)
                )
                (to_string (expected ~own ~holds_partition ~group))
                (to_string (got :> Intent.t))
            )
            all
        )
        [false; true]
    )
    all ;
  Alcotest.(check int) "combinations" (6 * 2 * 6) !count

let () =
  Alcotest.run "Partition_mode_intent"
    [
      ("effective", rules)
    ; ( "every combination"
      , [Alcotest.test_case "all 72" `Quick every_combination]
      )
    ]
