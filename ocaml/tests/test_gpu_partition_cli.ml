(*
 * Copyright (c) Cloud Software Group, Inc.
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

(* What xe shows of the division of a GPU: the pgpu and gpu-partition commands
   are run as xe runs them, through the command table and the XenAPI client,
   against a test database that holds each state of a card. *)

module Printer = Cli_printer

let setup () =
  Xapi.register_callback_fns () ;
  let __context = Test_common.make_test_database () in
  let rpc, session_id = Test_client.make_client_params ~__context in
  (__context, rpc, session_id)

(* Runs one xe command and returns what it printed *)
let xe rpc session_id name params =
  let cmds = Cli_operations.gen_cmds rpc session_id in
  match List.assoc_opt name cmds with
  | None ->
      Alcotest.failf "xe has no command %s" name
  | Some {Cli_cmdtable.implementation= No_fd f; _} ->
      let printed = ref [] in
      let printer x = printed := x :: !printed in
      f printer rpc session_id (Cli_args.from_pairs params) ;
      List.rev !printed
  | Some _ ->
      Alcotest.failf "xe %s is not a plain command" name

let has_command rpc session_id name =
  List.mem_assoc name (Cli_operations.gen_cmds rpc session_id)

let param_get rpc session_id cls ~uuid name =
  match
    xe rpc session_id (cls ^ "-param-get")
      [("uuid", uuid); ("param-name", name)]
  with
  | [Printer.PList [v]] ->
      v
  | _ ->
      Alcotest.failf "%s-param-get %s printed no single value" cls name

(* The rows of an xe -list, each as its (field, value) pairs. xe prints each
   field name with its access, as in "uuid ( RO)": a script drops it *)
let list rpc session_id cls params =
  let name key =
    match Astring.String.cut ~sep:" (" key with Some (n, _) -> n | None -> key
  in
  match xe rpc session_id (cls ^ "-list") params with
  | [Printer.PTable rows] ->
      List.map (List.map (fun (k, v) -> (name k, v))) rows
  | _ ->
      Alcotest.failf "%s-list printed no table" cls

let expect_refused ~what f =
  match f () with
  | _ ->
      Alcotest.failf "%s: accepted" what
  | exception Cli_util.Cli_failure _ ->
      ()

(* A set as xe prints it, split back as a script would: "; " between members,
   and an empty string for an empty set *)
let members s =
  match s with
  | "" ->
      []
  | s ->
      Astring.String.cuts ~sep:"; " s |> List.sort String.compare

let uuid_of ~__context self = Db.PGPU.get_uuid ~__context ~self

let partition_uuid ~__context self = Db.GPU_partition.get_uuid ~__context ~self

let profile = "MIG 1g.24gb+gfx"

(* A card of each state. [rows] gives it partitions with these vendor slot ids,
   as the last good read recorded them *)
let make_card ~__context ?(rows = []) partition_mode =
  let card = Test_common.make_pgpu ~__context ~partition_mode () in
  let rows =
    List.map
      (fun slot ->
        Test_common.make_gpu_partition ~__context ~pGPU:card ~profile
          ~vendor_slot_id:slot ~profile_id:47L ()
      )
      rows
  in
  (card, rows)

(* The script: which state an operator's script reads from one pgpu-list row,
   given only the printed partition-mode and partitions. This is the decision
   the documentation tells a script to make; it uses no free text *)
let state_of_row row =
  let field name =
    match List.assoc_opt name row with
    | Some v ->
        v
    | None ->
        Alcotest.failf "pgpu-list printed no %s" name
  in
  match (field "partition-mode", members (field "partitions")) with
  | "enabled", [] ->
      "enabled-none-carved"
  | "enabled", _ :: _ ->
      "partitioned"
  | ("unknown" | "possibly_enabled"), _ ->
      "unreadable"
  | "not_supported", _ ->
      "not-partitionable"
  | other, _ ->
      "other:" ^ other

(* Pairs of named states whose rows the script reads as the same state *)
let collisions states =
  let rec go acc = function
    | [] ->
        List.rev acc
    | (name, state) :: rest ->
        let same =
          List.filter_map
            (fun (other, state') ->
              if String.equal state state' then
                Some (name, other)
              else
                None
            )
            rest
        in
        go (List.rev_append same acc) rest
  in
  go [] states

let pgpu_rows rpc session_id =
  list rpc session_id "pgpu"
    [("params", "uuid,partition-mode,partitions"); ("all", "true")]

(* Reads every card's state from one pgpu-list, as a script would *)
let script_states ?(render = Fun.id) rpc session_id cards =
  let rows = pgpu_rows rpc session_id |> List.map render in
  List.map
    (fun (name, uuid) ->
      match
        List.find_opt (fun row -> List.assoc_opt "uuid" row = Some uuid) rows
      with
      | Some row ->
          (name, state_of_row row)
      | None ->
          Alcotest.failf "pgpu-list did not list card %s" name
    )
    cards

let four_states ~__context =
  let partitioned, _ = make_card ~__context ~rows:[3L; 4L; 5L; 6L] `enabled in
  let none_carved, _ = make_card ~__context `enabled in
  let unreadable, _ = make_card ~__context ~rows:[3L; 4L] `unknown in
  let not_partitionable, _ = make_card ~__context `not_supported in
  [
    ("partitioned", uuid_of ~__context partitioned)
  ; ("enabled-none-carved", uuid_of ~__context none_carved)
  ; ("unreadable", uuid_of ~__context unreadable)
  ; ("not-partitionable", uuid_of ~__context not_partitionable)
  ]

let test_four_states_told_apart () =
  let __context, rpc, session_id = setup () in
  let cards = four_states ~__context in
  let read = script_states rpc session_id cards in
  let n = List.length cards in
  let pairs = n * (n - 1) / 2 in
  let clashes = collisions read in
  Printf.printf "states=%d pairs=%d distinct=%d\n" n pairs
    (pairs - List.length clashes) ;
  Alcotest.(check (list (pair string string)))
    "no two states read the same" [] clashes ;
  List.iter
    (fun (name, state) ->
      Alcotest.(check string) ("the script reads " ^ name) name state
    )
    read

(* The check above has to be able to fail: a renderer that prints the mode of
   every card the same must make it report the states it merges *)
let test_disagreement_is_caught () =
  let __context, rpc, session_id = setup () in
  let cards = four_states ~__context in
  let broken row =
    List.map
      (fun (k, v) ->
        if k = "partition-mode" then
          (k, "enabled")
        else
          (k, v)
      )
      row
  in
  let clashes =
    collisions (script_states ~render:broken rpc session_id cards)
  in
  Alcotest.(check bool) "the merged states are reported" true (clashes <> []) ;
  Alcotest.(check bool)
    "unreadable is reported merged with partitioned" true
    (List.mem ("partitioned", "unreadable") clashes)

(* Known collision, as no GPU field says yet that a read was partial: a read
   that got the mode but not the partitions stores the mode and keeps the rows
   of the last good read, so it prints exactly as a card read in full. Turn
   this into a "different" check when that state is stored and shown *)
let test_known_collision_mode_read_rows_not () =
  let __context, rpc, session_id = setup () in
  let partitioned, _ = make_card ~__context ~rows:[3L; 4L] `enabled in
  let rows_unread, _ = make_card ~__context ~rows:[3L; 4L] `enabled in
  let read =
    script_states rpc session_id
      [
        ("partitioned", uuid_of ~__context partitioned)
      ; ("mode-read-rows-not", uuid_of ~__context rows_unread)
      ]
  in
  Alcotest.(check (list (pair string string)))
    "collides today"
    [("partitioned", "mode-read-rows-not")]
    (collisions read)

(* "Unreadable" does not mean that the partitions are gone: a failed read
   keeps the rows (Test_gpu_partition_reconcile checks that), and xe lists the
   rows of an unreadable card, each a reference that the second xe call
   resolves to a partition of that card *)
let test_unreadable_keeps_rows () =
  let __context, rpc, session_id = setup () in
  List.iter
    (fun mode ->
      let card, rows = make_card ~__context ~rows:[3L; 4L] mode in
      let uuid = uuid_of ~__context card in
      let shown =
        members (param_get rpc session_id "pgpu" ~uuid "partitions")
      in
      Alcotest.(check (list string))
        "the kept rows, as uuids"
        (List.map (partition_uuid ~__context) rows |> List.sort String.compare)
        shown ;
      Alcotest.(check (list string))
        "each resolves to a partition of the card"
        (List.map (fun _ -> uuid) shown)
        (List.map
           (fun p ->
             param_get rpc session_id "gpu-partition" ~uuid:p "pgpu-uuid"
           )
           shown
        )
    )
    [`unknown; `possibly_enabled]

(* Each partition shows the vendor's own identifiers raw, and the profile as
   the vendor's tool prints it *)
let test_partition_identifiers () =
  let __context, rpc, session_id = setup () in
  let card, rows = make_card ~__context ~rows:[3L; 4L; 5L; 6L] `enabled in
  let card = uuid_of ~__context card in
  let get row name =
    param_get rpc session_id "gpu-partition"
      ~uuid:(partition_uuid ~__context row)
      name
  in
  Alcotest.(check (list string))
    "vendor-slot-id" ["3"; "4"; "5"; "6"]
    (List.map (fun r -> get r "vendor-slot-id") rows) ;
  List.iter
    (fun r ->
      Alcotest.(check string) "profile, verbatim" profile (get r "profile") ;
      Alcotest.(check string) "profile-id" "47" (get r "profile-id") ;
      Alcotest.(check string) "pgpu-uuid" card (get r "pgpu-uuid")
    )
    rows ;
  let unknown_id =
    Test_common.make_gpu_partition ~__context ~profile ~vendor_slot_id:1L ()
  in
  Alcotest.(check string)
    "an unknown profile id prints -1" "-1"
    (get unknown_id "profile-id")

(* gpu-partition-list lists one row per partition, filters on the card, and
   names every field with params=all *)
let test_partition_list () =
  let __context, rpc, session_id = setup () in
  let card, rows = make_card ~__context ~rows:[3L; 4L] `enabled in
  let _other, _ = make_card ~__context ~rows:[3L] `enabled in
  let listed =
    list rpc session_id "gpu-partition"
      [("pgpu-uuid", uuid_of ~__context card); ("params", "all")]
  in
  Alcotest.(check (list string))
    "the card's partitions"
    (List.map (partition_uuid ~__context) rows |> List.sort String.compare)
    (List.map (List.assoc "uuid") listed |> List.sort String.compare) ;
  List.iter
    (fun field ->
      Alcotest.(check bool)
        (field ^ " in params=all") true
        (List.for_all (List.mem_assoc field) listed)
    )
    [
      "uuid"
    ; "pgpu-uuid"
    ; "profile"
    ; "vendor-slot-id"
    ; "profile-id"
    ; "state"
    ; "managed-by"
    ; "resident-VGPUs"
    ; "scheduled-VGPUs"
    ]

(* The two profile sets print as sets of the profile names. An empty remaining
   set reads differently with MIG off and with a full card only by the mode *)
let test_profile_sets () =
  let __context, rpc, session_id = setup () in
  let supported = ["MIG 1g.24gb"; "MIG 1g.24gb+gfx"; "MIG 4g.96gb"] in
  let card ?rows mode remaining =
    let self, _ = make_card ~__context ?rows mode in
    Db.PGPU.set_supported_partition_profiles ~__context ~self ~value:supported ;
    Db.PGPU.set_remaining_partition_profiles ~__context ~self ~value:remaining ;
    uuid_of ~__context self
  in
  let partly = card ~rows:[3L] `enabled ["MIG 1g.24gb"; "MIG 1g.24gb+gfx"] in
  let off = card `disabled [] in
  let full = card ~rows:[3L; 4L; 5L; 6L] `enabled [] in
  let get uuid name = param_get rpc session_id "pgpu" ~uuid name in
  Alcotest.(check (list string))
    "supported" supported
    (members (get partly "supported-partition-profiles")) ;
  Alcotest.(check (list string))
    "remaining"
    ["MIG 1g.24gb"; "MIG 1g.24gb+gfx"]
    (members (get partly "remaining-partition-profiles")) ;
  Alcotest.(check string)
    "remaining, MIG off" ""
    (get off "remaining-partition-profiles") ;
  Alcotest.(check string)
    "remaining, full" ""
    (get full "remaining-partition-profiles") ;
  Alcotest.(check (pair string string))
    "the mode tells the two empty sets apart" ("disabled", "enabled")
    (get off "partition-mode", get full "partition-mode")

(* [partitions] lists a card's rows in every state; the state of each tells a
   script which of them are on the card *)
let test_rows_in_every_state () =
  let __context, rpc, session_id = setup () in
  let card = Test_common.make_pgpu ~__context ~partition_mode:`enabled () in
  let row state slot =
    Test_common.make_gpu_partition ~__context ~pGPU:card ~profile
      ~vendor_slot_id:slot ~state ()
    |> partition_uuid ~__context
  in
  let present = row `present 3L in
  let pending = row `pending 4L in
  let destroying = row `destroying 5L in
  let uuid = uuid_of ~__context card in
  Alcotest.(check (list string))
    "every row is listed"
    (List.sort String.compare [present; pending; destroying])
    (members (param_get rpc session_id "pgpu" ~uuid "partitions")) ;
  Alcotest.(check (list (pair string string)))
    "each row shows its state"
    [(present, "present"); (pending, "pending"); (destroying, "destroying")]
    (List.map
       (fun p -> (p, param_get rpc session_id "gpu-partition" ~uuid:p "state"))
       [present; pending; destroying]
    ) ;
  Alcotest.(check (list string))
    "state=present lists only the rows on the card" [present]
    (list rpc session_id "gpu-partition"
       [("pgpu-uuid", uuid); ("state", "present"); ("params", "uuid")]
    |> List.map (List.assoc "uuid")
    )

(* Every value of the mode prints as its datamodel token, and no two alike *)
let test_every_mode_token () =
  let __context, rpc, session_id = setup () in
  let all : API.partition_mode list =
    [
      `not_supported
    ; `disabled
    ; `enable_on_reboot
    ; `enabled
    ; `disable_on_reboot
    ; `unknown
    ; `not_checked
    ; `not_in_use
    ; `possibly_enabled
    ]
  in
  (* fails to build when the enum gains a value that [all] does not list *)
  let _listed : API.partition_mode -> unit = function
    | `not_supported
    | `disabled
    | `enable_on_reboot
    | `enabled
    | `disable_on_reboot
    | `unknown
    | `not_checked
    | `not_in_use
    | `possibly_enabled ->
        ()
  in
  let shown =
    List.map
      (fun mode ->
        let card, _ = make_card ~__context mode in
        let shown =
          param_get rpc session_id "pgpu" ~uuid:(uuid_of ~__context card)
            "partition-mode"
        in
        Alcotest.(check string)
          "the datamodel token"
          (API.partition_mode_to_string mode)
          shown ;
        shown
      )
      all
  in
  Alcotest.(check int)
    "all distinct" (List.length all)
    (List.length (List.sort_uniq String.compare shown))

(* Nothing of the division can be written from xe *)
let test_read_only () =
  let __context, rpc, session_id = setup () in
  let card, row =
    match make_card ~__context ~rows:[3L] `enabled with
    | card, [row] ->
        (card, row)
    | _ ->
        Alcotest.fail "one row expected"
  in
  let uuid = uuid_of ~__context card in
  let row = partition_uuid ~__context row in
  let run cmd params () = xe rpc session_id cmd params in
  let sets =
    [
      "partitions"
    ; "supported-partition-profiles"
    ; "remaining-partition-profiles"
    ]
  in
  List.iter
    (fun name ->
      expect_refused ~what:("pgpu-param-set " ^ name)
        (run "pgpu-param-set" [("uuid", uuid); (name, "MIG 1g.24gb")]) ;
      expect_refused ~what:("pgpu-param-add " ^ name)
        (run "pgpu-param-add"
           [("uuid", uuid); ("param-name", name); ("param-key", "MIG 1g.24gb")]
        ) ;
      expect_refused
        ~what:("pgpu-param-remove " ^ name)
        (run "pgpu-param-remove"
           [("uuid", uuid); ("param-name", name); ("param-key", row)]
        ) ;
      expect_refused
        ~what:("pgpu-param-clear " ^ name)
        (run "pgpu-param-clear" [("uuid", uuid); ("param-name", name)])
    )
    sets ;
  expect_refused ~what:"pgpu-param-set partition-mode"
    (run "pgpu-param-set" [("uuid", uuid); ("partition-mode", "enabled")]) ;
  List.iter
    (fun cmd ->
      Alcotest.(check bool)
        (cmd ^ " does not exist") false
        (has_command rpc session_id cmd)
    )
    [
      "gpu-partition-param-set"
    ; "gpu-partition-param-add"
    ; "gpu-partition-param-remove"
    ; "gpu-partition-param-clear"
    ] ;
  Alcotest.(check (list string))
    "the database is unchanged" [row; "enabled"]
    [
      param_get rpc session_id "pgpu" ~uuid "partitions"
    ; param_get rpc session_id "pgpu" ~uuid "partition-mode"
    ]

(* A field that does not exist is refused, not printed empty *)
let test_unknown_field_refused () =
  let __context, rpc, session_id = setup () in
  let card, _ = make_card ~__context `enabled in
  match
    xe rpc session_id "pgpu-param-get"
      [("uuid", uuid_of ~__context card); ("param-name", "partition-state")]
  with
  | _ ->
      Alcotest.fail "an unknown field was printed"
  | exception Records.CLI_failed_to_find_param _ ->
      ()

let test =
  [
    ("Four states told apart", `Quick, test_four_states_told_apart)
  ; ("A check that can fail", `Quick, test_disagreement_is_caught)
  ; ( "Known collision: mode read, rows not"
    , `Quick
    , test_known_collision_mode_read_rows_not
    )
  ; ("Unreadable keeps its rows", `Quick, test_unreadable_keeps_rows)
  ; ("Partition identifiers", `Quick, test_partition_identifiers)
  ; ("gpu-partition-list", `Quick, test_partition_list)
  ; ("Profile sets", `Quick, test_profile_sets)
  ; ("Rows in every state", `Quick, test_rows_in_every_state)
  ; ("Every mode token", `Quick, test_every_mode_token)
  ; ("Read only", `Quick, test_read_only)
  ; ("Unknown field refused", `Quick, test_unknown_field_refused)
  ]
