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

open D

let versions_of ~__context host =
  Helpers.Checks.RPU.get_software_versions ~__context (Helpers.LocalObject host)
  |> Helpers.Checks.versions_string_of

(* The pool is being updated or upgraded, or its hosts' versions differ *)
let pool_is_updating ~__context =
  Helpers.rolling_upgrade_in_progress ~__context
  || Helpers.Checks.RPU.pool_has_different_host_platform_versions ~__context

let assert_gpu_partitioning_can_be_enabled ~__context =
  if pool_is_updating ~__context then (
    info "%s: refused during a pool update or upgrade; host versions: [ %s ]"
      __FUNCTION__
      (Db.Host.get_all ~__context
      |> List.map (fun host ->
          Printf.sprintf "%s: %s"
            (Db.Host.get_uuid ~__context ~self:host)
            (versions_of ~__context host)
      )
      |> String.concat "; "
      ) ;
    raise Api_errors.(Server_error (not_supported_during_upgrade, []))
  )

let assert_every_host_reported_gpu_partitioning ~__context =
  let not_reported self =
    match Db.Host.get_gpu_partitioning_status ~__context ~self with
    | `not_reported ->
        Some (Ref.string_of self)
    | `inactive | `entering | `active | `leaving ->
        None
  in
  match List.filter_map not_reported (Db.Host.get_all ~__context) with
  | [] ->
      ()
  | hosts ->
      raise
        Api_errors.(Server_error (gpu_partitioning_status_not_reported, hosts))

(* What every call that turns GPU partitioning on checks first *)
let assert_gpu_partitioning_can_be_turned_on ~__context =
  if not (Pool_features.is_enabled ~__context Features.GPU) then
    raise Api_errors.(Server_error (feature_restricted, [])) ;
  assert_gpu_partitioning_can_be_enabled ~__context ;
  assert_every_host_reported_gpu_partitioning ~__context

(* The request that a GPU follows: its own when it has one. When it has none,
   its group's, which [group] reads and which is read only then. A GPU that
   holds partition rows follows [enabled] when its group asks nothing or
   adopts, so that rows are never left to a GPU that nobody asked to divide; a
   group's own request reaches the GPUs that follow it even when they hold
   rows *)
let resolve ~has_rows ~group = function
  | `inherited -> (
    match group () with
    | (`enabled | `disabled | `not_checked | `delegated) as asked ->
        asked
    | `inherited ->
        if has_rows () then
          `enabled
        else
          `disabled
    | `adopted ->
        if has_rows () then
          `enabled
        else
          `adopted
  )
  | (`enabled | `disabled | `adopted | `not_checked | `delegated) as own ->
      own

(* Whether the GPU can be divided at all *)
let card_can_be_divided ~__context ~self =
  match Db.PGPU.get_partition_mode ~__context ~self with
  | `not_supported ->
      false
  | `disabled
  | `enable_on_reboot
  | `enabled
  | `disable_on_reboot
  | `unknown
  | `not_checked
  | `not_in_use
  | `possibly_enabled ->
      true

(* What the GPU's group asks of the GPUs that follow it; a GPU with no group,
   or that cannot be divided, follows no request *)
let group_request ~__context ~self =
  let group = Db.PGPU.get_GPU_group ~__context ~self in
  if Db.is_valid_ref __context group && card_can_be_divided ~__context ~self
  then
    Db.GPU_group.get_partition_mode_intent ~__context ~self:group
  else
    `inherited

(* Whether the database holds a partition row of the GPU *)
let holds_rows ~__context ~pgpu =
  match Db.PGPU.get_partitions ~__context ~self:pgpu with
  | [] ->
      false
  | _ :: _ ->
      true

(* Whether storing the request would make the GPU divided, or adopted, by its
   effect: the pool's checks for turning partitioning on apply then, whatever
   the value's name *)
let turns_on ~value ~has_rows ~group =
  match resolve ~has_rows ~group value with
  | `enabled | `adopted ->
      true
  | `disabled | `inherited | `not_checked | `delegated ->
      false

(* The refusal of a value, with the reason the administrator is given *)
let refuse_value ~value reason =
  raise
    Api_errors.(
      Server_error
        ( value_not_supported
        , [
            "partition_mode_intent"
          ; API.partition_mode_intent_to_string value
          ; reason
          ]
        )
    )

(* A call sets one request at a time, and only the ones that the convergence
   is built for are accepted *)
let assert_partition_mode_intent_accepted ~value =
  match value with
  | `enabled | `disabled | `inherited ->
      ()
  | `adopted ->
      refuse_value ~value "this release does not adopt a GPU yet"
  | `not_checked | `delegated ->
      refuse_value ~value "no call sets it"

(* Whether the host is among the pool's live hosts *)
let host_is_live ~__context host =
  List.exists
    (fun live -> Int.equal (Ref.compare live host) 0)
    (Helpers.get_live_hosts ~__context)

(* A run over several GPUs raises the first failure, whose code stays the
   run's own. When
   other cards failed too, and the first failure is one of the GPU partition
   errors, they are named at the end of its last parameter, the free message,
   and logged once with each one's exception *)
let name_other_failed_cards ~__context ~first_card ~others first =
  let partition_family code =
    List.exists (String.equal code)
      Api_errors.
        [
          gpu_partition_request_refused
        ; gpu_partition_operation_incomplete
        ; gpu_partition_helper_unavailable
        ]
  in
  let uuid_of_card pgpu = Db.PGPU.get_uuid ~__context ~self:pgpu in
  let uuid_of (pgpu, (_ : exn), (_ : Printexc.raw_backtrace)) =
    uuid_of_card pgpu
  in
  match others with
  | [] ->
      first
  | _ :: _ -> (
      error "%s: %d GPUs failed, the first being %s: %s" __FUNCTION__
        (List.length others + 1)
        (uuid_of_card first_card)
        (String.concat "; "
           (Printf.sprintf "%s: %s" (uuid_of_card first_card)
              (Printexc.to_string first)
           :: List.map
                (fun ((_, e, _) as failed) ->
                  Printf.sprintf "%s: %s" (uuid_of failed) (Printexc.to_string e)
                )
                others
           )
        ) ;
      match first with
      | Api_errors.Server_error (code, params) when partition_family code -> (
        match List.rev params with
        | message :: before ->
            Api_errors.Server_error
              ( code
              , List.rev
                  (Printf.sprintf
                     "%s; %d other GPU%s also failed: %s (see the host log)"
                     message (List.length others)
                     ( if List.length others = 1 then
                         ""
                       else
                         "s"
                     )
                     (String.concat ", " (List.map uuid_of others))
                  :: before
                  )
              )
        | [] ->
            first
      )
      | _ ->
          first
    )
