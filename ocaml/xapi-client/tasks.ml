(*
 * Copyright (C) Citrix Systems Inc.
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

open Client

module D = Debug.Make (struct let name = "tasks" end)

module TaskSet = Set.Make (struct
  type t = API.ref_task

  let compare = compare
end)

(* State of [wait_for_all_inner] during one round, i.e. between two calls
   to Event.from. It is updated at each call to Event.from. *)
type wait_state = {
    task_set: TaskSet.t
        (** Tasks we are still waiting for. A task leaves the set when it is
        finished (no longer pending, or destroyed). *)
  ; next_new_tasks: TaskSet.t
        (** Tasks that Event.from has not reported yet. At the first round,
        it contains all tasks. Then we check them at each round. *)
  ; completed_task_count: int
        (** Number of finished tasks since the beginning of the wait. *)
}

(* Return once none of the tasks have a `pending status. *)
let wait_for_all_inner ~rpc ~session_id ~all_timeout ~tasks ~callback
    ~on_progress =
  let classes =
    List.map (fun task -> Printf.sprintf "task/%s" (Ref.string_of task)) tasks
  in
  let timeout_span =
    match all_timeout with
    | Some t ->
        Some (t *. 1e9 |> Int64.of_float |> Mtime.Span.of_uint64_ns)
    | None ->
        None
  in
  let timer = Mtime_clock.counter () in
  let timeout = 5.0 in
  let get_new_classes task_set =
    TaskSet.fold
      (fun task l -> Printf.sprintf "task/%s" (Ref.string_of task) :: l)
      task_set []
  in
  (* Return false if [task] is no longer in the database (for example, the
     GC destroyed it). *)
  let task_exists task =
    try
      ignore @@ Client.Task.get_status ~rpc ~session_id ~self:task ;
      true
    with
    | Api_errors.Server_error (code, _) when code = Api_errors.handle_invalid ->
      false
  in
  (* [task] is finished (no longer pending, or destroyed): stop waiting for it
     and call [callback]. We also wait for the tasks that [callback] returns.
     They are new, so we add them to [next_new_tasks] too. Do nothing if we are
     not waiting for [task]. *)
  let complete_task (s : wait_state) task : wait_state =
    if TaskSet.mem task s.task_set then
      let task_set = TaskSet.remove task s.task_set in
      let completed_task_count = s.completed_task_count + 1 in
      let tasks_to_add = callback completed_task_count task in
      let task_set, next_new_tasks =
        List.fold_left
          (fun (set1, set2) task ->
            (TaskSet.add task set1, TaskSet.add task set2)
          )
          (task_set, s.next_new_tasks)
          tasks_to_add
      in
      {task_set; next_new_tasks; completed_task_count}
    else
      s
  in
  (* Check the tasks in [next_new_tasks] and empty it. Event.from does not
     report a task that was created and destroyed since our token. So if a
     task no longer exists, we complete it here. *)
  let complete_destroyed_new_tasks (s : wait_state) : wait_state =
    let new_tasks = s.next_new_tasks in
    TaskSet.fold
      (fun task s' ->
        if task_exists task then
          s'
        else
          complete_task s' task
      )
      new_tasks
      {s with next_new_tasks= TaskSet.empty}
  in
  (* A task is finished if its status is not pending, or if it is destroyed
     (event without record). *)
  let handle_record (s : wait_state) (e : Event_helper.event_record) :
      wait_state =
    match e with
    | Event_helper.Task (t, Some t_rec) ->
        on_progress t s.completed_task_count t_rec.API.task_progress ;
        if t_rec.API.task_status <> `pending then
          complete_task s t
        else
          s
    | Event_helper.Task (t, None) ->
        complete_task s t
    | _ ->
        s
  in
  let rec wait ~token ~state ~classes =
    if TaskSet.is_empty state.task_set then
      true
    else
      match timeout_span with
      | Some span when Mtime.Span.compare (Mtime_clock.count timer) span > 0 ->
          let tasks = TaskSet.elements state.task_set in
          let tasks_str =
            tasks |> List.map Ref.really_pretty_and_small |> String.concat ","
          in
          D.info "Waiting for tasks timed out on %s" tasks_str ;
          false
      | _ ->
          let open Event_types in
          let event_from_rpc =
            Client.Event.from ~rpc ~session_id ~classes ~token ~timeout
          in
          let event_from = Event_types.event_from_of_rpc event_from_rpc in
          let records =
            List.map Event_helper.record_of_event event_from.events
          in
          let state = complete_destroyed_new_tasks state in

          let new_state = List.fold_left handle_record state records in

          wait ~token:event_from.Event_types.token ~state:new_state
            ~classes:(get_new_classes new_state.task_set)
  in
  let token = "" in
  let task_set =
    List.fold_left
      (fun task_set' task -> TaskSet.add task task_set')
      TaskSet.empty tasks
  in
  (* When calling first all tasks are considered as new ones *)
  let state = {task_set; next_new_tasks= task_set; completed_task_count= 0} in
  wait ~token ~state ~classes

let wait_for_all ~rpc ~session_id ~tasks =
  wait_for_all_inner ~rpc ~session_id ~all_timeout:None ~tasks
    ~callback:(fun _ _ -> [])
    ~on_progress:(fun _ _ _ -> ())
  |> ignore

let wait_for_all_with_callback ~rpc ~session_id ~tasks ~callback =
  wait_for_all_inner ~rpc ~session_id ~all_timeout:None ~tasks ~callback
    ~on_progress:(fun _ _ _ -> ()
  )
  |> ignore

let wait_for_all_with_progress ~rpc ~session_id ~tasks ~callback ~on_progress =
  wait_for_all_inner ~rpc ~session_id ~all_timeout:None ~tasks ~callback
    ~on_progress
  |> ignore

let with_tasks_destroy ~rpc ~session_id ~timeout ~tasks =
  let wait_or_cancel () =
    D.info "Waiting for %d tasks, timeout: %.3fs" (List.length tasks) timeout ;
    if
      not
        (wait_for_all_inner ~rpc ~session_id ~all_timeout:(Some timeout) ~tasks
           ~callback:(fun _ _ -> [])
           ~on_progress:(fun _ _ _ -> ())
        )
    then (
      D.info "Canceling tasks" ;
      List.iter
        (fun task ->
          if Client.Task.get_status ~rpc ~session_id ~self:task = `pending then
            Client.Task.cancel ~rpc ~session_id ~task
        )
        tasks ;
      (* cancel is not immediate, give it a reasonable chance to take effect *)
      wait_for_all_inner ~rpc ~session_id ~all_timeout:(Some 60.) ~tasks
        ~callback:(fun _ _ -> [])
        ~on_progress:(fun _ _ _ -> ())
      |> ignore ;
      false
    ) else
      true
  in
  let destroy_all () =
    List.iter
      (fun task ->
        (* db gc thread in xapi may delete task from tasks table *)
        D.log_and_ignore_exn (fun () ->
            Client.Task.destroy ~rpc ~session_id ~self:task
        )
      )
      tasks
  in
  Xapi_stdext_pervasives.Pervasiveext.finally wait_or_cancel destroy_all
