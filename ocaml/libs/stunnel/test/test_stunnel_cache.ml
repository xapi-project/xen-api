(*
 * Copyright (C) 2026 Vates.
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

open Safe_resources

let port = 443

(* Put in the cache a stunnel without process, recognisable by its [id] *)
let add ~host id =
  Unixfd.with_socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 ~loc:__LOC__
  @@ fun fd _ ->
  Stunnel_cache.add
    Stunnel.
      {
        pid= Nopid
      ; fd
      ; host
      ; port
      ; connected_time= Unix.gettimeofday ()
      ; unique_id= Some id
      ; logfile= ""
      ; verified= None
      }

(* Take a stunnel from the cache and return its id *)
let take ~host =
  Stunnel_cache.with_remove ~host ~port (fun st -> st.Stunnel.unique_id)
  |> Option.join

let check = Alcotest.(check (option int))

let test_most_recent_first () =
  Stunnel_cache.flush () ;
  List.iter (add ~host:"a") [1; 2; 3] ;
  add ~host:"b" 4 ;
  check "last added" (Some 3) (take ~host:"a") ;
  check "then the previous one" (Some 2) (take ~host:"a") ;
  add ~host:"a" 5 ;
  check "added again" (Some 5) (take ~host:"a") ;
  check "oldest last" (Some 1) (take ~host:"a") ;
  check "no more" None (take ~host:"a") ;
  check "other host" (Some 4) (take ~host:"b")

let test_remove_all () =
  Stunnel_cache.flush () ;
  List.iter (add ~host:"a") [1; 2] ;
  add ~host:"b" 3 ;
  Stunnel_cache.remove_all ~host:"a" ~port ;
  Stunnel_cache.remove_all ~host:"unknown" ~port ;
  check "removed" None (take ~host:"a") ;
  check "other host kept" (Some 3) (take ~host:"b") ;
  add ~host:"a" 4 ;
  check "can be used again" (Some 4) (take ~host:"a")

let () =
  Alcotest.run "Stunnel_cache"
    [
      ( "stunnel_cache"
      , [
          ("most recent first", `Quick, test_most_recent_first)
        ; ("remove all", `Quick, test_remove_all)
        ]
      )
    ]
