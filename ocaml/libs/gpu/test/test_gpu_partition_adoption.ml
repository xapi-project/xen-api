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

open Gpu.Gpu_partition_adoption

(* An NVIDIA RTX PRO 6000 Blackwell, driver 595.80, as NVML reports it: GPU
   instances are placed in thirds of a slice, compute instances in slices *)

let p47 = {id= 47; slice_count= Some 1}

let p35 = {id= 35; slice_count= Some 2}

let p32 = {id= 32; slice_count= Some 4}

let catalogue = Some [p47; p35; p32]

let gi ?(cis = `Default) profile name start size =
  let default =
    List.find (fun p -> p.id = profile) [p47; p35; p32] |> fun p ->
    Option.get p.slice_count
  in
  let compute_instances =
    match cis with `Default -> [{start= 0; size= default}] | `These cis -> cis
  in
  {profile; name; placement= {start; size}; compute_instances}

let one_g ?cis start = gi ?cis 47 "MIG 1g.24gb+gfx" start 3

let two_g ?cis start = gi ?cis 35 "MIG 2g.48gb+gfx" start 6

let four_g ?cis start = gi ?cis 32 "MIG 4g.96gb+gfx" start 12

(* nvidia-smi mig -cgi 35,47,47 -C, as NVML listed it: GI 5, GI 6, GI 1 *)
let g3 = [one_g 6; one_g 9; two_g 0]

let g3_by_placement = [two_g 0; one_g 6; one_g 9]

let divided ?(disable_pending = false) ?(vfs = Some 48) ?(profiles = catalogue)
    gpu_instances =
  Divided {disable_pending; vfs; gpu_instances; profiles}

let string_of_answer = function
  | Adopt gpu_instances ->
      "Adopt "
      ^ String.concat ","
          (List.map
             (fun gi ->
               Printf.sprintf "%d@%d:%d" gi.profile gi.placement.start
                 gi.placement.size
             )
             gpu_instances
          )
  | Nothing_to_adopt ->
      "Nothing_to_adopt"
  | Unrepresentable issues ->
      "Unrepresentable "
      ^ String.concat ","
          (List.map
             (function
               | Partitions_without_vfs ->
                   "without_vfs"
               | Gpu_instance (gi, problem) ->
                   Printf.sprintf "%d@%d:%d %s" gi.profile gi.placement.start
                     gi.placement.size
                     ( match problem with
                     | No_compute_instance ->
                         "no_ci"
                     | Not_default_compute_instance ->
                         "not_default_ci"
                     | Slice_count_unknown ->
                         "slices_unknown"
                     )
               )
             issues
          )

let answers name observation expected =
  Alcotest.test_case name `Quick @@ fun () ->
  adopt observation |> string_of_answer |> Alcotest.(check string) name expected

let intends name observation expected =
  Alcotest.test_case name `Quick @@ fun () ->
  own_intent observation
  |> string_of_intent
  |> Alcotest.(check string) name expected

let intent =
  [
    intends "a GPU that cannot be divided keeps MIG off" Not_divisible "disabled"
  ; intends "MIG off" (Undivided {mode= Disabled}) "disabled"
  ; intends "MIG on with no GPU instance" (Undivided {mode= Enabled}) "enabled"
  ; intends "MIG on from the next reset"
      (Undivided {mode= Enable_on_reboot})
      "enabled"
  ; intends "MIG off from the next reset, with no GPU instance"
      (Undivided {mode= Disable_on_reboot})
      "disabled"
  ; intends "an undivided GPU read as not divisible keeps MIG off"
      (Undivided {mode= Not_supported})
      "disabled"
  ; intends "a divided GPU" (divided g3) "enabled"
  ; intends "a divided GPU whose MIG mode ends at the next reset"
      (divided ~disable_pending:true g3)
      "disabled"
  ; intends "a divided GPU whose layout cannot be expressed keeps its mode"
      (divided ~vfs:(Some 0) g3) "enabled"
  ]

let answering =
  [
    answers "a GPU that cannot be divided has nothing" Not_divisible
      "Nothing_to_adopt"
  ; answers "MIG off has nothing"
      (Undivided {mode= Disabled})
      "Nothing_to_adopt"
  ; answers "MIG on with no GPU instance has nothing"
      (Undivided {mode= Enabled})
      "Nothing_to_adopt"
  ; answers "a divided GPU read with no GPU instance has nothing" (divided [])
      "Nothing_to_adopt"
  ; answers "the heterogeneous layout, by placement" (divided g3)
      "Adopt 35@0:6,47@6:3,47@9:3"
  ; answers "the same layout in another order"
      (divided (List.rev g3))
      "Adopt 35@0:6,47@6:3,47@9:3"
  ; ( Alcotest.test_case "adopts each GPU instance exactly as read" `Quick
    @@ fun () ->
      match adopt (divided g3) with
      | Adopt adopted ->
          Alcotest.(check bool)
            "names, placements and compute instances" true
            (adopted = g3_by_placement)
      | answer ->
          Alcotest.fail (string_of_answer answer)
    )
  ; answers "a layout that leaves part of the GPU undivided"
      (divided [one_g 0; one_g 3])
      "Adopt 47@0:3,47@3:3"
  ; answers "a whole-GPU layout"
      (divided [four_g 0; four_g 12])
      "Adopt 32@0:12,32@12:12"
  ; answers "a GPU without SR-IOV" (divided ~vfs:None g3)
      "Adopt 35@0:6,47@6:3,47@9:3"
  ; answers "a divided GPU whose MIG mode ends at the next reset"
      (divided ~disable_pending:true g3)
      "Adopt 35@0:6,47@6:3,47@9:3"
  ; answers "GPU instances without VFs" (divided ~vfs:(Some 0) g3)
      "Unrepresentable without_vfs"
  ; answers "a GPU instance without a compute instance"
      (divided [two_g 0; one_g ~cis:(`These []) 6; one_g 9])
      "Unrepresentable 47@6:3 no_ci"
  ; answers "every GPU instance without a compute instance"
      (divided (List.map (fun gi -> {gi with compute_instances= []}) g3))
      "Unrepresentable 35@0:6 no_ci,47@6:3 no_ci,47@9:3 no_ci"
  ; answers "two compute instances"
      (divided
         [two_g ~cis:(`These [{start= 0; size= 1}; {start= 1; size= 1}]) 0]
      )
      "Unrepresentable 35@0:6 not_default_ci"
  ; answers "a default compute instance and another"
      (divided
         [two_g ~cis:(`These [{start= 0; size= 2}; {start= 1; size= 1}]) 0]
      )
      "Unrepresentable 35@0:6 not_default_ci"
  ; answers "a compute instance over part of the GPU instance"
      (divided [four_g ~cis:(`These [{start= 0; size= 2}]) 0])
      "Unrepresentable 32@0:12 not_default_ci"
  ; answers "a compute instance that does not start at slice 0"
      (divided [four_g ~cis:(`These [{start= 2; size= 2}]) 0])
      "Unrepresentable 32@0:12 not_default_ci"
  ; answers "a compute instance as large as the GPU instance's placement"
      (divided [one_g ~cis:(`These [{start= 0; size= 3}]) 0])
      "Unrepresentable 47@0:3 not_default_ci"
  ; answers "no catalogue"
      (divided ~profiles:None g3)
      "Unrepresentable 35@0:6 slices_unknown,47@6:3 slices_unknown,47@9:3 \
       slices_unknown"
  ; answers "a profile missing from the catalogue"
      (divided ~profiles:(Some [p35]) g3)
      "Unrepresentable 47@6:3 slices_unknown,47@9:3 slices_unknown"
  ; answers "a profile without a slice count"
      (divided ~profiles:(Some [p47; {p35 with slice_count= None}]) g3)
      "Unrepresentable 35@0:6 slices_unknown"
  ; answers "every reason, the GPU's own first, then by placement"
      (divided ~vfs:(Some 0)
         [one_g ~cis:(`These []) 9; two_g ~cis:(`These [{start= 1; size= 1}]) 0]
      )
      "Unrepresentable without_vfs,35@0:6 not_default_ci,47@9:3 no_ci"
  ]

(* Every layout of up to three GPU instances drawn from good and bad ones, on
   GPUs with and without VFs and catalogues: an answer adopts every GPU
   instance or none *)
let never_partial () =
  let good = [two_g 0; one_g 6; one_g 9] in
  let bad =
    [
      one_g ~cis:(`These []) 6
    ; two_g ~cis:(`These [{start= 0; size= 1}]) 0
    ; four_g ~cis:(`These [{start= 0; size= 1}; {start= 1; size= 3}]) 0
    ]
  in
  let rec subsets = function
    | [] ->
        [[]]
    | x :: rest ->
        let without = subsets rest in
        without @ List.map (List.cons x) without
  in
  let layouts =
    subsets (good @ bad) |> List.filter (fun l -> List.length l <= 3)
  in
  let checked = ref 0 in
  List.iter
    (fun gpu_instances ->
      List.iter
        (fun (vfs, profiles) ->
          incr checked ;
          let observation = divided ~vfs ~profiles gpu_instances in
          let has_bad = List.exists (fun gi -> List.mem gi bad) gpu_instances in
          let unchecked = profiles = None && gpu_instances <> [] in
          match (gpu_instances, adopt observation) with
          | [], Nothing_to_adopt ->
              ()
          | _ :: _, Adopt adopted ->
              Alcotest.(check bool)
                "adopts only a layout with nothing wrong" false
                (has_bad || unchecked || vfs = Some 0) ;
              Alcotest.(check int)
                "adopts every GPU instance"
                (List.length gpu_instances)
                (List.length adopted) ;
              List.iter
                (fun gi ->
                  Alcotest.(check bool)
                    "adopts each GPU instance read" true
                    (List.mem gi gpu_instances)
                )
                adopted
          | _ :: _, Unrepresentable issues ->
              Alcotest.(check bool) "names a reason" true (issues <> []) ;
              Alcotest.(check bool)
                "is unrepresentable only with something wrong" true
                (has_bad || unchecked || vfs = Some 0)
          | gpu_instances, answer ->
              Alcotest.failf "%d GPU instances: %s"
                (List.length gpu_instances)
                (string_of_answer answer)
        )
        [
          (Some 48, catalogue)
        ; (Some 0, catalogue)
        ; (None, catalogue)
        ; (Some 48, None)
        ]
    )
    layouts ;
  (* 1 + 6 + 15 + 20 layouts, each on four GPUs *)
  Alcotest.(check int) "layouts checked" (42 * 4) !checked

let describes name observation expected =
  Alcotest.test_case name `Quick @@ fun () ->
  describe observation |> Alcotest.(check string) name expected

let describing =
  [
    describes "an adoption names each GPU instance" (divided g3)
      "adopted with partition_mode_intent enabled: 3 GPU instances, MIG \
       2g.48gb+gfx at 0:6, MIG 1g.24gb+gfx at 6:3, MIG 1g.24gb+gfx at 9:3"
  ; describes "MIG off"
      (Undivided {mode= Disabled})
      "adopted with partition_mode_intent disabled: no GPU instance"
  ; describes "a GPU that cannot be divided" Not_divisible
      "adopted with partition_mode_intent disabled: the GPU cannot be divided"
  ; describes "a pending enable"
      (Undivided {mode= Enable_on_reboot})
      "adopted with partition_mode_intent enabled: no GPU instance; MIG mode \
       starts at the GPU's next reset"
  ; describes "a pending disable"
      (divided ~disable_pending:true [two_g 0])
      "adopted with partition_mode_intent disabled: 1 GPU instance, MIG \
       2g.48gb+gfx at 0:6; MIG mode ends at the GPU's next reset"
  ; describes "a layout that cannot be expressed names every reason"
      (divided ~vfs:(Some 0) [two_g 0; one_g ~cis:(`These []) 6])
      "adopted with partition_mode_intent enabled: its GPU instances cannot be \
       kept as they are, and are left on the GPU: its VFs are disabled, and \
       enabling them, as a vGPU start does, destroys its GPU instances; MIG \
       1g.24gb+gfx at 6:3 has no compute instance, so no vGPU can start on it"
  ]

let () =
  Alcotest.run "Gpu_partition_adoption"
    [
      ("own_intent", intent)
    ; ("adopt", answering)
    ; ("never partial", [Alcotest.test_case "every layout" `Quick never_partial])
    ; ("describe", describing)
    ]
