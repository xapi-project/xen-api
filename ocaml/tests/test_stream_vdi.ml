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

(* Host-free unit tests for the vhd-tool allocation-map parsers
   (Vhd_qcow_parsing.parse_header / parse_header_interval), XVA chunk arithmetic
   and the receiver in Stream_vdi. The send/recv round-trip (needs a live host) is in
   ocaml/quicktest; the qemu-img parser parse_header_qemu_img is covered separately. *)

(* Feed [json] to [f] through a temp-file fd. The parsers close the fd
   themselves (In_channel.close), so we don't. *)
let with_json_fd json f =
  let path = Filename.temp_file "test_stream_vdi" ".json" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove path with _ -> ())
    (fun () ->
      let oc = open_out_bin path in
      output_string oc json ;
      close_out oc ;
      let fd = Unix.openfile path [Unix.O_RDONLY] 0 in
      f fd
    )

(* ---------------------------------------------------------------------------
   Vhd_qcow_parsing: the vhd-tool header shapes
   --------------------------------------------------------------------------- *)

(* vhd-tool emits {"cluster_bits": n, "data_clusters": [...]}; cluster_size is
   derived as 1 lsl cluster_bits. 21 bits -> 2 MiB, the VHD block size. *)
let test_parse_header_vhd_tool () =
  let json = {|{"cluster_bits": 21, "data_clusters": [0, 1, 5]}|} in
  let cluster_size, clusters =
    with_json_fd json Vhd_qcow_parsing.parse_header
  in
  Alcotest.(check int)
    "cluster_size derived from cluster_bits" 2097152 cluster_size ;
  Alcotest.(check (list int)) "data cluster indices" [0; 1; 5] clusters

(* Same header, but data_clusters are [lo, hi] interval pairs. *)
let test_parse_header_interval_vhd_tool () =
  let json = {|{"cluster_bits": 21, "data_clusters": [[0, 2], [5, 5]]}|} in
  let cluster_size, intervals =
    with_json_fd json Vhd_qcow_parsing.parse_header_interval
  in
  Alcotest.(check int)
    "cluster_size derived from cluster_bits" 2097152 cluster_size ;
  Alcotest.(check (list (pair int int)))
    "data cluster intervals"
    [(0, 2); (5, 5)]
    intervals

(* The vhd-tool parser must reject the qemu-img `map` array shape, so the two
   JSON shapes can't be silently swapped (cf. the Qcow_tool_wrapper defect). *)
let test_parse_header_rejects_qemu_img_shape () =
  let qemu_map = {|[{"start": 0, "length": 1048576, "data": true}]|} in
  let raises =
    try
      ignore (with_json_fd qemu_map Vhd_qcow_parsing.parse_header) ;
      false
    with Yojson.Basic.Util.Type_error _ -> true
  in
  Alcotest.(check bool) "parse_header rejects a qemu-img map array" true raises

(* ---------------------------------------------------------------------------
   Stream_vdi.get_allocated_chunks_from_clusters: clusters -> 1 MiB chunk set
   --------------------------------------------------------------------------- *)

let elements = Stream_vdi.ChunkSet.elements

(* 512 KiB clusters in 1 MiB chunks: clusters 0..3 collapse to chunks {0, 1}. *)
let test_allocated_chunks_subchunk_cluster () =
  let set = Stream_vdi.get_allocated_chunks_from_clusters 524288 [0; 1; 2; 3] in
  Alcotest.(check (list int))
    "sub-chunk clusters fold into chunks" [0; 1] (elements set)

(* 2 MiB clusters in 1 MiB chunks: clusters {0, 1} cover chunks {0, 1, 2, 3}. *)
let test_allocated_chunks_multichunk_cluster () =
  let set = Stream_vdi.get_allocated_chunks_from_clusters 2097152 [0; 1] in
  Alcotest.(check (list int))
    "clusters larger than a chunk span several chunks" [0; 1; 2; 3]
    (elements set)

(* cluster_size equal to chunk_size: cluster n maps exactly to chunk n. *)
let test_allocated_chunks_boundary () =
  let set = Stream_vdi.get_allocated_chunks_from_clusters 1048576 [0; 3] in
  Alcotest.(check (list int))
    "cluster equal to chunk maps one-to-one" [0; 3] (elements set)

(* ---------------------------------------------------------------------------
   Stream_vdi.get_chunk_numbers_in_increasing_order: NBD extents -> chunk list
   --------------------------------------------------------------------------- *)

let data ?(flags = 0l) length = Stream_vdi.{flags; length= Int64.of_int length}

(* An extent ending on a chunk boundary covers one chunk, not the next. *)
let test_chunks_single_extent_on_boundary () =
  let result =
    Stream_vdi.get_chunk_numbers_in_increasing_order [data 1048576] 0L
  in
  Alcotest.(check (list int64))
    "extent ending on a boundary covers one chunk" [0L] result

(* One byte past the boundary spills into the next chunk. *)
let test_chunks_extent_spilling_into_next () =
  let result =
    Stream_vdi.get_chunk_numbers_in_increasing_order [data 1048577] 0L
  in
  Alcotest.(check (list int64))
    "one extra byte spills into the next chunk" [0L; 1L] result

(* A hole is skipped but still advances the offset, so the next data extent
   lands in the right chunk. *)
let test_chunks_hole_is_skipped () =
  let result =
    Stream_vdi.get_chunk_numbers_in_increasing_order
      [data ~flags:Stream_vdi.flag_hole 1048576; data 1048576]
      0L
  in
  Alcotest.(check (list int64))
    "a hole is skipped but still advances the offset" [1L] result

(* A zero extent is treated like a hole and skipped. *)
let test_chunks_zero_is_skipped () =
  let result =
    Stream_vdi.get_chunk_numbers_in_increasing_order
      [data ~flags:Stream_vdi.flag_zero 1048576; data 1048576]
      0L
  in
  Alcotest.(check (list int64)) "a zero extent is skipped" [1L] result

(* Two adjacent half-chunk extents both land in chunk 0; emitted only once. *)
let test_chunks_dedup_within_chunk () =
  let result =
    Stream_vdi.get_chunk_numbers_in_increasing_order
      [data 524288; data 524288]
      0L
  in
  Alcotest.(check (list int64))
    "adjacent extents in one chunk are not duplicated" [0L] result

(* A non-zero starting offset shifts the chunk numbers. *)
let test_chunks_respects_offset () =
  let result =
    Stream_vdi.get_chunk_numbers_in_increasing_order [data 1048576] 1048576L
  in
  Alcotest.(check (list int64))
    "a non-zero starting offset shifts the chunk number" [1L] result

(* Stream_vdi.recv_all and recv_all_vdi *)

module Unixext = Xapi_stdext_unix.Unixext

let sha1 data = Digestif.SHA1.(to_hex (digest_string data))

let xxhash data = Printf.sprintf "%016LX" (XXHash.XXH64.hash data)

let with_temp_fd f =
  Helpers.with_temp_file_of_content "test_stream_vdi" "" "" @@ fun path ->
  Unixext.with_file path [Unix.O_RDWR] 0 f

let rewind fd = ignore (Unix.lseek fd 0 Unix.SEEK_SET)

let vbd_rpc ~__context call =
  match (call.Rpc.name, call.Rpc.params) with
  | "VBD.create", [_; Rpc.Dict fields] ->
      let vDI = API.ref_VDI_of_rpc (List.assoc "VDI" fields) in
      let vM = API.ref_VM_of_rpc (List.assoc "VM" fields) in
      let device = Db.VDI.get_location ~__context ~self:vDI in
      Test_common.make_vbd ~__context ~vM ~vDI ~device ()
      |> API.rpc_of_ref_VBD
      |> Rpc.success
  | "VBD.destroy", [_; self] ->
      Db.VBD.destroy ~__context ~self:(API.ref_VBD_of_rpc self) ;
      Rpc.success Rpc.Null
  | ("VBD.get_uuid" | "VM.get_uuid" | "VBD.plug" | "VBD.unplug"), _ ->
      Rpc.success (Rpc.String "")
  | _ ->
      Alcotest.failf "Unhandled RPC in VBD mock: %s" call.Rpc.name

let with_disks ~__context disks f =
  let sR = Test_common.make_sr ~__context () in
  let contents = Alcotest.testable (Fmt.using sha1 Fmt.string) String.equal in
  let rec loop vdis = function
    | [] ->
        f vdis
    | (prefix, expected) :: rest ->
        with_temp_fd @@ fun fd ->
        (* Sm_fs_ops prefixes the VBD device with /dev/. Keep the file open
           so that /dev/fd/<n> points to this disk throughout the import. *)
        let location = Printf.sprintf "fd/%d" (Unixext.int_of_file_descr fd) in
        let virtual_size = Int64.of_int (String.length expected) in
        let vdi =
          Test_common.make_vdi ~__context ~sR ~location ~virtual_size ()
        in
        let result = loop ((prefix, vdi, virtual_size) :: vdis) rest in
        rewind fd ;
        Alcotest.check contents prefix expected (Unixext.string_of_fd fd) ;
        result
  in
  loop [] disks

let receive ?(force = false) format disks entries =
  let __context = Test_common.make_test_database () in
  let rpc = vbd_rpc ~__context in
  (* Stream_vdi.with_open_vdi uses the RPC passed to recv_all_vdi for
     attachment, but gets the cleanup RPC from the context. *)
  Context.set_test_rpc __context rpc ;
  with_disks ~__context disks @@ fun vdis ->
  with_temp_fd @@ fun fd ->
  let write_entry (name, data) =
    let hdr = Tar.Header.make name (Int64.of_int (String.length data)) in
    Tar_helpers.write_block hdr
      (fun fd -> Unixext.really_write_string fd data)
      fd
  in
  List.iter write_entry entries ;
  let position () = Unix.lseek fd 0 Unix.SEEK_CUR in
  let end_of_disks = position () in
  (* The caller, not the VDI receiver, consumes any trailing table. *)
  ( match format with
  | `Xva (0 | 1) ->
      write_entry ("checksums.xml", "<value/>")
  | _ ->
      ()
  ) ;
  Tar_helpers.write_end fd ;
  rewind fd ;
  let state =
    match format with
    | `Xva export_vsn ->
        let version = {(Importexport.this_version __context) with export_vsn} in
        Stream_vdi.recv_all ignore fd __context rpc Ref.null version force vdis
    | `Tar ->
        Stream_vdi.recv_all_vdi ignore fd __context rpc Ref.null
          ~checksum_state:Inline_only ~force:false vdis
  in
  Alcotest.(check int) "end of VDI data" end_of_disks (position ()) ;
  state

let first = "Ref:0/00000000"

let second = "Ref:0/00000001"

let half_mib = 512 * 1024

let test_recv_v0 () =
  let a = String.make half_mib 'a' in
  let b = String.make half_mib 'b' in
  let c = String.make half_mib 'c' in
  let chunks = [(first, a); (second, b); ("Ref:1/00000000", c)] in
  match receive (`Xva 0) [("Ref:0", a ^ b); ("Ref:1", c)] chunks with
  | Trailing_only table ->
      Alcotest.(check (slist (pair string string) compare))
        "SHA1 checksums across VDIs"
        (List.map (fun (name, data) -> (name, sha1 data)) chunks)
        table
  | _ ->
      Alcotest.fail "Missing computed checksums"

let expect_bad_checksum f =
  match f () with
  | exception Stream_vdi.Invalid_checksum _ ->
      ()
  | _ ->
      Alcotest.fail "Accepted an incorrect checksum"

let test_recv_v1 () =
  let data = String.make (2 * half_mib) 'a' in
  let run checksum =
    receive (`Xva 1)
      [("Ref:0", data)]
      [(first, data); (first ^ ".checksum", checksum)]
  in
  expect_bad_checksum (fun () -> run (sha1 "b")) ;
  match run (sha1 data) with
  | Inline_and_trailing ->
      ()
  | _ ->
      Alcotest.fail "Expected a trailing table after the inline checksum"

let check_inline_only = function
  | Stream_vdi.Inline_only ->
      ()
  | _ ->
      Alcotest.fail "Unexpected trailing table"

let test_recv_v2_sparse () =
  let a = String.make half_mib 'a' in
  let b = String.make half_mib 'b' in
  let chunk (name, data) = [(name, data); (name ^ ".xxhash", xxhash data)] in
  receive (`Xva 2)
    [("Ref:0", a ^ String.make half_mib '\000' ^ b)]
    (List.concat_map chunk [(first, a); ("Ref:0/00000002", b)])
  |> check_inline_only

let test_recv_padded_tar () =
  let a = String.make (half_mib + 1) 'a' in
  let b = String.make (half_mib - 1) 'b' in
  let chunk (i, data) =
    let name = Printf.sprintf "%s/%08d" Xapi_globs.vdi_tar_export_dir i in
    [(name, data); (name ^ ".checksum", sha1 data)]
  in
  receive `Tar
    [(Xapi_globs.vdi_tar_export_dir, a ^ b)]
    (List.concat_map chunk [(0, a); (1, b)])
  |> check_inline_only

let test_recv_bad_checksum () =
  let a = String.make half_mib 'a' in
  let b = String.make half_mib 'b' in
  let checksum = xxhash b in
  let entries =
    [
      (first, a)
    ; (first ^ ".xxhash", checksum)
    ; (second, b)
    ; (second ^ ".xxhash", checksum)
    ]
  in
  let run force = receive ~force (`Xva 2) [("Ref:0", a ^ b)] entries in
  expect_bad_checksum (fun () -> run false) ;
  check_inline_only (run true)

let test_recv_wrong_checksum_name () =
  let data = String.make (2 * half_mib) 'a' in
  match
    receive ~force:true (`Xva 2)
      [("Ref:0", data)]
      [(first, data); (second ^ ".checksum", sha1 data)]
  with
  | exception Stream_vdi.Failure _ ->
      ()
  | _ ->
      Alcotest.fail "Accepted a checksum for another chunk"

let test =
  [
    ("parse_header vhd-tool shape", `Quick, test_parse_header_vhd_tool)
  ; ( "parse_header_interval vhd-tool shape"
    , `Quick
    , test_parse_header_interval_vhd_tool
    )
  ; ( "parse_header rejects qemu-img map shape"
    , `Quick
    , test_parse_header_rejects_qemu_img_shape
    )
  ; ( "allocated chunks: sub-chunk clusters"
    , `Quick
    , test_allocated_chunks_subchunk_cluster
    )
  ; ( "allocated chunks: multi-chunk clusters"
    , `Quick
    , test_allocated_chunks_multichunk_cluster
    )
  ; ( "allocated chunks: cluster on boundary"
    , `Quick
    , test_allocated_chunks_boundary
    )
  ; ( "chunk numbers: single extent on boundary"
    , `Quick
    , test_chunks_single_extent_on_boundary
    )
  ; ( "chunk numbers: extent spilling into next"
    , `Quick
    , test_chunks_extent_spilling_into_next
    )
  ; ("chunk numbers: hole skipped", `Quick, test_chunks_hole_is_skipped)
  ; ("chunk numbers: zero skipped", `Quick, test_chunks_zero_is_skipped)
  ; ("chunk numbers: dedup within chunk", `Quick, test_chunks_dedup_within_chunk)
  ; ("chunk numbers: respects offset", `Quick, test_chunks_respects_offset)
  ; ("recv_all: XVA v0 across two VDIs", `Quick, test_recv_v0)
  ; ("recv_all: XVA v1 leaves the trailing table unread", `Quick, test_recv_v1)
  ; ("recv_all: sparse XVA v2 with xxHash", `Quick, test_recv_v2_sparse)
  ; ("recv_all_vdi: padded TAR chunks", `Quick, test_recv_padded_tar)
  ; ( "recv_all: only force permits a bad checksum"
    , `Quick
    , test_recv_bad_checksum
    )
  ; ( "recv_all: force still checks chunk names"
    , `Quick
    , test_recv_wrong_checksum_name
    )
  ]
