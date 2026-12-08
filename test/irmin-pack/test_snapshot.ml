(*
 * Copyright (c) 2018-2022 Tarides <contact@tarides.com>
 *
 * Permission to use, copy, modify, and distribute this software for any
 * purpose with or without fee is hereby granted, provided that the above
 * copyright notice and this permission notice appear in all copies.
 *
 * THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
 * WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
 * MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
 * ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
 * WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
 * ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
 * OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
 *)

open! Import
open Common

let root_export ~fs = Eio.Path.(fs / "_build" / "test-snapshot-export")
let root_import ~fs = Eio.Path.(fs / "_build" / "test-snapshot-import")
let src = Logs.Src.create "tests.snapshot" ~doc:"Tests"

module Log = (val Logs.src_log src : Logs.LOG)

module S = struct
  module Maker = Irmin_pack_unix.Maker (Conf)
  include Maker.Make (Schema)
end

let check_key = Alcotest.check_repr Key.t

let config ?(readonly = false) ?(fresh = true) ?max_entry_length
    ~indexing_strategy root =
  Irmin_pack.config ~readonly ?index_log_size ?max_entry_length ~fresh
    ~indexing_strategy root

let info = S.Info.empty

let read_string rbuf ~len =
  let buf, ofs = !rbuf in
  if String.length buf - ofs < len then failwith "small buffer"
  else
    let res = String.sub buf ofs len in
    rbuf := (buf, ofs + len);
    res

let set_int8 buf i =
  let b = Bytes.create 1 in
  Bytes.set_int8 b 0 i;
  Buffer.add_bytes buf b

let get_int8 rbuf =
  let string = read_string ~len:1 rbuf in
  Bytes.get_int8 (Bytes.of_string string) 0

let read_mbytes rbuf b =
  let string = read_string rbuf ~len:(Bytes.length b) in
  Bytes.blit_string string 0 b 0 (Bytes.length b)

let encode_bin_snapshot = Irmin.Type.(unstage (encode_bin S.Snapshot.t))
let decode_bin_snapshot = Irmin.Type.(unstage (decode_bin S.Snapshot.t))

let encode_with_size buf snapshot_inode =
  let size = ref 0 in
  let tmp = Buffer.create 0 in
  encode_bin_snapshot snapshot_inode (fun x ->
      size := !size + String.length x;
      Buffer.add_string tmp x);
  set_int8 buf !size;
  Buffer.add_buffer buf tmp

let decode_with_size rbuf =
  let size = get_int8 rbuf in
  let b = Bytes.create size in
  let () = read_mbytes rbuf b in
  let b = Bytes.to_string b in
  decode_bin_snapshot b (ref 0)

let restore repo ?on_disk buf =
  let on_disk =
    (on_disk :> [ `Path of Eio.Fs.dir_ty Eio.Path.t | `Reuse ] option)
  in
  let snapshot = S.Snapshot.Import.v ?on_disk repo in
  let total = String.length buf in
  let total_visited = ref 0 in
  let rbuf = ref (buf, 0) in
  let rec aux last_key =
    let _, read = !rbuf in
    if read < total then (
      incr total_visited;
      let elt = decode_with_size rbuf in
      let key = S.Snapshot.Import.save_elt snapshot elt in
      aux (Some key))
    else (!total_visited, last_key)
  in
  let result = aux None in
  S.Snapshot.Import.close snapshot repo;
  result

let test ~repo_export ~repo_import ?on_disk tree expected_visited =
  let commit = S.Commit.v repo_export ~parents:[] ~info tree in
  let tree = S.Commit.tree commit in
  let root_key = S.Tree.key tree |> Option.get in
  let buf = Buffer.create 0 in
  let total_visited =
    S.Snapshot.export ?on_disk repo_export (encode_with_size buf) ~root_key
  in
  Alcotest.(check int)
    "total visited during export" expected_visited total_visited;
  let total_visited, key =
    Buffer.contents buf |> restore repo_import ?on_disk
  in
  Alcotest.(check int)
    "total visited during import" expected_visited total_visited;
  let () =
    match (root_key, key) with
    | _, None -> Alcotest.fail "No key imported"
    | `Node key, Some key' -> check_key "snapshot key" key key'
    | `Contents _, _ -> Alcotest.fail "Root key should not be contents"
  in
  ()

let tree2 () =
  let t = S.Tree.singleton [ "a" ] "x" in
  let t = S.Tree.add t [ "b" ] "y" in
  let t = S.Tree.add t [ "c" ] "y" in
  S.Tree.add t [ "d" ] "y"

let test_in_memory ~fs ~indexing_strategy () =
  let root_export = root_export ~fs in
  let root_import = root_import ~fs in
  rm_dir root_export;
  rm_dir root_import;
  Eio.Switch.run @@ fun sw ->
  let repo_export =
    S.Repo.v
      (config ~sw ~fs ~readonly:false ~fresh:true ~indexing_strategy root_export)
  in
  let repo_import =
    S.Repo.v
      (config ~sw ~fs ~readonly:false ~fresh:true ~indexing_strategy root_import)
  in
  let test = test ~repo_export ~repo_import in
  let tree1 = S.Tree.singleton [ "a" ] "x" in
  let () = test tree1 2 in
  let tree2 = tree2 () in
  let () = test tree2 3 in
  let () = S.Repo.close repo_export in
  S.Repo.close repo_import

let test_in_memory_minimal =
  test_in_memory ~indexing_strategy:Irmin_pack.Indexing_strategy.minimal

let test_in_memory_always =
  test_in_memory ~indexing_strategy:Irmin_pack.Indexing_strategy.always

let test_on_disk ~fs ~indexing_strategy () =
  let root_export = root_export ~fs in
  let root_import = root_import ~fs in
  rm_dir root_export;
  rm_dir root_import;
  let index_on_disk = Eio.Path.(root_import / "index_on_disk") in
  Eio.Switch.run @@ fun sw ->
  let repo_export =
    S.Repo.v
      (config ~sw ~fs ~readonly:false ~fresh:true ~indexing_strategy root_export)
  in
  let repo_import =
    S.Repo.v
      (config ~sw ~fs ~readonly:false ~fresh:true ~indexing_strategy root_import)
  in
  let test = test ~repo_export ~repo_import in
  let tree2 = tree2 () in
  let () = test ~on_disk:(`Path index_on_disk) tree2 3 in
  let () = S.Repo.close repo_export in
  S.Repo.close repo_import

let test_on_disk_minimal =
  test_on_disk ~indexing_strategy:Irmin_pack.Indexing_strategy.minimal

let test_on_disk_always =
  test_on_disk ~indexing_strategy:Irmin_pack.Indexing_strategy.always

let start_gc ~domain_mgr repo commit =
  let commit_key = S.Commit.key commit in
  let launched = S.Gc.start_exn ~domain_mgr ~unlink:false repo commit_key in
  assert launched

let finalise_gc repo =
  let result = S.Gc.finalise_exn ~wait:true repo in
  match result with
  | `Idle | `Running -> Alcotest.fail "expected finalised gc"
  | `Finalised _ -> ()

let test_gc ~domain_mgr ~repo_export ~repo_import ?on_disk expected_visited =
  (* create the store *)
  let tree1 =
    let t = S.Tree.singleton [ "b"; "a" ] "x0" in
    S.Tree.add t [ "a"; "b" ] "x1"
  in
  let c1 = S.Commit.v repo_export ~parents:[] ~info tree1 in
  let k1 = S.Commit.key c1 in
  let tree2 = S.Tree.add tree1 [ "a"; "c" ] "x2" in
  let _ = S.Commit.v repo_export ~parents:[ k1 ] ~info tree2 in
  let tree3 =
    let t = S.Tree.remove tree1 [ "a"; "b" ] in
    S.Tree.add t [ "a"; "d" ] "x3"
  in
  let c3 = S.Commit.v repo_export ~parents:[ k1 ] ~info tree3 in
  (* call gc on last commit *)
  let () = start_gc ~domain_mgr repo_export c3 in
  let () = finalise_gc repo_export in
  let tree = S.Commit.tree c3 in
  let root_key = S.Tree.key tree |> Option.get in
  let buf = Buffer.create 0 in
  let total_visited =
    S.Snapshot.export ?on_disk repo_export (encode_with_size buf) ~root_key
  in
  Alcotest.(check int)
    "total visited during export" expected_visited total_visited;
  let total_visited, key =
    Buffer.contents buf |> restore repo_import ?on_disk
  in
  Alcotest.(check int)
    "total visited during import" expected_visited total_visited;
  match (root_key, key) with
  | _, None -> Alcotest.fail "No key imported"
  | `Node key, Some key' -> check_key "snapshot key" key key'
  | `Contents _, _ -> Alcotest.fail "Root key should not be contents"

let indexing_strategy = Irmin_pack.Indexing_strategy.minimal

let test_gced_store_in_memory ~fs ~domain_mgr () =
  let root_export = root_export ~fs in
  let root_import = root_import ~fs in
  rm_dir root_export;
  rm_dir root_import;
  Eio.Switch.run @@ fun sw ->
  let repo_export =
    S.Repo.v
      (config ~sw ~fs ~readonly:false ~fresh:true ~indexing_strategy root_export)
  in
  let repo_import =
    S.Repo.v
      (config ~sw ~fs ~readonly:false ~fresh:true ~indexing_strategy root_import)
  in
  let () = test_gc ~domain_mgr ~repo_export ~repo_import 5 in
  let () = S.Repo.close repo_export in
  S.Repo.close repo_import

let test_gced_store_on_disk ~fs ~domain_mgr () =
  let root_export = root_export ~fs in
  let root_import = root_import ~fs in
  rm_dir root_export;
  rm_dir root_import;
  let index_on_disk = Eio.Path.(root_import / "index_on_disk") in
  Eio.Switch.run @@ fun sw ->
  let repo_export =
    S.Repo.v
      (config ~sw ~fs ~readonly:false ~fresh:true ~indexing_strategy root_export)
  in
  let repo_import =
    S.Repo.v
      (config ~sw ~fs ~readonly:false ~fresh:true ~indexing_strategy root_import)
  in
  let () =
    test_gc ~domain_mgr ~repo_export ~repo_import ~on_disk:(`Path index_on_disk)
      5
  in
  let () = S.Repo.close repo_export in
  S.Repo.close repo_import

let test_export_import_reexport ~fs ~domain_mgr () =
  let root_export = root_export ~fs in
  let root_import = root_import ~fs in
  rm_dir root_export;
  rm_dir root_import;
  Eio.Switch.run @@ fun sw ->
  (* export a snapshot. *)
  let repo_export =
    S.Repo.v
      (config ~sw ~fs ~readonly:false ~fresh:true ~indexing_strategy root_export)
  in
  let tree = S.Tree.singleton [ "a" ] "y" in
  let parent_commit = S.Commit.v repo_export ~parents:[] ~info tree in
  let parent_key =
    Irmin_pack_unix.Pack_key.v_indexed (S.Commit.hash parent_commit)
  in
  let tree = S.Tree.singleton [ "a" ] "x" in
  let _ = S.Commit.v repo_export ~parents:[ parent_key ] ~info tree in
  let root_key = S.Tree.key tree |> Option.get in
  let buf = Buffer.create 0 in
  let _ = S.Snapshot.export repo_export (encode_with_size buf) ~root_key in
  let () = S.Repo.close repo_export in
  (* buf contains the snapshot, we can rm root_export and import the snapshot in
     a new store, with the key parent of type Indexed. *)
  rm_dir root_export;
  let repo_import =
    S.Repo.v
      (config ~sw ~fs ~readonly:false ~fresh:true ~indexing_strategy root_import)
  in
  let _, key = Buffer.contents buf |> restore repo_import in
  let key = Option.get key in
  let tree = S.Tree.of_key repo_import (`Node key) in
  let tree = Option.get tree in
  let commit = S.Commit.v repo_import ~info ~parents:[ parent_key ] tree in
  let commit_key = S.Commit.key commit in
  let commit_hash = S.Commit.hash commit in
  (* export the gc-based snapshot in a clean root_export. *)
  let () =
    S.create_one_commit_store ~domain_mgr repo_import commit_key root_export
  in
  let () = S.Repo.close repo_import in
  (* open the new store and check that everything is readable. *)
  let repo_export =
    S.Repo.v
      (config ~sw ~fs ~readonly:false ~fresh:false ~indexing_strategy
         root_export)
  in
  let commit = S.Commit.of_hash repo_export commit_hash in
  let commit = Option.get commit in
  let tree = S.Commit.tree commit in
  let got = S.Tree.find tree [ "a" ] in
  Alcotest.(check (option string)) "find blob" (Some "x") got;
  S.Repo.close repo_export

(* The entries read by an export are checked before being used: an invalid
   length, an entry which is not an inode, a child which is not a node or
   contents, or a hash which is not in the index raise [Corrupted_store]. *)
let test_corrupted_tree ~fs () =
  let root_export = root_export ~fs in
  rm_dir root_export;
  let direct key =
    match Irmin_pack_unix.Pack_key.inspect key with
    | Direct { offset; hash; length; _ } -> (offset, hash, length)
    | Indexed _ -> Alcotest.fail "not a direct key"
  in
  let export ?(f = ignore) repo msg key =
    match S.Snapshot.export repo f ~root_key:(`Node key) with
    | _ -> Alcotest.failf "%s: no exception" msg
    | exception Irmin_pack_unix.Pack_store.Corrupted_store _ -> ()
    | exception exn ->
        Alcotest.failf "%s: unexpected exception %s" msg
          (Printexc.to_string exn)
  in
  let node_key, contents_key =
    Eio.Switch.run @@ fun sw ->
    let repo = S.Repo.v (config ~sw ~fs ~indexing_strategy root_export) in
    let commit = S.Commit.v repo ~parents:[] ~info (tree2 ()) in
    let tree = S.Commit.tree commit in
    let node_key =
      match S.Tree.key tree with
      | Some (`Node key) -> key
      | Some (`Contents _) | None -> Alcotest.fail "no node key"
    in
    let contents_key =
      match Option.bind (S.Tree.find_tree tree [ "a" ]) S.Tree.key with
      | Some (`Contents (key, _)) -> key
      | Some (`Node _) | None -> Alcotest.fail "no contents key"
    in
    let offset, hash, _ = direct node_key in
    let commit_offset, _, commit_length = direct (S.Commit.key commit) in
    let with_length msg length =
      export repo msg (Irmin_pack_unix.Pack_key.v_direct ~offset ~length hash)
    in
    with_length "length longer than the limit" max_int;
    with_length "length after the end" 10_000_000;
    with_length "length shorter than an entry" 5;
    export repo "entry of another kind"
      (Irmin_pack_unix.Pack_key.v_direct ~offset:commit_offset
         ~length:commit_length hash);
    (* With the minimal indexing strategy, the inodes are not indexed *)
    export repo "hash not in the index"
      (Irmin_pack_unix.Pack_key.v_indexed hash);
    S.Repo.close repo;
    (node_key, contents_key)
  in
  (* An inode longer than the limit of the store is refused before its
     children are exported *)
  ( Eio.Switch.run @@ fun sw ->
    let _, _, node_length = direct node_key in
    let repo =
      S.Repo.v
        (config ~sw ~fs ~fresh:false ~max_entry_length:(node_length - 1)
           ~indexing_strategy root_export)
    in
    let exported = ref 0 in
    export repo "inode longer than the limit" node_key ~f:(fun _ ->
        incr exported);
    Alcotest.(check int) "nothing exported" 0 !exported;
    S.Repo.close repo );
  (* The kind of a child of the root inode becomes the kind of a commit *)
  let contents_offset, _, _ = direct contents_key in
  let suffix = Eio.Path.(native_exn (root_export / "store.0.suffix")) in
  let set_kind ~from kind =
    let ch = open_in_bin suffix in
    let contents =
      Fun.protect
        (fun () ->
          Bytes.of_string (really_input_string ch (in_channel_length ch)))
        ~finally:(fun () -> close_in ch)
    in
    let pos = Int63.to_int contents_offset + S.Hash.hash_size in
    Alcotest.(check char) "kind of the child" from (Bytes.get contents pos);
    Bytes.set contents pos kind;
    let ch = open_out_bin suffix in
    Fun.protect
      (fun () -> output_bytes ch contents)
      ~finally:(fun () -> close_out ch)
  in
  let child_of_kind msg ~from kind =
    set_kind ~from kind;
    Eio.Switch.run @@ fun sw ->
    let repo =
      S.Repo.v (config ~sw ~fs ~fresh:false ~indexing_strategy root_export)
    in
    export repo msg node_key;
    S.Repo.close repo
  in
  child_of_kind "child of kind commit" ~from:'B' 'D';
  child_of_kind "child of kind dangling parent commit" ~from:'D' 'P'

let tests ~fs ~domain_mgr =
  let tc name f = Alcotest.test_case name `Quick f in
  [
    tc "in memory minimal" (test_in_memory_minimal ~fs);
    tc "in memory always" (test_in_memory_always ~fs);
    tc "on disk minimal" (test_on_disk_minimal ~fs);
    tc "on disk always" (test_on_disk_always ~fs);
    tc "gced store, in memory" (test_gced_store_in_memory ~fs ~domain_mgr);
    tc "gced store, on disk" (test_gced_store_on_disk ~fs ~domain_mgr);
    tc "import old snapshot, export gc based snapshot"
      (test_export_import_reexport ~fs ~domain_mgr);
    tc "corrupted tree" (test_corrupted_tree ~fs);
  ]
