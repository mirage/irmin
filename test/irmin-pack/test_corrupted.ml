(*
 * Copyright (c) 2022-2022 Tarides <contact@tarides.com>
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

let root = Filename.concat "_build" "test-corrupted"

module Conf = Irmin_tezos.Conf

module Store = struct
  module Maker = Irmin_pack_unix.Maker (Conf)
  include Maker.Make (Schema)
end

let config ?(readonly = false) ?(fresh = true) ?max_entry_length root =
  Irmin_pack.config ~readonly ?index_log_size ?max_entry_length ~fresh root

let info () = Store.Info.empty

let read_file path =
  let ch = open_in_bin path in
  Fun.protect
    (fun () ->
      let len = in_channel_length ch in
      really_input_string ch len)
    ~finally:(fun () -> close_in ch)

let write_file path contents =
  let ch = open_out_bin path in
  Fun.protect
    (fun () -> output_string ch contents)
    ~finally:(fun () ->
      flush ch;
      close_out ch)

let test_corrupted_control_file () =
  rm_dir root;
  let control_file_path = Filename.concat root "store.control" in
  let* repo = Store.Repo.v (config ~fresh:true root) in
  let control_file_blob0 = read_file control_file_path in
  let* store = Store.main repo in
  let* () = Store.set_exn ~info store [ "a" ] "b" in
  let* () = Store.Repo.close repo in
  let control_file_blob1 = read_file control_file_path in
  assert (not (String.equal control_file_blob0 control_file_blob1));
  assert (String.length control_file_blob0 = String.length control_file_blob1);
  let split_write_at = 3 * String.length control_file_blob1 / 4 in
  let control_file_mix =
    String.sub control_file_blob1 0 split_write_at
    ^ String.sub control_file_blob0 split_write_at
        (String.length control_file_blob0 - split_write_at)
  in
  assert (String.length control_file_mix = String.length control_file_blob1);
  assert (not (String.equal control_file_blob0 control_file_mix));
  assert (not (String.equal control_file_blob1 control_file_mix));
  write_file control_file_path control_file_mix;
  let* error =
    Lwt.catch
      (fun () ->
        let+ r = Store.Repo.v (config ~fresh:false root) in
        Ok r)
      (fun exn -> Lwt.return (Error exn))
  in
  (match error with
  | Error (Irmin_pack_unix.Errors.Pack_error (`Corrupted_control_file s)) ->
      Alcotest.(check string)
        "path is corrupted" s "_build/test-corrupted/store.control"
  | _ -> Alcotest.fail "unexpected error");
  Lwt.return_unit

let direct_key key =
  match Irmin_pack_unix.Pack_key.inspect key with
  | Direct { offset; hash; length; _ } -> (offset, hash, length)
  | Indexed _ -> Alcotest.fail "not a direct key"

(* A store with one commit: the keys of the commit and of its root node. *)
let store_with_commit () =
  rm_dir root;
  let* repo = Store.Repo.v (config ~fresh:true root) in
  let* store = Store.main repo in
  let* () = Store.set_exn ~info store [ "a" ] "b" in
  let* commit = Store.Head.get store in
  let commit_key = Store.Commit.key commit in
  let node_key =
    match Store.Tree.key (Store.Commit.tree commit) with
    | Some (`Node key) -> key
    | Some (`Contents _) | None -> Alcotest.fail "no node key"
  in
  let+ () = Store.Repo.close repo in
  (commit_key, node_key)

(* Read the commit of [key] in the store. *)
let read_commit key =
  let* repo = Store.Repo.v (config ~fresh:false root) in
  Lwt.finalize
    (fun () -> Store.Commit.of_key repo key)
    (fun () -> Store.Repo.close repo)

let check_raises msg expected f =
  Lwt.try_bind f
    (fun _ -> Alcotest.failf "%s: no exception" msg)
    (fun exn ->
      if expected exn then Lwt.return_unit
      else
        Alcotest.failf "%s: unexpected exception %s" msg
          (Printexc.to_string exn))

let corrupted = function
  | Irmin_pack_unix.Pack_store.Corrupted_store _ -> true
  | _ -> false

(* The bytes of an entry are not trusted: a wrong kind or a wrong length is
   reported as a corruption, and no memory is allocated from the length. *)
let test_corrupted_entry () =
  let* commit_key, node_key = store_with_commit () in
  let offset, hash, length = direct_key commit_key in
  let node_offset, _, node_length = direct_key node_key in
  let key ~offset ~length =
    Irmin_pack_unix.Pack_key.v_direct ~offset ~length hash
  in
  let* () =
    check_raises "negative length" corrupted (fun () ->
        read_commit (key ~offset ~length:(-1)))
  in
  let* () =
    check_raises "length after the end"
      (function
        | Irmin_pack_unix.Pack_store.Invalid_read _ -> true | _ -> false)
      (fun () -> read_commit (key ~offset ~length:10_000_000))
  in
  let* () =
    check_raises "length longer than 1 GB" corrupted (fun () ->
        read_commit (key ~offset ~length:max_int))
  in
  let* () =
    check_raises "entry of another kind" corrupted (fun () ->
        read_commit (key ~offset:node_offset ~length:node_length))
  in
  (* The kind of the commit is not a kind any more *)
  let suffix = Filename.concat root "store.0.suffix" in
  let contents = Bytes.of_string (read_file suffix) in
  Bytes.set contents (Int63.to_int offset + Store.Hash.hash_size) 'X';
  write_file suffix (Bytes.to_string contents);
  check_raises "unknown kind" corrupted (fun () ->
      read_commit (key ~offset ~length))

(* A length longer than the entry is refused before allocating it, even when
   it fits in the store. A valid entry longer than 64 KiB is read. *)
let test_entry_length () =
  let* commit_key, _ = store_with_commit () in
  let big = String.make 200_000 'x' in
  let* repo = Store.Repo.v (config ~fresh:false root) in
  let* store = Store.main repo in
  let* () = Store.set_exn ~info store [ "big" ] big in
  let* () = Store.Repo.close repo in
  let* repo = Store.Repo.v (config ~fresh:false root) in
  let* store = Store.main repo in
  let* found = Store.find store [ "big" ] in
  Alcotest.(check (option string)) "long entry" (Some big) found;
  let* () = Store.Repo.close repo in
  let offset, hash, length = direct_key commit_key in
  let key =
    Irmin_pack_unix.Pack_key.v_direct ~offset ~length:(length + 100_000) hash
  in
  check_raises "length longer than the entry" corrupted (fun () ->
      read_commit key)

(* A store whose contents have no length header: their length comes from
   their keys. *)
module Store_without_header = struct
  module Conf = struct
    include Conf

    let contents_length_header = None
  end

  module Maker = Irmin_pack_unix.Maker (Conf)
  include Maker.Make (Schema)
end

(* A valid entry longer than 64 KiB, without length header, is read. *)
let test_entry_without_header () =
  let module S = Store_without_header in
  rm_dir root;
  let big = String.make 200_000 'x' in
  let* repo = S.Repo.v (config ~fresh:true root) in
  let* store = S.main repo in
  let* () = S.set_exn ~info:(fun () -> S.Info.empty) store [ "big" ] big in
  let* () = S.Repo.close repo in
  let* repo = S.Repo.v (config ~fresh:false root) in
  let* store = S.main repo in
  let* found = S.find store [ "big" ] in
  Alcotest.(check (option string)) "long entry" (Some big) found;
  S.Repo.close repo

let contains ~sub s =
  let n = String.length sub in
  let rec from i =
    i + n <= String.length s && (String.sub s i n = sub || from (i + 1))
  in
  from 0

(* The limit on the length of the entries comes from the configuration: a
   store which holds a longer entry is read with a larger limit. *)
let test_max_entry_length () =
  rm_dir root;
  let big = String.make 200_000 'x' in
  let* repo = Store.Repo.v (config ~fresh:true root) in
  let* store = Store.main repo in
  let* () = Store.set_exn ~info store [ "big" ] big in
  let* tree = Store.get_tree store [ "big" ] in
  let length =
    match Store.Tree.key tree with
    | Some (`Contents (key, _)) ->
        let _, _, length = direct_key key in
        length
    | Some (`Node _) | None -> Alcotest.fail "no contents key"
  in
  let* () = Store.Repo.close repo in
  let find ?max_entry_length () =
    let* repo = Store.Repo.v (config ~fresh:false ?max_entry_length root) in
    Lwt.finalize
      (fun () ->
        let* store = Store.main repo in
        Store.find store [ "big" ])
      (fun () -> Store.Repo.close repo)
  in
  let* () =
    check_raises "entry longer than the limit" corrupted (fun () ->
        find ~max_entry_length:100_000 ())
  in
  (* The limit is inclusive *)
  let* found = find ~max_entry_length:length () in
  Alcotest.(check (option string)) "exact limit" (Some big) found;
  let* () =
    check_raises "entry one byte longer than the limit" corrupted (fun () ->
        find ~max_entry_length:(length - 1) ())
  in
  let* found = find ~max_entry_length:300_000 () in
  Alcotest.(check (option string)) "larger limit" (Some big) found;
  let+ found = find () in
  Alcotest.(check (option string)) "default limit" (Some big) found

(* The GC reads the entries with the limit of the store. It also checks the
   lengths of the entries that it copies without decoding them. A corrupted
   entry makes it fail with an error which tells why. *)
let test_gc_max_entry_length () =
  let config ?max_entry_length ~fresh () =
    Irmin_pack.config ~fresh ?index_log_size ?max_entry_length
      ~indexing_strategy:Irmin_pack.Indexing_strategy.minimal root
  in
  (* A store with one commit: the keys of the commit and of its contents *)
  let store ~message contents =
    rm_dir root;
    let* repo = Store.Repo.v (config ~fresh:true ()) in
    let* store = Store.main repo in
    let info () = Store.Info.v ~author:"author" ~message 0L in
    let* () = Store.set_exn ~info store [ "a" ] contents in
    let* commit = Store.Head.get store in
    let* tree = Store.Tree.find_tree (Store.Commit.tree commit) [ "a" ] in
    let contents_key =
      match Option.bind tree Store.Tree.key with
      | Some (`Contents (key, _)) -> key
      | Some (`Node _) | None -> Alcotest.fail "no contents key"
    in
    let+ () = Store.Repo.close repo in
    (Store.Commit.key commit, contents_key)
  in
  let gc_fails msg ?max_entry_length commit_key =
    let* repo = Store.Repo.v (config ~fresh:false ?max_entry_length ()) in
    Lwt.finalize
      (fun () ->
        let* launched = Store.Gc.start_exn repo commit_key in
        Alcotest.(check bool) "GC launched" true launched;
        Lwt.try_bind
          (fun () -> Store.Gc.wait repo)
          (function
            | Ok _ -> Alcotest.failf "%s: the GC succeeded" msg
            | Error (`Msg error) ->
                Alcotest.failf "%s: unexpected GC error %s" msg error)
          (function
            | Irmin_pack_unix.Errors.Pack_error (`Gc_process_error error)
              when contains ~sub:"Corrupted store: Invalid length" error ->
                Lwt.return_unit
            | exn ->
                Alcotest.failf "%s: unexpected exception %s" msg
                  (Printexc.to_string exn)))
      (fun () -> Store.Repo.close repo)
  in
  (* A commit longer than the limit *)
  let* commit_key, _ = store ~message:(String.make 5_000 'm') "b" in
  let* () = gc_fails "long commit" ~max_entry_length:1_000 commit_key in
  (* Contents longer than the limit: they are not decoded *)
  let* commit_key, _ = store ~message:"" (String.make 5_000 'x') in
  let* () = gc_fails "long contents" ~max_entry_length:1_000 commit_key in
  (* The length header of the contents goes past the end of the data *)
  let* commit_key, contents_key = store ~message:"" (String.make 200 'x') in
  let offset, _, _ = direct_key contents_key in
  let suffix = Filename.concat root "store.0.suffix" in
  let blob = Bytes.of_string (read_file suffix) in
  let header = Int63.to_int offset + Store.Hash.hash_size + 1 in
  let byte i = Char.code (Bytes.get blob (header + i)) in
  if not (byte 0 >= 0x80 && byte 1 < 0x80) then
    Alcotest.fail "the length header is not 2 bytes long";
  Bytes.blit_string "\xff\x7f" 0 blob header 2;
  write_file suffix (Bytes.to_string blob);
  gc_fails "length header" commit_key

(* The integrity check counts the corrupted entries, and goes on with the
   others. *)
let test_integrity_check () =
  let* commit_key, _ = store_with_commit () in
  let offset, _, _ = direct_key commit_key in
  let suffix = Filename.concat root "store.0.suffix" in
  let blob = Bytes.of_string (read_file suffix) in
  Bytes.set blob (Int63.to_int offset + Store.Hash.hash_size) 'X';
  write_file suffix (Bytes.to_string blob);
  let* repo = Store.Repo.v (config ~fresh:false root) in
  Lwt.finalize
    (fun () ->
      let+ result = Store.integrity_check ~auto_repair:false repo in
      match result with
      | Error (`Corrupted 1) -> ()
      | Error (`Corrupted n) -> Alcotest.failf "%d corrupted entries" n
      | Error (`Cannot_fix msg) -> Alcotest.failf "cannot fix: %s" msg
      | Ok _ -> Alcotest.fail "the corrupted entry is not detected")
    (fun () -> Store.Repo.close repo)

(* An entry of the index whose kind is unknown is reported as a failure of
   the index. The entries of the index are in its log until it is merged. *)
let test_index_failure () =
  let* commit_key, _ = store_with_commit () in
  let _, hash, _ = direct_key commit_key in
  let log = Filename.concat root (Filename.concat "index" "log") in
  let blob = Bytes.of_string (read_file log) in
  let hash_bin = Irmin.Type.(unstage (to_bin_string Store.Hash.t)) hash in
  let rec find i =
    if i + String.length hash_bin > Bytes.length blob then
      Alcotest.fail "the commit is not in the log of the index"
    else if Bytes.sub_string blob i (String.length hash_bin) = hash_bin then i
    else find (i + 1)
  in
  (* The kind follows the hash, the offset and the length *)
  let kind = find 0 + String.length hash_bin + 8 + 4 in
  Bytes.set blob kind 'X';
  write_file log (Bytes.to_string blob);
  let* repo = Store.Repo.v (config ~fresh:false root) in
  Lwt.finalize
    (fun () ->
      check_raises "unknown kind in the index"
        (function
          | Irmin_pack_unix.Errors.Pack_error (`Index_failure _) -> true
          | _ -> false)
        (fun () -> Store.Commit.of_hash repo hash))
    (fun () -> Store.Repo.close repo)

(* The length of the entries written is checked before anything is written:
   an entry is written when the limit is its exact length, and refused when
   the limit is one byte shorter. *)
let test_write_max_entry_length () =
  let info () =
    Store.Info.v ~author:"author" ~message:(String.make 1_000 'm') 0L
  in
  (* One contents, an inode with steps in the dictionary or not, and a
     commit, written in this order in a fresh store: their keys *)
  let write ?max_entry_length () =
    rm_dir root;
    let* repo = Store.Repo.v (config ~fresh:true ?max_entry_length root) in
    Lwt.finalize
      (fun () ->
        let* store = Store.main repo in
        let* tree =
          Lwt_list.fold_left_s
            (fun tree step -> Store.Tree.add tree [ step ] "x")
            (Store.Tree.empty ())
            ("abcdef" :: List.init 30 string_of_int)
        in
        let* () = Store.set_tree_exn ~info store [] tree in
        let* commit = Store.Head.get store in
        let tree = Store.Commit.tree commit in
        let+ contents = Store.Tree.find_tree tree [ "0" ] in
        let contents_key =
          match Option.bind contents Store.Tree.key with
          | Some (`Contents (key, _)) -> key
          | Some (`Node _) | None -> Alcotest.fail "no contents key"
        in
        let node_key =
          match Store.Tree.key tree with
          | Some (`Node key) -> key
          | Some (`Contents _) | None -> Alcotest.fail "no node key"
        in
        (contents_key, node_key, Store.Commit.key commit))
      (fun () -> Store.Repo.close repo)
  in
  let* contents_key, node_key, commit_key = write () in
  let length key =
    let _, _, length = direct_key key in
    length
  in
  let contents = length contents_key
  and node = length node_key
  and commit = length commit_key in
  if not (contents < node && node < commit) then
    Alcotest.failf "lengths %d, %d, %d" contents node commit;
  (* [refused ~limit length] checks that an entry of [length] bytes is
     refused by a store whose limit is [limit]. *)
  let refused ~limit length =
    check_raises
      (Fmt.str "entry of %d bytes, limit %d" length limit)
      (function
        | Invalid_argument msg ->
            contains
              ~sub:(Fmt.str "length %d is longer than %d" length limit)
              msg
        | _ -> false)
      (fun () -> write ~max_entry_length:limit ())
  in
  let* () = refused ~limit:(contents - 1) contents in
  let* () = refused ~limit:contents node in
  let* () = refused ~limit:(node - 1) node in
  let* () = refused ~limit:node commit in
  let* () = refused ~limit:(commit - 1) commit in
  let+ _ = write ~max_entry_length:commit () in
  ()

(* Contents whose length is only known by encoding them. *)
module Unsized_contents = struct
  type t = string

  let t =
    let encode_bin = Irmin.Type.(unstage (encode_bin string))
    and decode_bin = Irmin.Type.(unstage (decode_bin string)) in
    let of_encoding buf off =
      let pos = ref off in
      let _ = decode_bin buf pos in
      !pos - off
    in
    Irmin.Type.like
      ~bin:
        (encode_bin, decode_bin, Irmin.Type.Size.custom_dynamic ~of_encoding ())
      Irmin.Type.string

  let merge = Irmin.Merge.(option (idempotent t))
end

module Store_with_unsized_contents = struct
  module Maker = Irmin_pack_unix.Maker (Conf)

  include Maker.Make (struct
    include Schema
    module Contents = Unsized_contents
  end)
end

(* The length of contents whose size is unknown is checked too. *)
let test_write_max_entry_length_unsized () =
  let module S = Store_with_unsized_contents in
  let write ?max_entry_length () =
    rm_dir root;
    let* repo = S.Repo.v (config ~fresh:true ?max_entry_length root) in
    Lwt.finalize
      (fun () ->
        let* store = S.main repo in
        let* () =
          S.set_exn
            ~info:(fun () -> S.Info.empty)
            store [ "a" ] (String.make 200 'x')
        in
        let+ tree = S.get_tree store [ "a" ] in
        match S.Tree.key tree with
        | Some (`Contents (key, _)) -> key
        | Some (`Node _) | None -> Alcotest.fail "no contents key")
      (fun () -> S.Repo.close repo)
  in
  let* key = write () in
  let _, _, length = direct_key key in
  let* () =
    check_raises "unsized contents"
      (function
        | Invalid_argument msg ->
            contains ~sub:(Fmt.str "length %d is longer" length) msg
        | _ -> false)
      (fun () -> write ~max_entry_length:(length - 1) ())
  in
  let+ _ = write ~max_entry_length:length () in
  ()

(* The steps of an inode can be in the dictionary: an unknown entry of the
   dictionary is a corruption. *)
let test_corrupted_inode () =
  rm_dir root;
  let* repo = Store.Repo.v (config ~fresh:true root) in
  let* store = Store.main repo in
  (* A step longer than 3 bytes goes to the dictionary *)
  let* () = Store.set_exn ~info store [ "abcdef" ] "b" in
  let* commit = Store.Head.get store in
  let node_key =
    match Store.Tree.key (Store.Commit.tree commit) with
    | Some (`Node key) -> key
    | Some (`Contents _) | None -> Alcotest.fail "no node key"
  in
  let* () = Store.Repo.close repo in
  let offset, _, _ = direct_key node_key in
  (* The id of the step in the dictionary: after the hash, the kind, the
     length header and the first fields of the inode *)
  let id = Int63.to_int offset + Store.Hash.hash_size + 5 in
  let suffix = Filename.concat root "store.0.suffix" in
  let contents = Bytes.of_string (read_file suffix) in
  Alcotest.(check char) "id of the step" '\000' (Bytes.get contents id);
  Bytes.set contents id '\127';
  write_file suffix (Bytes.to_string contents);
  let* repo = Store.Repo.v (config ~fresh:false root) in
  Lwt.finalize
    (fun () ->
      check_raises "unknown entry of the dictionary" corrupted (fun () ->
          Store.Backend.Node.find (Store.Backend.Repo.node_t repo) node_key))
    (fun () -> Store.Repo.close repo)

let tests =
  [
    Alcotest_lwt.test_case "Corrupted control file" `Quick (fun _switch ->
        test_corrupted_control_file);
    Alcotest_lwt.test_case "Corrupted entry" `Quick (fun _switch ->
        test_corrupted_entry);
    Alcotest_lwt.test_case "Entry length" `Quick (fun _switch ->
        test_entry_length);
    Alcotest_lwt.test_case "Entry without header" `Quick (fun _switch ->
        test_entry_without_header);
    Alcotest_lwt.test_case "Corrupted inode" `Quick (fun _switch ->
        test_corrupted_inode);
    Alcotest_lwt.test_case "Integrity check" `Quick (fun _switch ->
        test_integrity_check);
    Alcotest_lwt.test_case "Index failure" `Quick (fun _switch ->
        test_index_failure);
    Alcotest_lwt.test_case "Max entry length" `Quick (fun _switch ->
        test_max_entry_length);
    Alcotest_lwt.test_case "GC and max entry length" `Quick (fun _switch ->
        test_gc_max_entry_length);
    Alcotest_lwt.test_case "Write and max entry length" `Quick (fun _switch ->
        test_write_max_entry_length);
    Alcotest_lwt.test_case "Write unsized contents and max entry length" `Quick
      (fun _switch -> test_write_max_entry_length_unsized);
  ]
