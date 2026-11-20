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

let config ?(readonly = false) ?(fresh = true) root =
  Irmin_pack.config ~readonly ?index_log_size ~fresh root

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
  ]
