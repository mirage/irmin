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

let root fs = Eio.Path.(fs / "_build" / "test-corrupted")

module Conf = Irmin_tezos.Conf

module Store = struct
  module Maker = Irmin_pack_unix.Maker (Conf)
  include Maker.Make (Schema)
end

let config ~sw ~fs ?(readonly = false) ?(fresh = true) root =
  Irmin_pack.config ~sw ~fs ~readonly ?index_log_size ~fresh root

let info () = Store.Info.empty

let read_file path =
  let path = Eio.Path.native_exn path in
  let ch = open_in_bin path in
  Fun.protect
    (fun () ->
      let len = in_channel_length ch in
      really_input_string ch len)
    ~finally:(fun () -> close_in ch)

let write_file path contents =
  let path = Eio.Path.native_exn path in
  let ch = open_out_bin path in
  Fun.protect
    (fun () -> output_string ch contents)
    ~finally:(fun () ->
      flush ch;
      close_out ch)

let test_corrupted_control_file ~fs () =
  Eio.Switch.run @@ fun sw ->
  let root = root fs in
  rm_dir root;
  let control_file_path = Eio.Path.(root / "store.control") in
  let repo = Store.Repo.v (config ~sw ~fs ~fresh:true root) in
  let control_file_blob0 = read_file control_file_path in
  let store = Store.main repo in
  let () = Store.set_exn ~info store [ "a" ] "b" in
  let () = Store.Repo.close repo in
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
  let error =
    try Ok (Store.Repo.v (config ~sw ~fs ~fresh:false root) : Store.Repo.t)
    with exn -> Error exn
  in
  match error with
  | Error (Irmin_pack_unix.Errors.Pack_error (`Corrupted_control_file s)) ->
      Alcotest.(check string)
        "path is corrupted" s "./_build/test-corrupted/store.control"
  | _ -> Alcotest.fail "unexpected error"

(* The varint encoding of [n], in 9 bytes when [n] is negative *)
let varint n =
  let b = Buffer.create 9 in
  let rec aux n =
    if n >= 0 && n < 0x80 then Buffer.add_char b (Char.chr n)
    else (
      Buffer.add_char b (Char.chr (0x80 lor (n land 0x7f)));
      aux (n lsr 7))
  in
  aux n;
  Buffer.contents b

(* The length and the kind of an entry of the pack file are checked before
   being used by [traverse_pack_file], the core of [irmin-fsck]. *)
let test_corrupted_pack_entry ~fs ~domain_mgr () =
  let root = root fs in
  let config ~indexing_strategy ~sw ~fresh =
    Irmin_pack.config ~sw ~fs ~fresh ?index_log_size ~indexing_strategy root
  in
  let corrupt ?(gc = false)
      ?(indexing_strategy = Irmin_pack.Indexing_strategy.minimal) ?reason name
      patch =
    Eio.Switch.run @@ fun sw ->
    rm_dir root;
    let config = config ~indexing_strategy ~sw in
    let repo = Store.Repo.v (config ~fresh:true) in
    let store = Store.main repo in
    Store.set_exn ~info store [ "a" ] "b";
    if gc then (
      let commit = Store.Head.get store in
      Store.set_exn ~info store [ "c" ] "d";
      let _ = Store.Gc.start_exn ~domain_mgr repo (Store.Commit.key commit) in
      let _ = Store.Gc.finalise_exn ~wait:true repo in
      ());
    Store.Repo.close repo;
    let path, blob = patch () in
    write_file path blob;
    match Store.traverse_pack_file `Check_index (config ~fresh:false) with
    | () -> Alcotest.failf "%s: the corruption is not detected" name
    | exception Failure msg ->
        if not (String.ends_with ~suffix:"Corrupted data file?" msg) then
          Alcotest.failf "%s: unexpected error %S" name msg;
        Option.iter
          (fun reason ->
            if
              not
                (String.ends_with
                   ~suffix:(reason ^ ". Corrupted data file?")
                   msg)
            then Alcotest.failf "%s: unexpected reason in %S" name msg)
          reason
  in
  let hash_size = Store.Hash.hash_size in
  (* [patch_entry name f] applies [f] to the first entry of [name]. *)
  let patch_entry name f () =
    let path = Eio.Path.(root / name) in
    let blob = Bytes.of_string (read_file path) in
    f blob;
    (path, Bytes.to_string blob)
  in
  let suffix = patch_entry "store.0.suffix" in
  (* The length of the first entry is set to 16 GiB *)
  corrupt "length"
    (suffix (fun b ->
         Bytes.blit_string "\x80\x80\x80\x80\x40" 0 b (hash_size + 1) 5));
  corrupt "kind" (suffix (fun b -> Bytes.set b hash_size '\xff'));
  (* The stores which index all their entries, without lower layer, are
     traversed another way *)
  let always = Irmin_pack.Indexing_strategy.always in
  corrupt ~indexing_strategy:always "length, all entries indexed"
    (suffix (fun b ->
         Bytes.blit_string "\x80\x80\x80\x80\x40" 0 b (hash_size + 1) 5));
  (* The length header of the second entry, an inode, is set to 9 bytes, for
     a total length of 0 *)
  corrupt ~indexing_strategy:always "zero length, all entries indexed"
    (suffix (fun b ->
         let second = hash_size + 2 + Char.code (Bytes.get b (hash_size + 1)) in
         if Bytes.get b (second + hash_size) <> 'R' then
           Alcotest.failf "kind %C" (Bytes.get b (second + hash_size));
         Bytes.blit_string
           (varint (-(hash_size + 10)))
           0 b
           (second + hash_size + 1)
           9));
  (* A negative length header, with a total length which is not *)
  let negative_length () =
    suffix (fun b -> Bytes.blit_string (varint (-1)) 0 b (hash_size + 1) 9)
  in
  corrupt ~reason:"negative length" "negative length" (negative_length ());
  corrupt ~indexing_strategy:always ~reason:"negative length"
    "negative length, all entries indexed" (negative_length ());
  (* A length header which does not end *)
  corrupt "length header"
    (suffix (fun b ->
         Bytes.blit_string (String.make 9 '\x80') 0 b (hash_size + 1) 9));
  (* An inode of the first version, which has no length header, with one
     step of [size] bytes. Its length is read in its contents. *)
  let v1_inode size b =
    Bytes.set b hash_size 'N';
    Bytes.blit_string "\000\001\008" 0 b (hash_size + 1) 3;
    Bytes.blit_string size 0 b (hash_size + 4) (String.length size)
  in
  (* A step of 2^40 bytes: without a check, the entry hides the rest of the
     file. *)
  corrupt "length of a v1 entry" (suffix (v1_inode "\x80\x80\x80\x80\x80\x20"));
  corrupt ~reason:"while sizing the entry, likely a negative length"
    "negative length of a v1 entry"
    (suffix (v1_inode "\xff\xff\xff\xff\xff\xff\xff\xff\x7f"));
  (* After a GC, the offsets are virtual: the end of the data does not bound
     the reads in the prefix. The length of the first entry of the prefix, a
     one-byte varint, is set to go just past the prefix. *)
  corrupt ~gc:true "length in the prefix"
    (patch_entry "store.1.prefix" (fun b ->
         let len = Bytes.length b + 1 in
         if len >= 0x80 then Alcotest.failf "prefix of %d bytes" (len - 1);
         Bytes.set b (hash_size + 1) (Char.chr len)))

(* With a lower layer, all the entries of a store are indexed and traversed
   by [traverse_pack_file] like those of the stores which allow the GC. *)
let lower_layer_config ~fs =
  let root = root fs in
  rm_dir root;
  let lower_root = Some (create_lower_root ~fs ()) in
  fun ~sw ~fresh ->
    Irmin_pack.config ~sw ~fs ~fresh ?index_log_size
      ~indexing_strategy:Irmin_pack.Indexing_strategy.always ~lower_root root

module Conf_without_length_header = struct
  include Conf

  let contents_length_header = None
end

module Store_without_length_header = struct
  module Maker = Irmin_pack_unix.Maker (Conf_without_length_header)
  include Maker.Make (Schema)
end

(* A contents entry without length header can be longer than the buffer of
   [traverse_pack_file]: it is read again in full. With a lower layer, a store
   which indexes all its entries is traversed this way too. *)
let test_long_contents ~fs () =
  let module Store = Store_without_length_header in
  let config = lower_layer_config ~fs in
  Eio.Switch.run @@ fun sw ->
  let repo = Store.Repo.v (config ~sw ~fresh:true) in
  let store = Store.main repo in
  Store.set_exn ~info store [ "a" ] (String.make 2000 'x');
  Store.Repo.close repo;
  Store.traverse_pack_file `Check_index (config ~sw ~fresh:false)

module Store_with_list_contents = struct
  module Maker = Irmin_pack_unix.Maker (Conf_without_length_header)

  include Maker.Make (struct
    include Schema

    module Contents = struct
      type t = string list

      let t = Irmin.Type.(list string)
      let merge = Irmin.Merge.(option (idempotent t))
    end
  end)
end

(* The length of a contents entry made of several strings is decoded from
   all of them: the window of the traversal grows until it holds them. *)
let test_list_contents ~fs () =
  let module Store = Store_with_list_contents in
  let config = lower_layer_config ~fs in
  Eio.Switch.run @@ fun sw ->
  let repo = Store.Repo.v (config ~sw ~fresh:true) in
  let store = Store.main repo in
  let contents = List.init 3 (fun i -> String.make 50 (Char.chr (0x61 + i))) in
  Store.set_exn ~info store [ "a" ] contents;
  Store.Repo.close repo;
  (* The window of [test_traverse_pack_file] starts at 100 bytes *)
  Store.test_traverse_pack_file `Check_index (config ~sw ~fresh:false)

(* Each entry is read in a window of its size, whatever the size of the
   previous ones. *)
let test_small_after_large ~fs () =
  let module Store = Store_without_length_header in
  (* The bytes allocated by the traversal of 100 small entries between two
     entries of [large] bytes *)
  let allocated large =
    let config = lower_layer_config ~fs in
    Eio.Switch.run @@ fun sw ->
    let repo = Store.Repo.v (config ~sw ~fresh:true) in
    let store = Store.main repo in
    Store.set_exn ~info store [ "first" ] (String.make large 'a');
    let tree =
      List.fold_left
        (fun tree i ->
          Store.Tree.add tree [ string_of_int i ] (string_of_int i))
        (Store.get_tree store []) (List.init 100 Fun.id)
    in
    Store.set_tree_exn ~info store [] tree;
    Store.set_exn ~info store [ "last" ] (String.make large 'b');
    Store.Repo.close repo;
    let before = Gc.allocated_bytes () in
    Store.traverse_pack_file `Check_index (config ~sw ~fresh:false);
    Gc.allocated_bytes () -. before
  in
  let large = 1_000_000 in
  let small = allocated 1 in
  let allocated = allocated large in
  (* Reading the small entries in a window of [large] bytes would allocate
     about [100 * large] bytes *)
  if allocated -. small > float_of_int (10 * large) then
    Alcotest.failf "%.0f bytes allocated, %.0f with small entries only"
      allocated small

(* An entry longer than the limit of the configuration is refused, on both
   ways of traversing the pack file. An entry of exactly the limit is
   traversed. *)
let test_traverse_max_entry_length ~fs () =
  let root = root fs in
  let check indexing_strategy =
    Eio.Switch.run @@ fun sw ->
    rm_dir root;
    let config ?max_entry_length ~fresh () =
      Irmin_pack.config ~sw ~fs ~fresh ?index_log_size ~indexing_strategy
        ?max_entry_length root
    in
    let repo = Store.Repo.v (config ~fresh:true ()) in
    let store = Store.main repo in
    Store.set_exn ~info store [ "a" ] (String.make 5_000 'x');
    let length =
      match Store.Tree.key (Store.get_tree store [ "a" ]) with
      | Some (`Contents (key, _)) -> (
          match Irmin_pack_unix.Pack_key.inspect key with
          | Direct { length; _ } -> length
          | Indexed _ -> Alcotest.fail "not a direct key")
      | Some (`Node _) | None -> Alcotest.fail "no contents key"
    in
    Store.Repo.close repo;
    Store.traverse_pack_file `Check_index (config ~fresh:false ());
    (* The limit is inclusive *)
    Store.traverse_pack_file `Check_index
      (config ~fresh:false ~max_entry_length:length ());
    match
      Store.traverse_pack_file `Check_index
        (config ~fresh:false ~max_entry_length:(length - 1) ())
    with
    | () -> Alcotest.fail "an entry longer than the limit is traversed"
    | exception Failure msg ->
        if not (String.ends_with ~suffix:"Corrupted data file?" msg) then
          Alcotest.failf "unexpected error %S" msg
  in
  check Irmin_pack.Indexing_strategy.minimal;
  check Irmin_pack.Indexing_strategy.always

let tests ~fs ~domain_mgr =
  [
    Alcotest.test_case "Corrupted control file" `Quick
      (test_corrupted_control_file ~fs);
    Alcotest.test_case "Corrupted pack entry" `Quick
      (test_corrupted_pack_entry ~fs ~domain_mgr);
    Alcotest.test_case "Long contents" `Quick (test_long_contents ~fs);
    Alcotest.test_case "List contents" `Quick (test_list_contents ~fs);
    Alcotest.test_case "Small entries after a large one" `Quick
      (test_small_after_large ~fs);
    Alcotest.test_case "Traverse and max entry length" `Quick
      (test_traverse_max_entry_length ~fs);
  ]
