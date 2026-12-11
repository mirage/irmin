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

(* The statistics of the index library, before [Common.Index] hides it. *)
module Index_stats = Index.Stats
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

module Upper_control =
  Irmin_pack_unix.Control_file.Upper (Irmin_pack_unix.Io.Unix)

module Volume_control =
  Irmin_pack_unix.Control_file.Volume (Irmin_pack_unix.Io.Unix)

(* Control files appeared with V3 and volumes with V5: a control file with an
   older version is corrupted. *)
let test_control_file_old_version ~fs () =
  Eio.Switch.run @@ fun sw ->
  let root = root fs in
  rm_dir root;
  let path = Eio.Path.(root / "store.control") in
  let native = Eio.Path.native_exn path in
  let repo = Store.Repo.v (config ~sw ~fs ~fresh:true root) in
  let () = Store.Repo.close repo in
  let check_corrupted name = function
    | Error (`Corrupted_control_file s) -> Alcotest.(check string) name native s
    | Ok _ | Error _ -> Alcotest.failf "%s: not Corrupted_control_file" name
  in
  List.iter
    (fun v ->
      write_file path (Fmt.str "0000000%dxxxxxxxx" v);
      check_corrupted (Fmt.str "upper V%d" v)
        (Upper_control.read_raw_payload ~sw ~path))
    [ 1; 2 ];
  List.iter
    (fun v ->
      write_file path (Fmt.str "0000000%dxxxxxxxx" v);
      check_corrupted (Fmt.str "volume V%d" v)
        (Volume_control.read_raw_payload ~sw ~path))
    [ 1; 2; 3; 4 ];
  write_file path "00000001xxxxxxxx";
  let error =
    try Ok (Store.Repo.v (config ~sw ~fs ~fresh:false root) : Store.Repo.t)
    with exn -> Error exn
  in
  match error with
  | Error (Irmin_pack_unix.Errors.Pack_error (`Corrupted_control_file s)) ->
      Alcotest.(check string) "open" native s
  | _ -> Alcotest.fail "open: not Corrupted_control_file"

(* A control file fits in a page: a larger one is not read. *)
let test_control_file_too_large ~fs () =
  Eio.Switch.run @@ fun sw ->
  let root = root fs in
  rm_dir root;
  let path = Eio.Path.(root / "store.control") in
  let native = Eio.Path.native_exn path in
  let repo = Store.Repo.v (config ~sw ~fs ~fresh:true root) in
  let () = Store.Repo.close repo in
  let contents = read_file path in
  write_file path (contents ^ String.make (4097 - String.length contents) '\000');
  let open_fds () =
    match Sys.readdir "/proc/self/fd" with
    | fds -> Some (Array.length fds)
    | exception Sys_error _ -> None
  in
  let fds = open_fds () in
  Index_stats.reset_stats ();
  (match Upper_control.read_raw_payload ~sw ~path with
  | Error (`Corrupted_control_file s) -> Alcotest.(check string) "read" native s
  | Ok _ | Error _ -> Alcotest.fail "read: not Corrupted_control_file");
  (* The file is refused before it is read, and it is closed. *)
  Alcotest.(check int) "bytes read" 0 (Index_stats.get ()).bytes_read;
  Alcotest.(check (option int)) "open files" fds (open_fds ());
  let error =
    try Ok (Store.Repo.v (config ~sw ~fs ~fresh:false root) : Store.Repo.t)
    with exn -> Error exn
  in
  match error with
  | Error (Irmin_pack_unix.Errors.Pack_error (`Corrupted_control_file s)) ->
      Alcotest.(check string) "open" native s
  | _ -> Alcotest.fail "open: not Corrupted_control_file"

let tests ~fs =
  [
    Alcotest.test_case "Corrupted control file" `Quick
      (test_corrupted_control_file ~fs);
    Alcotest.test_case "Control file of an old version" `Quick
      (test_control_file_old_version ~fs);
    Alcotest.test_case "Control file larger than a page" `Quick
      (test_control_file_too_large ~fs);
  ]
