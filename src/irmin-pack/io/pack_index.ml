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
include Pack_index_intf

module Make_io (Io : Io_intf.S) (Io_index : Index.Platform.S) (K : Irmin.Hash.S) =
struct
  module Key = struct
    type t = K.t
    [@@deriving irmin ~short_hash ~equal ~to_bin_string ~decode_bin]

    let hash = short_hash ?seed:None
    let hash_size = 30
    let encode = to_bin_string
    let encoded_size = K.hash_size
    let decode s off = decode_bin s (ref off)
  end

  module Val = struct
    type t = int63 * int * Pack_value.Kind.t [@@deriving irmin]

    let encoded_size = (64 / 8) + (32 / 8) + 1

    let encode ((off, len, kind) : t) =
      let buf = Bytes.create encoded_size in
      Bytes.set_int64_be buf 0 (Int63.to_int64 off);
      Bytes.set_int32_be buf 8 (Int32.of_int len);
      Bytes.set buf 12 (Pack_value.Kind.to_magic kind);
      (* Bytes.unsafe_to_string usage: buf is local, uniquely owned. We assume the various
         functions above return unique ownership of buf. Then in the call to
         Bytes.unsafe_to_string we give up unique ownership of buf for ownership of the
         resulting string. This is safe. *)
      Bytes.unsafe_to_string buf

    let decode s pos : t =
      (* Bytes.unsafe_of_string usage: s is shared ownership; buf is shared ownership (we
         cannot mutate buf) and the lifetime of buf ends on return from this function; we
         assume the Bytes.get... functions require only shared ownership. This usage is
         safe. *)
      let buf = Bytes.unsafe_of_string s in
      let off = Bytes.get_int64_be buf pos |> Int63.of_int64 in
      let len = Bytes.get_int32_be buf (pos + 8) |> Int32.to_int in
      let kind = Bytes.get buf (pos + 12) |> Pack_value.Kind.of_magic_exn in
      (off, len, kind)
  end

  module Stats = Index.Stats
  module I = Index
  module Index_raw = Index.Make (Key) (Val) (Io_index) (Index.Cache.Unbounded)
  include Index_raw
  module Io = Io

  let v_exn =
    let cache = None in
    Index_raw.v ?cache

  let v ?flush_callback ?fresh ?readonly ?throttle ?lru_size ~log_size root =
    try
      Ok
        (v_exn ?flush_callback ?fresh ?readonly ?throttle ?lru_size ~log_size
           root)
    with
    | I.RO_not_allowed ->
        (* Happens when [fresh = true = readonly] *)
        assert false
    (*
    | Index_unix.Private.Raw.Not_written ->
        (* This is not expected to be raised but let's catch anyway to trigger
           a more precise error instead (i.e. the [assert false] below). This
           error is expected to be raised when a RO instance attemps an opening
           on a non-existing file. *)
        assert false
    *)
    (* | Unix.Unix_error (x, y, z) -> Error (`Io_misc (x, y, z)) *)
    | Failure msg -> Error (`Index_failure msg)

  let symlinks root = Io.symlinks Eio.Path.(root / "index")

  let v_rw ?flush_callback ?throttle ~fresh ~log_size root =
    let open Result_syntax in
    let* links = symlinks root in
    let* () =
      match (fresh, links) with
      | _, [] -> Ok ()
      | true, _ ->
          List.fold_left
            (fun acc path ->
              let* () = acc in
              Io.unlink path)
            (Ok ()) links
      | false, path :: _ ->
          [%log.err
            "Cannot open the index read-write: %a is a symbolic link"
              Eio.Path.pp path];
          Error `Not_a_file
    in
    v ?flush_callback ~fresh ~readonly:false ?throttle ~log_size
      (Eio.Path.native_exn root)

  let add ?overcommit t k v = replace ?overcommit t k v

  (* An entry of the index which cannot be decoded raises [Failure]. *)
  let find t k =
    match find t k with
    | exception Not_found -> None
    | exception Failure msg -> raise (Errors.Pack_error (`Index_failure msg))
    | h -> Some h

  let close_exn t = Index_raw.close t

  let close t =
    try
      close_exn t;
      Ok ()
    with
    | I.RO_not_allowed -> Error `Ro_not_allowed
    (* | Index_unix.Private.Raw.Not_written -> assert false *)
    (* | Unix.Unix_error (x, y, z) -> Error (`Io_misc (x, y, z)) *)
    | Failure msg -> Error (`Index_failure msg)

  let reload t =
    try
      Index_raw.sync t;
      Ok ()
    with
    | I.RO_not_allowed -> Error `Ro_not_allowed
    (* | Index_unix.Private.Raw.Not_written -> assert false *)
    (* | Unix.Unix_error (x, y, z) -> Error (`Io_misc (x, y, z)) *)
    | Failure msg -> Error (`Index_failure msg)

  let flush t ~with_fsync =
    try
      Index_raw.flush ~no_callback:() ~with_fsync t;
      Ok ()
    with
    | I.RO_not_allowed -> Error `Ro_not_allowed
    (* | Index_unix.Private.Raw.Not_written -> assert false *)
    (* | Unix.Unix_error (x, y, z) -> Error (`Io_misc (x, y, z)) *)
    | Failure msg -> Error (`Index_failure msg)
end
