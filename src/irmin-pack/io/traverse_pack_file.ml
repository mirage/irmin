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

module Stats : sig
  type t

  val empty : unit -> t
  val add : t -> Pack_value.Kind.t -> unit
  val duplicate_entry : t -> unit
  val missing_hash : t -> unit
  val pp : t Fmt.t
end = struct
  module Kind = Pack_value.Kind

  type t = {
    pack_values : int array;
    mutable duplicates : int;
    mutable missing_hashes : int;
  }

  let empty () =
    let pack_values = Array.make (List.length Kind.all) 0 in
    { pack_values; duplicates = 0; missing_hashes = 0 }

  let incr t n = t.pack_values.(n) <- t.pack_values.(n) + 1
  let add t k = incr t (Kind.to_enum k)
  let duplicate_entry t = t.duplicates <- t.duplicates + 1
  let missing_hash t = t.missing_hashes <- t.missing_hashes + 1

  let pp =
    let open Fmt.Dump in
    let pack_values =
      ListLabels.map Kind.all ~f:(fun k ->
          let name = Fmt.str "%a" Kind.pp k in
          let index = Kind.to_enum k in
          field name (fun t -> t.pack_values.(index)) Fmt.int)
    in
    record
      (pack_values
      @ [
          field "Duplicated entries" (fun t -> t.duplicates) Fmt.int;
          field "Missing entries" (fun t -> t.missing_hashes) Fmt.int;
        ])
end

module type Args = sig
  module File_manager : File_manager.S
  module Dispatcher : Dispatcher.S with module Fm = File_manager
  module Hash : Irmin.Hash.S

  module Index :
    Pack_index.S with type key := Hash.t and module Io = File_manager.Io

  module Inode : Inode.S with type hash := Hash.t
  module Contents : Pack_value.S
  module Commit : Pack_value.S
end

module Make (Args : Args) : sig
  val run :
    [ `Reconstruct_index of [ `In_place | `Output of string ]
    | `Check_index
    | `Check_and_fix_index ] ->
    Irmin.config ->
    unit

  val test :
    [ `Reconstruct_index of [ `In_place | `Output of string ]
    | `Check_index
    | `Check_and_fix_index ] ->
    Irmin.config ->
    unit
end = struct
  open Args
  module Io = File_manager.Io
  module Errs = Io_errors.Make (Io)
  module Progress = Io.Progress

  let pp_key = Irmin.Type.pp Hash.t
  let decode_key = Irmin.Type.(unstage (decode_bin Hash.t))

  (* [Repr] doesn't yet support buffered binary decoders, so we hack one
     together by re-interpreting [Invalid_argument _] exceptions from [Repr]
     as requests for more data. *)
  exception Not_enough_buffer

  type index_value = int63 * int * Pack_value.Kind.t
  [@@deriving irmin ~equal ~pp]

  type index_binding = { key : Hash.t; data : index_value }
  type missing_hash = { idx_pack : int; binding : index_binding }

  let pp_binding ppf x =
    let off, len, kind = x.data in
    Fmt.pf ppf "@[<v 0>%a with hash %a@,pack offset = %a, length = %d@]"
      Pack_value.Kind.pp kind pp_key x.key Int63.pp off len

  let to_index = function
    | Pack_value.Kind.Commit_v2 | Commit_v1 -> true
    | Contents | Inode_v1_unstable | Inode_v1_stable | Inode_v2_root
    | Inode_v2_nonroot | Dangling_parent_commit ->
        false

  module Index_reconstructor = struct
    let create ~dest config =
      let fs = Conf.fs config in
      let dest =
        match dest with
        | `Output path ->
            let path = Eio.Path.(fs / path) in
            if Io.classify_path path <> `No_such_file_or_directory then
              Fmt.invalid_arg "Can't reconstruct index. File already exits.";
            path
        | `In_place ->
            if Conf.readonly config then raise Irmin_pack.RO_not_allowed;
            Eio.Path.(fs / Conf.root config)
      in
      let log_size = Conf.index_log_size config in
      [%log.app
        "Beginning index reconstruction with parameters: { log_size = %d }"
          log_size];
      Index.v_rw ~fresh:true ~log_size dest |> Errs.raise_if_error

    let iter_pack_entry ~always index key data =
      let _, _, kind = data in
      if always || to_index kind then Index.add index key data;
      Ok ()

    let finalise index () =
      (* Ensure that the log file is empty, so that subsequent opens with a
         smaller [log_size] don't immediately trigger a merge operation. *)
      [%log.app "Completed indexing of pack entries. Running a final merge ..."];
      Index.try_merge index;
      Index.close_exn index
  end

  module Index_checker = struct
    let create config =
      let log_size = Conf.index_log_size config in
      [%log.app
        "Beginning index checking with parameters: { log_size = %d }" log_size];
      let index =
        Index.v_exn ~fresh:false ~readonly:true ~log_size (Conf.root config)
      in
      (index, ref 0)

    let iter_pack_entry ~always (index, idx_ref) key data =
      let _, _, kind = data in
      if always || to_index kind then (
        match Index.find index key with
        | None ->
            Error
              (`Missing_hash { idx_pack = !idx_ref; binding = { key; data } })
        | Some data' when not @@ equal_index_value data data' ->
            Error `Inconsistent_entry
        | Some _ ->
            incr idx_ref;
            Ok ())
      else Ok ()

    let finalise (index, _) () = Index.close_exn index
  end

  module Index_check_and_fix = struct
    let create config =
      let log_size = Conf.index_log_size config in
      [%log.app
        "Beginning index checking with parameters: { log_size = %d }" log_size];
      let root = Eio.Path.(Conf.fs config / Conf.root config) in
      let index =
        Index.v_rw ~fresh:false ~log_size root |> Errs.raise_if_error
      in
      (index, ref 0)

    let iter_pack_entry ~always (index, idx_ref) key data =
      let _, _, kind = data in
      if always || to_index kind then (
        match Index.find index key with
        | None ->
            Index.add index key data;
            Error
              (`Missing_hash { idx_pack = !idx_ref; binding = { key; data } })
        | Some data' when not @@ equal_index_value data data' ->
            Error `Inconsistent_entry
        | Some _ ->
            incr idx_ref;
            Ok ())
      else Ok ()

    let finalise (index, _) () =
      [%log.app "Completed indexing of pack entries. Running a final merge ..."];
      Index.try_merge index;
      Index.close_exn index
  end

  (* The data file may be corrupted: what is read from it is checked before
     being used. *)
  let corrupted ~off fmt =
    Fmt.kstr
      (fun msg ->
        Fmt.failwith
          "Couldn't decode the value at offset %a: %s. Corrupted data file?"
          Int63.pp off msg)
      fmt

  (* A read past the data, in a hole of a sparse file or in a missing volume,
     means that a length or an offset read from the files is wrong. *)
  let read_or_corrupted ~off f =
    try f ()
    with
    | Errors.Pack_error
        (( `Read_out_of_bounds | `Invalid_sparse_read _ | `Invalid_prefix_read _
         | `Invalid_volume_read _ | `Volume_not_found _ ) as e)
    ->
      corrupted ~off "%a" Errors.pp_base_error e

  let length_header = function
    | Pack_value.Kind.Contents -> Contents.length_header Contents
    | kind -> Pack_value.Kind.length_header_exn kind

  (* The lengths read from the files are checked before being used. An entry
     holds a hash, a kind and, if any, a length header of at least one byte.
     It ends before [end_offset], and is at most [max_entry_length] long. *)
  let entry_limit ~max_entry_length ~off ~end_offset =
    min (Int63.to_int Int63.Syntax.(end_offset - off)) max_entry_length

  let check_entry_length ~off ~limit kind len =
    let min_len =
      match length_header kind with
      | None -> Hash.hash_size + 1
      | Some `Varint -> Hash.hash_size + 2
    in
    if len < min_len || len > limit then corrupted ~off "invalid length %d" len

  let decode_entry_length = function
    | Pack_value.Kind.Contents -> Contents.decode_bin_length
    | Commit_v1 | Commit_v2 | Dangling_parent_commit -> Commit.decode_bin_length
    | Inode_v1_stable | Inode_v1_unstable | Inode_v2_root | Inode_v2_nonroot ->
        Inode.decode_bin_length

  let kind_of_magic ~off magic =
    match Pack_value.Kind.of_magic magic with
    | Some kind -> kind
    | None -> corrupted ~off "unknown kind %C" magic

  (* The length of an entry with a length header, read in the varint after its
     hash and its kind. The entry starts at [buffer_off] in [buffer]. *)
  let length_from_header ~off buffer buffer_off =
    let ilength = buffer_off + Hash.hash_size + 1 in
    let pos_ref = ref ilength in
    let suffix_length = Varint.decode_bin buffer pos_ref in
    if suffix_length < 0 then corrupted ~off "negative length";
    let length_length = !pos_ref - ilength in
    Hash.hash_size + 1 + length_length + suffix_length

  (* The length of an entry without length header is decoded from its
     contents by the sizers of Repr, which assert that the lengths that they
     read are not negative. The sizers are pure, so an assertion that fails
     there comes from the bytes of the entry: it is reported as a corruption,
     with its location in case it is a bug.

     An unknown tag of a variant looks like a truncated entry to the sizers
     ([Not_enough_buffer]): the window then grows up to the limit, and the
     error is "truncated entry". *)
  let length_without_header ~off kind buffer buffer_off =
    match decode_entry_length kind buffer buffer_off with
    | len -> len
    | exception Assert_failure (file, line, _) ->
        corrupted ~off
          "assertion at %s:%d while sizing the entry, likely a negative length"
          file line

  let decode_entry_exn ~off ~buffer ~buffer_off =
    try
      let buffer_pos = ref buffer_off in
      (* Decode the key and kind by hand *)
      let key = decode_key buffer buffer_pos in
      assert (!buffer_pos = buffer_off + Hash.hash_size);
      let kind = kind_of_magic ~off buffer.[!buffer_pos] in
      (* Get the length of the entire entry *)
      let entry_len =
        match length_header kind with
        | Some `Varint -> length_from_header ~off buffer buffer_off
        | None -> length_without_header ~off kind buffer buffer_off
      in
      { key; data = (off, entry_len, kind) }
    with
    | Invalid_argument msg when msg = "index out of bounds" ->
        raise Not_enough_buffer
    | Invalid_argument msg when msg = "String.blit / Bytes.blit_string" ->
        raise Not_enough_buffer

  (* The kind of the entry at [off], and its length read in its header if it
     has one. *)
  let read_entry_header dispatcher ~off =
    let min_bytes_needed_to_discover_length = Hash.hash_size + 1 in
    let max_bytes_needed_to_discover_length =
      min_bytes_needed_to_discover_length + Varint.max_encoded_size
    in
    (* The bytes after the end of the data stop the decoding of the length *)
    let buffer = Bytes.make max_bytes_needed_to_discover_length '\000' in
    let _len, _volume =
      read_or_corrupted ~off @@ fun () ->
      Dispatcher.read_range_exn dispatcher ~off
        ~min_len:min_bytes_needed_to_discover_length
        ~max_len:max_bytes_needed_to_discover_length buffer
    in
    let kind = kind_of_magic ~off (Bytes.get buffer Hash.hash_size) in
    match length_header kind with
    | None -> (kind, None)
    | Some `Varint -> (
        (* A varint longer than [Varint.max_encoded_size] is read past the
           buffer *)
        match length_from_header ~off (Bytes.unsafe_to_string buffer) 0 with
        | len -> (kind, Some len)
        | exception Invalid_argument _ -> corrupted ~off "invalid length header"
        )

  (* Read at most [len], by checking that [(off, len)] don't go out of bounds of
     the suffix file. Return the number of bytes read. *)
  let io_read_at_most ~off ~len buffer dispatcher =
    let len =
      let open Int63.Syntax in
      let bytes_after_off = Dispatcher.end_offset dispatcher - off in
      if bytes_after_off < Int63.of_int len then Int63.to_int bytes_after_off
      else len
    in
    let _ = Dispatcher.read_exn dispatcher ~off ~len buffer in
    len

  let on_entry { data; key } stats iter_pack_entry missing_hash =
    [%log.debug "k = %a (off, len, kind) = %a" pp_key key pp_index_value data];
    match iter_pack_entry key data with
    | Ok () -> Option.map Fun.id missing_hash
    | Error `Inconsistent_entry ->
        Stats.duplicate_entry stats;
        Option.map Fun.id missing_hash
    | Error (`Missing_hash x) ->
        Stats.missing_hash stats;
        Some x

  let ingest_data_file_after_v3 ~initial_buffer_size ~max_entry_length ~progress
      dispatcher iter_pack_entry =
    let stats = Stats.empty () in
    let buffer = ref (Bytes.create initial_buffer_size) in
    (* The buffer grows geometrically, up to [limit] *)
    let grow ~limit len =
      let size = Bytes.length !buffer in
      if len > size then buffer := Bytes.create (max len (min (2 * size) limit))
    in
    (* [read ~off ~limit len] is the bytes at [off], at most [len] of them: the
       read stops at the end of a chunk or of a volume. *)
    let read ~off ~limit len =
      grow ~limit len;
      let len, _volume =
        read_or_corrupted ~off @@ fun () ->
        Dispatcher.read_range_exn dispatcher ~off
          ~min_len:(min len (Hash.hash_size + 1))
          ~max_len:len !buffer
      in
      (* The decoders read the bytes of the string: it is not used once the
         buffer changes *)
      if len = Bytes.length !buffer then Bytes.unsafe_to_string !buffer
      else Bytes.sub_string !buffer 0 len
    in
    (* An entry without length header is read in a window which grows until
       it can be decoded. The sizers of Repr do not read what they skip: an
       entry longer than the bytes read is read again in full. *)
    let rec decode_without_header ~off ~limit window =
      let bytes = read ~off ~limit window in
      let len = String.length bytes in
      match decode_entry_exn ~off ~buffer:bytes ~buffer_off:0 with
      | { data = _, entry_len, kind; _ } as entry ->
          check_entry_length ~off ~limit kind entry_len;
          if entry_len <= len then entry
          else if len < window then corrupted ~off "truncated entry"
          else decode_without_header ~off ~limit entry_len
      | exception Not_enough_buffer ->
          if len < window || window = limit then
            corrupted ~off "truncated entry"
          else decode_without_header ~off ~limit (min (2 * window) limit)
    in
    let on_entry missing_hash off =
      let limit =
        entry_limit ~max_entry_length ~off
          ~end_offset:(Dispatcher.end_offset dispatcher)
      in
      let { key; data } =
        match read_entry_header dispatcher ~off with
        | _, None ->
            decode_without_header ~off ~limit (min initial_buffer_size limit)
        | kind, Some len -> (
            check_entry_length ~off ~limit kind len;
            grow ~limit len;
            let _ =
              read_or_corrupted ~off @@ fun () ->
              Dispatcher.read_exn dispatcher ~off ~len !buffer
            in
            try
              decode_entry_exn ~off
                ~buffer:(Bytes.unsafe_to_string !buffer)
                ~buffer_off:0
            with Not_enough_buffer -> corrupted ~off "truncated entry")
      in
      let off', entry_len, kind = data in
      let entry_lenL = Int63.of_int entry_len in
      assert (off = off');
      Stats.add stats kind;
      progress entry_lenL;
      (entry_len, on_entry { key; data } stats iter_pack_entry missing_hash)
    in
    let rec traverse off missing_hash =
      match Dispatcher.next_valid_offset dispatcher ~off with
      | None -> missing_hash
      | Some off ->
          let len, missing_hash = on_entry missing_hash off in
          let after_off =
            let open Int63.Syntax in
            off + Int63.of_int len
          in
          traverse after_off missing_hash
    in
    let missing_hash = traverse Int63.zero None in
    (stats, missing_hash)

  let ingest_data_file_before_v3 ~initial_buffer_size ~max_entry_length
      ~progress ~total dispatcher iter_pack_entry =
    let buffer = ref (Bytes.create initial_buffer_size) in
    (* The number of bytes of data in the buffer. The bytes after them are
       zeros. *)
    let filled = ref 0 in
    let refill_buffer ~from =
      let buffer_len = Bytes.length !buffer in
      let len =
        read_or_corrupted ~off:from @@ fun () ->
        io_read_at_most ~off:from ~len:buffer_len !buffer dispatcher
      in
      Bytes.fill !buffer len (buffer_len - len) '\000';
      filled := len
    in
    let expand_and_refill_buffer ~from =
      let length = Bytes.length !buffer in
      (* All the data left is in the buffer *)
      if !filled < length then corrupted ~off:from "truncated entry"
      else if length >= max_entry_length then
        Fmt.failwith
          "Couldn't decode the value at offset %a in %d of buffer space. \
           Corrupted data file?"
          Int63.pp from length
      else (
        buffer := Bytes.create (min (2 * length) max_entry_length);
        refill_buffer ~from)
    in
    let stats = Stats.empty () in
    let rec loop_entries ~buffer_off off missing_hash =
      if off >= total then (stats, missing_hash)
      else
        let buffer_off, off, missing_hash =
          match
            (* Bytes.unsafe_to_string usage: possibly safe, depending on details of
               implementation of decode_entry_exn TODO either justify clearly that this is
               safe, or change to use safe Bytes.to_string *)
            decode_entry_exn ~off
              ~buffer:(Bytes.unsafe_to_string !buffer)
              ~buffer_off
          with
          | { key; data } ->
              let off', entry_len, kind = data in
              check_entry_length ~off
                ~limit:(entry_limit ~max_entry_length ~off ~end_offset:total)
                kind entry_len;
              let entry_lenL = Int63.of_int entry_len in
              assert (off = off');
              Stats.add stats kind;
              progress entry_lenL;
              let off = Int63.Syntax.(off + entry_lenL) in
              let missing_hash =
                on_entry { data; key } stats iter_pack_entry missing_hash
              in
              (buffer_off + entry_len, off, missing_hash)
          | exception Not_enough_buffer ->
              let () =
                if buffer_off > 0 then
                  (* Try again with the value at the start of the buffer. *)
                  refill_buffer ~from:off
                else
                  (* The entire buffer isn't enough to hold this value: expand it. *)
                  expand_and_refill_buffer ~from:off
              in
              (0, off, missing_hash)
        in
        loop_entries ~buffer_off off missing_hash
    in
    refill_buffer ~from:Int63.zero;
    loop_entries ~buffer_off:0 Int63.zero None

  let run_or_test ~initial_buffer_size mode config =
    let always =
      Conf.indexing_strategy config
      |> Irmin_pack.Indexing_strategy.is_minimal
      |> not
    in
    let iter_pack_entry, finalise, message =
      match mode with
      | `Reconstruct_index dest ->
          let open Index_reconstructor in
          let v = create ~dest config in
          (iter_pack_entry ~always v, finalise v, "Reconstructing index")
      | `Check_index ->
          let open Index_checker in
          let v = create config in
          (iter_pack_entry ~always v, finalise v, "Checking index")
      | `Check_and_fix_index ->
          let open Index_check_and_fix in
          let v = create config in
          (iter_pack_entry ~always v, finalise v, "Checking and fixing index")
    in
    let run_duration = Io.Clock.counter () in
    let fm = File_manager.open_ro config |> Errs.raise_if_error in
    let dispatcher = Dispatcher.v fm |> Errs.raise_if_error in
    let total = Dispatcher.end_offset dispatcher in
    let max_entry_length = Conf.max_entry_length config in
    let ingest_data progress =
      if File_manager.gc_allowed fm then
        ingest_data_file_after_v3 ~initial_buffer_size ~max_entry_length
          dispatcher iter_pack_entry ~progress
      else
        ingest_data_file_before_v3 ~initial_buffer_size ~max_entry_length ~total
          dispatcher iter_pack_entry ~progress
    in
    let stats, missing_hash =
      let bar =
        let open Progress.Line.Using_int63 in
        list
          [ const message; bytes; elapsed (); bar total; percentage_of total ]
      in
      Progress.(with_reporter bar) ingest_data
    in
    finalise ();
    File_manager.close fm |> Errs.raise_if_error;
    let run_duration = Io.Clock.count run_duration in
    let store_stats fmt =
      Fmt.pf fmt "Store statistics:@,  @[<v 0>%a@]" Stats.pp stats
    in
    match missing_hash with
    | None ->
        [%log.app
          "%a in %a. %t"
            Fmt.(styled `Green string)
            "Success" Mtime.Span.pp run_duration store_stats]
    | Some x ->
        let msg =
          match mode with
          | `Check_index -> "Detected missing entries"
          | `Check_and_fix_index ->
              "Detected missing entries and added them to index"
          | _ -> assert false
        in
        [%log.err
          "%a in %a.@,\
           First pack entry missing from index is the %d entry of the pack:@,\
          \  %a@,\
           %t"
            Fmt.(styled `Red string)
            msg Mtime.Span.pp run_duration x.idx_pack pp_binding x.binding
            store_stats]

  let run = run_or_test ~initial_buffer_size:1024
  let test = run_or_test ~initial_buffer_size:100
end
