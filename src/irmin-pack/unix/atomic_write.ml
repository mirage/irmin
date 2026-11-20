open Import
include Irmin_pack.Atomic_write

module Table (K : Irmin.Type.S) = Hashtbl.Make (struct
  type t = K.t [@@deriving irmin ~short_hash ~equal]

  let hash = short_hash ?seed:None
end)

module Make_persistent (Io : Io.S) (K : Irmin.Type.S) (V : Value.S) = struct
  module Tbl = Table (K)
  module W = Irmin.Backend.Watch.Make (K) (V)
  module Io_errors = Io_errors.Make (Io)

  type key = K.t [@@deriving irmin ~pp ~to_bin_string ~of_bin_string]
  type value = V.t [@@deriving irmin ~equal ~decode_bin ~of_bin_string]
  type watch = W.watch

  type t = {
    index : int63 Tbl.t;
    cache : V.t Tbl.t;
    block : Io.t;
    mutable block_size : int63;
    mutable reported : int63 option;
        (* The offset of the last entry reported beyond the end of the file *)
    w : W.t;
  }

  let dead_header_size = 16
  let decode_bin = Irmin.Type.(unstage (decode_bin int32))
  let length_size = 4

  (* The limit of the length of a branch name. A larger key length read from
     the file comes from a corrupted file: it is refused before a buffer of
     that size is allocated, even when the file is that large, which costs
     nothing for a sparse file. *)
  let max_key_size = 65_536

  let read_length32 ~file_pos block =
    let buf = Bytes.create length_size in
    Io.read_exn block ~off:!file_pos ~len:length_size buf;
    (file_pos := Int63.Syntax.(!file_pos + Int63.of_int length_size));
    let pos_ref = ref 0 in
    let v = decode_bin (Bytes.unsafe_to_string buf) pos_ref in
    assert (!pos_ref = length_size);
    Int32.to_int v

  let entry = Irmin.Type.(pair (string_of `Int32) V.t)
  let entry_to_bin_string = Irmin.Type.(unstage (to_bin_string entry))
  let block_size block = Io_errors.raise_if_error (Io.read_size block)

  let set_entry t ?off k v =
    let k = key_to_bin_string k in
    let buf = entry_to_bin_string (k, v) in
    let len = String.length buf in
    let off = match off with None -> block_size t.block | Some off -> off in
    Io.write_exn t.block ~off ~len buf

  let value_encoded_size =
    match Irmin.Type.Size.of_value V.t with
    | Repr.Size.Static n -> n
    | Dynamic _ | Unknown ->
        failwith
          "Irmin_pack.Atomic_write: supplied value type must have a \
           fixed-width binary encoding"

  (* Read the entries from [t.block_size] to [to_]. [t.block_size] moves to
     the end of each complete entry, so that a next refill starts after the
     entries read before an error. A truncated entry at the end may be in the
     middle of its write: it is read later. A corrupted length which goes
     beyond the end of the file cannot be told apart from it: the next entries
     are not read. The lengths come from the file: they are checked before
     use, and a key length above [max_key_size] is an error. *)
  let refill t ~to_ =
    let decoding_error () = Io_errors.raise_error `Decoding_error in
    let file_pos = ref t.block_size in
    let remaining () = Int63.to_int Int63.Syntax.(to_ - !file_pos) in
    let rec aux () =
      let start = !file_pos in
      if remaining () < length_size then ()
      else
        let key_encoded_size = read_length32 ~file_pos t.block in
        if key_encoded_size < 0 || key_encoded_size > max_key_size then (
          [%log.err
            "[branches] %s: invalid key length %d at offset %a"
              (Io.path t.block) key_encoded_size Int63.pp start];
          decoding_error ())
        else if key_encoded_size > remaining () - value_encoded_size then (
          if
            (* Each read-only [find] comes back to this entry: it is reported
               once *)
            not (Option.equal Int63.equal t.reported (Some start))
          then (
            t.reported <- Some start;
            [%log.warn
              "[branches] %s: entry beyond the end of the file at offset %a, \
               not read yet"
              (Io.path t.block) Int63.pp start]))
        else
          let buf_size = key_encoded_size + value_encoded_size in
          let buf =
            let buf = Bytes.create buf_size in
            Io.read_exn t.block ~off:!file_pos ~len:buf_size buf;
            let open Int63.Syntax in
            file_pos := !file_pos + Int63.of_int buf_size;
            Bytes.unsafe_to_string buf
          in
          let key =
            match String.sub buf 0 key_encoded_size |> key_of_bin_string with
            | Ok k -> k
            | Error (`Msg e) ->
                [%log.err "[branches] cannot decode a key: %s" e];
                decoding_error ()
          in
          let value =
            let pos_ref = ref key_encoded_size in
            let v = decode_bin_value buf pos_ref in
            if !pos_ref <> buf_size then decoding_error ();
            v
          in
          if not (equal_value value V.null) then Tbl.add t.cache key value;
          Tbl.add t.index key start;
          t.block_size <- !file_pos;
          (aux [@tailcall]) ()
    in
    aux ()

  let sync_offset t =
    let size = block_size t.block in
    if size > t.block_size then refill t ~to_:size

  let unsafe_find t k =
    [%log.debug "[branches] find %a" pp_key k];
    if Io.readonly t.block then sync_offset t;
    try Some (Tbl.find t.cache k) with Not_found -> None

  let find t k = Lwt.return (unsafe_find t k)

  let unsafe_mem t k =
    [%log.debug "[branches] mem %a" pp_key k];
    try Tbl.mem t.cache k with Not_found -> false

  let mem t v = Lwt.return (unsafe_mem t v)

  let unsafe_remove t k =
    Tbl.remove t.cache k;
    try
      let off = Tbl.find t.index k in
      set_entry t ~off k V.null
    with Not_found -> ()

  let remove t k =
    [%log.debug "[branches] remove %a" pp_key k];
    unsafe_remove t k;
    W.notify t.w k None

  let watches = W.v ()

  let v ?(fresh = false) ?(readonly = false) file =
    let block =
      if
        (not readonly)
        && (fresh || Io.classify_path file = `No_such_file_or_directory)
      then (
        let io =
          Io_errors.raise_if_error (Io.create ~path:file ~overwrite:true)
        in
        Io.write_exn io ~off:Int63.zero ~len:dead_header_size
          (String.make dead_header_size '\000');
        io)
      else Io_errors.raise_if_error (Io.open_ ~path:file ~readonly)
    in
    let cache = Tbl.create 997 in
    let index = Tbl.create 997 in
    let size = block_size block in
    let block_size = Int63.of_int dead_header_size in
    let t = { cache; index; block; block_size; reported = None; w = watches } in
    let check () =
      refill t ~to_:size;
      (* A writer appends after the end of the file: it cannot leave a
         truncated entry, from a crash, before the next ones *)
      if t.block_size <> size && not readonly then (
        if size < Int63.of_int dead_header_size then
          [%log.err
            "[branches] %s: file of %a bytes, shorter than its header" file
              Int63.pp size]
        else
          [%log.err
            "[branches] %s: truncated or corrupted entry at offset %a. \
             Truncating the file at this offset removes this entry and the \
             next ones."
            file Int63.pp t.block_size];
        Io_errors.raise_error `Decoding_error)
    in
    match check () with
    | () -> Lwt.return t
    | exception e ->
        let bt = Printexc.get_raw_backtrace () in
        Io_errors.log_if_error "closing the branch store" (Io.close block);
        Printexc.raise_with_backtrace e bt

  let clear _ = Fmt.failwith "Unsupported operation"

  (* A name longer than [max_key_size] is refused when it is written, as it
     would be when it is read. *)
  let check_key k =
    let size = String.length (key_to_bin_string k) in
    if size > max_key_size then
      Fmt.invalid_arg
        "Irmin_pack_unix.Atomic_write: a branch name of %d bytes is longer \
         than the limit of %d bytes"
        size max_key_size

  let unsafe_set t k v =
    try
      let off = Tbl.find t.index k in
      Tbl.replace t.cache k v;
      set_entry t ~off k v
    with Not_found ->
      let offset = block_size t.block in
      set_entry t k v;
      Tbl.add t.cache k v;
      Tbl.add t.index k offset

  let set t k v =
    [%log.debug "[branches %s] set %a" (Io.path t.block) pp_key k];
    check_key k;
    unsafe_set t k v;
    W.notify t.w k (Some v)

  let equal_v_opt = Irmin.Type.(unstage (equal (option V.t)))

  let unsafe_test_and_set t k ~test ~set =
    let v = try Some (Tbl.find t.cache k) with Not_found -> None in
    if not (equal_v_opt v test) then Lwt.return_false
    else
      let return () = Lwt.return_true in
      match set with
      | None -> unsafe_remove t k |> return
      | Some v -> unsafe_set t k v |> return

  let test_and_set t k ~test ~set =
    [%log.debug "[branches] test-and-set %a" pp_key k];
    check_key k;
    unsafe_test_and_set t k ~test ~set >>= function
    | true -> W.notify t.w k set >|= fun () -> true
    | false -> Lwt.return_false

  let list t =
    [%log.debug "[branches] list"];
    let keys = Tbl.fold (fun k _ acc -> k :: acc) t.cache [] in
    Lwt.return keys

  let watch_key t = W.watch_key t.w
  let watch t = W.watch t.w
  let unwatch t = W.unwatch t.w

  let unsafe_close t =
    Tbl.reset t.index;
    Tbl.reset t.cache;
    Io_errors.raise_if_error (Io.close t.block);
    W.clear t.w

  let close t = unsafe_close t
  let flush _t = ()
end
