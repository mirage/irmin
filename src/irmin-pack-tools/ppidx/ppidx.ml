module Sha256 = Irmin.Hash.SHA256
module Blake2B = Irmin_tezos.Schema.Hash

module type Type = Irmin_pack_unix.Index.S

type store = Tezos | Irmin

type t = { hash : string; off : Optint.Int63.t; len : int; kind : string }
[@@deriving irmin]

let error fmt = Fmt.kstr (fun msg -> Fmt.epr "irmin-ppidx: %s@." msg) fmt

(* The index library reads past the end of a file which is shorter than its
   header says, and checks what it reads with assertions. So the size of each
   file is checked first. A file of the index starts with four words: the
   length of the entries, the version, the generation and the length of the
   fan, which comes after these words and before the entries. A file shorter
   than these words is being created: the library ignores it in read-only
   mode (index 1.6 stops on an assertion for some of these sizes). *)
let check_index_file ~entry_size path =
  let header_size = 4 * 8 in
  let read_header ic =
    let size = in_channel_length ic in
    if size < header_size then None
    else Some (size, really_input_string ic header_size)
  in
  if not (Sys.file_exists path) then Ok ()
  else
    match
      let ic = open_in_bin path in
      Fun.protect (fun () -> read_header ic) ~finally:(fun () -> close_in ic)
    with
    | exception Sys_error msg -> Error msg
    | exception End_of_file ->
        (* The file was truncated after its size was read. *)
        Fmt.error "%s is truncated" path
    | None -> Ok ()
    | Some (size, header) ->
        let length = String.get_int64_be header 0 in
        let fan_size = String.get_int64_be header 24 in
        let available = Int64.of_int (size - header_size) in
        if
          length < 0L
          || fan_size < 0L
          || Int64.rem length (Int64.of_int entry_size) <> 0L
        then Fmt.error "%s has a header which is not valid" path
        else if fan_size > available || length > Int64.sub available fan_size
        then Fmt.error "%s is truncated" path
        else Ok ()

let main store_type root_folder =
  let module Index =
    (val match store_type with
         | Irmin -> (module Irmin_pack_unix.Index.Make (Sha256) : Type)
         | Tezos -> (module Irmin_pack_unix.Index.Make (Blake2B) : Type))
  in
  let dump_json k v =
    let hash = Irmin.Type.to_string Index.Key.t k in
    let off, len, kind = v in
    let kind = Fmt.str "%a" Irmin_pack.Pack_value.Kind.pp kind in
    let a = { hash; off; len; kind } in
    Fmt.pr "%a@." (Irmin.Type.pp_json t) a
  in
  (* An entry is a key, an offset, a length and a kind, as in
     [Irmin_pack_unix.Pack_index]. *)
  let entry_size = Index.Key.encoded_size + 8 + 4 + 1 in
  let rec check_files = function
    | [] -> Ok ()
    | name :: names -> (
        match
          check_index_file ~entry_size
            Filename.(concat (concat root_folder "index") name)
        with
        | Ok () -> check_files names
        | Error _ as e -> e)
  in
  match check_files [ "data"; "log"; "log_async" ] with
  | Error msg ->
      error "%s" msg;
      1
  | Ok () -> (
      (* The binary decoders of the entries raise [Invalid_argument] or
         [Failure] on bytes which are not valid. *)
      match
        Index.v ~readonly:true ~log_size:500_000 root_folder
        |> Result.map (Index.iter dump_json)
      with
      | Ok () -> 0
      | Error (`Index_failure msg) ->
          error "%s" msg;
          1
      | Error (`Io_misc e) ->
          error "%a" (Irmin.Type.pp Index.Io.misc_error_t) e;
          1
      | exception (Invalid_argument msg | Failure msg) ->
          error "the index cannot be decoded (%s)" msg;
          1
      | exception (Assert_failure _ as exn) ->
          (* The index library also checks the files with assertions. The
             check of the sizes above rules out most of them. *)
          error "the index cannot be decoded (%s)" (Printexc.to_string exn);
          1)

(** Cmdliner **)

open Cmdliner

let store_type =
  Arg.(
    required
    & pos 0 (some (enum [ ("Tezos", Tezos); ("Irmin", Irmin) ])) None
    & info [] ~docv:"store type" ~doc:"the type of store, either Irmin or Tezos")

let root_folder =
  Arg.(
    required
    & pos 1 (some string) None
    & info [] ~docv:"root_folder" ~doc:"the path to the store")

let main_cmd =
  let doc = "a json printer for the informations stored in the index folder" in
  let info = Cmd.info "irmin-ppidx" ~doc in
  Cmd.v info Term.(const main $ store_type $ root_folder)

let () = exit (Cmd.eval' ~catch:false main_cmd)
