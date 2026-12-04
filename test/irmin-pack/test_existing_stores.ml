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

let src = Logs.Src.create "tests.integrity_checks" ~doc:"Test integrity checks"

module Log = (val Logs.src_log src : Logs.LOG)

let config ?(readonly = false) ?(fresh = true)
    ?(indexing_strategy = Irmin_pack.Indexing_strategy.always) ?lower_root root
    =
  Irmin_pack.config ~readonly ~index_log_size:1000 ~indexing_strategy ~fresh
    ~lower_root root

let archive =
  [
    ("bar", [ ([ "a"; "d" ], "x"); ([ "a"; "b"; "c" ], "z") ]);
    ("foo", [ ([ "b" ], "y") ]);
  ]

let root_v1_archive, root_v1, tmp =
  let open Fpath in
  ( v "test" / "irmin-pack" / "data" / "version_1" |> to_string,
    v "_build" / "test_pack_version_1" |> to_string,
    v "_build" / "test_index_reconstruct" |> to_string )

module Test (S : Irmin.Generic_key.KV with type Schema.Contents.t = string) =
struct
  let check_commit repo commit bindings =
    commit |> S.Commit.key |> S.Commit.of_key repo >>= function
    | None ->
        Alcotest.failf "Commit `%a' is dangling in repo" S.Commit.pp_hash commit
    | Some commit ->
        let tree = S.Commit.tree commit in
        bindings
        |> Lwt_list.iter_s (fun (key, value) ->
               S.Tree.find tree key
               >|= Alcotest.(check (option string))
                     (Fmt.str "Expected binding [%a ↦ %s]"
                        Fmt.(Dump.list string)
                        key value)
                     (Some value))

  let check_repo repo structure =
    structure
    |> Lwt_list.iter_s @@ fun (branch, bindings) ->
       S.Branch.find repo branch >>= function
       | None -> Alcotest.failf "Couldn't find expected branch `%s'" branch
       | Some commit -> check_commit repo commit bindings

  let commit_of_string repo c =
    match Irmin.Type.of_string S.Hash.t c with
    | Ok x -> (
        let* commit = S.Commit.of_hash repo x in
        match commit with
        | None -> Alcotest.fail "could not find commit in store"
        | Some x -> Lwt.return x)
    | _ -> Alcotest.fail "could not read hash"

  let bin_string_of_string c =
    let s = ref "" in
    let f x = s := !s ^ x in
    let () =
      match Irmin.Type.of_string S.Hash.t c with
      | Ok x -> Irmin.Type.(unstage (encode_bin S.Hash.t)) x f
      | _ -> Alcotest.fail "could not read hash"
    in
    !s
end

module Small_conf = struct
  let entries = 2
  let stable_hash = 3
  let contents_length_header = Some `Varint
  let inode_child_order = `Hash_bits
  let forbid_empty_dir_persistence = false
end

module V1_maker = Irmin_pack_unix.Maker (Small_conf)
module V2_maker = Irmin_pack_unix.Maker (Conf)

module Schema_v2 = struct
  open Irmin
  module Metadata = Metadata.None
  module Contents = Contents.String_v2
  module Path = Path.String_list
  module Branch = Branch.String
  module Hash = Hash.SHA1
  module Node = Node.Generic_key.Make_v2 (Hash) (Path) (Metadata)
  module Commit = Commit.Generic_key.Make_v2 (Hash)
  module Info = Info.Default
end

module V1 () = V1_maker.Make (Schema_v2)
module V2 () = V2_maker.Make (Schema_v2)

module Test_store = struct
  module S = V2 ()
  include Test (S)
end

module Test_reconstruct = struct
  module S = V2 ()
  include Test (S)

  let setup_test_env () =
    setup_test_env ~root_archive:root_v1_archive ~root_local_build:root_v1;
    setup_test_env ~root_archive:root_v1_archive ~root_local_build:tmp

  let test_reconstruct () =
    let module Kind = Irmin_pack.Pack_value.Kind in
    setup_test_env ();
    let conf = config ~readonly:false ~fresh:false root_v1 in
    (* Open store in RW to migrate it to V3. *)
    let* repo = S.Repo.v conf in
    let* () = S.Repo.close repo in
    (* Test on a V3 store. *)
    S.test_traverse_pack_file (`Reconstruct_index `In_place) conf;
    let index_old =
      Index.v_exn ~fresh:false ~readonly:false ~log_size:500_000 tmp
    in
    let index_new =
      Index.v_exn ~fresh:false ~readonly:false ~log_size:500_000 root_v1
    in
    Index.iter
      (fun k (offset, length, kind) ->
        [%log.debug
          "index find k = %a (off, len, kind) = (%a, %d, %a)"
            (Irmin.Type.pp S.Hash.t) k Int63.pp offset length Kind.pp kind];
        match Index.find index_new k with
        | Some (offset', length', kind') ->
            Alcotest.(check int63) "check offset" offset offset';
            Alcotest.(check int) "check length" length length';
            Alcotest.(check_repr Kind.t) "check kind" kind kind'
        | None ->
            Alcotest.failf "expected to find hash %a" (Irmin.Type.pp S.Hash.t) k)
      index_old;
    Index.close_exn index_old;
    Index.close_exn index_new;
    [%log.app
      "Checking old bindings are still reachable post index reconstruction)"];
    let* r = S.Repo.v conf in
    check_repo r archive >>= fun () -> S.Repo.close r

  let test_gc_allowed () =
    setup_test_env ();
    let conf = config ~readonly:false ~fresh:false root_v1 in
    let* repo = S.Repo.v conf in
    let allowed = S.Gc.is_allowed repo in
    Alcotest.(check bool)
      "deleting gc not allowed on stores with V1 objects" allowed false;
    S.Repo.close repo

  (* [with_logs f] is the result of [f ()] with the warnings and the app
     messages that it logged, in order. They still reach the current
     reporter. *)
  let with_logs f =
    let logged = ref [] in
    let previous = Logs.reporter () in
    let report src level ~over k msgf =
      match level with
      | Logs.Warning | Logs.App ->
          msgf @@ fun ?header ?tags fmt ->
          Fmt.kstr
            (fun msg ->
              logged := (level, msg) :: !logged;
              previous.Logs.report src level ~over k (fun m ->
                  m ?header ?tags "%s" msg))
            fmt
      | _ -> previous.Logs.report src level ~over k msgf
    in
    Logs.set_reporter { Logs.report };
    Fun.protect
      ~finally:(fun () -> Logs.set_reporter previous)
      (fun () ->
        let result = f () in
        (result, List.rev !logged))

  let contains ~sub s =
    let n = String.length sub in
    let rec from i =
      i + n <= String.length s && (String.sub s i n = sub || from (i + 1))
    in
    from 0

  let about_lower_layer msg = contains ~sub:"lower layer" msg

  (* [check_index name conf] runs [`Check_index] on [conf], and returns the
     number of warnings about the lower layer and the final message. *)
  let check_index name conf =
    let (), logs =
      with_logs (fun () -> S.test_traverse_pack_file `Check_index conf)
    in
    let warnings =
      List.filter
        (fun (level, msg) -> level = Logs.Warning && about_lower_layer msg)
        logs
    in
    match
      List.rev logs |> List.find_opt (fun (level, _) -> level = Logs.App)
    with
    | Some (_, final) -> (List.length warnings, final)
    | None -> Alcotest.failf "%s: no final message" name

  (* The configurations that [irmin-fsck] builds (see [Checks]): they never set
     [lower_root]. *)
  let fsck_reconstruct_conf root =
    Irmin_pack.Conf.init ~readonly:false ~fresh:false ~no_migrate:true root

  let fsck_check_conf root =
    Irmin_pack.Conf.init ~readonly:true ~fresh:false ~no_migrate:true
      ~indexing_strategy:Irmin_pack.Indexing_strategy.minimal root

  (* The first opening of a store with a lower layer moves all its data to a
     volume of the lower layer: the suffix of its upper layer is then empty. *)
  let migrate_to_lower () =
    setup_test_env ();
    let conf =
      config ~readonly:false ~fresh:false
        ~indexing_strategy:Irmin_pack.Indexing_strategy.minimal
        ~lower_root:(Filename.concat root_v1 "lower")
        root_v1
    in
    let* repo = S.Repo.v conf in
    let+ () = S.Repo.close repo in
    conf

  (* [traverse_pack_file] must not read past the end of the empty suffix. It
     does not traverse the volumes of the lower layer: [`Check_index] warns
     about it and reports a partial check, also with the configuration of
     [irmin-fsck], which has no [lower_root]. *)
  let test_traverse_with_lower () =
    let* conf = migrate_to_lower () in
    let check name conf =
      let warnings, final = check_index name conf in
      Alcotest.(check int)
        (name ^ ": one warning about the lower layer")
        1 warnings;
      Alcotest.(check bool)
        (name ^ ": partial check reported")
        true
        (contains ~sub:"Partial check" final
        && not (contains ~sub:"Success" final))
    in
    check "irmin-fsck configuration" (fsck_check_conf root_v1);
    check "configuration with lower_root" conf;
    let* repo = S.Repo.v conf in
    check_repo repo archive >>= fun () -> S.Repo.close repo

  let index_bindings root =
    let index =
      Index.v_exn ~fresh:false ~readonly:true ~log_size:500_000 root
    in
    let bindings = ref [] in
    Index.iter
      (fun k (off, len, kind) ->
        let binding =
          Fmt.str "%a %a %d %a" (Irmin.Type.pp S.Hash.t) k Int63.pp off len
            Irmin_pack.Pack_value.Kind.pp kind
        in
        bindings := binding :: !bindings)
      index;
    Index.close_exn index;
    List.sort String.compare !bindings

  (* The modes that write the index refuse a store with lower volumes, before
     they touch the index: an in-place reconstruction would drop the entries
     of the lower layer. *)
  let test_refuse_with_lower () =
    let* conf = migrate_to_lower () in
    let before = index_bindings root_v1 in
    Alcotest.(check bool) "index not empty" true (before <> []);
    let check_refused name mode conf =
      match S.test_traverse_pack_file mode conf with
      | () -> Alcotest.failf "%s: expected a refusal" name
      | exception Failure msg ->
          Alcotest.(check bool)
            (name ^ ": error about the lower layer")
            true (about_lower_layer msg)
    in
    check_refused "reconstruct-index" (`Reconstruct_index `In_place)
      (fsck_reconstruct_conf root_v1);
    let output = Filename.concat tmp "reconstructed_index" in
    check_refused "reconstruct-index with an output"
      (`Reconstruct_index (`Output output))
      (fsck_reconstruct_conf root_v1);
    Alcotest.(check bool) "no output index" false (Sys.file_exists output);
    check_refused "integrity-check-index --auto-repair" `Check_and_fix_index
      (fsck_check_conf root_v1);
    Alcotest.(check (list string))
      "index unchanged" before (index_bindings root_v1);
    let* repo = S.Repo.v conf in
    let* () = check_repo repo archive in
    (* The commits that live in the lower layer are found by hash through the
       index. *)
    let* bar = S.Branch.get repo "bar" in
    let* found = S.Commit.of_hash repo (S.Commit.hash bar) in
    Alcotest.(check bool) "commit found by hash" true (Option.is_some found);
    S.Repo.close repo

  (* No warning and an unqualified success on a store without lower volumes. *)
  let test_traverse_without_volumes () =
    setup_test_env ();
    (* Open the store in RW to migrate it to V3. *)
    let* repo = S.Repo.v (config ~readonly:false ~fresh:false root_v1) in
    let+ () = S.Repo.close repo in
    let warnings, final =
      check_index "irmin-fsck configuration" (fsck_check_conf root_v1)
    in
    Alcotest.(check int) "no warning about the lower layer" 0 warnings;
    Alcotest.(check bool)
      "success reported" true
      (contains ~sub:"Success" final && not (about_lower_layer final))

  (* An in-place reconstruction still repairs a corrupted index: the number of
     lower volumes is read before the index is opened. *)
  let test_reconstruct_corrupted_index () =
    setup_test_env ();
    let conf = config ~readonly:false ~fresh:false root_v1 in
    (* Open the store in RW to migrate it to V3. *)
    let* repo = S.Repo.v conf in
    let* () = S.Repo.close repo in
    let log = Filename.concat (Filename.concat root_v1 "index") "log" in
    (* Overwrite the version in the header of the log of the index. *)
    Out_channel.with_open_gen [ Open_wronly; Open_binary ] 0 log (fun oc ->
        Out_channel.seek oc 8L;
        Out_channel.output_string oc "garbage!");
    S.test_traverse_pack_file (`Reconstruct_index `In_place)
      (fsck_reconstruct_conf root_v1);
    let* repo = S.Repo.v conf in
    let* () = check_repo repo archive in
    let* bar = S.Branch.get repo "bar" in
    let* found = S.Commit.of_hash repo (S.Commit.hash bar) in
    Alcotest.(check bool) "commit found by hash" true (Option.is_some found);
    S.Repo.close repo
end

module Test_corrupted_stores = struct
  let root_archive, root =
    let open Fpath in
    ( v "test" / "irmin-pack" / "data" / "corrupted" |> to_string,
      v "_build" / "test_integrity" |> to_string )

  let setup_env () = setup_test_env ~root_archive ~root_local_build:root

  module S = V2 ()
  include Test (S)

  let test () =
    setup_env ();
    let* rw = S.Repo.v (config ~fresh:false root) in
    [%log.app
      "integrity check on a store where 3 entries are missing from pack"];
    let* result = S.integrity_check ~auto_repair:false rw in
    (match result with
    | Ok `No_error -> Alcotest.fail "Store is corrupted, the check should fail"
    | Error (`Corrupted 3) -> ()
    | _ -> Alcotest.fail "With auto_repair:false should not match");
    let* result = S.integrity_check ~auto_repair:true rw in
    (match result with
    | Ok (`Fixed 3) -> ()
    | _ -> Alcotest.fail "Integrity check should repair the store");
    let* result = S.integrity_check ~auto_repair:false rw in
    (match result with
    | Ok `No_error -> ()
    | _ -> Alcotest.fail "Store is repaired, should return Ok");
    S.Repo.close rw

  let root_archive, root_local_build =
    let open Fpath in
    ( v "test" / "irmin-pack" / "data" / "version_3_minimal" |> to_string,
      v "_build" / "test_corrupt_minimal" |> to_string )

  let setup_env () = setup_test_env ~root_archive ~root_local_build

  module IO = Irmin_pack_unix.Io.Unix

  let write_corrupted_data_to_suffix () =
    let path = Filename.concat root_local_build "store.0.suffix" in
    let io = IO.open_ ~path ~readonly:false |> Result.get_ok in
    let corrupted_node_hash =
      (* the correct hash starts with '9', modified it to have an incorrect hash
         on disk. *)
      "1b120e5019dcc6cd90b4d9c9826c9ebbebdc0023"
    in
    let s = bin_string_of_string corrupted_node_hash in
    let len = String.length s in
    assert (len = 20);
    IO.write_exn io ~off:(Int63.of_int 54) ~len s;
    IO.close io |> Result.get_ok

  let test_minimal () =
    setup_env ();
    [%log.app "integrity check on a good minimal store"];
    let config =
      config ~fresh:false
        ~indexing_strategy:Irmin_pack.Indexing_strategy.minimal root_local_build
    in
    let* rw = S.Repo.v config in

    let* commit =
      commit_of_string rw "22e159de13b427226e5901defd17f0c14e744205"
    in
    let* result = S.integrity_check ~heads:[ commit ] ~auto_repair:false rw in
    let () =
      match result with
      | Ok `No_error -> ()
      | Error (`Cannot_fix err) -> Alcotest.failf "Store is corrupted %s" err
      | _ -> Alcotest.fail "Unexpected result of integrity_check"
    in
    let* () = S.Repo.close rw in
    [%log.app "integrity check on a corrupted minimal store"];
    write_corrupted_data_to_suffix ();
    let* rw = S.Repo.v config in
    let* result = S.integrity_check ~heads:[ commit ] ~auto_repair:false rw in
    let () =
      match result with
      | Ok `No_error -> Alcotest.fail "Store is corrupted, check should fail"
      | Error (`Cannot_fix err) ->
          let err = String.sub err 0 33 in
          Alcotest.(check string)
            "corrupted store" "Inconsistencies found: Wrong_hash" err
      | _ -> Alcotest.fail "Unexpected result of integrity_check"
    in

    let* () = S.Repo.close rw in
    Lwt.return_unit
end

module Test_corrupted_inode = struct
  let root_archive, root =
    let open Fpath in
    ( v "test" / "irmin-pack" / "data" / "corrupted_inode" |> to_string,
      v "_build" / "test_integrity_inode" |> to_string )

  let setup_test_env () = setup_test_env ~root_archive ~root_local_build:root

  module S = V1 ()
  include Test (S)

  let test () =
    setup_test_env ();
    let* rw = S.Repo.v (config ~fresh:false root) in
    [%log.app "integrity check of inodes on a store with one corrupted inode"];
    let c2 = "8d89b97726d9fb650d088cb7e21b78d84d132c6e" in
    let* c2 = commit_of_string rw c2 in
    let* result = S.integrity_check_inodes ~heads:[ c2 ] rw in
    (match result with
    | Ok _ ->
        Alcotest.failf
          "Store is corrupted for second commit, the check should fail"
    | Error _ -> ());
    let c1 = "1b1e259ca4e7bb8dc32c73ade93d8181c29cebe6" in
    let* c1 = commit_of_string rw c1 in
    let* result = S.integrity_check_inodes ~heads:[ c1 ] rw in
    (match result with
    | Error _ ->
        Alcotest.fail
          "Store is not corrupted for first commit, the check should not fail."
    | Ok _ -> ());
    S.Repo.close rw
end

module Test_traverse_gced = struct
  let root_archive, root_local_build =
    let open Fpath in
    ( v "test" / "irmin-pack" / "data" / "version_3_minimal" |> to_string,
      v "_build" / "test_reconstruct" |> to_string )

  let setup_test_env () = setup_test_env ~root_archive ~root_local_build

  module S = V2 ()
  include Test (S)

  let commit_and_gc conf =
    let* repo = S.Repo.v conf in
    let* commit =
      commit_of_string repo "22e159de13b427226e5901defd17f0c14e744205"
    in
    let tree = S.Commit.tree commit in
    let* tree = S.Tree.add tree [ "abba"; "baba" ] "x" in
    let* commit = S.Commit.v repo ~info:S.Info.empty ~parents:[] tree in
    let commit_key = S.Commit.key commit in
    let* _launched = S.Gc.start_exn ~unlink:false repo commit_key in
    let* result = S.Gc.finalise_exn ~wait:true repo in
    let* () =
      match result with
      | `Running -> Alcotest.fail "expected finalised gc"
      (* consider `Idle as success because gc can finalise during commit as well *)
      | `Idle | `Finalised _ -> Lwt.return_unit
    in
    S.Repo.close repo

  let test_traverse_pack () =
    let module Kind = Irmin_pack.Pack_value.Kind in
    setup_test_env ();
    let conf =
      config ~readonly:false ~fresh:false
        ~indexing_strategy:Irmin_pack.Indexing_strategy.minimal root_local_build
    in
    let* () = commit_and_gc conf in
    S.test_traverse_pack_file `Check_index conf;
    Lwt.return_unit
end

let tests =
  [
    Alcotest_lwt.test_case "Test index reconstruction" `Quick (fun _switch ->
        Test_reconstruct.test_reconstruct);
    Alcotest_lwt.test_case "Test traversal of a store with a lower layer" `Quick
      (fun _switch -> Test_reconstruct.test_traverse_with_lower);
    Alcotest_lwt.test_case "Test index rewrite refused with lower volumes"
      `Quick (fun _switch -> Test_reconstruct.test_refuse_with_lower);
    Alcotest_lwt.test_case "Test traversal of a store without lower volumes"
      `Quick (fun _switch -> Test_reconstruct.test_traverse_without_volumes);
    Alcotest_lwt.test_case "Test in-place reconstruction of a corrupted index"
      `Quick (fun _switch -> Test_reconstruct.test_reconstruct_corrupted_index);
    Alcotest_lwt.test_case "Test gc not allowed" `Quick (fun _switch ->
        Test_reconstruct.test_gc_allowed);
    Alcotest_lwt.test_case "Test integrity check" `Quick (fun _switch ->
        Test_corrupted_stores.test);
    Alcotest_lwt.test_case "Test integrity check minimal stores" `Quick
      (fun _switch -> Test_corrupted_stores.test_minimal);
    Alcotest_lwt.test_case "Test integrity check for inodes" `Quick
      (fun _switch -> Test_corrupted_inode.test);
    Alcotest_lwt.test_case "Test traverse pack on gced store" `Quick
      (fun _switch -> Test_traverse_gced.test_traverse_pack);
  ]
