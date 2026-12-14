(*
 * Copyright (c) 2013-2022 Thomas Gazagnaire <thomas@gazagnaire.org>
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

module Json = struct
  include Yojson.Safe
  include Yojson.Safe.Util
end

type concrete = Store.Tree.concrete

module Alcotest = struct
  include Alcotest

  let yojson = testable Json.pp Json.equal
end

(** Helpers for constructing data *)

(** Tree with a single child *)
let stree only_key only_child = `Tree [ (only_key, only_child) ]

(** Sequence of nested trees each with exactly one child *)
let strees : string list -> concrete -> concrete = List.fold_right stree

let contents v = `Contents (v, ())

let set_tree store tree =
  Store.Tree.of_concrete tree
  |> Store.set_tree_exn ~info:Store.Info.none store []

type test_case = Store.t -> unit Lwt.t

let test_get_contents_list : test_case =
 fun store ->
  let data = strees [ "a"; "b"; "c" ] (contents "data")
  and query =
    query
    @@ func "main"
    @@ func "tree"
    @@ func "get_contents"
         ~params:[ ("path", string "a/b/c") ]
         (list [ field "path"; field "__typename" ])
  in
  set_tree store data >>= fun () ->
  let+ (result : (string * Json.t) list) = exec query Json.to_assoc in
  Alcotest.(check (list (pair string yojson)))
    "Returned entry data is valid"
    [ ("path", `String "/a/b/c"); ("__typename", `String "Contents") ]
    result;
  ()

let test_list_contents_recursively : test_case =
 fun store ->
  let* () =
    Store.set_exn store [ "a"; "b"; "c" ] "data" ~info:Store.Info.none
  in
  let* () =
    Store.set_exn store [ "a"; "b"; "d" ] "data1" ~info:Store.Info.none
  in
  let q =
    query
    @@ func "main"
    @@ func "tree"
    @@ func "list_contents_recursively" (list [ field "path"; field "value" ])
  in
  let+ contents = exec q Json.to_list >|= List.map Json.to_assoc in
  Alcotest.(check (list (list (pair string yojson))))
    "Contents list matches"
    [
      [ ("path", `String "/a/b/c"); ("value", `String "data") ];
      [ ("path", `String "/a/b/d"); ("value", `String "data1") ];
    ]
    contents

let test_get_tree_list : test_case =
 fun store ->
  let data =
    strees [ "a"; "b"; "c" ]
      (`Tree
        [ ("leaf", contents "data1"); ("branch", stree "f" (contents "data2")) ])
  and query =
    query
    @@ func "main"
    @@ func "tree"
    @@ func "get_tree" ~params:[ ("path", string "a/b/c") ]
    @@ func "list" (list [ field "path"; field "__typename" ])
  in
  set_tree store data >>= fun () ->
  let+ path_data = exec query Json.(fun x -> to_list x |> List.map to_assoc) in
  Alcotest.(check (list (list (pair string yojson))))
    "Returned entry data is valid"
    [
      [ ("path", `String "/a/b/c/branch"); ("__typename", `String "Tree") ];
      [ ("path", `String "/a/b/c/leaf"); ("__typename", `String "Contents") ];
    ]
    path_data;
  ()

let test_get_last_modified : test_case =
 fun store ->
  let data = stree "a" (contents "data")
  and query =
    query
    @@ func "main"
    @@ func "last_modified"
         ~params:[ ("path", string "a"); ("n", int 1); ("depth", int 1) ]
    @@ func "tree"
    @@ func "get_contents"
         ~params:[ ("path", string "a") ]
         (list [ field "value"; field "__typename" ])
  in
  set_tree store data >>= fun () ->
  let+ result = exec query Json.(fun m -> to_list m |> List.map to_assoc) in
  Alcotest.(check (list (list (pair string yojson))))
    "Returned entry data is valid "
    [ [ ("value", `String "data"); ("__typename", `String "Contents") ] ]
    result;
  ()

let test_commit : test_case =
 fun _ ->
  let query0 =
    query @@ func "main" @@ func "head" (list [ field "hash"; field "key" ])
  in
  let* result = exec query0 Json.to_assoc in
  let hash = List.assoc "hash" result |> Json.to_string in
  let key = List.assoc "key" result |> Json.to_string in
  let query1 =
    query @@ func "commit_of_key" ~params:[ ("key", var "key") ] @@ field "hash"
  in
  let vars = [ ("key", `String key) ] in
  let+ hash' = exec ~vars query1 Json.to_string in
  Alcotest.(check string) "Hashes equal" hash hash'

let test_mutation : test_case =
 fun store ->
  let m =
    mutation
    @@ func "set" ~params:[ ("path", string "foo"); ("value", string "bar") ]
    @@ field "hash"
  in
  let* _hash = exec m Json.to_string in
  let q =
    query
    @@ func "main"
    @@ func "tree"
    @@ func "get_contents" ~params:[ ("path", string "foo") ]
    @@ field "value"
  in
  let* value = Store.get store [ "foo" ] in
  let+ result' = exec q Json.to_string in
  Alcotest.(check string) "Contents equal" "bar" result';
  Alcotest.(check string) "Contents equal stored value" "bar" value

let test_mutation_test_set_and_get : test_case =
 fun store ->
  (* {parents: [], allow_empty: false, retries: 1, message: "Hello", author: "Me"} *)
  let message = "A commit message" in
  let vars =
    [
      ( "info",
        `Assoc
          [
            ("parents", `List []);
            ("allow_empty", `Bool false);
            ("retries", `Int 1);
            ("message", `String message);
            ("author", `String "irmin-test-graphql");
          ] );
    ]
  in
  let m =
    mutation
    @@ func "test_set_and_get"
         ~params:
           [
             ("info", var "info");
             ("path", string "foo");
             ("test", string "bar");
             ("set", string "baz");
           ]
    @@ func "info"
    @@ field "message"
  in
  let* exec_message = exec ~vars m Json.to_string in
  let q =
    query
    @@ func "main"
    @@ func "tree"
    @@ func "get_contents" ~params:[ ("path", string "foo") ]
    @@ field "value"
  in
  let* value = Store.get store [ "foo" ] in
  let+ result' = exec q Json.to_string in
  Alcotest.(check string) "Contents equal" "baz" result';
  Alcotest.(check string) "Contents equal stored value" "baz" value;
  Alcotest.(check string) "Same commit message" message exec_message

let test_contents_hash : test_case =
 fun _store ->
  let v = "bar" in
  let m =
    query
    @@ func "contents_hash" ~params:[ ("value", string v) ]
    @@ field "hash"
  in
  let+ hash = exec m Json.to_string in
  let actual_hash =
    Store.Contents.hash v |> Irmin.Type.to_string Store.Hash.t
  in
  Alcotest.(check string) "Content hash equal" actual_hash hash

let test_update_tree : test_case =
 fun store ->
  let* commit = Store.Head.get store in
  let hash = Store.Commit.hash commit |> Irmin.Type.to_string Store.hash_t in
  let m =
    mutation
    @@ func "update_tree" ~params:[ ("path", string "/"); ("tree", raw "[]") ]
    @@ field "hash"
  in
  let* hash' = exec m Json.to_string in
  Alcotest.(check string) "Hashes equal" hash hash';
  let m =
    mutation
    @@ func "update_tree"
         ~params:
           [
             ("path", string "/");
             ("tree", raw {| [{path: "foo", value: "bar1"}] |});
           ]
    @@ field "hash"
  in
  let* hash' = exec m Json.to_string in
  if String.equal hash hash' then
    Alcotest.fail "Hashes should not be equal after update";
  let* contents = Store.get store [ "foo" ] in
  Alcotest.(check string) "Contents at foo" contents "bar1";
  let m =
    mutation
    @@ func "update_tree"
         ~params:[ ("path", string "/"); ("tree", raw {| [{path: "foo"}] |}) ]
    @@ field "hash"
  in
  let* () = exec m ignore in
  let+ contents = Store.find store [ "foo" ] in
  Alcotest.(check (option string)) "Contents empty after update" contents None

let test_remove : test_case =
 fun store ->
  let info () = Store.Info.v 0L in
  let path_param = string "test/remove" in
  let* () = Store.set_exn store [ "test"; "remove" ] "XXX" ~info in
  let m =
    mutation @@ func "remove" ~params:[ ("path", path_param) ] @@ field "hash"
  in
  let* () = exec m ignore in
  let q =
    query
    @@ func "main"
    @@ func "tree"
    @@ func "get_contents" ~params:[ ("path", path_param) ]
    @@ field "value"
  in
  let+ c = exec q Json.to_string_option in
  Alcotest.(check (option string)) "Contents have been removed" c None

let test_branch_list : test_case =
 fun store ->
  let repo = Store.repo store in
  let* head = Store.Head.get store in
  let* () = Store.Branch.set repo "A" head in
  let* () = Store.Branch.set repo "B" head in
  let q = query @@ func "branches" @@ list [ field "name" ] in
  let+ branches =
    exec q (fun x ->
        Json.to_list x |> List.map Json.to_assoc |> List.map List.hd)
  in
  let branches =
    List.sort
      (fun (_, a) (_, b) ->
        String.compare (Json.to_string a) (Json.to_string b))
      branches
  in
  Alcotest.(check (list (pair string yojson)))
    "Check branch list" branches
    [ ("name", `String "A"); ("name", `String "B"); ("name", `String "main") ]

let test_revert store =
  let* head = Store.Head.get store in
  let parents = Store.Commit.parents head in
  let parent = List.hd parents in
  let parent_s = Irmin.Type.to_string Store.hash_t parent in
  let q =
    mutation
    @@ func "revert" ~params:[ ("commit", string parent_s) ]
    @@ field "hash"
  in
  let* hash = exec q Json.to_string in
  Alcotest.(check string) "hash is parent hash" hash parent_s;
  let+ new_head = Store.Head.get store in
  let new_hash =
    Store.Commit.hash new_head |> Irmin.Type.to_string Store.hash_t
  in
  Alcotest.(check string) "parent is new head" parent_s new_hash

(** [check_mutation_error ~mutation query] sends [query] and checks that the
    GraphQL response reports an error for [mutation] and no result. *)
let check_mutation_error ~mutation query =
  let+ res = send_query (string_of_query query) in
  let body =
    match res with Ok body -> body | Error (`Msg e) -> Alcotest.fail e
  in
  let json = Json.from_string body in
  match Json.member "errors" json with
  | `Null -> Alcotest.failf "Expected an error, got: %s" body
  | errors ->
      let paths =
        Json.to_list errors
        |> List.map (fun e -> Json.member "path" e |> Json.to_list)
      in
      Alcotest.(check (list (list yojson)))
        "Error on the mutation"
        [ [ `String mutation ] ]
        paths;
      Alcotest.(check yojson)
        "No result" `Null
        (Json.member "data" json |> Json.member mutation)

(* Both branches change the same value, so merging one into the other
   conflicts: the mutation must report an error, not the current head. *)
let test_merge_with_branch_conflict store =
  let repo = Store.repo store in
  let info () = Store.Info.v 0L in
  let path = [ "merge"; "conflict" ] in
  let* into = Store.of_branch repo "merge-into" in
  let* () = Store.set_exn into path "base" ~info in
  let* from = Store.clone ~src:into ~dst:"merge-from" in
  let* () = Store.set_exn into path "into" ~info in
  let* () = Store.set_exn from path "from" ~info in
  let* head_before = Store.Head.get into in
  let m =
    mutation
    @@ func "merge_with_branch"
         ~params:
           [ ("branch", string "merge-into"); ("from", string "merge-from") ]
    @@ field "hash"
  in
  let* () = check_mutation_error ~mutation:"merge_with_branch" m in
  let* head_after = Store.Head.get into in
  let hash c = Store.Commit.hash c |> Irmin.Type.to_string Store.hash_t in
  Alcotest.(check string)
    "Head unchanged by the failed merge" (hash head_before) (hash head_after);
  let* () = Store.Branch.remove repo "merge-into" in
  Store.Branch.remove repo "merge-from"

let test_revert_unknown_commit _store =
  let unknown =
    Store.Contents.hash "not a commit" |> Irmin.Type.to_string Store.hash_t
  in
  let m =
    mutation
    @@ func "revert" ~params:[ ("commit", string unknown) ]
    @@ field "hash"
  in
  check_mutation_error ~mutation:"revert" m

let test_merge_with_branch_unknown_branch _store =
  let m =
    mutation
    @@ func "merge_with_branch"
         ~params:
           [
             ("branch", string "merge-into"); ("from", string "no-such-branch");
           ]
    @@ field "hash"
  in
  check_mutation_error ~mutation:"merge_with_branch" m

(** [contains ~sub s] is [true] if [sub] occurs in [s]. *)
let contains ~sub s =
  let n = String.length sub in
  let rec aux i =
    i + n <= String.length s && (String.sub s i n = sub || aux (i + 1))
  in
  aux 0

(** [check_invalid_branch_name ~arg query] sends [query] and checks that the
    server rejects its argument [arg] as an invalid [BranchName]. *)
let check_invalid_branch_name ~arg query =
  let+ res = send_query (string_of_query query) in
  match res with
  | Ok body -> Alcotest.failf "Expected an error, got: %s" body
  | Error (`Msg e) ->
      let expected = Printf.sprintf "Argument `%s` of type `BranchName`" arg in
      if not (contains ~sub:expected e) then
        Alcotest.failf "Expected an invalid branch name, got: %s" e

let test_invalid_branch_name _store =
  let bad = string "a b" in
  let m =
    mutation
    @@ func "set"
         ~params:
           [ ("branch", bad); ("path", string "a"); ("value", string "v") ]
    @@ field "hash"
  in
  let* () = check_invalid_branch_name ~arg:"branch" m in
  let q = query @@ func "branch" ~params:[ ("name", bad) ] @@ field "name" in
  check_invalid_branch_name ~arg:"name" q

(* A branch with no head has no commits, so [lcas] and [last_modified] return
   empty lists. *)
let test_branch_without_head store =
  let repo = Store.repo store in
  let* src = Store.of_branch repo "lcas-src" in
  let* () = Store.set_exn src [ "a" ] "v" ~info:Store.Info.none in
  let* head = Store.Head.get src in
  let* () = Store.Branch.remove repo "lcas-src" in
  let hash = Store.Commit.hash head |> Irmin.Type.to_string Store.hash_t in
  let q =
    query
    @@ func "branch" ~params:[ ("name", string "no-head") ]
    @@ list
         [
           func "lcas" ~params:[ ("commit", string hash) ] (field "hash");
           func "last_modified" ~params:[ ("path", string "a") ] (field "hash");
         ]
  in
  let+ result = exec q Json.to_assoc in
  Alcotest.(check (list (pair string yojson)))
    "Empty lists"
    [ ("lcas", `List []); ("last_modified", `List []) ]
    result

(* The [lcas] of the head of a branch and one of its ancestors is that
   ancestor. *)
let test_lcas_with_ancestor store =
  let repo = Store.repo store in
  let* t = Store.of_branch repo "lcas-head" in
  let* () = Store.set_exn t [ "a" ] "1" ~info:Store.Info.none in
  let* ancestor = Store.Head.get t in
  let* () = Store.set_exn t [ "a" ] "2" ~info:Store.Info.none in
  let hash = Store.Commit.hash ancestor |> Irmin.Type.to_string Store.hash_t in
  let q =
    query
    @@ func "branch" ~params:[ ("name", string "lcas-head") ]
    @@ func "lcas" ~params:[ ("commit", string hash) ]
    @@ field "hash"
  in
  let* lcas = exec q Json.(fun l -> to_list l |> List.map to_string) in
  Alcotest.(check (list string)) "The ancestor" [ hash ] lcas;
  Store.Branch.remove repo "lcas-head"

let suite store =
  let test_case : string -> test_case -> unit Alcotest_lwt.test_case =
   fun name f -> Alcotest_lwt.test_case name `Quick (fun _ () -> f store)
  in
  [
    ( "GRAPHQL",
      [
        test_case "get_contents-list" test_get_contents_list;
        test_case "list_contents_recursively" test_list_contents_recursively;
        test_case "get_tree-list" test_get_tree_list;
        test_case "get_last_modified" test_get_last_modified;
        test_case "commit" test_commit;
        test_case "contents_hash" test_contents_hash;
        test_case "mutation" test_mutation;
        test_case "mutation_test-set-and-get" test_mutation_test_set_and_get;
        test_case "update_tree" test_update_tree;
        test_case "remove" test_remove;
        test_case "branches" test_branch_list;
        test_case "revert" test_revert;
        test_case "merge_with_branch-conflict" test_merge_with_branch_conflict;
        test_case "revert-unknown-commit" test_revert_unknown_commit;
        test_case "merge_with_branch-unknown-branch"
          test_merge_with_branch_unknown_branch;
        test_case "invalid-branch-name" test_invalid_branch_name;
        test_case "branch-without-head" test_branch_without_head;
        test_case "lcas-with-ancestor" test_lcas_with_ancestor;
      ] );
  ]

let () =
  Random.self_init ();
  Logs.set_reporter (Logs_fmt.reporter ());
  Logs.set_level (Some Debug);
  let main =
    let* { event_loop; store } = spawn_graphql_server () in
    Lwt.pick [ event_loop; Alcotest_lwt.run "irmin-graphql" (suite store) ]
  in
  Lwt_main.run main
