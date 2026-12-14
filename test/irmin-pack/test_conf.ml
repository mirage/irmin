(*
 * Copyright (c) 2026 Tarides <contact@tarides.com>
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

let refused msg f =
  match f () with
  | _ -> Alcotest.failf "%s: no exception" msg
  | exception Invalid_argument _ -> ()

(* The limit on the length of the entries must be positive, and fit in the
   index. *)
let test_max_entry_length ~fs () =
  Eio.Switch.run @@ fun sw ->
  let init max_entry_length =
    Irmin_pack.Conf.init ~sw ~fs ~max_entry_length Eio.Path.(fs / "root")
  in
  (* On a 32-bit platform, [int] cannot hold [Int32.max_int] *)
  let largest =
    Int64.(to_int (min (of_int Stdlib.max_int) (of_int32 Int32.max_int)))
  in
  refused "zero" (fun () -> init 0);
  refused "negative" (fun () -> init (-1));
  if largest < max_int then
    refused "longer than the index can hold" (fun () -> init (largest + 1));
  let config = init largest in
  Alcotest.(check int)
    "largest" largest
    (Irmin_pack.Conf.max_entry_length config);
  (* A value set without [init] is checked when it is read *)
  let config =
    Irmin.Backend.Conf.add config Irmin_pack.Conf.Key.max_entry_length 0
  in
  refused "set without init" (fun () -> Irmin_pack.Conf.max_entry_length config)

let tests ~fs =
  [ Alcotest.test_case "max entry length" `Quick (test_max_entry_length ~fs) ]
