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

module Rusage = Irmin_unix.Rusage

let check_counters (r : Rusage.t) =
  let non_negative name x =
    Alcotest.(check bool)
      (name ^ " is non-negative")
      true
      (Int64.compare x 0L >= 0)
  in
  Alcotest.(check bool) "utime is non-negative" true (r.utime >= 0.);
  Alcotest.(check bool) "stime is non-negative" true (r.stime >= 0.);
  non_negative "minflt" r.minflt;
  non_negative "majflt" r.majflt;
  non_negative "inblock" r.inblock;
  non_negative "oublock" r.oublock;
  non_negative "nvcsw" r.nvcsw;
  non_negative "nivcsw" r.nivcsw

let test_get () =
  let before = Rusage.get () in
  check_counters before;
  (* Use some CPU time and memory. *)
  let a = Array.init 1_100_000 (fun i -> float_of_int i) in
  ignore (Sys.opaque_identity (Array.fold_left ( +. ) 0. a));
  let after = Rusage.get () in
  check_counters after;
  Alcotest.(check bool)
    "CPU time does not decrease" true
    (after.utime +. after.stime >= before.utime +. before.stime);
  Alcotest.(check bool)
    "maxrss does not decrease" true
    (Int64.compare after.maxrss before.maxrss >= 0);
  (* [maxrss] is in kibibytes on Linux, the BSDs, macOS and Windows. The
     array alone takes 8_800_000 bytes, that is about 8_600 kibibytes, so
     [maxrss] is at least 8_000 kibibytes, and at least 8_000_000 if it were
     counted in bytes. The test process stays well below 8 GB. *)
  Alcotest.(check bool)
    "maxrss is in kibibytes" true
    (Int64.compare after.maxrss 8_000L >= 0
    && Int64.compare after.maxrss 8_000_000L < 0)

let suite = [ Alcotest.test_case "get" `Quick test_get ]
