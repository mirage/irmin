(*
 * Copyright (c) 2019-2022 Zach Shipko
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

(** Resource usage of the current process.

    This is a portable subset of [getrusage(2)]. On Windows, the times come from
    [GetProcessTimes], [maxrss] and [minflt] come from [GetProcessMemoryInfo],
    and the other counters are always [0]. *)

type t = {
  utime : float;  (** User CPU time, in seconds. *)
  stime : float;  (** System CPU time, in seconds. *)
  maxrss : int64;
      (** Maximum resident set size, in kibibytes on Linux, the BSDs, macOS and
          Windows. *)
  minflt : int64;
      (** Page faults serviced without I/O. On Windows, all the page faults. *)
  majflt : int64;  (** Page faults serviced with I/O. *)
  inblock : int64;  (** Block input operations. *)
  oublock : int64;  (** Block output operations. *)
  nvcsw : int64;  (** Voluntary context switches. *)
  nivcsw : int64;  (** Involuntary context switches. *)
}

val get : unit -> t
(** [get ()] is the resource usage of the current process.

    @raise Failure if the system does not report it. *)
