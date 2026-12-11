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
include module type of Irmin_pack.Atomic_write

(** A store of branches in a file. The lengths read from the file are checked: a
    corrupted entry raises [Decoding_error] when a writer opens the file, and
    when branches are read.

    A branch name is at most 64 KiB long: [set] and [test_and_set] raise
    [Invalid_argument] for a longer name, before writing anything, and a longer
    key length read from the file is a corrupted one.

    A read-only store stops before an entry which goes beyond the end of the
    file, like an entry being written, and reads it once it is complete. The
    branches after it are not read until then: if the entry is corrupted, they
    stay hidden, also from the read-only checks of [irmin-fsck]. A warning is
    logged once for each such entry. *)
module Make_persistent (Io : Io_intf.S) (K : Irmin.Type.S) (V : Value.S) :
  Persistent with type key = K.t and type value = V.t
