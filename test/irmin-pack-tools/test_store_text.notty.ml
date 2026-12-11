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

(* The images of the strings read from the store are built without a
   terminal: notty only raises on the strings it is given. *)

let render image =
  let buf = Buffer.create 64 in
  Notty.Render.to_buffer buf Notty.Cap.dumb (0, 0)
    (Notty.I.width image, Notty.I.height image)
    image;
  Buffer.contents buf

let test_commit_info () =
  let image =
    Store_text.commit_info ~attr:Notty.A.empty ~author:"J\xc3\xa9r\xc3\xb4me\n"
      ~message:"\xff\xc2\x9b\\" ~date:"today"
  in
  Alcotest.(check string)
    "commit info"
    "Author:  J\xc3\xa9r\xc3\xb4me\\n\n\
     Message: \\255\\u{9b}\\\\\n\
     Date:    today"
    (render image)

let test_utf_8 () =
  let s = "J\xc3\xa9r\xc3\xb4me \xe2\x9c\x93 \xe6\x97\xa5\xe6\x9c\xac" in
  Alcotest.(check string) "kept" s (Store_text.escaped s)

let test_every_byte () =
  for i = 0 to 255 do
    let s = String.make 1 (Char.chr i) in
    ignore (Notty.I.string Notty.A.empty (Store_text.escaped s))
  done

let test_every_char () =
  let buf = Buffer.create 4 in
  for i = 0 to 0xffff do
    if Uchar.is_valid i then (
      Buffer.clear buf;
      Uutf.Buffer.add_utf_8 buf (Uchar.of_int i);
      ignore
        (Notty.I.string Notty.A.empty
           (Store_text.escaped (Buffer.contents buf))))
  done

let () =
  Alcotest.run "store_text"
    [
      ( "store_text",
        [
          Alcotest.test_case "Commit info" `Quick test_commit_info;
          Alcotest.test_case "Valid UTF-8" `Quick test_utf_8;
          Alcotest.test_case "Every byte" `Quick test_every_byte;
          Alcotest.test_case "Every character" `Quick test_every_char;
        ] );
    ]
