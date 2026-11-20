let escaped s =
  let buf = Buffer.create (String.length s) in
  let add () _ = function
    | `Malformed bytes -> Buffer.add_string buf (String.escaped bytes)
    | `Uchar u -> (
        match Uchar.to_int u with
        | 0x5c -> Buffer.add_string buf "\\\\"
        | c when c < 0x20 || c = 0x7f ->
            Buffer.add_string buf (Char.escaped (Char.chr c))
        | c when 0x80 <= c && c < 0xa0 -> Printf.bprintf buf "\\u{%x}" c
        | _ -> Uutf.Buffer.add_utf_8 buf u)
  in
  Uutf.String.fold_utf_8 add () s;
  Buffer.contents buf

let commit_info ~attr ~author ~message ~date =
  let open Notty.I in
  string attr "Author:"
  <-> string attr "Message:"
  <-> string attr "Date:"
  <|> void 1 0
  <|> (string attr (escaped author)
      <-> string attr (escaped message)
      <-> string attr date)
