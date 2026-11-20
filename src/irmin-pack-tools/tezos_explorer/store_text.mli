(** Images of the strings read from the store.

    Notty raises [Invalid_argument] on a string which is not valid UTF-8 or
    which holds a control character. The strings read from a store may hold
    anything, as the store may be corrupted: they are escaped. *)

val escaped : string -> string
(** [escaped s] is [s] where the control characters, the backslashes and the
    bytes which are not valid UTF-8 are escaped as in an OCaml string literal.
    The other characters are kept. It can be given to notty. *)

val commit_info :
  attr:Notty.attr ->
  author:string ->
  message:string ->
  date:string ->
  Notty.image
(** [commit_info ~attr ~author ~message ~date] is the image of the info of a
    commit. The author and the message are escaped. *)
