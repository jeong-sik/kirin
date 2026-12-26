(** Bytes from outside that stand for text. *)

(** [to_utf_8 bytes] is [bytes] with U+FFFD in place of what is not UTF-8. The
    standards for URLs and forms decode text this way. *)
val to_utf_8 : string -> string

(** [escaped_byte text i] is the byte that the escape at position [i] of [text]
    stands for: [%] and two hexadecimal digits. [None] when there is no such
    escape. *)
val escaped_byte : string -> int -> char option

(** [escape ~plain text] is [text] with an escape, such as [%2F], in place of
    every byte that is not [plain]. *)
val escape : plain:(char -> bool) -> string -> string
