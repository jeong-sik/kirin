(** [name=value] pairs as the URL standard reads them: the body of an HTML form
    ([application/x-www-form-urlencoded]) and the query string of a URL.

    @since 3.0.0
    @status stable *)

type error =
  | Too_many_fields of { max_fields : int }
      (** Answer it with 413: the rest of the text has not been read. *)

(** One line for people. It contains nothing that the client sent. *)
val error_message : error -> string

(** 1000 *)
val default_max_fields : int

(** [parse text] is the fields of [text], in its order. A name that the text
    repeats, as a group of checkboxes does, is in the list once per value.

    As the standard says, nothing but the number of fields is an error: [+] is
    a space, [%] without two hexadecimal digits after it stays as it is, a
    field without [=] has the value [""], [a&&b] has two fields, and bytes that
    are not UTF-8 become U+FFFD.

    [max_fields] is {!default_max_fields} unless given. *)
val parse : ?max_fields:int -> string -> ((string * string) list, error) result
