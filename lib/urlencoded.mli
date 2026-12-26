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

(** [fields text] is the fields of [text], in its order. A name that the text
    repeats, as a group of checkboxes does, comes once per value. A field is
    read when the sequence reaches it, and again each time that it is reached.

    As the standard says, every text is valid: [+] is a space, [%] without two
    hexadecimal digits after it stays as it is, a field without [=] has the
    value [""], [a&&b] has two fields, and bytes that are not UTF-8 become
    U+FFFD. *)
val fields : string -> (string * string) Seq.t

(** [parse text] is the list of {!fields}, or an error if there are more than
    [max_fields], which is {!default_max_fields} unless given. *)
val parse : ?max_fields:int -> string -> ((string * string) list, error) result

(** [encode pairs] is the text that {!fields} reads as [pairs], if they are UTF-8.
    Letters, digits, [*], [-], [.] and [_] stay as they are, a space becomes [+],
    and every other byte [%XX].

    {[ Response.redirect ("/search?" ^ Urlencoded.encode [ ("q", "a & b"); ("page", "2") ]) ]} *)
val encode : (string * string) list -> string
