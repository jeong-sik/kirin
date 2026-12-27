(** JSON text to values, strictly as RFC 8259 defines it, and values to text for places
    where JSON alone is not enough.

    One function for every place that reads JSON from outside. It refuses what
    Yojson's own parser lets through: [NaN], [Infinity], comments, numbers such
    as [01] or [1.], control characters in strings, invalid UTF-8. A value that
    {!parse} returns can always be printed as JSON again.

    @since 3.0.0
    @status stable *)

(** Why a text is not accepted. *)
type reason =
  | Unexpected_end  (** The text stops inside a value, or is empty. *)
  | Unexpected_character of char  (** A byte that the grammar does not allow there. *)
  | Invalid_escape
      (** A backslash with something else than the grammar allows after it, or
          half of a surrogate pair. *)
  | Invalid_utf8
  | Number_out_of_range
      (** A number with a fraction or an exponent that is too large for a
          [float], such as [1e400]. *)
  | Too_deep of { max_depth : int }
      (** More than [max_depth] arrays and objects inside each other. *)

(** [offset] counts bytes from the start of the text, from 0. *)
type error = { offset : int; reason : reason }

(** [error_message error] is one line for people, such as
    ["byte 12: unexpected '}'"]. It contains nothing but the position and at
    most one character of the text, so it can go back to the client. *)
val error_message : error -> string

(** 128 *)
val default_max_depth : int

(** [parse text] is the value that [text] stands for.

    [max_depth] (default {!default_max_depth}) is the number of arrays and
    objects that may be inside each other. Parsing stops at the first bracket
    past it, so the time and the stack that a text can cost are bounded by its
    length and by [max_depth].

    A number without fraction and exponent is an [`Int], or an [`Intlit] with
    its digits when it does not fit into an [int]. A name that an object
    repeats is in the result as often as in the text. *)
val parse : ?max_depth:int -> string -> (Yojson.Safe.t, error) result

(** {1 Writing}

    [Yojson.Safe.to_string] writes a value for everybody who expects JSON. In some places
    somebody else reads the text first. What they would take for something of their own is
    written as an escape here, such as [\u003c], which is the same character for every
    program that reads JSON. Bytes that are not UTF-8 become U+FFFD.

    These functions raise [Yojson.Json_error] for a number that JSON does not have, such as
    [`Float nan]. *)

(** [for_script value] is [value] where a browser looks for HTML: inside of a [<script>]
    element, whose end would be the text [</script>] in [value], or in the answer to a script
    that puts all it gets into the page, as htmx does. {!Html.json_script} makes the element,
    and {!Response.json} the answer.

    A script reads it with [JSON.parse]. JavaScript reads nearly the same as a part of a
    program, but there a field with the name [__proto__] is no field.

    It is not for an attribute, since the quotes of the JSON stay as they are. There JSON is
    a text like any other, for {!Html.a_data} or {!Template.html_escape}. *)
val for_script : Yojson.Safe.t -> string

(** [for_header value] is [value] in ASCII, for a header field. Browsers take each byte of
    a field for one letter, so UTF-8 would arrive as other letters. *)
val for_header : Yojson.Safe.t -> string
