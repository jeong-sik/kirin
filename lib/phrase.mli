(** Plain text with placeholders, such as [Hello, {{name}}!]. Internal to the
    library: [I18n] keeps its texts in this form, and [Template.interpolate]
    is the function here. *)

(** A text without a mistake. It does not change. *)
type t

(** The interface of [I18n] says what these are. *)
type mistake = Unclosed_placeholder | Invisible_character of Uchar.t

(** [parse text] is the text, or the first mistake in it. *)
val parse : string -> (t, mistake) result

(** [fill t args] is the text with the value of each name in [args]. The
    values are not read. A placeholder without a value stays as it was
    written. *)
val fill : t -> (string * string) list -> string

(** [interpolate text args] is like {!fill} for any text, also one with a
    mistake: an unclosed placeholder is plain text. *)
val interpolate : string -> (string * string) list -> string
