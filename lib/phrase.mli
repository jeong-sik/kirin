(** Plain text with placeholders, such as [Hello, {{name}}!]. Internal to the
    library: [I18n] keeps its texts in this form, and [Template.interpolate]
    is the function here. *)

(** A text without an unclosed placeholder. It does not change. *)
type t

(** [parse text] is [None] if [text] has an unclosed placeholder. The
    interface of [I18n] says what that is. *)
val parse : string -> t option

(** [fill t args] is the text with the value of each name in [args]. The
    values are not read. A placeholder without a value stays as it was
    written. *)
val fill : t -> (string * string) list -> string

(** [interpolate text args] is like {!fill} for any text: an unclosed
    placeholder is plain text. *)
val interpolate : string -> (string * string) list -> string
