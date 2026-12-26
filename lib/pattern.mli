(** Regular expressions as JSON Schema means them: the syntax of ECMA-262 with
    its [u] flag, which is also that of the [pattern] attribute in HTML.

    The expression is searched anywhere in the text. [^] matches only at the
    start of the text and [$] only at its end, so [^[0-9]{6}$] is for a text
    that is six digits and nothing else. A character is a Unicode scalar value:
    [^.{2}$] matches two Hangul syllables, and [[가-힣]] is one.

    Supported: characters, [.], classes such as [[a-z_]] and [[^@]],
    [\d \D \w \W \s \S], the escapes [\t \n \v \f \r \0 \xHH \uHHHH \u{H}],
    groups [( )] and [(?: )], [|], [* + ? {n} {n,} {n,m}] and their lazy forms.
    Not supported: look-ahead, look-behind, back-references, [\b], [\B],
    [\p{ }], [\cX], two [\uHHHH] for one character, and named groups. *)

(** A compiled expression. All domains may use it at the same time. *)
type t

(** Raises [Invalid_argument] for an expression that is wrong, not supported,
    or longer than 10,000 steps when its counted repetitions are written out. *)
val compile : string -> t

(** The text that {!compile} got. *)
val source : t -> string

(** Whether the expression matches somewhere in the text, which has to be
    UTF-8. It takes time in proportion to the length of the text and to the
    number of steps of the expression, whatever the text is, and keeps nothing
    of it. *)
val matches : t -> string -> bool
