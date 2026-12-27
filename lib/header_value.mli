(** Header fields whose value has parameters, such as
    [Content-Disposition: form-data; name="a"] (RFC 9110, 5.6.6). *)

(** [field line] is the name, in lower case, and the value of a header line
    that stands there without its line break. [None] when it is not such a line,
    or has control characters. *)
val field : string -> (string * string) option

(** [main value] is what [value] has before its first [;], in lower case. For a
    Content-Type that is the media type. *)
val main : string -> string

(** [parameters value] is what [value] has after its first [;]: the names in
    lower case, the values without their quotes. [None] when it is malformed.

    In a quoted text a backslash before a quotation mark or another backslash
    is taken off. Any other one stays: browsers send the backslashes of a file
    name as they are. *)
val parameters : string -> (string * string) list option

(** [extended value] is the text of a parameter whose name ends in [*], such as
    [UTF-8''na%C3%AFve.txt] (RFC 8187). [None] when it is malformed, is not
    UTF-8 or has control characters. *)
val extended : string -> string option

(** {1 Finding a name}

    A name that is there twice has no value: whoever read the message before
    may have taken the other one. *)

(** [None] unless [name] is there once. *)
val one : string -> (string * string) list -> string option

(** [Some None] when [name] is not there, [None] when it is there more than
    once. *)
val at_most_one : string -> (string * string) list -> string option option
