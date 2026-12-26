(** Spaces that look like one or like nothing, but are not the space of the
    keyboard. Text from a word processor or a web page brings them along.
    Between braces they would become a part of the name, and the name would have
    no value. Internal to the library. *)

(** The first one in the text, such as U+00A0. *)
val find : string -> Uchar.t option
