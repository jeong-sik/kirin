(** Text from anywhere in a line of the log.

    Some of it comes from clients. So none of it begins a new line, gives an order to
    a terminal, or is longer than {!max_length}. What is not UTF-8 becomes U+FFFD. *)

(** So many bytes are kept of one text. *)
val max_length : int

(** 512. Enough of one thing that a client has sent, such as a path. *)
val max_from_client : int

(** [cut ~at text] is [text], or its first [at] bytes and how many there were more. *)
val cut : at:int -> string -> string

(** [add buffer text] adds [text]. Only what a terminal does not show but obeys is
    escaped, as in JSON: [\n], [\u001b]. *)
val add : Buffer.t -> string -> unit

(** [add_json buffer value] adds [value] as RFC 8259 wants it, whatever is in it: a
    number that JSON does not have becomes a string, such as ["nan"]. *)
val add_json : Buffer.t -> Yojson.Safe.t -> unit

(** [add_value buffer value] is for [name=value]: JSON too, but a text without spaces
    or quotes in it stands there without quotes. *)
val add_value : Buffer.t -> Yojson.Safe.t -> unit
