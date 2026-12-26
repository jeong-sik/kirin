(** A text with the time it was signed, how long it is valid, and an
    HMAC-SHA256: what {!Signed} and {!Cookie.Signed} have in common. *)

type key

(** @raise Invalid_argument if a key is shorter than 32 bytes. *)
val key : ?previous:string list -> string -> key

(** What a text is signed for. *)
type t

(** [make ~kind ~key ~valid_for name]: a text is accepted by the declaration with
    the same [kind] and [name] only. [kind] is fixed in the code of a module, so
    that two modules can share a key.
    @raise Invalid_argument if [valid_for] is not positive. *)
val make : kind:string -> key:key -> valid_for:int -> string -> t

(** The parts, with a [.] between them. [value] is the last one, as it is. *)
val write : ?clock:_ Eio.Time.clock -> t -> string -> string

(** The value that {!write} was given, and the second in which it was. *)
val read :
  ?clock:_ Eio.Time.clock ->
  t ->
  string ->
  (int * string, [ `Invalid | `Expired ]) result
