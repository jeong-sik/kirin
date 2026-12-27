(** The items, in memory. Several domains may use them. *)

type item = { name : string; amount : int }
type t

val create : unit -> t

(** Each with its id, in the order in which they came. *)
val all : t -> (string * item) list

val find : t -> string -> item option
val add : t -> item -> unit

(** These two do nothing when somebody has deleted the item. *)

val change : t -> string -> item -> unit
val delete : t -> string -> unit
