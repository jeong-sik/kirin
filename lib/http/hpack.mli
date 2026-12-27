(** The compression of header fields in HTTP/2 (RFC 7541).

    Both sides of a connection remember the last fields that were sent, and a field
    that comes again is a number. So every block of fields has to be decoded, in the
    order in which they were sent, and whatever becomes of its request: the next block
    counts on it. *)

(** A name in small letters, and a value. *)
type field = string * string

(** What a field counts for in a limit: its length, and 32 for what it takes to
    remember it (RFC 7541 §4.1, RFC 9113 §6.5.2). *)
val size_of : field -> int

(** The memory for the fields that one side remembers, 4,096 bytes. It is what HTTP/2
    has without a setting, and this side does not ask for another. *)
val table_size : int

(** For the fields that arrive. *)
module Decoder : sig
  type t

  type error =
    | Malformed of string
        (** From here on the two sides remember different things. The connection cannot
            go on. *)
    | Too_large
        (** The fields together are larger than the limit. They were decoded all the
            same, so the next block can be. *)

  val create : unit -> t

  (** [decode t ~limit block] are the fields of [block], which is a whole one. *)
  val decode : t -> limit:int -> string -> (field list, error) result
end

(** For the fields that are sent. *)
module Encoder : sig
  type t

  val create : unit -> t

  (** [set_table_size t size] is for the setting SETTINGS_HEADER_TABLE_SIZE of the
      other side. More than {!table_size} is not used. *)
  val set_table_size : t -> int -> unit

  (** [encode t out fields] adds one block to [out]. The other side has to get the
      blocks in the order in which they were made. *)
  val encode : t -> Buffer.t -> field list -> unit
end
