(** A connection in memory. *)

type socket = [ `Generic ] Eio.Net.stream_socket_ty Eio.Resource.t

(** What one read gets of the bytes that are there. *)
type portion =
  | One_write  (** What was written at once, or a part of it. *)
  | Bytes of int  (** So many, wherever a write has ended, or all when there are fewer. *)

(** One of its two ways. *)
type way

val way : portion:portion -> room:int -> way

(** How many more bytes can be written before somebody has to wait. *)
val set_room : way -> int -> unit

(** [put way bytes] is a write that does not wait for room. In a way that is broken the
    bytes are lost.
    @raise Failure after {!finish}. *)
val put : way -> string -> unit

(** Whoever reads gets what was put there before, and then [End_of_file]. *)
val finish : way -> unit

(** Whoever reads gets what was put there before, and then an error. Whoever writes gets
    the error at once. *)
val break : way -> unit

(** The bytes that were read so far. *)
val bytes_read : way -> int

(** [socket ~reads ~writes ()] is one end. When it is closed the other end can read the
    rest, and not write any more. As with a file descriptor of Eio, that happens when all
    reads and writes that still run on this end are over, and one that begins after
    [close] raises [Invalid_argument].

    @param on_write is called with the bytes of each write.
    @param on_end is called once, when this end says that nothing more will come. One that
           is closed without that has not said it.
    @param on_close is called once, when the other end can notice that it is closed. *)
val socket :
  reads:way ->
  writes:way ->
  ?on_write:(string -> unit) ->
  ?on_end:(unit -> unit) ->
  ?on_close:(unit -> unit) ->
  unit ->
  socket

(** Both ends. As on a real connection, a write waits when the other end does not read:
    after 64 KiB. *)
val pair : portion:portion -> socket * socket
