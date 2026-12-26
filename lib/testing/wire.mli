(** A connection in memory. *)

type socket = [ `Generic ] Eio.Net.stream_socket_ty Eio.Resource.t

(** One of its two ways. *)
type way

val way : room:int -> way

(** How many more bytes can be written before somebody has to wait. *)
val set_room : way -> int -> unit

(** [put way bytes]: a read gets [bytes], or a part of them, and nothing else together
    with them. It does not wait for room. In a way that is broken they are lost.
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
val pair : unit -> socket * socket
