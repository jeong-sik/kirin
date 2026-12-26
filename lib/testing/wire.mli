(** A connection in memory. *)

type socket = [ `Generic ] Eio.Net.stream_socket_ty Eio.Resource.t

(** One of its two ways. *)
type way

val way : room:int -> way

(** How many more bytes can be written before somebody has to wait. *)
val set_room : way -> int -> unit

(** [put way bytes]: a read gets [bytes], or a part of them, and nothing else together
    with them. It does not wait for room. *)
val put : way -> string -> unit

(** Whoever reads gets what was put there before, and then [End_of_file]. *)
val finish : way -> unit

(** Whoever reads gets what was put there before, and then an error. Whoever writes gets
    the error at once. *)
val break : way -> unit

(** The bytes that were read so far. *)
val bytes_read : way -> int

(** [socket ~reads ~writes ()] is one end. What it writes waits in [writes] for the other
    end, or is given to [deliver] instead. When it is closed the other end can read the
    rest, and not write any more.

    @param on_end is called once, when this end says that nothing more will come.
    @param on_close is called once, when it is closed; [on_end] comes first. *)
val socket :
  reads:way ->
  writes:way ->
  ?deliver:(string -> unit) ->
  ?on_end:(unit -> unit) ->
  ?on_close:(unit -> unit) ->
  unit ->
  socket

(** Both ends. As on a real connection, a write waits when the other end does not read:
    after 64 KiB. *)
val pair : unit -> socket * socket
