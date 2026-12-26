(** A server over lines of text: the transport that the protocol calls stdio. *)

val serve :
  principal:'p -> stdin:_ Eio.Flow.source -> stdout:_ Eio.Flow.sink -> 'p Server.t -> unit
