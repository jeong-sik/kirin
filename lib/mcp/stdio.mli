(** A server over lines of text: the transport that the protocol calls stdio. *)

val serve :
  ?on_finished:('p Watch.finished -> unit) ->
  principal:'p ->
  stdin:_ Eio.Flow.source ->
  stdout:_ Eio.Flow.sink ->
  'p Server.t ->
  unit
