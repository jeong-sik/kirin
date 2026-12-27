(** Opening a connection to a host that may have several addresses.

    One of them may not respond, such as an IPv6 address on a network that does not
    carry IPv6. So the next one is tried a moment later, while the first is still
    waiting, and the first connection that is there is taken (RFC 8305). *)

(** [connect network ~names ~clock ~allow ~over url use] calls [use] with each
    connection that is opened as long as [over] is not resolved. [use] resolves it to
    take the connection, and keeps it by not returning: the connection is closed when
    [use] returns.

    [connect] returns when all connections are closed, with the reason if there was
    none.
    @raise exn what [allow] raises, and {!Names.look_up}. *)
val connect :
  Network.t ->
  names:Names.t ->
  clock:_ Eio.Time.Mono.t ->
  allow:(Eio.Net.Ipaddr.v4v6 -> bool) ->
  over:_ Eio.Promise.t ->
  Url.t ->
  (Network.flow -> unit) ->
  (unit, Error.reason) result
