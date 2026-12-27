(** One request to its server: over an idle connection if there is one, or over a new
    one. *)

(** [run connections secure message ~timers ~limits ~sent use] is [Ok (use response)].
    It sets [sent] when something of the request may have left this machine.

    A server closes an idle connection when it likes, also while the next request is on
    its way. So the request is sent once more, over a new connection, when all of this is
    true:
    - it went over a connection that had been idle;
    - that one has ended before the first byte of a response;
    - nothing of the request had been handed to the operating system, or the server does
      the same for one as for two of them ({!Message.is_idempotent}).

    After every other failure the caller decides. *)
val run :
  Connections.t ->
  Secure.t ->
  Message.t ->
  timers:Kirin_http.Timers.t ->
  limits:Limits.t ->
  sent:bool ref ->
  (Body.t Response.t -> 'a) ->
  ('a, Error.reason) result
