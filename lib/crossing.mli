(** Responses that leave the domain where they were made. *)

(** [from calls ~timers response] is [response], made in the domain of [calls], for another
    one. The function of a streamed body runs in the domain of [calls], whoever sends the body,
    and each piece goes to the one who does. [timers] is called there too. It gets the timers of
    the connection, and gives those of the domain.
    @raise Invalid_argument for a response that takes over the connection. *)
val from :
  Calls.t ->
  timers:(Kirin_http.Timers.t option -> Kirin_http.Timers.t option) ->
  Response.t ->
  Response.t
