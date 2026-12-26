(** How long a request waits, and how much of a response is kept in memory. Times are
    in seconds and may be [infinity]. One may end late, by up to a tenth of the shortest
    of the three, and never by more than a second. *)

type t = {
  connect : float;
      (** Until there is a connection: to look up the name, to connect, and to agree
          on TLS, all together. *)
  silence : float;
      (** Until the next bytes of a body arrive, and until the server has taken the
          next 64 KiB of the request. *)
  whole : float;
      (** From the call to the last byte of the response, with redirects, further
          tries, and the pauses in between. It is the only limit for a server that has
          got the request and thinks about it. For {!Kirin_client.with_response} it ends
          with the head of the response: what comes then may go on for hours, as long as
          it is not silent. *)
  body_size : int;
      (** Bytes of a body that is read into memory, and of the data of one event of an
          event stream or one line of it. A body that is read through {!Body.source} may
          have any length. *)
}

(** 10 s to connect, 60 s of silence, 20 s for the whole, 10 MiB. The whole is shorter
    than the 30 seconds that a handler has for its response, so that it can still say
    what went wrong. *)
val default : t

(** One of the times, to say which one was over. *)
type time = Connect | Silence | Whole
