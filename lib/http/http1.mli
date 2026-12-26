(** HTTP/1.1 on a connection: one request after another, each with its response.

    {v
      first byte          head complete        handler returned      body sent
idle -----------> reading -------------> running -------------> writing -------> idle
    v}

    A response that has to be cut ends the connection (see {!Answer}): the client has no
    other way to tell that a part is missing. *)

(** [serve transport ~reset] serves the client until one side ends the connection. [reset] is
    called when a cut response would look complete to it, and has to prevent that. *)
val serve : Transport.t -> reset:(unit -> unit) -> unit
