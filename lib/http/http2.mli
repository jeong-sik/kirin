(** A connection with HTTP/2 (RFC 9113).

    A client sends many requests at the same time, each on a stream of its own. One fiber
    reads the frames, and each request has a fiber for its handler. What the handlers send
    goes through {!Outbox}, and what they read comes from {!Inbox}.

    An application sees no difference to HTTP/1.1, but for one thing: a response cannot be an
    {!Response.Upgrade}. Browsers know that, and open a connection with HTTP/1.1 for a
    WebSocket.

    Not here: push, which browsers have given up, and priorities, which RFC 9113 has given up.
    The streams take turns. *)

(** [is_preface input] is [true] when the client begins with HTTP/2. It waits for as many
    bytes as it takes to know that, and leaves them where they are.
    @raise End_of_file when the connection ends before that. *)
val is_preface : Input.t -> bool

(** [serve transport] serves the client until one side ends the connection. *)
val serve : Transport.t -> unit
