(** Redirects, for a program that wants them followed. *)

(** [next message response] is the request that [response] asks for, or [None] when it
    is no redirect or one that is not followed. The program gets the response then.

    - After 303 the next request is a GET, or a HEAD if this was one. After 301 and 302
      a POST becomes a GET, as in browsers, and everything else stays what it is. After
      307 and 308 everything does.
    - On the same origin the header fields go along.
    - To another origin only a GET or a HEAD goes, with the few header fields of
      {!Message.moved_away}. A server cannot make the client send a body or a secret to
      another one.
    - From [https] it never goes to [http].
    - The [Location] has to be there once, and be a URL that {!Url} takes. *)
val next : Message.t -> _ Response.t -> Message.t option
