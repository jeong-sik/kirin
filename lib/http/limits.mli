(** How long a connection waits, and how much it takes. Times are in seconds
    and may be [infinity]; sizes are in bytes. *)

type t = {
  idle : float;
      (** Until the first byte of the next request. A load balancer that keeps
          its connections for 60 seconds must not find them closed: keep it
          above that. *)
  head : float;
      (** From the first byte of a request to the end of its head. With HTTP/2 this is for
          the beginning of the connection. *)
  head_size : int;
      (** The head of a request. With HTTP/1.1, as much is read ahead while a handler
          runs. *)
  body : float;
      (** Waiting for the body of a request, all waits together. The time a
          handler takes between two reads does not count. *)
  body_rate : int;
      (** Every [body_rate] bytes that arrive add a second to [body]. So a long
          upload may take as long as it needs, but not slower than that. *)
  body_size : int;  (** The body of a request, unless its handler changes it. *)
  handler : float;
      (** From the call of the handler to its response, without the time it
          waits for the body of the request. Writing a streamed response does
          not count, except for what its writer does {!Application.time.inside}
          this time: for a file, Kirin opens it and reads its first 64 KiB there.
          What a middleware still does after the handler was cancelled for its time
          does not count either: that has a limit of its own, which is as long. *)
  write : float;
      (** Until the operating system has taken the next 64 KiB of a response.
          It takes more after the client has read a part of what is
          buffered. When much waits for other clients too, the time goes down as far as
          [close], see {!Load.pressure}. [infinity] is no limit, whatever waits. *)
  unread : int;
      (** What a handler left of the request body is read and dropped up to this
          size. If more is left, the connection closes after the response. With HTTP/2 the
          client is told to stop. *)
  close : float;
      (** Reading what a client still sends when the server is done with it. To
          close at once would make the operating system discard the
          response. It is also the least that is left of [write] when the server has too
          much to do. *)
  streams : int;
      (** How many requests a client may have open at the same time on one connection
          with HTTP/2. *)
  window : int;
      (** How much of a body a client may send with HTTP/2 before the handler has read it,
          once the handler has begun to. Before that it is 64 KiB, and it is never less. A
          round trip to the client brings at most so much, so an upload from far away is
          faster with more. *)
}

(** 75 s idle; the head: 10 s, 64 KiB; the body: 20 s, 500 bytes per second,
    10 MiB; 30 s for a handler; 60 s for a write; 256 KiB unread; 2 s to
    close; 100 streams with windows of 256 KiB. *)
val default : t

val shortest_time : t -> float
