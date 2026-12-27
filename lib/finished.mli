(** A request that is over.

    The server makes one of these for every request, when the last byte of its response
    has been sent. So a stream of an hour has one after an hour, and a request that no
    handler has seen, because it could not be read, has one as well.

    [on_finished] of {!Server.config} gets them. By default that is {!Logger.finished},
    which writes one line about each.

    @since 3.0.0
    @status stable *)

type ending = Kirin_http.Application.ending =
  | Whole  (** The whole response was sent. For a WebSocket: its function has returned. *)
  | Cut  (** The application failed in the middle of the response. The log has the error. *)
  | Stalled  (** The client has not taken the response in time. *)
  | Client_left
  | Stopped  (** The server could not wait for it any more. *)

(** ["whole"], ["cut"], ["stalled"], ["client_left"] or ["stopped"]. *)
val ending_to_string : ending -> string

type t = {
  id : string;  (** The {!Request.id}. *)
  client : Ip.t option;  (** The {!Request.client}. *)
  head : Kirin_http.Head.t option;
      (** What was asked for, and the header fields. [None] when that could not be read. *)
  route : string option;  (** The {!Request.route}. *)
  status : Http.Status.t option;  (** [None] when there was no time for a response. *)
  refused : string option;
      (** Why Kirin has refused the request: what the client has done wrong, such as ["the
          body is longer than 64 bytes"], or that the server had too much to do. An error
          that the application returns says nothing here. *)
  sent : int;
      (** Bytes: the response with its head, and what a WebSocket has sent. *)
  seconds : float;
      (** Since the first byte of the request, so the time that the client needed for the
          rest of it is a part of this. *)
  ending : ending;
}

(** ["GET /users/42 200 3.2ms 512B 127.0.0.1"], and what went wrong. The query is not in
    it, because it can hold what does not belong into a log, and of a path that is longer
    than 512 bytes the beginning is. *)
val to_string : t -> string

(** The same as values: [method], [path], [protocol] (["HTTP/2"]), [route], [status],
    [seconds], [sent], [client], [ending] and [refused], as far as they are known. *)
val fields : t -> (string * Yojson.Safe.t) list
