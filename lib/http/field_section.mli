(** A request and a response as fields (RFC 9113 §8).

    HTTP/2 has no first line. The method, the target and the status are fields too,
    in front of the others, and their names begin with a colon.

    What is refused here makes a request malformed (§8.1.1), and nobody answers it:
    its stream ends with [PROTOCOL_ERROR]. Whether the path and the host mean something
    is a question for {!Head}, as with HTTP/1.1, and the answer to that is a response. *)

type request = {
  meth : string;  (** A token. *)
  path : string option;
      (** The path and the query as they were sent, not empty. [None] for the method
          CONNECT, and only for that one. *)
  headers : Http.Header.t;
      (** The other fields, with two differences. Host is what [:authority] says, when
          the client has sent that. And there is one Cookie: a client may send each
          cookie on its own, which compresses better (§8.2.3). *)
}

(** [request fields] is the request with this header section. An [Error] says what is
    wrong with it, for a log. *)
val request : Hpack.field list -> (request, string) result

(** [trailers fields] looks at the fields behind a body, which nobody reads. *)
val trailers : Hpack.field list -> (unit, string) result

(** [response status fields] is the header section of a response. The names get small
    letters. Fields about the connection, such as [Keep-Alive], are left out: HTTP/2
    has frames for that, and a client has to refuse a response with them (§8.2.2). *)
val response : Http.Status.t -> (string * string) list -> Hpack.field list
