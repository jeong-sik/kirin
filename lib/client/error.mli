(** Why there is no response.

    A server that answers has answered: 404 and 500 are responses. An error says that
    there is none, or none that can be used. *)

type t = {
  reason : reason;
  sent : bool;
      (** [false]: no server has got anything of the request. It can be made again,
          whatever it asks for. [true]: a server may have got it, and may have done
          what it asks for. *)
}

and reason =
  | Bad_url of Url.error
  | Bad_method
      (** The method is no word, or is CONNECT, or has a constructor of its own and was
          given as [`Other "HEAD"]. *)
  | Bad_header of string
      (** The name of a header field that cannot be sent: its name or its value has a
          character that is not allowed, such as a line break, or the client writes
          this field itself, such as [Content-Length]. *)
  | Forbidden_address
      (** The host has no address that the [allow] of {!Kirin_client.create} takes. *)
  | Unknown_host  (** The name of the host has no address. *)
  | Cannot_connect of exn
      (** To none of the addresses. This is the last error of the operating system. *)
  | No_authorities of string
      (** There is nobody to vouch for a server, see {!Trust.system}. *)
  | Untrusted of X509.Validation.validation_error
      (** The certificate of the server is for another host, has expired, or was signed by
          nobody that this client trusts. *)
  | No_tls of Kirin_tls.Flow.error  (** The server and the client did not agree on TLS. *)
  | Timed_out of Limits.time
  | Connection_lost  (** The connection ended before the response did. *)
  | Bad_response of bad_response
  | Too_large of { limit : int }  (** The body is longer than {!Limits.t.body_size}. *)
  | Client_closed  (** The switch of the client has ended. *)

(** What the server has sent is not HTTP/1.1, or can be read in two ways, or has a head
    of more than 64 KiB or 100 fields. *)
and bad_response =
  | Head of Kirin_http.Response_head.error
  | Framing of Kirin_http.Framing.error
  | Chunk
  | Upgrade  (** 101, which nobody has asked for. *)

(** One line for a log, without control characters. The path and the query of the URL and
    the values of header fields may contain secrets, so they are never in it. The address
    and the port of the server can be. Of a certificate it says only what is wrong: the
    names in it are the choice of a stranger. To see them all the same there is
    [X509.Validation.pp_validation_error]. *)
val to_string : t -> string

(** Raised when a body is read and does not arrive. {!Kirin_client.with_response}
    returns it as an [Error]. *)
exception Failed of t
