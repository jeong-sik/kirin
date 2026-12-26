(** A request as it goes over a connection. It is checked, so that nothing in it can
    be taken for the end of a header field or for another request. *)

type content = { content_type : string; bytes : string }

type t = private {
  meth : Http.Method.t;
  url : Url.t;
  headers : (string * string) list;  (** The ones that the program has given. *)
  content : content option;
}

val make :
  Http.Method.t ->
  Url.t ->
  headers:(string * string) list ->
  content option ->
  (t, Error.reason) result

(** [with_cookies cookies t] is [t] with these names and values in a [Cookie] field,
    unless the program has given such a field itself. *)
val with_cookies : (string * string) list -> t -> t

(** {1 After a redirect} *)

(** [as_get t] is [t] as a GET, without the content and the fields that describe it. *)
val as_get : t -> t

(** [moved t url] is [t] for [url], which has the same origin. *)
val moved : t -> Url.t -> t

(** [moved_away t url] is [t] for [url] on another origin. Of the header fields only
    those go there that are the same for every server: [Accept], [Accept-Encoding],
    [Accept-Language] and [User-Agent]. The others may have a secret in them, and
    nobody can tell which: APIs have names such as [X-Api-Key] for it. *)
val moved_away : t -> Url.t -> t

(** {1 On the connection} *)

(** [to_strings t] is what is sent, in order. *)
val to_strings : t -> string list

(** [is_idempotent t] is [true] when the server does the same whether it gets [t] once
    or twice, because the method says so (RFC 9110 §9.2.2). *)
val is_idempotent : t -> bool
