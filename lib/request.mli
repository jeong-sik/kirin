(** Request module - Incoming HTTP request representation and accessors.

    @since 1.0.0
    @status stable *)

(** Path parameters extracted from route matching. *)
type params = (string * string) list

(** The request type with all HTTP request data. *)
type t = {
  meth : Http.Method.t;
  uri : Uri.t;
  headers : Http.Header.t;
  body_source : Eio.Buf_read.t;
  mutable cached_body : string option;
  params : params;
  ctx : Hmap.t;
  raw : Http.Request.t;
  peer : Eio.Net.Sockaddr.stream;
}

(** [make ~peer ~raw ~body_source] creates a new request from HTTP
    components.  [peer] is the address of the connection the request
    arrived on; the server passes the address cohttp-eio accepted. *)
val make :
  peer:Eio.Net.Sockaddr.stream -> raw:Http.Request.t -> body_source:Eio.Buf_read.t -> t

(** [peer req] is the address of the connection [req] arrived on.  Behind
    a reverse proxy this is the proxy, not the client; see
    {!Ratelimit.get_client_id}. *)
val peer : t -> Eio.Net.Sockaddr.stream

(** [meth req] returns the HTTP method. *)
val meth : t -> Http.Method.t

(** [uri req] returns the full URI. *)
val uri : t -> Uri.t

(** [path req] returns the request path. *)
val path : t -> string

(** [headers req] returns all headers. *)
val headers : t -> Http.Header.t

(** [header name req] returns the value of header [name], if present. *)
val header : string -> t -> string option

(** [body req] reads the entire body as a string and caches it. *)
val body : t -> string

(** [body_source req] returns the raw body source for streaming reads. *)
val body_source : t -> Eio.Buf_read.t

(** [param name req] returns the path parameter [name], if present. *)
val param : string -> t -> string option

(** [param_exn name req] returns the path parameter [name].
    Raises [Failure] if [name] is not found. *)
val param_exn : string -> t -> string

(** [query name req] is the first value sent under [name] in the query string,
    or [None] if the name was not sent. [?a] and [?a=] both send [""].

    {!query}, {!query_all} and {!query_fields} all read the query string with
    {!Urlencoded.fields}, for which every text is valid. Only {!query_fields}
    has an error: it returns all fields, so it limits their number. *)
val query : string -> t -> string option

(** [query_all name req] is every value sent under [name], in the order sent:
    [["1"; "2"]] for [a] in [?a=1&b=3&a=2], and [[]] if the name was not sent.
    A value with a comma in it is one value. *)
val query_all : string -> t -> string list

(** [query_fields req] is {!Urlencoded.parse} of the query string: every
    parameter in order, a repeated name once per value. *)
val query_fields : t -> ((string * string) list, Urlencoded.error) result

(** [with_params params req] returns a copy of [req] with new path parameters. *)
val with_params : params -> t -> t

(** [ctx req] returns the middleware context map. *)
val ctx : t -> Hmap.t

(** [with_ctx ctx req] returns a copy of [req] with a new context map. *)
val with_ctx : Hmap.t -> t -> t

(** [json_body req] is {!Json.parse} of the request body: strict JSON, nested
    at most {!Json.default_max_depth} deep. It does not look at the
    Content-Type. *)
val json_body : t -> (Yojson.Safe.t, Json.error) result

(** [form_body req] is {!Urlencoded.parse} of the request body: the fields of
    an HTML form in order, a repeated name once per value. It does not look at
    the Content-Type; for a form with files see {!Multipart}. *)
val form_body : t -> ((string * string) list, Urlencoded.error) result

(** [content_type req] returns the Content-Type header, if present. *)
val content_type : t -> string option

(** [is_json req] returns [true] if the Content-Type indicates JSON. *)
val is_json : t -> bool
