(** Reading a request with a {!Schema}.

    {[
      let create req =
        match Input.json user req with
        | Ok user -> Response.json (save user)
        | Error error -> Input.response error
    ]}

    [Kirin.validated], [Kirin.validated_query] and [Kirin.validated_form] are
    the same around a handler.

    @since 3.0.0
    @status stable *)

type error =
  | Unreadable of Kirin_http.Body.error
      (** The body did not arrive as a whole, or is longer than
          {!Request.set_body_limit} allows. *)
  | Invalid of Schema.Error.t list
      (** What the client sent does not fit the schema, or cannot be read as JSON. *)
  | Not_json  (** The Content-Type does not say that the body is JSON, see {!json}. *)
  | Not_a_form
      (** The Content-Type is neither [application/x-www-form-urlencoded] nor
          [multipart/form-data]. *)
  | Bad_form of Urlencoded.error  (** The form or the query string could not be read. *)
  | Bad_upload of Multipart.error  (** The [multipart/form-data] could not be taken apart. *)

(** The body as JSON. The Content-Type has to say that it is: see {!Request.is_json}. A form
    on another site can send a text that is JSON, with the cookies of a user, but it cannot
    say so. A request without a Content-Type is {!Not_json} too, because a script on another
    site can send one. *)
val json : 'a Schema.t -> Request.t -> ('a, error) result

(** The query string. *)
val query : 'a Schema.fields -> Request.t -> ('a, error) result

(** The body as an HTML form, in either of the two ways that browsers send one.
    With files it is [multipart/form-data]. The whole form is in memory. For
    other limits than {!Multipart.default_limits} use {!Multipart.read} with
    {!Schema.decode_pairs}, and for files that do not fit into memory
    {!Multipart.iter}. *)
val form : 'a Schema.fields -> Request.t -> ('a, error) result

(** 400 for {!Invalid}, 415 for {!Not_json} and {!Not_a_form}, 413 for a form with too
    many fields or a body that is too long, 408 when the client stopped sending, and
    what {!Multipart.status} says for {!Bad_upload}. *)
val status : error -> Http.Status.t

(** A {!Response.problem} with {!status}. Its member ["errors"] is a list like that
    of {!Schema.Error.to_json} for every error, and [detail] says the first one in
    words. *)
val response : error -> Response.t
