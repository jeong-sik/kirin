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
  | Invalid of Schema.error list
      (** What the client sent does not fit the schema, or is not JSON. *)
  | Bad_form of Urlencoded.error  (** The form or the query string could not be read. *)

(** The body as JSON. It does not look at the Content-Type. *)
val json : 'a Schema.t -> Request.t -> ('a, error) result

(** The query string. *)
val query : 'a Schema.fields -> Request.t -> ('a, error) result

(** The body as an HTML form. *)
val form : 'a Schema.fields -> Request.t -> ('a, error) result

(** 400 for {!Invalid}, and 413 for a form with too many fields. *)
val status : error -> Http.Status.t

(** The shape of {!Schema.errors_to_json} for every error. *)
val to_json : error -> Yojson.Safe.t

(** {!to_json} with {!status}. *)
val response : error -> Response.t
