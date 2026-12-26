(** What a client is told when it does not get what it asked for.

    These are the problem details of RFC 9457, without the status: that is the
    one of the response. {!Response.problem} makes a response of them, and
    {!Middleware.on_problem} decides how it looks.

    @since 3.0.0
    @status stable *)

type t = private {
  kind : string option;
      (** A URI for this kind of problem, for programs that treat it in a
          special way: the member ["type"]. Without one, the status says all. *)
  title : string option;  (** What {!title} returns, when it is not the default. *)
  detail : string option;  (** For people: what is wrong with this request. *)
  members : (string * Yojson.Safe.t) list;  (** More for programs. *)
}

(** @raise Invalid_argument if one of the [members] has the name of a member
    that is there anyway: ["type"], ["title"], ["status"] or ["detail"]. *)
val make :
  ?kind:string ->
  ?title:string ->
  ?detail:string ->
  ?members:(string * Yojson.Safe.t) list ->
  unit ->
  t

(** [title ~status t] is a short text for the kind of problem. Without one of its
    own it is that of the status, such as ["Not Found"]. *)
val title : status:Http.Status.t -> t -> string

(** {1 How it looks without {!Middleware.on_problem}} *)

(** [application/problem+json] *)
val json_type : string

val to_json : status:Http.Status.t -> t -> Yojson.Safe.t

(** [to_html ~status t] is a small page with the status, the title and the
    detail. *)
val to_html : status:Http.Status.t -> t -> string

(** [prefers_html accept] is [true] when the Accept field [accept] gives HTML
    more weight than JSON, as those of browsers do. *)
val prefers_html : string -> bool
