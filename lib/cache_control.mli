(** Who may keep a response, and for how long: the Cache-Control field
    (RFC 9111, 5.2.2).

    {[
      Kirin.scope "/blog"
        [ Kirin.cache_control (Cache_control.public ~s_maxage:600 60) ]
        [ Kirin.get "/:id" show_post ]
    ]}

    Times are in seconds. *)

type t

(** Nobody keeps it. *)
val no_store : t

(** Everybody may keep it, and asks the server before each use whether it is
    still right. With an ETag the answer to that has no body. *)
val no_cache : t

(** The same, for the browser of one user only: no cache between the server and
    the browser keeps it. For pages that show who is logged in. *)
val private_no_cache : t

(** [private_ n] is for the browser of one user, which may use it for [n] seconds
    without asking.

    For [stale_while_revalidate] more seconds it may show the old response once
    more, while it asks for a new one (RFC 5861). *)
val private_ : ?stale_while_revalidate:int -> int -> t

(** [public n] is for everybody, for [n] seconds. [s_maxage] is another time for
    the caches between the server and the browsers, such as a CDN.
    @raise Invalid_argument if a time is negative, as {!private_} does. *)
val public : ?s_maxage:int -> ?stale_while_revalidate:int -> int -> t

(** For everybody, for a year, and not even asked for when the user reloads the
    page (RFC 8246). For a URL that gets another name when its content changes,
    like the ones of {!Static.url}. *)
val immutable : t

(** [for_one_user policy] is [policy] for the browser of one user only: no cache
    between the server and the browser keeps the response. For [public 60] it is
    [private_ 60], and what is private already stays as it is. *)
val for_one_user : t -> t

(** The value of the field. *)
val to_string : t -> string

(** [set policy response] is [response] with [policy] instead of the Cache-Control
    that it had. *)
val set : t -> Response.t -> Response.t

(** [middleware policy handler] is for a group of routes. It adds [policy] to the
    answers to GET and HEAD that have no Cache-Control of their own:

    - An answer that succeeds, or is a 304, gets [policy]. When it sets a cookie,
      it gets {!for_one_user} of it.
    - An error, 400 and above, gets {!no_store}. Otherwise a cache may show a 404
      for a while after the page is there.
    - A redirect stays as it is.

    It sees what [handler] returns. A middleware around it that sets a cookie has to
    keep the caches away itself. *)
val middleware : t -> (Request.t -> Response.t) -> Request.t -> Response.t
