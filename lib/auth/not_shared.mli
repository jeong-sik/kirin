(** Keep a response that is for one client out of the caches that several people
    share, such as that of a content delivery network. *)

(** [always resp] has [Cache-Control: private, no-store], whatever [resp] had. For a
    response that sets a cookie which is a secret. *)
val always : Kirin.Response.t -> Kirin.Response.t

(** [unless_stated resp] is [resp] if its [Cache-Control] says [private], [no-store] or
    [no-cache], and [always resp] if not. *)
val unless_stated : Kirin.Response.t -> Kirin.Response.t

(** [unless_set resp] is [resp] if it has a [Cache-Control], whatever that says, and
    [always resp] if not. *)
val unless_set : Kirin.Response.t -> Kirin.Response.t

(** [vary names resp] says that the response depends on these request headers. *)
val vary : string list -> Kirin.Response.t -> Kirin.Response.t
