(** Which web pages may call.

    A page of any site can make the browser of a visitor send requests to a
    server on the machine of that visitor, and with DNS rebinding also read the
    answers. The browser says in [Origin] whose page it was. Programs that are
    not browsers do not send it. *)

type t = [ `Loopback | `Only of string list | `Any ]

(** [guard t] answers a page that may not call with a 403. The other ones can read
    every response, as with {!Kirin.cors}.
    @raise Invalid_argument if something in [`Only] is not the origin of a page. *)
val guard : t -> Kirin.Middleware.t
