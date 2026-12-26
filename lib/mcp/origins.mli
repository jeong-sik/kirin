(** Which web pages may call.

    A page of any site can make the browser of a visitor send requests to a
    server on the machine of that visitor, and with DNS rebinding also read the
    answers. The browser says in [Origin] whose page it was. Programs that are
    not browsers do not send it. *)

type t = [ `Loopback | `Only of string list | `Any ]

(** @raise Invalid_argument when something in [`Only] is not an origin. *)
val check : t -> unit

(** [guard t handler] answers a page that may not call with 403. To the others it
    gives the headers without which a browser keeps the answer from them. *)
val guard : t -> Kirin.Router.handler -> Kirin.Router.handler

(** What a browser asks before it sends a request of another site. *)
val preflight : methods:string -> Kirin.Router.handler
