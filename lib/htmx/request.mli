(** What a request of htmx says about itself, for handlers that answer differently because
    of it. Every program can send the same, so nothing here says who may do something.

    @since 3.0.0
    @status stable *)

(** htmx has sent it. *)
val is_htmx : Kirin.Request.t -> bool

(** It is from a link or a form inside of {!Kirin_htmx.boost}, and wants what a browser would
    get there: the whole page. *)
val is_boosted : Kirin.Request.t -> bool

(** Somebody goes back to a page that htmx has not kept, and needs all of it. With
    {!Kirin_htmx.config} the browser asks for it by itself, unless a setting says otherwise. *)
val is_history_restore : Kirin.Request.t -> bool

(** It is from htmx, and none of the two above: the answer becomes a part of a page. *)
val wants_fragment : Kirin.Request.t -> bool

(** The names of the fields that {!wants_fragment} looks at, for the [Vary] field of an
    answer that depends on it. {!Kirin_htmx.respond} writes it. *)
val vary : string

(** The id of the element that gets the answer, if it has one. *)
val target : Kirin.Request.t -> string option

(** The id of the element that has made the request, if it has one. *)
val trigger : Kirin.Request.t -> string option

(** Its [name], if it has one. *)
val trigger_name : Kirin.Request.t -> string option

(** What the user has answered to {!Kirin_htmx.prompt}. *)
val prompt : Kirin.Request.t -> string option

(** The address of the page, with scheme and host. *)
val current_url : Kirin.Request.t -> string option
