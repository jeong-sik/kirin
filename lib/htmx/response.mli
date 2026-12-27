(* with module Hx = Kirin_htmx *)
(** What a response can tell htmx, in header fields. The functions on a response leave the
    rest of it as it is:

    {[
      Kirin.fragment (seat_row seat)
      |> Hx.Response.trigger "seats-changed" ~detail:[ ("free", `Int free) ]
    ]}

    htmx sees no field of a redirect: the browser follows it without a word. The fields can
    contain letters of every language, although a browser reads ASCII only there.

    @since 3.0.0
    @status stable *)

(** {1 With an answer} *)

(** [trigger event response] sends [event] to the element that has made the request, from where
    it goes up to the [body]. Other elements hear it with {!Kirin_htmx.trigger}, such as
    [Hx.trigger "seats-changed from:body"], and scripts with [addEventListener].

    [detail] is the [detail] of the event. When it has a field [target], a CSS selector, the
    event goes to that element, and so do the events that were added after it. When there is
    no such element, htmx raises an exception, and does not show the answer.

    The event comes before the page changes, or after that with [`Swap], or when the new
    elements have settled with [`Settle].

    A response can have several events. One with a name that is there already takes its place.
    @raise Invalid_argument if the response has such a field that is not from here. *)
val trigger :
  ?after:[ `Swap | `Settle ] ->
  ?detail:(string * Yojson.Safe.t) list ->
  string ->
  Kirin.Response.t ->
  Kirin.Response.t

(** What the browser shows as the address of the page afterwards, and has in its history as a
    new entry. This counts, and not {!Kirin_htmx.push_url} of the element. *)
val push_url : [ `Unchanged | `Address of string ] -> Kirin.Response.t -> Kirin.Response.t

(** The same, in place of the entry that is there. *)
val replace_url : [ `Unchanged | `Address of string ] -> Kirin.Response.t -> Kirin.Response.t

(** [retarget selector] is another target than the one that the element has, for example for
    an error. *)
val retarget : string -> Kirin.Response.t -> Kirin.Response.t

(** [reswap style] is another {!Kirin_htmx.swap} than that of the element. *)
val reswap : ?modifiers:Swap.modifier list -> Swap.t -> Kirin.Response.t -> Kirin.Response.t

(** [reselect selector] is another {!Kirin_htmx.select} than that of the element. *)
val reselect : string -> Kirin.Response.t -> Kirin.Response.t

(** {1 Instead of an answer}

    These are for requests of htmx only: any other browser would show nothing. To leave the
    page there is {!Kirin_htmx.redirect}. *)

(** [location ~target address] makes htmx ask for [address], put the answer into [target], and
    show [address] as that of the page. [target] is a CSS selector, and none of the words that
    {!Kirin_htmx.target} knows. *)
val location : target:string -> ?swap:Swap.t -> string -> Kirin.Response.t

(** Loads the page again. *)
val refresh : Kirin.Response.t
