(** {{:https://htmx.org}htmx} with {!Kirin.Html}: the attributes, what a request says, and
    what a response can tell the page.

    With htmx, an element of a page can make a request, and the answer is HTML that takes the
    place of a part of the page:

    {[
      open Kirin.Html
      module Hx = Kirin_htmx

      let row seat =
        li []
          [ text seat.name;
            button
              [ Hx.delete (Kirin.Url.path [ "seats"; seat.id ]); Hx.target "closest li";
                Hx.swap `Delete; Hx.confirm (Printf.sprintf "Delete %s?" seat.name) ]
              [ text "Delete" ] ]
    ]}

    This is for htmx 2. The script itself is not in the library: put its file among yours, and
    [script [ a_src "/htmx.min.js"; a_defer ]] into the [head]. From a CDN it needs
    [a_integrity], as in [examples/shopping_list].

    Attributes that are not here are [Html.attribute "hx-..."]. The
    {{:https://htmx.org/reference/}reference of htmx} has all of them.

    {b HTML from others} that comes in through {!Kirin.Html.raw} can have such attributes too,
    and would make requests in the name of whoever looks at it. A program that cleans HTML
    has to remove what begins with [hx-] and [data-hx-]. An element around it with
    [attribute "hx-disable" ""] switches htmx off inside.

    @since 3.0.0
    @status stable *)

type attribute := Kirin.Html.attribute

(** {1 A page and its parts} *)

(** [respond ~layout part req] is [part] alone when [req] wants a part of a page
    ({!Request.wants_fragment}), and the whole page [layout part] for everybody else. So one
    address works with htmx and without it, in a bookmark, and when the page is loaded again:

    {[
      let show_seats req = Hx.respond ~layout (seat_list (free_seats ())) req
    ]}

    No cache between the server and the browser keeps the response. Most of them know it by
    its address only, and would show the part to people who want the page. The browser keeps
    both apart, by the [Vary] field. A page that every cache may keep needs an address that
    always gives the page, and other addresses for its parts, with {!Kirin.fragment}. *)
val respond :
  ?status:Http.Status.t ->
  layout:(Kirin.Html.t -> Kirin.Html.t) ->
  Kirin.Html.t ->
  Kirin.Request.t ->
  Kirin.Response.t

(** [redirect address req] leaves the page for [address], with htmx and without it. A usual
    redirect is not enough for that: the browser follows it without a word to htmx, which
    then puts the other page into the target.

    {[
      let members_only handler req =
        match member req with
        | Some _ -> handler req
        | None -> Hx.redirect "/login" req
    ]}

    To show a part again after a form was sent, a usual redirect is right:
    [Kirin.redirect ~status:`See_other "/seats"]. *)
val redirect : string -> Kirin.Request.t -> Kirin.Response.t

(** [config ()] belongs into the [head] of every page. It makes htmx show an answer with the
    status 422, a form with its mistakes. By itself, htmx 2 shows no answer from 400 on.

    [settings] are {{:https://htmx.org/reference/#config}others}. These are for a page with a
    [Content-Security-Policy] that allows neither [eval] nor styles inside of the page:

    {[
      Hx.config
        ~settings:[ ("allowEval", `Bool false); ("includeIndicatorStyles", `Bool false) ] ()
    ]} *)
val config : ?settings:(string * Yojson.Safe.t) list -> unit -> Kirin.Html.t

(** {1 Requests}

    The address is one of this site, see {!Kirin.Url.path}. Without {!trigger}, a form makes
    the request when it is sent, a field when it has changed, and everything else when
    somebody clicks on it.

    A form sends its fields. Another element sends its own value, and those of the form
    around it, unless it is {!get}. With {!get} and {!delete} they are in the query of the
    address, and otherwise in the body.

    {b A form needs [a_method] and [a_action], too.} Until htmx has loaded, the browser sends
    the form itself. Without the two it puts all fields into the address of the page, so a
    password can be read in the address bar, in the history and in logs:

    {[
      form [ a_method `POST; a_action "/login"; Hx.post "/login" ]
        [ input [ a_type "password"; a_name "password" ]; button [] [ text "Log in" ] ]
    ]} *)

val get : string -> attribute
val post : string -> attribute
val put : string -> attribute
val patch : string -> attribute
val delete : string -> attribute

(** [trigger "input changed delay:300ms"] is when the element makes its request, in the
    {{:https://htmx.org/attributes/hx-trigger/}language of htmx}. What stands in brackets
    there is JavaScript, so nothing that a user has typed may be in it. *)
val trigger : string -> attribute

(** [boost true] makes htmx load what the links and forms inside of the element lead to, and put
    it in place of the [body]. [boost false] is for a part of that where it shall not. *)
val boost : bool -> attribute

(** {2 What is sent with it} *)

(** [include_ selector] sends the fields that [selector] finds, too. *)
val include_ : string -> attribute

(** [vals [ ("page", `Int 2) ]] sends these fields, too. *)
val vals : (string * Yojson.Safe.t) list -> attribute

(** The same for header fields. *)
val headers : (string * string) list -> attribute

(** {2 Before and while it is sent} *)

(** [confirm question] asks the user first. *)
val confirm : string -> attribute

(** [prompt question] asks for a text first. The handler gets it with {!Request.prompt}. *)
val prompt : string -> attribute

(** [indicator selector] shows the elements that [selector] finds, which have the class
    [htmx-indicator], until the answer is there. *)
val indicator : string -> attribute

(** [disabled_elt selector] disables these elements until the answer is there. *)
val disabled_elt : string -> attribute

(** [sync "closest form:abort"] is what happens with two requests at the same time, see
    {{:https://htmx.org/attributes/hx-sync/}hx-sync}. *)
val sync : string -> attribute

(** {1 Answers} *)

(** [target selector] is where the answer goes: a CSS selector, or one of the words of htmx,
    such as ["this"] and ["closest li"]. Without it, that is the element itself. *)
val target : string -> attribute

(** [swap style] is what the answer does there. *)
val swap : ?modifiers:Swap.modifier list -> Swap.t -> attribute

(** [select selector] takes this part of the answer only. *)
val select : string -> attribute

(** [swap_oob style] is for an element in an answer that goes somewhere else than the rest
    (out of band): to the element with the same [id], or to those that [target] finds. With
    [`Outer_html] the element itself goes there, and otherwise what is inside of it.

    {[
      Kirin.fragment
        (concat [ row seat; span [ a_id "free"; Hx.swap_oob `Outer_html ] [ textf "%d" free ] ])
    ]}

    A browser drops a [tr] or [td] that comes after another element, because it is in no
    table. {!Kirin.Html.template} around it keeps it. *)
val swap_oob : ?target:string -> Swap.part -> attribute

(** What the browser shows as the address of the page afterwards, and has in its history as a
    new entry: the address of the request, or another one. *)
val push_url : [ `Requested | `Unchanged | `Address of string ] -> attribute

(** The same, in place of the entry that is there. *)
val replace_url : [ `Requested | `Unchanged | `Address of string ] -> attribute

(** The element stays as it is when an answer has one with the same [id], such as a video that
    is playing. *)
val preserve : attribute

(** {1 Scripts} *)

(** [on event program] runs [program] at [event], like {!Kirin.Html.a_on}, but for every event,
    also for {{:https://htmx.org/events/}those of htmx}: [on "htmx:after-request" "this.reset()"].
    [program] is JavaScript, so nothing that a user has typed may be in it. htmx needs [eval] to
    run it. On a page that does not allow that (see {!config}), nothing happens.
    @raise Invalid_argument if [event] has a capital letter, which would be lost in the name
    of an attribute. The events of htmx have names without: [htmx:after-request] is
    [htmx:afterRequest]. *)
val on : string -> string -> attribute

(** {1 Modules} *)

module Swap = Swap
module Request = Request
module Response = Response
