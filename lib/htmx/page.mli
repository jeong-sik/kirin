(** What a handler answers to htmx. {!Kirin_htmx} describes these functions. *)

val respond :
  ?status:Http.Status.t ->
  layout:(Kirin.Html.t -> Kirin.Html.t) ->
  Kirin.Html.t ->
  Kirin.Request.t ->
  Kirin.Response.t

val redirect : string -> Kirin.Request.t -> Kirin.Response.t

val only_html :
  (Kirin.Request.t -> Kirin.Response.t) -> Kirin.Request.t -> Kirin.Response.t
