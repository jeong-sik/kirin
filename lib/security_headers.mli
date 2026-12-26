(** What browsers should not do with the responses of this server.

    {[
      let one_year = 365. *. 24. *. 3600.
      let app = Kirin.security_headers ~https_for:one_year @@ Kirin.router routes
    ]}

    @since 3.0.0
    @status stable *)

(** Who may show a page of this server in a frame of theirs. [`Only origins] are
    those and nobody else, so it needs the own origin when pages of this server show
    each other. *)
type frames = [ `Same_origin | `Nobody | `Only of string list | `Anybody ]

(** [add handler] adds these header fields to all responses of [handler], also to
    errors. What a response has already stays as it is: a page with a
    [Content-Security-Policy] or an [X-Frame-Options] of its own says itself who may
    show it.

    - [X-Content-Type-Options: nosniff]: a browser takes the [Content-Type] as it is.
      Otherwise it may run an uploaded text as a script.
    - [Content-Security-Policy: frame-ancestors 'self'], or what [frames] says. In a
      frame, somebody else can lay your page under a button of theirs, and the click
      of a user goes to your page.
    - [Content-Security-Policy] with the text of [csp], if there is one. Browsers
      apply it along with the one for [frames].
    - [Strict-Transport-Security] with [https_for], if there is one: for so many
      seconds, a browser that has been here uses HTTPS only for this host, and lets
      nobody click away a wrong certificate. There is no way back for it before that
      time is over, except with [~https_for:0.] over HTTPS. The field is left out
      when {!Request.scheme} is [`Http].

    @param frames the default is [`Same_origin].
    @raise Invalid_argument if one of [frames] is no origin, [csp] cannot be sent, or
    [https_for] is less than 0 or not a number. *)
val add :
  ?frames:frames ->
  ?csp:string ->
  ?https_for:float ->
  Middleware.t

(** [script_hash script] is how a [csp] allows one script inside of a page: that with
    exactly the text [script] between [<script>] and [</script>]. A line may end in LF, CR
    or both: to a browser, they are the same.

    {[
      let csp = "script-src 'self' " ^ Kirin.Security_headers.script_hash theme_js
    ]}

    A page with such scripts is the same for everybody, so it can be cached. With a
    nonce, every response has to be another one. *)
val script_hash : string -> string
