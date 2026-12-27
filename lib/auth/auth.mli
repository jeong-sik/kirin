(* with
   module Api = Kirin.Api
   module Schema = Kirin.Schema
   type login = { user_id : int }
   type user = { id : int; name : string }
   module Users : sig val rename : int -> string -> unit end *)
(** Who sends a request, and whether they may.

    A check finds that out. It gives the principal, the one who sent the request,
    as a value of a type of your own, or it refuses. {!require} puts a check in
    front of a handler, which gets the principal as its first argument. So the
    handler cannot run without the check, and there is no table of the request
    in which it would have to look a user up.

    {[
      open Kirin_auth

      type role = Member | Admin
      type user = { id : int; name : string; role : role }

      (* [sessions] is a [Session.t], and [find_user] looks into the database. *)
      let user =
        Session.check sessions
        |> Auth.and_then (fun { user_id } ->
             match find_user user_id with
             | Some user -> Ok user
             | None -> Error Auth.Unknown)

      let admin = Auth.only (fun user -> user.role = Admin) user

      let account user _req = Kirin.text ("Hello " ^ user.name)

      let routes =
        [ Kirin.get "/account" (Auth.require ~login:"/login" user account);
          Kirin.post "/articles" (Auth.require admin publish) ]
    ]}

    To make sure that every route names its rule, let the routes of the
    application be made by functions that ask for it:

    {[
      let get path rule handler = Kirin.get path (rule handler)

      let routes =
        [ get "/" Auth.everyone home;
          get "/account" (Auth.require ~login:"/login" user) account ]
    ]}

    A route without a rule then does not compile.

    A check runs when the request arrives. A WebSocket or an event stream that is
    open goes on when the login behind it has ended.

    Checks are immutable, and any domain may use them.

    @since 3.0.0
    @status stable *)

(** Why somebody may not. *)
type refusal =
  | Unknown
      (** We do not know who it is, because they said nothing or something wrong.
          The answer is 401, or the login page. *)
  | Forbidden  (** We know who it is, and they may not. The answer is 403. *)
  | Answer of Kirin.Response.t
      (** Another answer, such as [Kirin.problem `Service_unavailable] when the
          database is down. *)

(** Finds a principal of type ['p]. *)
type 'p check

(** {1 Checks} *)

(** [bearer verify] is for a client that sends [Authorization: Bearer <token>]
    (RFC 6750). [verify] gets the token, and returns the principal, or
    [Error Unknown] if the token is not valid. [Kirin_oauth.Jwt.verify] reads tokens that
    are JWTs.

    [parameters] go into the [WWW-Authenticate] of a 401 that this check causes,
    where [error="invalid_token"] is added when a token was there. The default is
    [[ ("realm", "api") ]]. The [resource_metadata] of a protected resource belongs
    there (RFC 9728).

    @raise Invalid_argument if [parameters] is empty or cannot stand in a header. *)
val bearer :
  ?parameters:(string * string) list ->
  (string -> ('p, refusal) result) ->
  'p check

(** [api_key verify] is for a client that sends a key in the header [header],
    which is [X-API-Key] unless given. Compare it to a secret with
    {!Kirin.Secret.equal}. If there are many keys, store a hash of each, and look
    for the hash. *)
val api_key : ?header:string -> (string -> ('p, refusal) result) -> 'p check

(** [make ~reads ~challenge f] is a check of your own.

    [reads] are the names of the headers that [f] looks at. They go into the
    [Vary] of the response, so that a cache does not take the answer for one
    client as the answer for another one.

    [challenge] is a scheme with its parameters, such as
    [("Negotiate", [])]. HTTP wants a 401 to say in [WWW-Authenticate] how a
    client can log in.

    [credentials] is what a client sends, for the document of a route with {!input}. One
    of them is enough. When [reads] is [Authorization] alone, it is that header with the
    scheme of [challenge], unless you say something else.

    @raise Invalid_argument if one of them cannot stand in a header. *)
val make :
  ?credentials:Kirin.Api.credentials list ->
  reads:string list ->
  challenge:string * (string * string) list ->
  (Kirin.Request.t -> ('p, refusal) result) ->
  'p check

(** {1 Combining them} *)

(** [and_then f check] goes on with the principal of [check]: it looks up the
    user that a token names, for example, or refuses some of them. *)
val and_then : ('p -> ('q, refusal) result) -> 'p check -> 'q check

(** [only may check] refuses a principal for which [may] is [false], as
    {!Forbidden}. *)
val only : ('p -> bool) -> 'p check -> 'p check

(** [first checks] tries one check after another, and takes the first principal:
    a page and a command line tool can use one route, the one with a session and
    the other one with a token. If every check refuses, the answer is that of the
    first one that did not say {!Unknown}. If all of them did, it is a 401 that
    names every way to log in.
    @raise Invalid_argument if [checks] is empty. *)
val first : 'p check list -> 'p check

(** {1 Rules for routes} *)

(** [require check handler] calls [handler] with the principal, and answers itself
    if [check] refuses.

    With [login], the path of a login page, a browser that opens a page is sent
    there instead of getting a 401. The page that it wanted is in the query as
    [next], and {!Kirin.redirect_local} leads back to it after the login. A form
    without an [action] goes to the address of its page, with [next] still in it.
    A request that a script makes, or a program, gets the 401.

    [fun handler -> require check (fun _ -> handler)] is a middleware for
    {!Kirin.scope}, when the handlers do not need the principal.

    The 401 and the 403 are problems, see {!Kirin.Response.problem}: a
    {!Kirin.on_problem} around the routes decides how they look.

    {b Caches.} What the handler answers is for this principal, and so is what the
    client gets for an exception of the handler. The response gets
    [Cache-Control: private, no-store], unless it has one with [private],
    [no-store] or [no-cache]. So a cache that several people share never stores it.

    @raise Invalid_argument if [login] is not a path of this site. *)
val require :
  ?login:string ->
  'p check ->
  ('p -> Kirin.Request.t -> Kirin.Response.t) ->
  Kirin.Request.t ->
  Kirin.Response.t

(** [input check] is the principal, for a route that says what it reads, see
    {!Kirin.Api}:
    {[
      let rename =
        Api.put "/account/name"
          Api.(
            let+ user = Auth.input user
            and+ name = json Schema.(obj (field "name" (string ()))) in
            (user, name))
          ~answers:[ Api.empty `No_content ]
          (fun (user, name) _req ->
            Users.rename user.id name;
            Kirin.empty `No_content)
    ]}
    Everybody else gets the answer of {!require}, and the document says what a client has to
    send. Inputs are read one after the other, so this one belongs to the front.

    @raise Invalid_argument if nobody has told {!make} the [credentials] of [check], and as
    {!Kirin.Api.custom} does. *)
val input : 'p check -> 'p Kirin.Api.input

(** [optional check handler] calls [handler] with [None] if [check] finds nobody, or
    somebody who may not. An {!Answer} of the check is the answer here too.

    What a handler answers to [None] is the same for everybody, so it may set a
    [Cache-Control] that lets a shared cache store it. Many of these caches, those
    of content delivery networks among them, ignore [Vary]. They then show this
    page to people who are logged in. *)
val optional :
  'p check ->
  ('p option -> Kirin.Request.t -> Kirin.Response.t) ->
  Kirin.Request.t ->
  Kirin.Response.t

(** No check. It returns the handler as it is. *)
val everyone :
  (Kirin.Request.t -> Kirin.Response.t) -> Kirin.Request.t -> Kirin.Response.t

(** [run check req] is what [check] says about [req], for code that writes its own
    answers: a function that tells an MCP server who is calling, for example. A
    handler is better behind {!require}, which also answers those who may not, and
    keeps shared caches out. *)
val run : 'p check -> Kirin.Request.t -> ('p, refusal) result
