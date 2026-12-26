(** What the server knows about a visitor from one request to the next.

    The browser gets a cookie with a random id, and the data stay on the server, as
    a value of a type of your own. {!create} is called once, when the application
    starts:

    {[
      open Kirin_auth

      type login = { user_id : int; team : string }

      let logins =
        Session.create
          ~store:(Session_store.memory ())
          ~idle:(30 * 60)
          ~lifetime:(12 * 60 * 60)
          ~to_json:(fun { user_id; team } ->
            `Assoc [ ("user_id", `Int user_id); ("team", `String team) ])
          Kirin.Schema.(
            obj
              (let+ user_id = field "user_id" (int ())
               and+ team = field "team" (string ()) in
               { user_id; team }))
          "login"

      let log_in { user_id; team } req =
        Session.start logins req { user_id; team } (Kirin.redirect "/account")

      let log_out req = Session.stop logins req (Kirin.redirect "/")

      let account =
        Auth.require (Session.check logins) (fun { user_id; _ } _req ->
          Kirin.text (Printf.sprintf "You are user %d" user_id))

      let change_team team req =
        Session.update logins req
          (fun login -> ({ login with team }, ()))
          (fun _ -> Kirin.redirect "/account")
    ]}

    {b A visitor for whom nothing is stored has no session and gets no cookie.}
    Only {!start}, and {!update} with [~initial], set the cookie, and only {!stop}
    deletes it.

    {b When a session ends.} [idle] seconds after its last request, or [lifetime]
    seconds after its start, whatever the browser does, and at once with {!stop}.
    To save writes, not every request is noted: a session may end up to a tenth of
    [idle] early. A release that changes the two times does so for all sessions.
    Longer times count from the next request on, if it comes before the old end.

    {b Requests at the same time.} The store holds the truth, and nothing is kept
    between two calls of these functions. A change by {!update} is made to the data
    that are there at that moment, in one step, so no two changes of one session
    can lose each other, in whatever fiber, domain or process they are made. Which
    one comes first is not defined. After {!stop}, and for the old session after
    {!start}, no check accepts the id any more, and an {!update} that is still on
    its way finds no session.

    {b After a deployment} the data of a running session may no longer fit the
    schema. Then there is no session, and people log in once more. The data stay in
    the store until their time is over, because a server with the release of before
    can still read them, and kirin logs a warning at each request that comes with
    them. To spare people the login, give a new field a default in the schema. It
    has to be one that the field accepts, because {!update} writes it. While servers
    of two releases run side by side, a change made by the older one drops the
    fields that it does not know. {!check} drops nothing.

    To end all sessions of one user, after a new password for example, store a
    number with the user and a copy of it in the session, compare the two in a
    check, and change the one with the user.

    {b Forged requests.} The cookie is [SameSite=Lax], so a request from a page of
    another site comes without it, unless somebody follows a link. Put
    {!Kirin.Cross_origin.protect} around the application as well: for browsers, a
    subdomain is the same site.

    @since 3.0.0
    @status stable *)

(** Sessions with data of type ['a]. They may be used by any domain. *)
type 'a t

(** [create ~store ~idle ~lifetime ~to_json schema purpose] declares sessions whose
    data [to_json] writes and [schema] reads. [idle] and [lifetime] are in seconds.

    [purpose] is a text of your choice that no other kind of session in this store
    has, in any program: ["login"], or ["shop login"] if two programs share a
    database. A session that was started for one purpose is not there for any other
    one. A release that changes the text ends all sessions.

    [cookie] is [Kirin.Cookie.make "__Host-session"] unless given: the browser sends
    it over HTTPS only, and forgets it when it closes. To keep people logged in after
    that, give it a [max_age], the same as [lifetime]. For development without HTTPS
    in a browser that makes no exception for [localhost], use
    [Kirin.Cookie.make ~secure:false "session"].

    Two kinds of sessions, one for people who have logged in and one for the cart
    of everybody, need two purposes and two cookies. The cookies keep them apart in
    a browser. But a client can send the id of one in the cookie of the other, and
    then only the purpose tells them apart.

    [clock] tells the time. The default is {!Kirin.Time_compat}, which the server
    sets.

    @raise Invalid_argument if [idle] or [lifetime] is not positive. *)
val create :
  ?clock:_ Eio.Time.clock ->
  ?cookie:Kirin.Cookie.t ->
  store:Session_store.t ->
  idle:int ->
  lifetime:int ->
  to_json:('a -> Yojson.Safe.t) ->
  'a Kirin.Schema.t ->
  string ->
  'a t

(** [check t] finds the data of the session, for {!Auth.require} and
    {!Auth.optional}. *)
val check : 'a t -> 'a Auth.check

(** [start t req data resp] starts a session with [data], and puts its cookie on
    [resp]. The id is always a new one, and the session that [req] had, if any, has
    ended: an id that somebody planted in the browser before the login is worth
    nothing after it. To take something over from the old session, read it with
    {!check} first.

    No cache stores the response: it gets [Cache-Control: private, no-store].

    @raise Invalid_argument if [schema] does not accept what [to_json] makes of
    [data]: the next request could not read it. *)
val start : 'a t -> Kirin.Request.t -> 'a -> Kirin.Response.t -> Kirin.Response.t

(** [update t req change respond] changes the data. [change data] is the new data,
    and a result of your own: the answer is [respond (Some result)]. When another
    request changes the same session at that moment, [change] is called again with
    what the other one stored, and only the last call counts. So it should do
    nothing but compute. [respond] runs once, after the change is stored.

    If [req] has no session, the answer is [respond None]. With [initial] it is
    another one: a session with the data of [change initial] starts, as with
    {!start}, and [respond] gets the result.

    {[
      let add_to_cart item req =
        Session.update carts req ~initial:[]
          (fun items -> (item :: items, ()))
          (fun _ -> Kirin.redirect "/cart")
    ]}

    What [change] takes out is taken once, also when two requests come at the same
    time. Here it is a list of messages for the next page:

    {[
      let settings req =
        Session.update messages req
          (fun texts -> ([], texts))
          (fun texts -> settings_page (Option.value texts ~default:[]))
    ]}

    Two requests of a browser that has no session yet start two, and the browser
    keeps one of them.

    @raise Invalid_argument as {!start} does. *)
val update :
  ?initial:'a ->
  'a t ->
  Kirin.Request.t ->
  ('a -> 'a * 'b) ->
  ('b option -> Kirin.Response.t) ->
  Kirin.Response.t

(** [stop t req resp] ends the session of [req], if there is one, and makes the
    browser forget the cookie. *)
val stop : 'a t -> Kirin.Request.t -> Kirin.Response.t -> Kirin.Response.t

(** {1 When the store cannot answer}

    Then all of these functions answer with a 503 and not with the response that
    they were given, and the reason goes to the log. Nobody is told that they are
    logged in, or out, when they are not. The 503 is a {!Kirin.Response.problem}.

    After the 503 of an {!update} the change may be stored all the same: the
    connection can break when the database has done its work, and before its answer
    comes. A client that sends the request again then makes the change twice. *)
