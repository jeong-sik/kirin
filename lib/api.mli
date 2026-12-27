(* with
   module Users : sig val rename : int -> string -> 'user option end
   module Shops : sig val find : string -> 'shop option end *)
(** Routes that say what they read and what they answer, and the OpenAPI document that is
    made from them.

    {[
      module Api = Kirin.Api
      module Schema = Kirin.Schema

      type user = { id : int; name : string }

      let user =
        Schema.(
          named "User"
            (obj
               (let+ id = field "id" (int ())
                and+ name = field "name" (string ()) in
                { id; name })))

      let rename =
        Api.put "/users/:id" ~summary:"Gives a user another name"
          Api.(
            let+ id = path Schema.(field "id" (int ~minimum:1 ()))
            and+ name = json Schema.(obj (field "name" (string ~max_length:100 ()))) in
            (id, name))
          ~answers:[ Api.answer `OK user; Api.problem `Not_found ]
          (fun (id, name) _req ->
            match Users.rename id name with
            | Some { id; name } -> Kirin.json (`Assoc [ ("id", `Int id); ("name", `String name) ])
            | None -> Kirin.not_found ())

      let routes = [ rename; Kirin.get "/" home ]

      let app =
        Kirin.router
          (Kirin.get "/openapi.json" (Api.document ~title:"Users" ~version:"1" routes)
           :: routes)
    ]}

    {b What comes in} is read before the handler runs, with the same words that the
    document is made of. So the document cannot ask for something else than the server does.
    In a query or a form the server also takes what browsers send, such as [on] for a ticked
    checkbox, see {!Schema.decode_pairs}. A request that does not fit gets the answer of
    {!Input.response}, which names everything that is wrong with this input, and the handler
    does not run.

    {b What goes out} is made by the handler, as everywhere, and the server does not compare
    it with [answers]. Tests do that, see {!differs}.

    {b The routes} are ordinary ones: they go into {!Router.router}, {!Router.scope} and
    {!Router.through} together with the others.

    @since 3.0.0
    @status stable *)

(** {1 What a route reads} *)

(** Something that a route reads from each request, and that becomes an ['a]. *)
type 'a input

(** For a route that reads nothing: [Api.get "/users" Api.nothing ~answers list_users],
    where [list_users] gets [()]. *)
val nothing : unit input

(** The parameters of the pattern: all of them, and no others. Those in the prefix of a
    {!Router.scope} around the route are parameters of the pattern too. When many routes
    share one, define it once:
    {[ let team = Api.path Schema.(field "team" (int ())) ]}

    An id that cannot be one is a 400, like everything else that does not fit, and not a
    404. A program that gets a 404 may take a user for deleted and forget them, but here the
    program itself is wrong, and the answer says where. *)
val path : 'a Schema.fields -> 'a input

(** The query string, see {!Input.query}. A list is its name once for each item, here and in
    a {!form}, so an empty one is not there at all. One that may be empty needs a default,
    or is an {!Schema.optional_field}. Of any other the document says that it has at least
    one item. *)
val query : 'a Schema.fields -> 'a input

(** Header fields. Their names ignore case. *)
val header : 'a Schema.fields -> 'a input

(** The body as JSON, see {!Input.json}. *)
val json : 'a Schema.t -> 'a input

(** The body as an HTML form, see {!Input.form}. With a {!Schema.file} it has to be
    [multipart/form-data]. *)
val form : 'a Schema.fields -> 'a input

(** Inputs are read in the order in which they are written, and the first one that does not
    fit answers. So ask first who it is: a stranger should not make the server read a body. *)
val ( and+ ) : 'a input -> 'b input -> ('a * 'b) input

val ( let+ ) : 'a input -> ('a -> 'b) -> 'b input

(** {2 Something else} *)

(** How a request can say who has sent it. *)
type credentials =
  | Authorization of string
      (** The header [Authorization] with this scheme, such as ["Bearer"]. *)
  | Header of string  (** A secret in the header with this name, such as ["X-API-Key"]. *)
  | Cookie of string  (** A secret in the cookie with this name. *)

(** [custom rule] is a value that [rule] finds. It gets the rest of the work as a function,
    and calls that with the value or answers itself:
    {[
      let shop =
        Api.custom (fun continue req ->
          match Option.bind (Kirin.Request.host req) Shops.find with
          | Some shop -> continue shop req
          | None -> Kirin.not_found ())
    ]}
    For somebody who has logged in there is [Kirin_auth.Auth.input].

    [credentials] is for a rule that asks who it is. The document then says that a request
    needs one of them. It says nothing about other things that [rule] looks at.

    [rule] may be called again for each request, so what has to stay, such as a counter,
    has to be made outside of it.
    @raise Invalid_argument
      if a name in [credentials] has other characters than letters, digits, [.], [_] and
      [-]: OpenAPI has no others there. *)
val custom :
  ?credentials:credentials list -> (('a -> Router.handler) -> Router.handler) -> 'a input

(** {1 What a route answers}

    [description] says when the answer comes, for people. Without it, the document has the
    words of the status, such as "Created". *)

(** What a route answers with one status. *)
type answer

(** JSON. The schema can be the one that also reads such values. Then a field with a default
    is one that may be missing in the answer, too, for those who read the document. *)
val answer : ?description:string -> Http.Status.t -> 'a Schema.t -> answer

(** No body, as in {!Response.empty} and {!Response.redirect}. *)
val empty : ?description:string -> Http.Status.t -> answer

(** Everything else, such as ["text/csv"], ["image/*"] for any picture, or
    ["text/event-stream"] for {!Sse}. *)
val data : ?description:string -> content_type:string -> Http.Status.t -> answer

(** An error that the reader should know about. The document says for each route that there
    can be a {!Response.problem}, so none of them has to be listed. It says that also of a
    status from 400 on that is declared in another way, because Kirin itself answers a
    request that does not fit, before the handler runs. *)
val problem : ?description:string -> Http.Status.t -> answer

(** {1 Routes} *)

(** What it takes to declare a route: the pattern, what it reads, what it answers, and the
    handler, which gets what was read.

    [summary] is a few words, and [description] may be long. A viewer groups the routes by
    [tags]. [id] is the name for programs that make a client out of the document. Without
    one it is made of the method and the pattern: [put_users_by_id] for PUT and
    ["/users/:id"]. Two patterns can give the same, as ["/blog/posts"] and ["/blog-posts"]
    do, and then {!document} asks for an [id] of one of them.

    @raise Invalid_argument for a {{!section:mistakes}mistake} in the declaration. *)
type 'a declaration =
  ?summary:string ->
  ?description:string ->
  ?tags:string list ->
  ?id:string ->
  string ->
  'a input ->
  answers:answer list ->
  ('a -> Router.handler) ->
  Router.route

val get : 'a declaration
val post : 'a declaration
val put : 'a declaration
val patch : 'a declaration
val delete : 'a declaration

(** These methods, and no others, can be in a document. *)
val route :
  [ `DELETE | `GET | `HEAD | `OPTIONS | `PATCH | `POST | `PUT | `TRACE ] -> 'a declaration

(** {1 The document} *)

(** [document ~title ~version routes] is a handler that answers with the OpenAPI 3.1
    document of [routes]. Give it the list that the router gets, so that it knows the
    prefixes. Routes that were made without this module, as with {!Router.get}, are not in
    the document.

    The document is made once, when [document] gets its routes.

    [version] is that of the API. [description] may be long. [servers] are the addresses of
    the API, such as ["https://api.example.com"], for a document that is read elsewhere.
    Without them they are where the document has come from.

    Kirin has no page that shows the document to people. Swagger UI, Redoc, Scalar and the
    like open its address, and [docs/API.md] has a route with one of them.

    {b What is not in it:}
    - what {!Schema.json_schema} cannot say, such as what a {!Schema.map} checks, and the
      default of a field;
    - what a middleware around the route asks for or answers, how a {!Middleware.on_problem}
      writes errors, and the headers of answers;
    - the limits of the server, such as the length of a body and the number of its fields;
    - that a login is optional: a route with [credentials] asks for one of them;
    - how a text is read, in a path, a query, a header or a form. [2.0] is no whole number
      there, and an empty text counts as missing for a field that may be missing, see
      {!Schema.decode_pairs}. In a path a text cannot be [.] or [..], and in a form a file
      needs a file name.

    @raise Invalid_argument for a {{!section:mistakes}mistake} in one of the routes. *)
val document :
  ?description:string ->
  ?servers:string list ->
  title:string ->
  version:string ->
  Router.route list ->
  Router.handler

(** The same document as a value, for a program that writes it into a file. *)
val to_json :
  ?description:string ->
  ?servers:string list ->
  title:string ->
  version:string ->
  Router.route list ->
  Yojson.Safe.t

(** {1 In tests} *)

(** [differs routes req response] says in words what [response] has that the route of [req]
    has not declared, and is [None] when there is nothing. [routes] is the list that the
    router gets, as for {!document}: the route is found by its whole pattern, with the
    prefixes of its scopes. Around the router of a test, every request of the test checks
    the document:
    {[
      let as_declared handler req =
        let response = handler req in
        Option.iter failwith (Api.differs routes req response);
        response

      let app = as_declared (Kirin.router routes)
    ]}

    It compares the status, the type of the content, and a body of JSON with its schema.
    What a middleware of the route has answered counts as well: a client gets it from this
    route. These are no differences:
    - a {!Response.problem}, or a page of HTML, with a status from 400 on, because the
      document says of every error that there can be one. The [errors] of a problem have to
      look like those of {!Schema.Error.to_json};
    - a HEAD without a body, which the router sends to the route for GET;
    - a 304 or a 206, which {!Conditional} makes of a 200 when a request asks for it.

    A body that is written while it is sent is not looked at, because it may have no end, nor
    is one that is compressed. For a request without a route, and for a route that has
    declared nothing or is not in [routes], there is nothing to compare. *)
val differs : Router.route list -> Request.t -> Response.t -> string option

(** {1:mistakes Mistakes}

    A declaration that cannot be right raises [Invalid_argument] when the program starts.
    The text names the route.

    {b The functions for routes} do that for
    - a second body, and any body for GET, HEAD and TRACE;
    - a parameter that is read twice;
    - no answers at all, two with the same status, and one that cannot be sent: a body with a
      204, a {!problem} with a status below 400, or a 1xx other than 101;
    - a pattern with a star at the end. OpenAPI has nothing for it: such a route is made with
      {!Router.get}, and is not in the document;
    - a field that OpenAPI cannot describe in its place. A {!Schema.file} can only be in a
      form. A parameter or a field of a form cannot be [null], but it can be missing, see
      {!Schema.optional_field}. In the path and in a header it cannot be a list, and in the
      query no list of objects. And it has to be written in one way for all of its values: as
      JSON if it is an object or a list, and otherwise as a plain text;
    - the headers [Accept], [Authorization], [Content-Type] and [Cookie]. OpenAPI describes
      them elsewhere.

    {b {!Router.router} and {!document}} compare the parameters of the pattern with those of
    {!path}. They are the first to know the prefixes of all scopes.

    {b {!document}} does it for
    - two routes with one id;
    - two schemas with one name. The one of all errors is [ProblemDetails];
    - two patterns that differ only in the names of their parameters, as ["/users/:id"] and
      ["/users/:user"] do. OpenAPI takes them for the same path. *)
