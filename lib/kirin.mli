(** Kirin - OCaml 5.x Eio-native Web Framework

    Direct-style async web framework with type-safe routing,
    middleware composition, and SSR integrations.

    {[
      let () = Kirin.start ~port:8000
        @@ Kirin.logger
        @@ Kirin.router [
             Kirin.get "/" (fun _ -> Kirin.html "Hello, Kirin!");
           ]
    ]}

    For SSR adapters, import directly: [Kirin_react], [Kirin_vue], etc.
    For sub-modules, use qualified paths: [Kirin.Cookie.get], [Kirin.Websocket.upgrade], etc.
*)

(** {1 Core Types} *)

type handler = Request.t -> Response.t
type middleware = handler -> handler
type route = Router.route

(** {1 Request Helpers} *)

(** What [:name] in the pattern of the route stands for, see {!Request.param}. *)
val param : string -> Request.t -> string

(** What the star at the end of the pattern stands for, see {!Request.rest}. *)
val rest : Request.t -> string list

(** The first field with this name in the query string. *)
val query : string -> Request.t -> string option

val body : Request.t -> string
val json_body : Request.t -> (Yojson.Safe.t, Json.error) result
val form_body : Request.t -> ((string * string) list, Urlencoded.error) result
val header : string -> Request.t -> string option

(** {1 Response Helpers} *)

val text : ?status:Http.Status.t -> string -> Response.t
val html :
  ?status:Http.Status.t -> ?doctype:bool -> string -> Response.t
val json : ?status:Http.Status.t -> Yojson.Safe.t -> Response.t
val json_string : ?status:Http.Status.t -> string -> Response.t

(** A page that is made with {!Html}, see {!Response.page}. *)
val page : ?status:Http.Status.t -> Html.t -> Response.t

(** A part of a page, for a script that puts it into one, see {!Response.fragment}. *)
val fragment : ?status:Http.Status.t -> Html.t -> Response.t

val empty : Http.Status.t -> Response.t
val redirect : ?status:Http.Status.t -> string -> Response.t
val redirect_permanent : string -> Response.t
val redirect_local :
  ?status:Http.Status.t -> default:string -> string option -> Response.t

(** An error, see {!Response.problem}. {!on_problem} decides how it looks. *)
val problem :
  ?kind:string ->
  ?title:string ->
  ?detail:string ->
  ?members:(string * Yojson.Safe.t) list ->
  Http.Status.t ->
  Response.t

val not_found : ?detail:string -> unit -> Response.t
val bad_request : ?detail:string -> unit -> Response.t
val server_error : ?detail:string -> unit -> Response.t
val with_header : string -> string -> Response.t -> Response.t
val with_status : Http.Status.t -> Response.t -> Response.t

(** {1 Response Inspection} *)

val response_body : Response.t -> Response.body
val response_status : Response.t -> int
val response_header : string -> Response.t -> string option

(** {1 Routing}

    {!Router} describes these. *)

val router :
  ?on_exception:(Request.t -> exn -> Printexc.raw_backtrace -> Response.t) ->
  route list ->
  handler

val get : string -> handler -> route
val post : string -> handler -> route
val put : string -> handler -> route
val patch : string -> handler -> route
val delete : string -> handler -> route
val head : string -> handler -> route
val options : string -> handler -> route

(** Routes below a prefix, and middlewares for everything there. *)
val scope : string -> middleware list -> route list -> route list

(** Middlewares for these routes. *)
val through : middleware list -> route list -> route list

(** {1 Middleware} *)

val logger : Middleware.t

(** Changes every response, also that to a failure, see {!Middleware.on_response}. *)
val on_response : (Request.t -> Response.t -> Response.t) -> Middleware.t

(** Decides how errors look, see {!Middleware.on_problem}. *)
val on_problem :
  (Request.t -> Http.Status.t -> Problem.t -> Response.t) -> Middleware.t

(** How many seconds the handlers have, see {!Middleware.time_limit}. *)
val time_limit : float -> Middleware.t

(** The addresses of the proxies in front of the server, see {!Proxies.trust}. Put
    it around everything that asks for {!Request.client}. *)
val behind_proxies :
  ?client:string -> ?scheme:string -> ?host:string -> string list -> Middleware.t

(** One address for a site, see {!Proxies.canonical}. *)
val canonical : ?from:string list -> string -> Middleware.t

(** Which pages of other sites may read the responses, see {!Cors.allow}. *)
val cors :
  ?credentials:bool -> ?expose:string list -> ?max_age:float -> Cors.origins -> Middleware.t

(** What browsers should not do with the responses, see {!Security_headers.add}. *)
val security_headers :
  ?frames:Security_headers.frames -> ?csp:string -> ?https_for:float -> Middleware.t

val timing : Middleware.t
val pipeline : Middleware.t list -> Middleware.t

(** {1 Server} *)

(** {!Server} describes these, and how a server stops. *)

val start :
  ?config:Server.config ->
  ?host:string ->
  ?port:int ->
  ?on_ready:(Eio.Net.Sockaddr.stream -> unit) ->
  handler ->
  unit

val run :
  ?config:Server.config ->
  ?host:string ->
  ?port:int ->
  ?stop:unit Eio.Promise.t ->
  ?on_ready:(Eio.Net.Sockaddr.stream -> unit) ->
  sw:Eio.Switch.t ->
  env:
    < net : _ Eio.Net.t ;
      clock : _ Eio.Time.clock ;
      mono_clock : _ Eio.Time.Mono.t ;
      domain_mgr : _ Eio.Domain_manager.t ;
      fs : Eio.Fs.dir_ty Eio.Path.t ;
      .. > ->
  handler ->
  unit

(** {1 Configuration} *)

type config = Server.config
val default_config : Server.config

(** How long the server waits for a client, and how much it takes. *)
module Limits = Kirin_http.Limits

(** {1 Files} *)

(** [static files] answers for the files of a directory, and leaves the other
    requests to the handler behind it. See {!Static}. *)
val static : Static.t -> (Request.t -> Response.t) -> Request.t -> Response.t

(** [file path] is a handler for one file. See {!Static.file}. *)
val file : ?content_type:string -> string -> Request.t -> Response.t

(** [attachment name response] is a download with a file name in any language. See
    {!Response.attachment}. *)
val attachment : string -> Response.t -> Response.t

(** {1 Cookie Shortcuts} *)

val cookie : Cookie.t -> Request.t -> string option
val cookies : Request.t -> (string * string) list
val set_cookie : Cookie.t -> string -> Response.t -> Response.t
val delete_cookie : Cookie.t -> Response.t -> Response.t
val cookie_signed :
  ?clock:_ Eio.Time.clock ->
  Cookie.Signed.t ->
  Request.t ->
  (string, [ `Missing | `Invalid | `Expired ]) result
val set_cookie_signed :
  ?clock:_ Eio.Time.clock ->
  Cookie.Signed.t -> string -> Response.t -> Response.t
val delete_cookie_signed : Cookie.Signed.t -> Response.t -> Response.t

(** {1 Compression} *)

(** See {!Compress.middleware}, which has more options. *)
val compress :
  ?min_size:int ->
  (Request.t -> Response.t) -> Request.t -> Response.t

(** {1 Rate Limiting} *)

(** [rate_limit 100 ~per:60.] lets each client send 100 requests in 60 seconds, to
    all routes together that this one value is put around, see {!Ratelimit}.
    {!Ratelimit.client} says who a client is, unless there is a [key].
    @raise Invalid_argument as {!Ratelimit.create} does. *)
val rate_limit : ?key:(Request.t -> string) -> per:float -> int -> Middleware.t

(** {1 Caching} *)

(** Answers with a 304 when the client has the page already. See
    {!Conditional.middleware}. *)
val etag : (Request.t -> Response.t) -> Request.t -> Response.t

(** [with_etag tag response] names the version of a page, for {!etag}. *)
val with_etag : Etag.t -> Response.t -> Response.t

(** [cache_control policy] says for a group of routes who may keep the answers, and
    for how long. See {!Cache_control.middleware}. *)
val cache_control :
  Cache_control.t -> (Request.t -> Response.t) -> Request.t -> Response.t

(** {1 Streaming} *)

(** See {!Response.stream}. *)
val stream :
  ?status:Http.Status.t ->
  ?headers:(string * string) list ->
  ?length:int -> ((string -> unit) -> unit) -> Response.t

(** {1 Template Shortcuts} *)

type template = Template.t
type template_context = Template.context
val template_parse : string -> (template, Template.error) result
val template_parse_exn : string -> template
val template_context_empty : template_context
val template_context : (string * string) list -> template_context
val template_context_of : (string * Yojson.Safe.t) list -> template_context
val template_render :
  ?partials:Template.partials -> template_context -> template -> string
val template_html :
  ?partials:Template.partials -> template_context -> template -> Response.t
val template_interpolate : string -> (string * string) list -> string
val html_escape : string -> string

(** {1 TLS Shortcuts} *)

val tls_config :
  cert_file:string ->
  key_file:string ->
  ?ca_file:string ->
  ?alpn:string list -> unit -> Tls_config.t Tls_config.result
val tls_from_pem :
  certificate:string ->
  private_key:string ->
  ?ca_cert:string -> ?alpn:string list -> unit -> Tls_config.t
val tls_dev : unit -> Tls_config.t
val tls_validate : Tls_config.t -> unit Tls_config.result
val tls_error_string : Tls_config.error -> string

(** {1 Typed input} *)

(** [validated schema handler] reads the JSON body with [schema] and gives the
    value to [handler]. A request that does not fit gets the answer of
    {!Input.response}, and [handler] does not run. The Content-Type has to be
    [application/json], or to end in [+json]: see {!Input.json}. *)
val validated :
  'a Schema.t -> ('a -> Request.t -> Response.t) -> Request.t -> Response.t

(** The same for the query string. *)
val validated_query :
  'a Schema.fields -> ('a -> Request.t -> Response.t) -> Request.t -> Response.t

(** The same for a body that is an HTML form, also one with files: see
    {!Input.form}. *)
val validated_form :
  'a Schema.fields -> ('a -> Request.t -> Response.t) -> Request.t -> Response.t

(** {1 Modules} *)

module Html = Html
module Url = Url
module Json = Json
module Urlencoded = Urlencoded
module Request = Request
module Response = Response
module Problem = Problem
module Router = Router
module Middleware = Middleware
module Server = Server
module Static = Static
module Media_type = Media_type
module Fs_compat = Fs_compat
module Time_compat = Time_compat
module Cookie = Cookie
module Signed = Signed
module Secret = Secret
module Cross_origin = Cross_origin
module Etag = Etag
module Conditional = Conditional
module Cache_control = Cache_control
module Multipart = Multipart
module Compress = Compress
module Ratelimit = Ratelimit
module Ip = Ip
module Proxies = Proxies
module Cors = Cors
module Security_headers = Security_headers
module Template = Template
module Tls_config = Tls_config
module Trace = Trace
module Pool = Pool
module Cache = Cache
module Websocket = Websocket
module Hub = Hub
module Sse = Sse
module Logger = Logger
module Cluster = Cluster
module Schedule = Schedule
module Health = Health
module Metrics = Metrics
module Db = Db
module Migrate = Migrate
module Query = Query
module Graphql = Graphql_adapter
module Graphql_relay = Graphql_relay
module Openapi = Openapi
module Grpc = Grpc
module Mcp = Mcp_adapter
module WebRTC = Webrtc_adapter
module Secure_random = Kirin_secure_random

type webrtc_connection_state = Webrtc_adapter.connection_state =
  | New | Connecting | Connected | Disconnected | Failed | Closed
module I18n = I18n
module Schema = Schema
module Input = Input
module Testing = Testing
