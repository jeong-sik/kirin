(* with
   module Mcp = Kirin_mcp
   module Weather : sig val find : 'a val to_string : 'a end
   module Orders : sig val find : 'a end
   module Plugins : sig val tools : 'a end
   module Users : sig val id : 'a val is_staff : 'a val of_token : 'a end
   val server : unit Mcp.t
   val access : unit Mcp.access *)
(** A server for the Model Context Protocol (MCP): it lets a program that works
    with a language model use what an application can do and knows.

    {[
      module Mcp = Kirin_mcp

      let forecast =
        Mcp.tool "forecast" ~description:"The weather of the next days in a city" ~read_only:true
          Kirin.Schema.(
            let+ city = field "city" (string ()) ~description:"in English, such as Seoul"
            and+ days = field ~default:3 "days" (int ~minimum:1 ~maximum:7 ()) in
            (city, days))
          (fun _ (city, days) ->
            match Weather.find city ~days with
            | Some weather -> Ok [ Mcp.text (Weather.to_string weather) ]
            | None -> Error ("There is no weather for " ^ city))

      let server = Mcp.server ~name:"weather" ~version:"1.0.0" [ forecast ]
      let () = Kirin.start (Kirin.router (Mcp.routes server ~access:Mcp.anyone))
    ]}

    A server is a value that never changes, and {!server_for} chooses one for each
    request. {!routes} puts it into a web application, and {!stdio} serves it to the
    program that has started this one.

    It speaks the revision 2026-07-28 of the protocol, in which every request
    stands for itself, and 2025-11-25 and 2025-06-18, in which a client begins
    with a handshake. The functions below are the same for all of them. *)

(** {1 Calls} *)

(** What a function gets besides its input. ['p] is what the application knows
    about the caller, see {!val-access}.

    The function runs in a fiber of its own, and may take as long as it needs.
    When the client leaves or cancels the call, it is cancelled the way Eio does
    that. What it raises is logged, and the client gets to know no more than that
    it has failed. The same goes for what a {!Kirin.Schema.map} raises that reads
    its input. *)
type 'p call

(** Who is calling. *)
val principal : 'p call -> 'p

(** [progress call value] tells the client how far the work is, [total] being the
    end, if that is known. Every report has to have a higher [value] than the one
    before: others are not sent, and neither are reports to a client that has not
    asked for them.

    It never waits, and can be called from every domain. A client that is slow
    gets only the last one of several reports.
    @raise Invalid_argument if [message] is not UTF-8. *)
val progress : 'p call -> ?total:float -> ?message:string -> float -> unit

(** {1 Contents}

    Every function raises [Invalid_argument] for a text that is not UTF-8. The
    protocol has no other: such bytes go into an {!image}, an {!audio} or a
    {!binary}. *)

(** A part of an answer. *)
type content

val text : string -> content

(** [image ~mime bytes], for example with ["image/png"]. *)
val image : mime:string -> string -> content

(** [audio ~mime bytes], for example with ["audio/wav"]. *)
val audio : mime:string -> string -> content

(** What a resource holds. *)
type document

(** A text. *)
val document : ?mime:string -> string -> document

(** Any bytes. *)
val binary : ?mime:string -> string -> document

(** [embed ~uri document] is the document itself, with the address under which it
    can be found. *)
val embed : uri:string -> document -> content

(** [link ~name uri] is only the address of one, which the client may read
    later. *)
val link :
  ?title:string -> ?description:string -> ?mime:string -> name:string -> string -> content

(** {1 What a server has}

    Texts have to be UTF-8 here too: names and descriptions, and what a schema
    says about its fields. *)

(** A tool, a resource or a prompt. In a file of its own its type has to be
    written down, since nothing there says who the callers are:
    [let forecast : unit Mcp.feature = ...] *)
type 'p feature

(** [tool name input run] is something that a model can decide to use. It reads
    the [description] and what the fields of [input] are for
    ({!Kirin.Schema.field}). A tool without input has [Kirin.Schema.return ()].

    [run] gets the decoded input. [Error] is for the model too: it can see what
    was wrong and try something else. The same goes for input that does not fit;
    then [run] is not called.

    The hints are for the client, which may ask people before a call that changes
    something. Without them it has to expect the worst. [read_only]: the tool
    changes nothing. [destructive]: it may delete or overwrite something.
    [idempotent]: to call it again with the same input changes nothing more.
    [open_world]: it deals with things outside of the application, such as the
    web.
    @raise Invalid_argument
      if [name] is anything but 1 to 128 letters, digits, [_], [-] and [.] *)
val tool :
  ?title:string ->
  ?read_only:bool ->
  ?destructive:bool ->
  ?idempotent:bool ->
  ?open_world:bool ->
  description:string ->
  string ->
  'i Kirin.Schema.fields ->
  ('p call -> 'i -> (content list, string) result) ->
  'p feature

(** The same for a tool whose result is JSON that a program can read. The client
    gets to know its shape, [output], before. A result of another shape is a
    mistake of [run], and goes to the log instead of the client.

    A member that [output] does not name is such a mistake, too: it could be one
    that nobody outside should see. For an object inside of the result, its own
    [Kirin.Schema.obj ~additional:false] says the same. *)
val structured_tool :
  ?title:string ->
  ?read_only:bool ->
  ?destructive:bool ->
  ?idempotent:bool ->
  ?open_world:bool ->
  description:string ->
  output:'o Kirin.Schema.fields ->
  string ->
  'i Kirin.Schema.fields ->
  ('p call -> 'i -> (Yojson.Safe.t, string) result) ->
  'p feature

(** [json_tool name input run] is a {!tool} for an application that has the JSON
    Schema of its input already. Clients get [input] as it is.

    [run] gets the arguments as the client has sent them, an object. Nothing here
    compares them with [input]. For what does not fit, [run] returns an [Error].
    @raise Invalid_argument
      if [input] does not say ["type": "object"], or if there is an [x-mcp-header]
      in it. With that, a client sends an argument in a header as well, and the
      server has to compare the two. This one does not do that. *)
val json_tool :
  ?title:string ->
  ?read_only:bool ->
  ?destructive:bool ->
  ?idempotent:bool ->
  ?open_world:bool ->
  description:string ->
  string ->
  Yojson.Safe.t ->
  ('p call -> Yojson.Safe.t -> (content list, string) result) ->
  'p feature

(** [resource ~name uri read] is something to read, at an address that the
    application makes up, such as ["docs://readme"]. [None] means that it is not
    there, or that the caller must not know about it. [mime] is for a document
    that does not say its own.
    @raise Invalid_argument
      if [uri] has no scheme, or a character that a URI cannot have. *)
val resource :
  ?title:string ->
  ?description:string ->
  ?mime:string ->
  name:string ->
  string ->
  ('p call -> document option) ->
  'p feature

(** [template ~name uri variables read] is many of them:
    {[
      Mcp.template ~name:"order" "shop://orders/{id}" ~mime:"application/json"
        Kirin.Schema.(field "id" (int ()))
        (fun call id -> Option.map order_document (Orders.find (Mcp.principal call) id))
    ]}
    [{id}] stands for at least one character, but not for a [/]. [{+path}] stands
    for any, and has to be the end. What the client sends there is
    percent-decoded, so there may be anything in it: a path with [..] too. An
    address whose variables do not fit is not one of these resources.
    @raise Invalid_argument
      if [uri] is no such template, or does not have exactly the [variables]. *)
val template :
  ?title:string ->
  ?description:string ->
  ?mime:string ->
  name:string ->
  string ->
  'v Kirin.Schema.fields ->
  ('p call -> 'v -> document option) ->
  'p feature

(** What somebody has said in a conversation. *)
type message

(** By the user. *)
val user : content -> message

(** By the model. *)
val assistant : content -> message

(** [prompt name arguments build] is the beginning of a conversation that a user
    can choose. Arguments arrive as texts, like the fields of a form
    ({!Kirin.Schema.decode_pairs}). [build] can find something wrong with them as
    well: its [Error] is for the user.

    While the user types an argument with an {!Kirin.Schema.enum}, the client can
    ask for the values that begin like that. This holds for the variables of a
    {!template} too. *)
val prompt :
  ?title:string ->
  ?description:string ->
  string ->
  'a Kirin.Schema.fields ->
  ('p call -> 'a -> (message list, string) result) ->
  'p feature

(** {1 Servers} *)

type 'p t

(** [server ~name ~version features] has the features in this order.
    [instructions] is for the model: what it should know to use the server well.
    @raise Invalid_argument
      if two tools or two prompts have the same name, or two resources the same
      address, or if a text is not UTF-8. *)
val server :
  ?title:string -> ?instructions:string -> name:string -> version:string -> 'p feature list -> 'p t

(** [server_for choose] is the server that [choose] has for whoever is calling:
    {[
      let for_everybody = Mcp.server ~name:"shop" ~version:"1.0.0" [ search ]
      let for_staff = Mcp.server ~name:"shop" ~version:"1.0.0" [ search; refund ]
      let shop = Mcp.server_for (fun user -> if Users.is_staff user then for_staff else for_everybody)
    ]}
    It chooses for every request. So what somebody can see in a list and what they
    can call is the same, and a tool of another server is an unknown tool. What
    [choose] raises goes to the log, and the client gets to know no more than that
    something has failed.

    This is also how tools come and go while the program runs:
    {[
      let current = Atomic.make (server_with (Plugins.tools ()))
      let plugins = Mcp.server_for (fun _ -> Atomic.get current)
      let reload () = Atomic.set current (server_with (Plugins.tools ()))
    ]}
    Clients of 2026-07-28 may keep a list for a minute. The older ones do not get to
    know that there is a new one: they see it when they ask again.

    Make the servers before, and not in [choose]: {!server} checks everything
    that is in one. *)
val server_for : ('p -> 'p t) -> 'p t

(** {1 Who may call} *)

(** Why somebody may not call. *)
type denial =
  | Unauthenticated
      (** Nobody knows who it is: 401. The client asks for another token, and its user
          may have to log in again. *)
  | Insufficient_scope of string list
      (** The token needs these scopes: 403. The client asks for one that has them. A
          text has one scope, or several with spaces between them, as in a token:
          ["orders:read orders:write"].

          A scope has the visible characters of ASCII without the quote and the
          backslash (RFC 6749). With others in it, the request ends with
          [Invalid_argument]. *)
  | Answer of Kirin.Response.t
      (** Another answer, such as [Kirin.problem `Service_unavailable] when the
          database is down. The client gets it as it is. It need not have a message of
          the protocol in it: with the status of an error, HTTP allows any body. *)

(** Where clients get their tokens (RFC 9728). *)
type oauth = {
  resource : string;  (** The URL of the server as clients see it: ["https://example.com/mcp"]. *)
  authorization_servers : string list;  (** Their URLs, at least one. *)
  scopes : string list;
      (** What a client should ask for to begin with, written like those of
          {!denial}. *)
}

type 'p access

(** Everybody may call who can reach the port, and the application does not know
    who it is. *)
val anyone : unit access

(** [access ~id principal] lets the application decide. [principal] gets every
    request before its body is read, and says who is calling. The tools get what
    it returns, so that can hold whatever else they need from the request. For a
    token, [principal] has to check that it is meant for this server, not only
    that it is valid.

    [id] tells two callers apart. In the older revisions a client cancels a call
    with a message, and only the one who has started the call can do that.

    With [oauth], {!routes} also tells clients which authorization server to go to.
    {[
      let by_token =
        Kirin_auth.Auth.bearer (fun token ->
          Option.to_result (Users.of_token token) ~none:Kirin_auth.Auth.Unknown)

      let denied : Kirin_auth.Auth.refusal -> Mcp.denial = function
        | Unknown -> Unauthenticated
        | Forbidden -> Answer (Kirin.problem `Forbidden)
        | Answer response -> Answer response

      let access =
        Mcp.access ~id:Users.id (fun req ->
          Kirin_auth.Auth.run by_token req |> Result.map_error denied)
    ]}
    When nobody can tell who it is, because the database is down for example, that is
    an {!Answer} and not {!Unauthenticated}: another token would not help. What
    [principal] raises is a 500, as everywhere.
    @raise Invalid_argument
      if [oauth] has something in it that clients could not use, such as an address
      without a scheme. *)
val access :
  ?oauth:oauth -> id:('p -> string) -> (Kirin.Request.t -> ('p, denial) result) -> 'p access

(** {1 What has become of a call}

    For logs, metrics and audits. {!Kirin.Finished}, which is about the request, cannot
    tell this: a call that has failed is an answer like any other. *)

type outcome =
  | Answered
  | Failed of string  (** The [Error] of a tool. *)
  | Refused of string
      (** There is no such tool, resource or prompt, or something is wrong with the
          arguments or with the request. This is what the client was told. The
          [Error] of a prompt is here, too. *)
  | Raised of exn * Printexc.raw_backtrace
      (** It is in the log as well. The client only knows that something has
          failed. *)
  | Cancelled  (** The client has left or cancelled it, or the server ends. *)

type 'p finished = {
  principal : 'p;
  kind : [ `Tool | `Resource | `Prompt ];
  asked : string;
      (** The name of the tool or the prompt, or the address of the resource, as the
          client has sent it. There may be anything in it. It is empty when the
          client has not said which one. *)
  name : string option;
      (** The same as it is declared: for a {!template}, its address with the
          variables. [None] when there is none. This is the one to count by, since
          clients cannot make up new ones. *)
  seconds : float;  (** Since the request was read. *)
  outcome : outcome;
}

(** {1 Serving} *)

(** [routes server ~access] serves it at [path] (default: ["/mcp"]).

    [path] is the whole path, as clients see it. With [oauth] there is a second one
    that begins with ["/.well-known/"], which clients only look for at the root. So
    these routes cannot be in a {!Kirin.scope}. {!Kirin.through} puts middlewares
    around them:
    {[
      Kirin.router (Kirin.through [ limit ] (Mcp.routes server ~access ~path:"/tools/mcp"))
    ]}

    A call is answered with JSON when its result is there within 15 seconds, and
    otherwise with an event stream, also as soon as there is progress to report.

    [origins] says which web pages may call: a page can make the browser of a
    visitor send requests to servers that only the visitor can reach. [`Loopback],
    the default, is for pages from [localhost] or its addresses, [`Only] for
    those from origins like ["https://example.com"]. Other pages get a 403, also
    those of the application itself: with DNS rebinding, a page of somebody else
    looks like one of them. Programs that are not browsers do not say an origin, and
    may call.

    The pages that may call can read all that they get, also an error. That needs no
    {!Kirin.cors}, and one around the whole application lets no other page call.

    When the {!Kirin.Server} stops, calls that are running have its [grace] to end.
    What is left then is cancelled, and the client gets no answer: it sees the end of
    the connection.

    Nothing is kept from one request to the next. So clients do not notice when the
    program starts again, or when there are several processes. Only a message that
    cancels a call has to reach the process where the call is running. Clients of
    the older revisions send one; since 2026-07-28 a client closes the connection, or
    with HTTP/2 the stream.

    [on_finished] gets to know what has become of each call, also of one for a tool
    that does not exist. Several can run at the same time, in several domains. The
    answer waits for it, and nobody cancels it. What it raises goes to the log, and
    changes nothing for the client. It does not hear of requests that are refused
    before anybody knows who is calling and what: by [origins] or by {!access}, for
    their Content-Type, or because the body is no message.
    @raise Invalid_argument
      if something in [`Only] is no such origin, or is ["null"], which every page can
      have; or if [path] is no pattern of the {!Kirin.Router}. *)
val routes :
  ?path:string ->
  ?origins:[ `Loopback | `Only of string list | `Any ] ->
  ?on_finished:('p finished -> unit) ->
  access:'p access ->
  'p t ->
  Kirin.Router.route list

(** [stdio ~principal ~stdin ~stdout server] serves the program that has started
    this one, which writes a message in each line. It returns when [stdin] ends.
    What is still running then is cancelled.

    Nothing else may write to [stdout]. Kirin does not: what it has to say goes to
    stderr, as everything from {!Kirin.Logger} does. [on_finished] is the one of
    {!routes}.
    {[
      Eio_main.run (fun env ->
        Mcp.stdio server ~principal:() ~stdin:(Eio.Stdenv.stdin env) ~stdout:(Eio.Stdenv.stdout env))
    ]} *)
val stdio :
  ?on_finished:('p finished -> unit) ->
  principal:'p ->
  stdin:_ Eio.Flow.source ->
  stdout:_ Eio.Flow.sink ->
  'p t ->
  unit
