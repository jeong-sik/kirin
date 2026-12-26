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

    A server is a value that never changes. {!routes} puts it into a web
    application, and {!stdio} serves it to the program that has started this one.

    It speaks the revision 2026-07-28 of the protocol, in which every request
    stands for itself, and 2025-11-25 and 2025-06-18, in which a client begins
    with a handshake. The functions below are the same for all of them. *)

(** {1 Calls} *)

(** What a function gets besides its input. ['p] is what the application knows
    about the caller, see {!val-access}.

    The function runs in a fiber of its own, and may take as long as it needs.
    When the client leaves or cancels the call, it is cancelled the way Eio does
    that. What it raises is logged, and the client gets to know no more than that
    it has failed. *)
type 'p call

(** Who is calling. *)
val principal : 'p call -> 'p

(** [progress call value] tells the client how far the work is, [total] being the
    end, if that is known. Every report has to have a higher [value] than the one
    before: others are not sent, and neither are reports to a client that has not
    asked for them.

    It never waits, and can be called from every domain. A client that is slow
    gets the newest report only.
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
    mistake of [run], and goes to the log instead of the client. *)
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
    ({!Kirin.Schema.decode_pairs}). While the user types one with an
    {!Kirin.Schema.enum}, the client can ask for the values that begin like that;
    this holds for the variables of a {!template} too. *)
val prompt :
  ?title:string ->
  ?description:string ->
  string ->
  'a Kirin.Schema.fields ->
  ('p call -> 'a -> message list) ->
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

(** {1 Who may call} *)

(** Why somebody may not call. *)
type denial =
  | Unauthenticated  (** Nobody knows who it is: 401. *)
  | Insufficient_scope of string list  (** The token needs these scopes: 403. *)

(** Where clients get their tokens (RFC 9728). *)
type oauth = {
  resource : string;  (** The URL of the server as clients see it: ["https://example.com/mcp"]. *)
  authorization_servers : string list;  (** Their URLs, at least one. *)
  scopes : string list;  (** What a client should ask for to begin with. *)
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

    [id] tells two callers apart: a session of the older revisions belongs to the
    one who has started it.

    With [oauth], {!routes} also tells clients which authorization server to go to.
    {[
      let access =
        Mcp.access ~id:Users.id (fun req ->
          match Option.bind (Kirin_auth.Middleware.extract_bearer_token req) Users.of_token with
          | Some user -> Ok user
          | None -> Error Mcp.Unauthenticated)
    ]}
    @raise Invalid_argument
      if [oauth] has something in it that clients could not use. *)
val access :
  ?oauth:oauth -> id:('p -> string) -> (Kirin.Request.t -> ('p, denial) result) -> 'p access

(** {1 Serving} *)

(** [routes server ~access] serves it at [path] (default: ["/mcp"]).

    A call is answered with JSON when its result is there within 15 seconds, and
    otherwise with an event stream, also as soon as there is progress to report.

    [origins] says which web pages may call: a page can make the browser of a
    visitor send requests to servers that only the visitor can reach. [`Loopback],
    the default, is for pages from [localhost] or its addresses, [`Only] for
    those from origins like ["https://example.com"]. Other pages get a 403.
    Programs that are not browsers do not say an origin, and may call.

    Those pages get the CORS headers that they need from here. With
    {!Kirin.cors} around these routes they would get them twice, and refuse them.

    Sessions of the older revisions are kept in memory, for a day after the last
    request, and at most 10000 of them: then the one that was not used for the
    longest time has to begin anew. With several processes, a client with a
    session has to reach the same process every time.
    @raise Invalid_argument if something in [`Only] is not an origin. *)
val routes :
  ?path:string ->
  ?origins:[ `Loopback | `Only of string list | `Any ] ->
  access:'p access ->
  'p t ->
  Kirin.Router.route list

(** [stdio ~principal ~stdin ~stdout server] serves the program that has started
    this one, which writes a message in each line. It returns when [stdin] ends.
    What is still running then is cancelled.

    Nothing else may write to [stdout]. {!Kirin.Logger} writes to stderr.
    {[
      Eio_main.run (fun env ->
        Mcp.stdio server ~principal:() ~stdin:(Eio.Stdenv.stdin env) ~stdout:(Eio.Stdenv.stdout env))
    ]} *)
val stdio :
  principal:'p -> stdin:_ Eio.Flow.source -> stdout:_ Eio.Flow.sink -> 'p t -> unit
