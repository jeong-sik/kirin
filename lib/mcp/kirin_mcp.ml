type 'p call = 'p Call.t

let principal = Call.principal
let progress = Call.progress

type content = Content.t
type document = Content.document
type message = Content.message

let text = Content.text
let image = Content.image
let audio = Content.audio
let document = Content.document
let binary = Content.binary
let embed = Content.embed
let link = Content.link
let user = Content.user
let assistant = Content.assistant

type 'p feature = 'p Feature.t

let tool = Feature.tool
let structured_tool = Feature.structured_tool
let json_tool = Feature.json_tool
let resource = Feature.resource
let template = Feature.template
let prompt = Feature.prompt

type 'p t = 'p Server.t

let server = Server.make
let server_for = Server.choose

type outcome = Call.outcome =
  | Answered
  | Failed of string
  | Refused of string
  | Raised of exn * Printexc.raw_backtrace
  | Cancelled

type 'p finished = 'p Watch.finished = {
  principal : 'p;
  kind : [ `Tool | `Resource | `Prompt ];
  asked : string;
  name : string option;
  seconds : float;
  outcome : outcome;
}

type denial = Access.denial =
  | Unauthenticated
  | Insufficient_scope of string list
  | Answer of Kirin.Response.t

type oauth = Access.oauth = { resource : string; authorization_servers : string list; scopes : string list }
type 'p access = 'p Access.t

let anyone = Access.anyone
let access = Access.make
let routes = Endpoint.routes
let stdio = Stdio.serve
