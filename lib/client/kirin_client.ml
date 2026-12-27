module Url = Url
module Limits = Limits
module Error = Error
module Trust = Trust
module Address = Address
module Network = Network
module Body = Body
module Events = Events

type t = {
  client : Call.client;
  limits : Limits.t;
}

let create ~sw ~env ?(limits = Limits.default) ?(trust = Trust.system) ?(allow = fun _ -> true)
    ?network ?(random = Retry.by_chance) () =
  let network =
    match network with
    | Some network -> network
    | None -> Network.system (Eio.Stdenv.net env)
  in
  let clock = Eio.Stdenv.clock env and mono_clock = Eio.Stdenv.mono_clock env in
  { client = Call.client ~sw ~clock ~mono_clock ~random ~trust ~allow network; limits }

let with_cookies t = { t with client = Call.with_cookies t.client }
let cookies t url = Call.cookies t.client ~from:Same_site url
let keep_cookies t url headers = Call.keep_cookies t.client url headers

type 'body response = 'body Response.t = {
  status : Http.Status.t;
  headers : Http.Header.t;
  url : Url.t;
  body : 'body;
}

type content = Message.content = {
  content_type : string;
  bytes : string;
}

let json value = { content_type = "application/json"; bytes = Yojson.Safe.to_string value }

let form fields =
  { content_type = "application/x-www-form-urlencoded"; bytes = Url.encode_fields fields }

let message meth url ~query ~headers ~body =
  match Url.of_string url with
  | Error error -> Error (Error.Bad_url error)
  | Ok url -> Message.make meth (Url.add_query query url) ~headers body

(* [use] gets the limit for the whole as well, see {!Call.run}. *)
let call ?limits ?(redirects = 0) ?(retries = 0) ?(query = []) ?(headers = []) ?body t meth url use =
  match message meth url ~query ~headers ~body with
  | Error reason -> Error { Error.reason; sent = false }
  | Ok message ->
    let limits = Option.value limits ~default:t.limits in
    Call.run t.client message ~limits ~redirects ~retries use

let with_response ?limits ?redirects ?retries ?query ?headers ?body t meth url fn =
  call ?limits ?redirects ?retries ?query ?headers ?body t meth url (fun whole response ->
    Kirin_http.Timers.cancel whole;
    fn response)

let request ?limits ?redirects ?retries ?query ?headers ?body t meth url =
  call ?limits ?redirects ?retries ?query ?headers ?body t meth url (fun _whole response ->
    { response with body = Body.to_string response.body })

let get ?limits ?redirects ?retries ?query ?headers t url =
  request ?limits ?redirects ?retries ?query ?headers t `GET url

let post ?limits ?redirects ?retries ?query ?headers t url ~body =
  request ?limits ?redirects ?retries ?query ?headers ~body t `POST url
