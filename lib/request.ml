(** Request module - Incoming HTTP request representation *)

module Body = Kirin_http.Body
module Target = Kirin_http.Target
module Connection = Kirin_http.Connection

type params = (string * string) list

type server = {
  leaving : unit Eio.Promise.t;
  stopping : unit Eio.Promise.t;
  background : (unit -> unit) -> unit;
}

type found = { mutable route : string option }
type scheme = [ `Http | `Https ]

type t = {
  meth : Http.Method.t;
  target : Target.t;
  headers : Http.Header.t;
  body : Body.t;
  peer : Eio.Net.Sockaddr.stream;
  client : Ip.t option;
  scheme : scheme option;
  host : string option;
  server : server;
  time : Connection.time;
  found : found;
  params : params;
  rest : string list;
  ctx : Hmap.t;
}

let no_server =
  let never () = fst (Eio.Promise.create ()) in
  { leaving = never (); stopping = never (); background = (fun fn -> fn ()) }

let create ~server ~time ~peer ~headers ~body meth target =
  {
    meth;
    target;
    headers;
    body;
    peer;
    client = Ip.of_peer peer;
    scheme = None;
    host = Http.Header.get headers "host";
    server;
    time;
    found = { route = None };
    params = [];
    rest = [];
    ctx = Hmap.empty;
  }

let of_connection ?(server = no_server) (r : Connection.request) =
  create ~server ~time:r.time ~peer:r.peer ~headers:r.head.headers ~body:r.body r.head.meth r.target

let loopback = `Tcp (Eio.Net.Ipaddr.V4.loopback, 0)

let make ?(peer = loopback) ?(server = no_server) ?(headers = []) ?(body = "") meth target =
  match Target.parse target with
  | Error e -> invalid_arg (Format.asprintf "Request.make: %S: %a" target Target.pp_error e)
  | Ok (_, target) ->
    create ~server ~time:Connection.no_limit ~peer ~headers:(Http.Header.of_list headers)
      ~body:(Body.of_string body) meth target

let meth t = t.meth
let target t = t.target
let path t = t.target.path
let headers t = t.headers
let header name t = Http.Header.get t.headers name

let uri t =
  match t.target.query with
  | None -> Uri.of_string t.target.path
  | Some query -> Uri.of_string (t.target.path ^ "?" ^ query)

(* The sender *)

let peer t = t.peer
let client t = t.client
let scheme t = t.scheme
let host t = t.host

let sent_by ?client ?scheme ?host t =
  let or_else known said = match said with Some _ -> said | None -> known in
  {
    t with
    client = or_else t.client client;
    scheme = or_else t.scheme scheme;
    host = or_else t.host host;
  }

(* The server *)

let server_is_leaving t = Eio.Promise.is_resolved t.server.leaving
let stopping t = t.server.stopping
let background t fn = t.server.background fn

(* The body *)

let body t = Body.to_string t.body
let body_source t = Body.source t.body
let set_body_limit n t = Body.set_limit t.body n

(* Time *)

let set_time_limit seconds t = t.time.set seconds
let within_its_time fn t = t.time.inside (fun time -> fn { t with time })

(* The route *)

let route t = t.found.route
let rest t = t.rest

let param name t =
  match List.assoc_opt name t.params with
  | Some value -> value
  | None ->
    invalid_arg
      (Printf.sprintf "Kirin.param: there is no parameter %S in %s" name
         (match route t with
          | Some pattern -> Printf.sprintf "the pattern %S" pattern
          | None -> "this request, because no router has found a route for it"))

let on_route ~pattern ~params ~rest t =
  t.found.route <- pattern;
  { t with params; rest }

(* The query *)

let query_string t = Option.value t.target.query ~default:""

let query_values name t =
  Seq.filter_map
    (fun (sent, value) -> if String.equal sent name then Some value else None)
    (Urlencoded.fields (query_string t))

let query name t = Option.map fst (Seq.uncons (query_values name t))

let query_all name t = List.of_seq (query_values name t)
let query_fields t = Urlencoded.parse (query_string t)

(* Copies: they share the body *)

let with_meth meth t = { t with meth }
let with_params params t = { t with params }
let ctx t = t.ctx
let with_ctx ctx t = { t with ctx }

(* Reading the body *)

let json_body t = Json.parse (body t)

let form_body t = Urlencoded.parse (body t)
let content_type t = header "content-type" t

let is_json t =
  match content_type t with
  | Some ct -> String.sub ct 0 (min 16 (String.length ct)) = "application/json"
  | None -> false
