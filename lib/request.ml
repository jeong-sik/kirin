(** Request module - Incoming HTTP request representation *)

module Body = Kirin_http.Body
module Target = Kirin_http.Target
module Application = Kirin_http.Application

type params = (string * string) list

type server = {
  leaving : unit Eio.Promise.t;
  stopping : unit Eio.Promise.t;
  background : (unit -> unit) -> unit;
}

type scheme = [ `Http | `Https ]

type home = {
  calls : Calls.t;
  hold_server : (unit -> unit) -> bool;
  catch_up : unit -> unit;
}

(* What is found out about a request on its way, for all copies of it. *)
type shared = {
  exchange : Exchange.t;
  mutable failure : (exn * Response.t) option;
}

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
  time : Application.time;
  fork : 'a. (unit -> 'a) -> 'a Eio.Promise.or_exn;
  timers : Kirin_http.Timers.t option;
  home : home option;
  params : params;
  rest : string list;
  ctx : Hmap.t;
  routing : routing;
}

and routing = {
  shared : shared;
  on_exception : (exn -> Printexc.raw_backtrace -> Response.t) option;
  next : t -> Response.t;
}

let not_yet_routed exchange =
  let next _ =
    invalid_arg
      "Kirin: a middleware calls its handler with the request that it got, or with a copy, and \
       not with one of its own"
  in
  { shared = { exchange; failure = None }; on_exception = None; next }

let no_server =
  let never () = fst (Eio.Promise.create ()) in
  { leaving = never (); stopping = never (); background = (fun fn -> fn ()) }

(* Without a connection there is nothing that a fiber could end with. *)
let run_now fn =
  Eio.Promise.create_resolved (match fn () with value -> Ok value | exception exn -> Error exn)

let create ~server ~time ~exchange ~peer ~scheme ~headers ~body meth target =
  {
    meth;
    target;
    headers;
    body;
    peer;
    client = exchange.Exchange.client;
    scheme;
    host = Http.Header.get headers "host";
    server;
    time;
    fork = run_now;
    timers = None;
    home = None;
    params = [];
    rest = [];
    ctx = Hmap.empty;
    routing = not_yet_routed exchange;
  }

let of_connection ?(server = no_server) ?exchange ?home (r : Application.request) =
  let exchange =
    match exchange with Some exchange -> exchange | None -> Exchange.make (Ip.of_peer r.peer)
  in
  let scheme = if r.is_secure then Some `Https else None in
  let request =
    create ~server ~time:r.time ~exchange ~peer:r.peer ~scheme ~headers:r.head.headers
      ~body:r.body r.head.meth r.target
  in
  { request with fork = (fun fn -> r.fork fn); timers = r.timers; home }

let loopback = `Tcp (Eio.Net.Ipaddr.V4.loopback, 0)

let make ?(peer = loopback) ?(server = no_server) ?(headers = []) ?(body = "") meth target =
  match Target.parse target with
  | Error e -> invalid_arg (Format.asprintf "Request.make: %S: %a" target Target.pp_error e)
  | Ok (_, target) ->
    create ~server ~time:Application.no_limit ~exchange:(Exchange.make (Ip.of_peer peer)) ~peer
      ~scheme:None ~headers:(Http.Header.of_list headers) ~body:(Body.of_string body) meth target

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
let id t = t.routing.shared.exchange.id

let sent_by ?client ?scheme ?host ?id t =
  let or_else known said = match said with Some _ -> said | None -> known in
  let { exchange; _ } = t.routing.shared in
  exchange.client <- or_else exchange.client client;
  Option.iter
    (fun id ->
      if not (Exchange.may_be_id id) then invalid_arg (Printf.sprintf "Request.sent_by: id %S" id);
      exchange.id <- id)
    id;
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
let fork t fn = t.fork fn
let timers t = t.timers

(* The body *)

let body t = Body.to_string t.body
let body_source t = Body.source t.body
let set_body_limit n t = Body.set_limit t.body n

(* Time *)

let set_time_limit seconds t = t.time.set seconds

(* The route *)

let route t = t.routing.shared.exchange.route
let rest t = t.rest

exception No_parameter of { name : string; route : string option }

let () =
  Printexc.register_printer (function
    | No_parameter { name; route } ->
      let where =
        match route with
        | Some pattern -> Printf.sprintf "the pattern %S" pattern
        | None -> "a request without a route"
      in
      Some (Printf.sprintf "Kirin.param: there is no parameter %S in %s" name where)
    | _ -> None)

let param name t =
  match List.assoc_opt name t.params with
  | Some value -> value
  | None -> raise (No_parameter { name; route = route t })

module Private = struct
  let passed_on t = { t with scheme = None }

  let within_its_time fn t = t.time.inside (fun time -> fn { t with time })

  let on_route ~pattern ~params ~rest t =
    t.routing.shared.exchange.route <- pattern;
    { t with params; rest }

  let next t = t.routing.next
  let with_next next t = { t with routing = { t.routing with next } }
  let on_exception t = t.routing.on_exception

  let with_on_exception on_exception t =
    let on_exception exn backtrace = on_exception t exn backtrace in
    { t with routing = { t.routing with on_exception = Some on_exception } }

  (* The limits, the connection and the server stay where they are. In one domain, none of
     their functions lets another fiber in between. So what the handler gives them begins where
     the handler is, at once, and the domain before only hears of it. *)
  let moved ~sw ~to_:owner ~timers t =
    match t.home with
    | None -> t
    | Some { calls = before; hold_server; catch_up = _ } ->
      (* Only the domain before looks into [time]. For a limit inside of another one it is there
         by the time that this domain gets to what is sent from here. *)
      let rec time_there (time : Application.time ref) : Application.time =
        let set seconds =
          Calls.check_here owner;
          Calls.send before (fun () -> !time.set seconds)
        and inside fn =
          let inner = ref Application.no_limit in
          let count wait =
            match !time.inside (fun time -> inner := time; wait ()) with
            | Ok () | Error `Timeout -> ()
            (* There is another domain before that one, and it is not there any more. *)
            | exception Calls.Gone -> ()
          in
          Calls.stay owner (fun () -> fn (time_there inner)) ~held_by:before count
          |> Option.to_result ~none:`Timeout
        in
        { set; inside }
      in
      let start fn hold = Calls.start ~sw owner fn ~held_by:before hold in
      let hold_server fn =
        Option.is_some (start fn (fun wait -> ignore (hold_server wait : bool)))
      in
      let background = Background.run Owner ~hold:hold_server in
      let fork fn =
        match start fn (fun wait -> ignore (t.fork wait : unit Eio.Promise.or_exn)) with
        | Some result -> result
        | None -> Eio.Promise.create_resolved (Error Calls.Gone)
      in
      let on_exception there exn backtrace =
        Calls.run before (fun () ->
          Crossing.from before ~timers:(fun _ -> t.timers) (there exn backtrace))
      in
      {
        t with
        server = { t.server with background };
        time = time_there (ref t.time);
        fork;
        timers;
        home =
          Some { calls = owner; hold_server; catch_up = (fun () -> Calls.let_them_begin owner) };
        routing = { t.routing with on_exception = Option.map on_exception t.routing.on_exception };
      }

  let catch_up t = Option.iter (fun { catch_up; _ } -> catch_up ()) t.home
  let failure t = t.routing.shared.failure
  let set_failure failure t = t.routing.shared.failure <- failure
end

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
let with_headers headers t = { t with headers }
let with_params params t = { t with params }
let ctx t = t.ctx
let with_ctx ctx t = { t with ctx }

(* Reading the body *)

let json_body t = Json.parse (body t)

let form_body t = Urlencoded.parse (body t)
let content_type t = header "content-type" t
let media_type t = Option.map Header_value.main (content_type t)

let preferred media_types t =
  let accept = Http.Header.get_multi t.headers "accept" in
  Accept.preferred media_types (Accept.parse (String.concat "," accept))

let is_json t =
  match media_type t with
  | Some name -> name = "application/json" || String.ends_with ~suffix:"+json" name
  | None -> false
