(* A client that does what a test says, at the other end of a connection that
   {!Kirin_http.Connection} serves.

   The clock moves on whenever everybody waits, so a test that lasts minutes
   for the server takes no time, and one in which the server waits for
   something that never comes fails at once. *)

module Application = Kirin_http.Application
module Connection = Kirin_http.Connection
module Limits = Kirin_http.Limits
module Load = Kirin_http.Load
module Response = Kirin_http.Response
module Body = Kirin_http.Body
module Secure = Kirin_http.Secure
module Raw = Kirin_testing.Connection

type t = {
  raw : Raw.t;  (* the end of the client *)
  flow : [ `Generic ] Eio.Net.stream_socket_ty Eio.Resource.t;  (* and of the server *)
  now : unit -> float;
  sleep : float -> unit;
  mutable known : int;  (* how much {!news} has returned *)
  mutable was_reset : bool;
  mutable not_secured : Secure.failure option;
  mutable failures : string list;  (* reported by the server, the last one first *)
  mutable troubles : string list;
  mutable finished : (Kirin_http.Head.t option * Application.finished) list;
  server_leaves : unit -> unit;  (* says that it will stop *)
  finish : unit -> unit;  (* stops the server *)
  cancel : unit -> unit;  (* cancels it, so that it finishes nothing *)
}

(* [net] is a network of kirin-testing. It has no servers here, only the clocks. *)
let create ?(server_leaves = ignore) ?(finish = ignore) ?(cancel = ignore) net =
  let raw, flow = Raw.pair net in
  {
    raw;
    flow;
    now = (fun () -> Kirin_testing.now net);
    sleep = Eio.Time.Mono.sleep (Kirin_testing.env net)#mono_clock;
    known = 0;
    was_reset = false;
    not_secured = None;
    failures = [];
    troubles = [];
    finished = [];
    server_leaves;
    finish;
    cancel;
  }

(* [flow], as if it had this descriptor. *)
let with_descriptor fd (Eio.Resource.T (flow, handler)) :
    [ `Generic ] Eio.Net.stream_socket_ty Eio.Resource.t =
  let bindings =
    Eio.Resource.H (Eio_unix.Resource.T, fun _ -> fd) :: Eio.Resource.bindings handler
  in
  Eio.Resource.T (flow, Eio.Resource.handler bindings)

let peer = `Tcp (Eio.Net.Ipaddr.V4.loopback, 4000)

(* What a listener gets from its socket: a new client, or an error. *)
type arrival =
  | Client of t
  | Fails of exn
  | At of float * arrival
  | After of unit Eio.Promise.t * arrival

module Scripted_socket = struct
  type tag = [ `Generic ]

  type nonrec t = {
    arrivals : arrival Eio.Stream.t;
    connection : t -> tag Eio.Net.stream_socket_ty Eio.Resource.t * Eio.Net.Sockaddr.stream;
    wait : float -> unit;
  }

  let rec await t = function
    | Client c -> t.connection c
    | Fails exn -> raise exn
    | At (seconds, arrival) -> t.wait seconds; await t arrival
    | After (promise, arrival) -> Eio.Promise.await promise; await t arrival

  let accept t ~sw:_ = await t (Eio.Stream.take t.arrivals)
  let close _ = ()
  let listening_addr _ = `Unix "script"

  (* Eio 1.6 asks for these, and has types for them that 1.3 has not. *)
  let setsockopt _ _ _ = failwith "setsockopt"
  let getsockopt _ _ = failwith "getsockopt"
end

let scripted_socket_ops = Eio.Net.Pi.listening_socket (module Scripted_socket)

(* A socket to listen on, and what makes somebody arrive there. *)
let socket ~sw ~mono_clock ?(peer = peer)
    ?(descriptor = fun () -> Unix.socket PF_INET SOCK_STREAM 0) () =
  let arrivals = Eio.Stream.create max_int in
  let connection t =
    (with_descriptor (Eio_unix.Fd.of_unix ~sw ~close_unix:true (descriptor ())) t.flow, peer)
  in
  let socket = { Scripted_socket.arrivals; connection; wait = Eio.Time.Mono.sleep mono_clock } in
  (Eio.Resource.T (socket, scripted_socket_ops), Eio.Stream.add arrivals)

let send t bytes = Raw.send t.raw bytes
let leave t = Raw.leave t.raw
let break t = Raw.reset t.raw
let take_only t n = Raw.take_only t.raw n
let received t = Raw.received t.raw

(* What it has received since the last time that somebody asked. *)
let news t =
  let all = received t in
  let news = String.sub all t.known (String.length all - t.known) in
  t.known <- String.length all;
  news

let writes t = Raw.writes t.raw
let bytes_read t = Raw.bytes_read t.raw
let ended_at t = Raw.ended_at t.raw
let is_closed t = Raw.is_closed t.raw

(* Waits until the server is done with the connection; the time of that. *)
let await_closed t = Raw.await_closed t.raw

(* Waits until everybody waits for something that only the test can do, or for a later time.
   The clock moves only then, here by a nanosecond. *)
let settle t = t.sleep 1e-9

(* When the server has written something for the first time, and for the last time. *)
let first_write t = fst (List.hd (writes t))
let last_write t = fst (List.hd (List.rev (writes t)))

let text ?(status = `OK) ?(headers = []) s : Response.t =
  { status; headers = Http.Header.of_list headers; body = String s }

let stream ?length ?(headers = []) write : Response.t =
  let write { Response.send; _ } = write send in
  { status = `OK; headers = Http.Header.of_list headers; body = Stream { length; write } }

let on_failure _ failure =
  text (Fmt.str "%a" Application.pp_failure failure) ~status:(Application.failure_status failure)

(* An application that has nothing to say about itself. *)
let application ?(on_failure = on_failure) respond : Application.t =
  {
    respond;
    on_failure;
    amend = Fun.id;
    report = (fun _ _ -> ());
    on_finished = (fun _ _ -> ());
  }

(* TLS where the handshake is [agree]. *)
let secure agree : Secure.t =
  { agree = (fun ~protocols:_ flow -> agree flow); watch = (fun ~clock:_ ~on_problem:_ -> ()) }

(* Both sides have agreed on [protocol] at once, and nothing is encrypted. *)
let agreed protocol = secure (fun flow -> Ok { flow; protocol })

(* The same for a client that hears no goodbye. [shutdown] is what happens instead. *)
let deaf shutdown =
  let module Flow = struct
    type t = Eio.Flow.two_way_ty Eio.Resource.t

    let read_methods = []
    let single_read = Eio.Flow.single_read
    let single_write = Eio.Flow.single_write
    let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src
    let shutdown _ _ = shutdown ()
  end
  in
  let ops = Eio.Flow.Pi.two_way (module Flow) in
  secure (fun flow -> Ok { flow = Eio.Resource.T (flow, ops); protocol = None })

(* For a server that takes on whatever comes. *)
let any_load () = Load.create ~requests:max_int ~unsent:max_int

(* When a server is gone, it has nothing to do any more, however its connections ended. *)
let check_nothing_is_left load =
  if Load.requests load <> 0 || Load.waiting load <> 0 || Load.unsent load <> 0 then
    failwith
      (Printf.sprintf
         "after the server, it still counts %d requests, and %d responses with %d bytes that wait"
         (Load.requests load) (Load.waiting load) (Load.unsent load))

(* [with_clients respond fn] is [fn connect], and each [connect ()] is one more
   client of the same server. [respond] gets the switch of the whole test, for
   fibers that outlive their request. [before] runs before the work on each
   request, and may wait. *)
let serve_clients ?(limits = Limits.default) ~load ?on_failure ?(amend = Fun.id)
    ?(before = ignore) ?secure ?(http2 = false) respond fn =
  Eio_mock.Backend.run_full @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env and mono_clock = Eio.Stdenv.mono_clock env in
  let net = Kirin_testing.create ~sw ~env () in
  let failures = ref [] and troubles = ref [] and finished = ref [] in
  let note list pp x = list := Fmt.str "%a" pp x :: !list in
  let leaving, leave = Eio.Promise.create () in
  let application =
    let application =
      application ?on_failure (respond ~sw ~sleep:(Eio.Time.Mono.sleep mono_clock))
    in
    {
      application with
      on_failure =
        (fun head failure ->
          note failures Application.pp_failure failure;
          application.on_failure head failure);
      amend;
      report = (fun _ trouble -> note troubles Application.pp_trouble trouble);
      on_finished = (fun head one -> finished := (head, one) :: !finished);
    }
  in
  let shared =
    Connection.share ~sw ~limits ~load ~leaving ~clock ~mono_clock ?secure ~http2
      (fun ~peer:_ serve ->
        before ();
        serve application)
  in
  let cancelled, cancel = Eio.Promise.create () in
  let connect () =
    let t =
      create net
        ~server_leaves:(Eio.Promise.resolve leave)
        ~finish:(fun () -> Connection.finish shared)
        ~cancel:(Eio.Promise.resolve cancel)
    in
    Eio.Fiber.fork_daemon ~sw (fun () ->
      Eio.Fiber.first
        (fun () ->
          match Connection.serve shared ~peer ~reset:(fun () -> t.was_reset <- true) t.flow with
          | Ok () -> ()
          | Error failure -> t.not_secured <- Some failure)
        (fun () -> Eio.Promise.await cancelled);
      t.failures <- !failures;
      t.troubles <- !troubles;
      t.finished <- !finished;
      Eio.Resource.close t.flow;
      `Stop_daemon);
    t
  in
  fn connect

let with_clients ?limits ?(load = any_load ()) ?on_failure ?amend ?before ?secure ?http2 respond
    fn =
  let result =
    serve_clients ?limits ~load ?on_failure ?amend ?before ?secure ?http2 respond fn
  in
  check_nothing_is_left load;
  result

let with_client_and_switch ?limits ?load ?on_failure ?amend ?before ?secure ?http2 respond fn =
  with_clients ?limits ?load ?on_failure ?amend ?before ?secure ?http2 respond (fun connect ->
    fn (connect ()))

let with_client ?limits ?load ?on_failure ?amend ?before ?secure ?http2 respond fn =
  with_client_and_switch ?limits ?load ?on_failure ?amend ?before ?secure ?http2
    (fun ~sw:_ -> respond) fn

(* How each request ended, in their order: ["GET / 200 whole"]. *)
let endings t =
  let describe (head, { Application.status; ending; _ }) =
    let request =
      match head with
      | Some { Kirin_http.Head.meth; target = Resource { path; _ }; _ } ->
        Http.Method.to_string meth ^ " " ^ path
      | Some { Kirin_http.Head.meth; target = Whole_server; _ } -> Http.Method.to_string meth ^ " *"
      | None -> "?"
    in
    let status =
      Option.fold status ~none:"-" ~some:(fun s -> string_of_int (Http.Status.to_int s))
    in
    let ending =
      match ending with
      | Whole -> "whole"
      | Cut -> "cut"
      | Stalled -> "stalled"
      | Client_left -> "the client left"
      | Stopped -> "stopped"
    in
    String.concat " " [ request; status; ending ]
  in
  List.rev_map describe t.finished

(* Requests *)

let request ?(meth = "GET") ?(version = "1.1") ?(headers = []) ?(body = "") target =
  let fields = List.map (fun (name, value) -> Printf.sprintf "%s: %s\r\n" name value) headers in
  let length =
    if body = "" then "" else Printf.sprintf "Content-Length: %d\r\n" (String.length body)
  in
  Printf.sprintf "%s %s HTTP/%s\r\nHost: t\r\n%s%s\r\n%s" meth target version
    (String.concat "" fields) length body

let close = [ "Connection", "close" ]
