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

type t = {
  now : unit -> float;
  sleep : float -> unit;
  incoming : [ `Bytes of string | `End | `Reset ] Eio.Stream.t;
  mutable unread : string;  (* what the server has not read of the last [`Bytes] *)
  mutable bytes_read : int;
  mutable room : int;  (* how many bytes the client still takes *)
  mutable more_room : unit Eio.Promise.t * unit Eio.Promise.u;
  received : Buffer.t;
  mutable writes : (float * string) list;  (* the last one first *)
  mutable write_error : exn option;
  mutable shut_down_at : float option;  (* the server has ended its side *)
  mutable was_reset : bool;
  mutable not_secured : Secure.failure option;
  mutable failures : string list;  (* reported by the server, the last one first *)
  mutable troubles : string list;
  mutable finished : (Kirin_http.Head.t option * Application.finished) list;
  (* When the server was done with the connection. *)
  closed : float Eio.Promise.t * float Eio.Promise.u;
  server_leaves : unit -> unit;  (* says that it will stop *)
  finish : unit -> unit;  (* stops the server *)
  cancel : unit -> unit;  (* cancels it, so that it finishes nothing *)
}

let create ?(server_leaves = ignore) ?(finish = ignore) ?(cancel = ignore) mono_clock =
  {
    now = (fun () -> Int64.to_float (Mtime.to_uint64_ns (Eio.Time.Mono.now mono_clock)) /. 1e9);
    sleep = Eio.Time.Mono.sleep mono_clock;
    incoming = Eio.Stream.create max_int;
    unread = "";
    bytes_read = 0;
    room = max_int;
    more_room = Eio.Promise.create ();
    received = Buffer.create 1000;
    writes = [];
    write_error = None;
    shut_down_at = None;
    was_reset = false;
    not_secured = None;
    failures = [];
    troubles = [];
    finished = [];
    closed = Eio.Promise.create ();
    server_leaves;
    finish;
    cancel;
  }

module Flow = struct
  type nonrec t = t

  let read_methods = []

  let rec single_read t dst =
    if t.unread <> "" then begin
      let n = min (Cstruct.length dst) (String.length t.unread) in
      Cstruct.blit_from_string t.unread 0 dst 0 n;
      t.unread <- String.sub t.unread n (String.length t.unread - n);
      t.bytes_read <- t.bytes_read + n;
      n
    end
    else
      match Eio.Stream.take t.incoming with
      | `Bytes s ->
        t.unread <- s;
        single_read t dst
      | `End ->
        Eio.Stream.add t.incoming `End;
        raise End_of_file
      | `Reset ->
        Eio.Stream.add t.incoming `Reset;
        raise (Eio.Net.err (Connection_reset Eio_mock.Simulated_failure))

  let rec single_write t buffers =
    (* As on a real connection, the others get their turn first. *)
    Eio.Fiber.yield ();
    Option.iter raise t.write_error;
    if Option.is_some t.shut_down_at then failwith "the server writes after it has ended its side";
    if t.room = 0 then begin
      Eio.Promise.await (fst t.more_room);
      single_write t buffers
    end
    else begin
      let data = Cstruct.concat buffers in
      let n = min t.room (Cstruct.length data) in
      t.room <- t.room - n;
      let taken = Cstruct.to_string ~len:n data in
      Buffer.add_string t.received taken;
      t.writes <- (t.now (), taken) :: t.writes;
      n
    end

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src

  let shutdown t = function
    | `Send -> if Option.is_none t.shut_down_at then t.shut_down_at <- Some (t.now ())
    | `Receive | `All -> failwith "the server ends the client's side"
end

let flow_ops = Eio.Flow.Pi.two_way (module Flow)
let close t = Eio.Promise.resolve (snd t.closed) (t.now ())

(* What a listener accepts. *)
let connection ~fd t : [ `Generic ] Eio.Net.stream_socket_ty Eio.Resource.t =
  let bindings =
    Eio.Resource.H (Eio.Resource.Close, close)
    :: Eio.Resource.H (Eio_unix.Resource.T, fun _ -> fd)
    :: Eio.Resource.bindings flow_ops
  in
  Eio.Resource.T (t, Eio.Resource.handler bindings)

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
    (connection t ~fd:(Eio_unix.Fd.of_unix ~sw ~close_unix:true (descriptor ())), peer)
  in
  let socket = { Scripted_socket.arrivals; connection; wait = Eio.Time.Mono.sleep mono_clock } in
  (Eio.Resource.T (socket, scripted_socket_ops), Eio.Stream.add arrivals)

let send t s = Eio.Stream.add t.incoming (`Bytes s)
let leave t = Eio.Stream.add t.incoming `End
let break t =
  t.write_error <- Some (Eio.Net.err (Connection_reset Eio_mock.Simulated_failure));
  Eio.Stream.add t.incoming `Reset

(* The client takes no more than [n] further bytes. *)
let take_only t n = t.room <- n

let take t n =
  t.room <- (if n > max_int - t.room then max_int else t.room + n);
  let _, wake = t.more_room in
  t.more_room <- Eio.Promise.create ();
  Eio.Promise.resolve wake ()

let received t = Buffer.contents t.received
let is_closed t = Eio.Promise.is_resolved (fst t.closed)

(* Waits until the server is done with the connection; the time of that. *)
let await_closed t = Eio.Promise.await (fst t.closed)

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
      create mono_clock
        ~server_leaves:(Eio.Promise.resolve leave)
        ~finish:(fun () -> Connection.finish shared)
        ~cancel:(Eio.Promise.resolve cancel)
    in
    Eio.Fiber.fork_daemon ~sw (fun () ->
      Eio.Fiber.first
        (fun () ->
          match
            Connection.serve shared ~peer
              ~reset:(fun () -> t.was_reset <- true)
              (Eio.Resource.T (t, flow_ops))
          with
          | Ok () -> ()
          | Error failure -> t.not_secured <- Some failure)
        (fun () -> Eio.Promise.await cancelled);
      t.failures <- !failures;
      t.troubles <- !troubles;
      t.finished <- !finished;
      close t;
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
