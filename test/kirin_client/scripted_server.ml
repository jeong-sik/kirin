(* Servers that do what a test says, at the other end of the connections that
   {!Kirin_client} opens. They are in {!Kirin_testing.run}, so a test that lasts minutes
   for the client takes no time. *)

module Client = Kirin_client
module Raw = Kirin_testing.Connection

(* {1 What the script of a server does} *)

type connection = {
  now : unit -> float;
  sleep : float -> unit;
  start : float;  (* when the test has begun, on the clock of [raw] *)
  raw : Raw.t;  (* the end of the server *)
  flow : Eio.Flow.two_way_ty Eio.Resource.t;  (* the same, to read from it *)
  reader : Eio.Buf_read.t;
}

type request = {
  line : string;
  headers : (string * string) list;
  body : string;
}

(* The next request. It raises [End_of_file] when the client has closed the connection
   instead of sending one. *)
let read_request c =
  let line = Eio.Buf_read.line c.reader in
  let rec fields () =
    match Eio.Buf_read.line c.reader with
    | "" -> []
    | field ->
      let colon = String.index field ':' in
      let value = String.sub field (colon + 1) (String.length field - colon - 1) in
      (String.sub field 0 colon, String.trim value) :: fields ()
  in
  let headers = fields () in
  let length = Option.value (List.assoc_opt "Content-Length" headers) ~default:"0" in
  { line; headers; body = Eio.Buf_read.take (int_of_string length) c.reader }

let send c text = Eio.Flow.copy_string text c.flow

let response ?(status = "200 OK") ?(headers = []) body =
  let fields = List.map (fun (name, value) -> name ^ ": " ^ value ^ "\r\n") headers in
  Printf.sprintf "HTTP/1.1 %s\r\nContent-Length: %d\r\n%s\r\n%s" status (String.length body)
    (String.concat "" fields) body

let respond ?status ?headers c body = send c (response ?status ?headers body)

(* The server ends its side, as when it closes the connection. What the client sends
   from now on goes nowhere. *)
let finish c = Raw.leave c.raw

(* Both sides are lost. *)
let reset c = Raw.reset c.raw

(* From now on, no more than [n] bytes wait for the server. *)
let take_only c n = Raw.take_only c.raw n

(* The connection is lost before anything of the next request has left. *)
let take_nothing c =
  take_only c 0;
  c.sleep 1.;
  reset c

let is_closed c = Raw.is_closed c.raw

(* Waits until the client has closed the connection; the time of that. *)
let await_closed c = Raw.await_closed c.raw -. c.start

(* When the client has ended its side, if it did so before it closed the connection. *)
let goodbye_at c = Option.map (fun time -> time -. c.start) (Raw.ended_at c.raw)

(* [answer request] for each request on the connection, until the client leaves. *)
let rec serve answer c =
  let request = read_request c in
  answer c request;
  serve answer c

(* The same text for every request. *)
let always text = serve (fun c _ -> send c text)

(* One script for each connection, and the last one for all that follow. *)
let in_turn scripts =
  let left = ref scripts in
  fun c ->
    match !left with
    | [] -> failwith "a connection without a script"
    | [ last ] -> last c
    | next :: others ->
      left := others;
      next c

(* {1 The network} *)

type t = {
  now : unit -> float;
  sleep : float -> unit;
  mutable connections : connection list;  (* the first one first *)
  mutable attempts : (float * string * int) list;  (* time, address and port of each *)
  mutable lookups : string list;
  (* Another client of the same servers. *)
  new_client : sw:Eio.Switch.t -> Client.t;
}

let address text = Eio.Net.Ipaddr.of_raw (Ipaddr.to_octets (Ipaddr.of_string_exn text))
let address_to_string (address : Eio.Net.Ipaddr.v4v6) =
  Ipaddr.to_string (Ipaddr.of_octets_exn (address :> string))

let refuse () = raise (Eio.Net.err (Connection_failure (Refused Eio_mock.Simulated_failure)))

(* A packet that nobody answers. *)
let ignore_it () = Eio.Fiber.await_cancel ()

(* The end of the client, when the connection breaks in the moment in which a write is
   cancelled that waits. The [posix] backend of Eio raises only that then. *)
module Breaking = struct
  type t = Client.Network.flow

  let read_methods = []
  let single_read = Eio.Flow.single_read

  let single_write t buffers =
    try Eio.Flow.single_write t buffers
    with Eio.Cancel.Cancelled _ ->
      raise (Eio.Net.err (Connection_reset Eio_mock.Simulated_failure))

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src
  let shutdown = Eio.Flow.shutdown
end

let breaking =
  let ops = Eio.Flow.Pi.two_way (module Breaking) in
  fun client_end -> Eio.Resource.T (client_end, ops)

let default_names = [ "server.test", [ "192.0.2.1" ] ]

(* On the real clock, for a test that never waits and never ends. The first alarm raises
   an exception, so that the test has failed and the others go on. Whoever gets it may
   make an [Error] of it and continue: then the second one ends the program. *)
let in_a_minute fn =
  let alarm seconds = ignore (Unix.alarm seconds : int) in
  let too_long = "the test takes longer than a minute" in
  let ring_again _ =
    prerr_endline (too_long ^ ", and does not end when it is told to");
    exit 1
  in
  let ring _ =
    Sys.set_signal Sys.sigalrm (Signal_handle ring_again);
    alarm 60;
    failwith too_long
  in
  Sys.set_signal Sys.sigalrm (Signal_handle ring);
  alarm 60;
  Fun.protect fn ~finally:(fun () -> alarm 0)

(* [run script fn] is [fn client t]. Each connection gets a fiber that runs [script] on
   it; a script ends quietly when the client closes the connection. [look_up] and
   [reach] are called for each name and for each attempt to connect. They may wait or
   raise; if they return, the addresses of [names] are the result, and the connection is
   there. The client gets [client_end] of its end. [today] is the time of the day. *)
let run ?(names = default_names) ?(look_up = fun _ _ -> ()) ?(reach = fun _ _ -> ())
    ?(client_end = Fun.id) ?limits ?trust ?allow ?random ?(today = 0.) script fn =
  in_a_minute @@ fun () ->
  Kirin_testing.run ~now:today @@ fun net ->
  let sw = Kirin_testing.switch net and env = Kirin_testing.env net in
  let now () = Int64.to_float (Mtime.to_uint64_ns (Eio.Time.Mono.now env#mono_clock)) /. 1e9 in
  let sleep = Eio.Time.Mono.sleep env#mono_clock in
  let rec t =
    {
      now;
      sleep;
      connections = [];
      attempts = [];
      lookups = [];
      new_client =
        (fun ~sw ->
          let network = { Client.Network.look_up = addresses; connect } in
          Client.create ~sw ~env ?limits ?trust ?allow ?random ~network ());
    }
  and addresses name =
    t.lookups <- t.lookups @ [ name ];
    look_up t name;
    List.map address (Option.value (List.assoc_opt name names) ~default:[])
  and connect ~sw:connection_sw to_ port =
    let address = address_to_string to_ in
    t.attempts <- t.attempts @ [ now (), address, port ];
    reach t address;
    let raw, client = Raw.pair net in
    Eio.Switch.on_release connection_sw (fun () -> Eio.Resource.close client);
    let flow = (Raw.flow raw :> Eio.Flow.two_way_ty Eio.Resource.t) in
    let reader = Eio.Buf_read.of_flow flow ~max_size:max_int in
    let c = { now; sleep; start = today; raw; flow; reader } in
    t.connections <- t.connections @ [ c ];
    Eio.Fiber.fork_daemon ~sw (fun () ->
      (try script c with End_of_file | Eio.Io _ -> ());
      `Stop_daemon);
    client_end (client :> Client.Network.flow)
  in
  fn (t.new_client ~sw) t

(* {1 For the tests} *)

let url = "http://server.test/"
let first_connection t = List.hd t.connections
let sent c = Raw.received c.raw
let count t = List.length t.connections

(* How many GET requests have come over [c]. *)
let count_requests c =
  String.split_on_char '\n' (sent c)
  |> List.filter (String.starts_with ~prefix:"GET ")
  |> List.length

let count_open t = List.length (List.filter (fun c -> not (is_closed c)) t.connections)

(* More than a fiber needs for anything that these tests do without a pause. *)
let many_turns = 100

let wait_turns turns = for _ = 1 to turns do Eio.Fiber.yield () done

(* Lets every other fiber run until it waits for something. *)
let settle () = wait_turns many_turns

(* [fn turns] for every number of turns after which something else can happen. The result
   has each outcome once. *)
let after_any_turns fn = List.sort_uniq compare (List.init many_turns fn)

(* What becomes of [call client] when the client ends [after] so many seconds. *)
let when_the_client_ends t ~after call =
  Eio.Switch.run @@ fun sw ->
  let running =
    Eio.Switch.run @@ fun client_sw ->
    let client = t.new_client ~sw:client_sw in
    let running = Eio.Fiber.fork_promise ~sw (fun () -> call client) in
    t.sleep after;
    running
  in
  Eio.Promise.await_exn running

let error = Alcotest.testable (Fmt.of_to_string Client.Error.to_string) ( = )
let outcome body = Alcotest.(result (pair int body) error)

(* The status and the body, or the error. *)
let plain result =
  Result.map
    (fun (response : _ Client.response) -> Http.Status.to_int response.status, response.body)
    result

let check_outcome name expected result =
  Alcotest.check (outcome Alcotest.string) name expected (plain result)

let hello = response "hello"
let check_hello name result = check_outcome name (Ok (200, "hello")) result

let failed ?(sent = true) reason = Error { Client.Error.reason; sent }
let check_int = Alcotest.(check int)
let check_seconds = Alcotest.(check (float 0.001))

(* A limit ends up to a second late. *)
let check_limit ?(late = 1.) name limit seconds =
  if seconds < limit || seconds > limit +. late +. 0.001 then
    Alcotest.failf "%s: %.2f s instead of %.2f s" name seconds limit
