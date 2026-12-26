(* Servers that do what a test says, at the other end of the connections that
   {!Kirin_client} opens.

   The clock moves on whenever everybody waits. So a test that lasts minutes for the
   client takes no time, and one in which somebody waits for ever fails soon, see
   {!longest_test}. *)

module Client = Kirin_client

(* {1 A connection in memory} *)

(* What one side has sent waits here until the other one reads it. *)
type direction = {
  mutable waiting : string;
  mutable capacity : int;  (* how many bytes may wait *)
  mutable state : [ `Open | `Ended | `Reset | `Reset_by_next_write ];
  changed : Eio.Condition.t;
}

type connection = {
  now : unit -> float;
  sleep : float -> unit;
  from_client : direction;
  to_client : direction;
  sent_by_client : Buffer.t;
  closed : float Eio.Promise.t * float Eio.Promise.u;  (* by the client *)
  mutable goodbye_at : float option;  (* when the client has ended its side *)
  flow : Eio.Flow.two_way_ty Eio.Resource.t;  (* the end of the server *)
  reader : Eio.Buf_read.t;
}

let direction () =
  { waiting = ""; capacity = max_int; state = `Open; changed = Eio.Condition.create () }

let change direction fn =
  fn ();
  Eio.Condition.broadcast direction.changed

let set_state direction state = change direction (fun () -> direction.state <- state)
let connection_reset () = Eio.Net.err (Connection_reset Eio_mock.Simulated_failure)

let rec read direction buffer =
  match direction.waiting, direction.state with
  | "", `Ended -> raise End_of_file
  | "", `Reset -> raise (connection_reset ())
  | "", (`Open | `Reset_by_next_write) ->
    Eio.Condition.await_no_mutex direction.changed;
    read direction buffer
  | waiting, _ ->
    let n = min (Cstruct.length buffer) (String.length waiting) in
    Cstruct.blit_from_string waiting 0 buffer 0 n;
    change direction (fun () ->
      direction.waiting <- String.sub waiting n (String.length waiting - n));
    n

(* Some of the bytes, as many as there is room for. *)
let rec write direction data =
  match direction.state with
  | `Ended | `Reset | `Reset_by_next_write -> raise (connection_reset ())
  | `Open ->
    let room = direction.capacity - String.length direction.waiting in
    if room <= 0 then begin
      Eio.Condition.await_no_mutex direction.changed;
      write direction data
    end
    else begin
      let taken = String.sub data 0 (min room (String.length data)) in
      change direction (fun () -> direction.waiting <- direction.waiting ^ taken);
      taken
    end

(* One end of a connection. *)
type side = {
  incoming : direction;
  outgoing : direction;
  on_write : string -> unit;
  on_goodbye : unit -> unit;
}

module Flow = struct
  type t = side

  let read_methods = []
  let single_read t buffer = read t.incoming buffer

  let single_write t buffers =
    if t.outgoing.state = `Reset_by_next_write then begin
      set_state t.outgoing `Reset;
      set_state t.incoming `Reset
    end;
    let taken = write t.outgoing (Cstruct.copyv buffers) in
    t.on_write taken;
    String.length taken

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src

  let shutdown t = function
    | `Receive -> ()
    | `Send | `All ->
      t.on_goodbye ();
      if t.outgoing.state = `Open then set_state t.outgoing `Ended
end

let flow =
  let ops = Eio.Flow.Pi.two_way (module Flow) in
  fun side -> Eio.Resource.T (side, ops)

(* {1 What the script of a server does} *)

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
let finish c = set_state c.to_client `Ended

(* Both sides are lost. *)
let reset c =
  set_state c.to_client `Reset;
  set_state c.from_client `Reset

(* The client does not notice before it writes. *)
let reset_by_next_write c = set_state c.from_client `Reset_by_next_write

(* From now on, no more than [n] bytes wait for the server. *)
let take_only c n = change c.from_client (fun () -> c.from_client.capacity <- n)

let is_closed c = Eio.Promise.is_resolved (fst c.closed)

(* Waits until the client has closed the connection; the time of that. *)
let await_closed c = Eio.Promise.await (fst c.closed)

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

(* The end of the server, and the one of the client, which closes it when [sw] ends. *)
let open_connection t ~sw =
  let from_client = direction () and to_client = direction () in
  let server_side =
    flow { incoming = from_client; outgoing = to_client; on_write = ignore; on_goodbye = ignore }
  in
  let c =
    {
      now = t.now;
      sleep = t.sleep;
      from_client;
      to_client;
      sent_by_client = Buffer.create 1000;
      closed = Eio.Promise.create ();
      goodbye_at = None;
      flow = server_side;
      reader = Eio.Buf_read.of_flow server_side ~max_size:max_int;
    }
  in
  let on_goodbye () = if Option.is_none c.goodbye_at then c.goodbye_at <- Some (t.now ()) in
  Eio.Switch.on_release sw (fun () ->
    Eio.Promise.resolve (snd c.closed) (t.now ());
    if c.from_client.state = `Open then set_state c.from_client `Ended;
    set_state c.to_client `Reset);
  let client_side =
    flow
      {
        incoming = to_client;
        outgoing = from_client;
        on_write = Buffer.add_string c.sent_by_client;
        on_goodbye;
      }
  in
  c, client_side

let default_names = [ "server.test", [ "192.0.2.1" ] ]

(* A week on the clock of the test. Something looks at the limits of a request every
   second, so the clock goes on also when nothing else will ever happen. *)
let longest_test = 7. *. 86_400.

(* [run script fn] is [fn client t]. Each connection gets a fiber that runs [script] on
   it; a script ends quietly when the client closes the connection. [look_up] and
   [reach] are called for each name and for each attempt to connect. They may wait or
   raise; if they return, the addresses of [names] are the result, and the connection is
   there. [today] is the time of the day. *)
let run ?(names = default_names) ?(look_up = fun _ _ -> ()) ?(reach = fun _ _ -> ()) ?limits
    ?trust ?allow ?(today = 0.) script fn =
  Eio_mock.Backend.run_full @@ fun env ->
  Eio.Switch.run ~name:"test" @@ fun sw ->
  let mono_clock = Eio.Stdenv.mono_clock env in
  let clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time clock today;
  let client_env =
    object
      method net = Eio_mock.Net.make "nobody asks the operating system"
      method clock = clock
      method mono_clock = mono_clock
    end
  in
  let rec t =
    {
      now = (fun () -> Int64.to_float (Mtime.to_uint64_ns (Eio.Time.Mono.now mono_clock)) /. 1e9);
      sleep = (fun seconds -> Eio.Time.Mono.sleep mono_clock seconds);
      connections = [];
      attempts = [];
      lookups = [];
      new_client =
        (fun ~sw ->
          let network = { Client.Network.look_up = addresses; connect } in
          Client.create ~sw ~env:client_env ?limits ?trust ?allow ~network ());
    }
  and addresses name =
    t.lookups <- t.lookups @ [ name ];
    look_up t name;
    List.map address (Option.value (List.assoc_opt name names) ~default:[])
  and connect ~sw:connection_sw to_ port =
    let address = address_to_string to_ in
    t.attempts <- t.attempts @ [ t.now (), address, port ];
    reach t address;
    let c, client_side = open_connection t ~sw:connection_sw in
    t.connections <- t.connections @ [ c ];
    Eio.Fiber.fork_daemon ~sw (fun () ->
      (try script c with End_of_file | Eio.Io _ -> ());
      `Stop_daemon);
    client_side
  in
  Eio.Fiber.fork_daemon ~sw (fun () ->
    t.sleep longest_test;
    failwith "somebody waits for ever");
  fn (t.new_client ~sw) t

(* {1 For the tests} *)

let url = "http://server.test/"
let first_connection t = List.hd t.connections
let sent c = Buffer.contents c.sent_by_client
let count t = List.length t.connections
let count_open t = List.length (List.filter (fun c -> not (is_closed c)) t.connections)

(* Lets every other fiber run until it waits for something. *)
let settle () = for _ = 1 to 20 do Eio.Fiber.yield () done

let error = Alcotest.testable (Fmt.of_to_string Client.Error.to_string) ( = )
let outcome body = Alcotest.(result (pair int body) error)

(* The status and the body, or the error. *)
let plain result =
  Result.map
    (fun (response : _ Client.response) -> Http.Status.to_int response.status, response.body)
    result

let check_outcome name expected result =
  Alcotest.check (outcome Alcotest.string) name expected (plain result)

let failed ?(sent = true) reason = Error { Client.Error.reason; sent }
let check_int = Alcotest.(check int)
let check_seconds = Alcotest.(check (float 0.001))

(* A limit ends up to a second late. *)
let check_limit ?(late = 1.) name limit seconds =
  if seconds < limit || seconds > limit +. late +. 0.001 then
    Alcotest.failf "%s: %.2f s instead of %.2f s" name seconds limit
