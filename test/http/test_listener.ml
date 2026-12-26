module C = Test_client
module T = Test_responses
module Connection = Kirin_http.Connection
module Limits = Kirin_http.Limits
module Listener = Kirin_http.Listener

(* A server whose clients come as the script of a test says. *)
type t = {
  now : unit -> float;
  sleep : float -> unit;
  leave : unit -> unit;
  stop : unit -> unit;
  slots : Listener.slots;
  events : unit -> string list;  (* without the connections that come and go *)
  connections : unit -> int * int;  (* how many were opened, and closed *)
  ended : (float, exn) result Eio.Promise.t;  (* when [Listener.run] has returned *)
  cancel : unit -> unit;
}

(* What the listener gets from its socket: a new client, or an error. *)
type arrival =
  | Client of C.t
  | Fails of exn
  | At of float * arrival
  | After of unit Eio.Promise.t * arrival

module Scripted_socket = struct
  type tag = [ `Generic ]

  type t = {
    script : arrival Queue.t;
    connection : C.t -> tag Eio.Net.stream_socket_ty Eio.Resource.t * Eio.Net.Sockaddr.stream;
    sleep : float -> unit;
  }

  let rec await t = function
    | Client c -> t.connection c
    | Fails exn -> raise exn
    | At (seconds, arrival) -> t.sleep seconds; await t arrival
    | After (promise, arrival) -> Eio.Promise.await promise; await t arrival

  let accept t ~sw:_ =
    match Queue.take_opt t.script with
    | Some arrival -> await t arrival
    | None -> Eio.Fiber.await_cancel ()

  let close _ = ()
  let listening_addr _ = `Unix "script"

  (* Eio 1.6 asks for these, and has types for them that 1.3 has not. *)
  let setsockopt _ _ _ = failwith "setsockopt"
  let getsockopt _ _ = failwith "getsockopt"
end

let scripted_socket_ops = Eio.Net.Pi.listening_socket (module Scripted_socket)
let tcp = `Tcp (Eio.Net.Ipaddr.V4.loopback, 4000)

let ignore_trouble _ _ = ()

(* A function for [on_event], and what it has seen. *)
let watch () =
  let events = ref [] and opened = ref 0 and closed = ref 0 in
  let on_event (event : Listener.event) =
    match event with
    | Opened -> incr opened
    | Closed -> incr closed
    | Full _ | Cannot_accept _ | Not_opened _ | Failed _ ->
      events := Fmt.str "%a" Listener.pp_event event :: !events
  in
  (on_event, (fun () -> List.rev !events), fun () -> (!opened, !closed))

(* [arrivals client] makes the script; [client ()] is a new client. *)
let with_listener ?(slots = 1000) ?(limits = Limits.default) ?(report = ignore_trouble)
    ?(peer = tcp) ?(descriptor = fun () -> Unix.socket PF_INET SOCK_STREAM 0) ~arrivals respond fn =
  Eio_mock.Backend.run_full @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let clock = Eio.Stdenv.clock env and mono_clock = Eio.Stdenv.mono_clock env in
  let sleep = Eio.Time.Mono.sleep mono_clock in
  let now () = Int64.to_float (Mtime.to_uint64_ns (Eio.Time.Mono.now mono_clock)) /. 1e9 in
  let connection c =
    let fd = Eio_unix.Fd.of_unix ~sw ~close_unix:true (descriptor ()) in
    (C.connection ~fd c, peer)
  in
  let script = Queue.of_seq (List.to_seq (arrivals (fun () -> C.create mono_clock))) in
  let socket =
    Eio.Resource.T ({ Scripted_socket.script; connection; sleep }, scripted_socket_ops)
  in
  let on_event, events, connections = watch () in
  let leaving, leave = Eio.Promise.create () in
  let stop, set_stop = Eio.Promise.create () in
  let slots = Listener.slots slots in
  let share sw =
    let application = { (C.application (respond ~sleep)) with report } in
    Connection.share ~sw ~limits ~leaving ~clock ~mono_clock (fun ~peer:_ serve ->
      serve application)
  in
  let context = ref None in
  let ended =
    Eio.Fiber.fork_promise ~sw (fun () ->
      Eio.Cancel.sub (fun cc ->
        context := Some cc;
        Listener.run share socket ~stop ~mono_clock ~slots ~on_event);
      now ())
  in
  fn
    {
      now;
      sleep;
      leave = Eio.Promise.resolve leave;
      stop = Eio.Promise.resolve set_stop;
      slots;
      events;
      connections;
      ended;
      cancel = (fun () -> Eio.Cancel.cancel (Option.get !context) (Failure "enough"));
    };
  if not (Eio.Promise.is_resolved stop) then Eio.Promise.resolve set_stop ()

let statuses c = List.map (fun r -> r.T.status) (T.responses (C.received c))
let ok ~sleep:_ _ = C.text "ok"
let last_request = C.request ~headers:C.close "/"

(* One client whose requests have been sent already. *)
let sending wire client =
  let c = client () in
  C.send c wire;
  c

let unix_error error = Eio_unix.Unix_error (error, "accept", "")

(* As Eio reports them. *)
let io_error : Unix.error -> exn = function
  | ECONNRESET -> Eio.Net.err (Connection_reset (unix_error ECONNRESET))
  | EPERM -> Eio.Fs.err (Permission_denied (unix_error EPERM))
  | e -> Eio.Exn.create (Eio.Exn.X (unix_error e))

let check_events name expected t = Alcotest.(check (list string)) name expected (t.events ())

(* [arrivals] and then a client, who is answered after [at] seconds. There are
   two places: one that is lost would be missing. *)
let check_goes_on name ~at ~events arrivals =
  let served = ref None in
  with_listener ~slots:2 ok
    ~arrivals:(fun client ->
      let c = sending last_request client in
      served := Some c;
      arrivals @ [ Client c ])
    (fun t ->
      let c = Option.get !served in
      let closed = C.await_closed c in
      Alcotest.(check (list int)) (name ^ ": the next client") [ 200 ] (statuses c);
      Alcotest.(check (float 0.)) (name ^ ": when") at closed;
      check_events name events t)

let connections_that_fail_before () =
  List.iter
    (fun error ->
      let exn = io_error error in
      check_goes_on (Unix.error_message error) ~at:0. [ Fails exn ]
        ~events:[ "a connection failed before it was accepted: " ^ Printexc.to_string exn ])
    [
      ECONNABORTED; ECONNRESET; EPERM; ENETDOWN; ENOPROTOOPT; EHOSTDOWN; EHOSTUNREACH;
      EOPNOTSUPP; ENETUNREACH; EUNKNOWNERR 64; EUNKNOWNERR 71;
    ]

let no_resources () =
  List.iter
    (fun error ->
      let exn = io_error error in
      let event =
        "cannot accept a connection, trying again in 1s: " ^ Printexc.to_string exn
      in
      check_goes_on (Unix.error_message error) ~at:2. ~events:[ event; event ]
        [ Fails exn; Fails exn ])
    [ EMFILE; ENFILE; ENOBUFS; ENOMEM ]

let broken_socket () =
  let check name exn =
    with_listener ok ~arrivals:(fun _ -> [ Fails exn ]) @@ fun t ->
    match Eio.Promise.await t.ended with
    | Ok _ -> Alcotest.failf "%s: it returned" name
    | Error e -> Alcotest.(check string) name (Printexc.to_string exn) (Printexc.to_string e)
  in
  check "EBADF" (io_error EBADF);
  check "EINVAL" (io_error EINVAL);
  check "no error of the operating system" (Failure "oops")

let full n = Printf.sprintf "%d connections are open, new ones have to wait" n
let busy seconds ~sleep _ = sleep seconds; C.text "ok"

let limited_connections () =
  let clients = ref [] in
  with_listener ~slots:2 (busy 10.)
    ~arrivals:(fun client ->
      clients := List.init 3 (fun _ -> sending last_request client);
      List.map (fun c -> Client c) !clients)
    (fun t ->
      let third = List.nth !clients 2 in
      t.sleep 9.;
      Alcotest.(check int) "the third one waits" 0 third.bytes_read;
      Alcotest.(check int) "two are open" 2 (Listener.open_connections t.slots);
      Alcotest.(check (pair int int)) "as was reported" (2, 0) (t.connections ());
      check_events "it is reported once" [ full 2 ] t;
      let closed = List.map C.await_closed !clients in
      Alcotest.(check (list (float 0.))) "it takes the place of another" [ 10.; 10.; 20. ] closed;
      List.iter (fun c -> Alcotest.(check (list int)) "answered" [ 200 ] (statuses c)) !clients;
      Alcotest.(check int) "none is open" 0 (Listener.open_connections t.slots);
      Alcotest.(check (pair int int)) "as was reported too" (3, 3) (t.connections ());
      check_events "and not again" [ full 2 ] t)

let full_again () =
  with_listener ~slots:2 (busy 10.)
    ~arrivals:(fun client ->
      let next () = Client (sending last_request client) in
      [ next (); next (); next (); At (30., next ()); next () ])
    (fun t ->
      t.sleep 100.;
      check_events "once for each time" [ full 2; full 2 ] t);
  (* One place is taken for the whole time, and three share the other. *)
  with_listener ~slots:2
    (fun ~sleep r -> sleep (if r.target.path = "/long" then 50. else 10.); C.text "ok")
    ~arrivals:(fun client ->
      let next target = Client (sending (C.request ~headers:C.close target) client) in
      [ next "/long"; next "/"; next "/"; next "/" ])
    (fun t ->
      t.sleep 100.;
      check_events "once while it stays full" [ full 2 ] t)

(* A defect in one connection is no reason to end the others. The second one
   needs the place of the first. *)
let defects () =
  let check name raised =
    let first = ref None and second = ref None in
    let respond ~sleep:_ (r : Connection.request) =
      if r.target.path = "/bad" then C.stream (fun send -> send "a"; failwith "cut")
      else C.text "ok"
    in
    with_listener ~slots:1 respond
      ~report:(fun _ _ -> raise raised)
      ~arrivals:(fun client ->
        let a = sending (C.request "/bad") client and b = sending last_request client in
        first := Some a;
        second := Some b;
        [ Client a; Client b ])
      (fun t ->
        ignore (C.await_closed (Option.get !first));
        ignore (C.await_closed (Option.get !second));
        Alcotest.(check (list int)) (name ^ ": the next client") [ 200 ]
          (statuses (Option.get !second));
        Alcotest.(check (pair int int)) (name ^ ": both are closed") (2, 2) (t.connections ());
        check_events name [ full 1; "a connection failed: " ^ Printexc.to_string raised ] t)
  in
  check "it raises" (Failure "oops");
  check "a cancellation from elsewhere" (Eio.Cancel.Cancelled (Failure "oops"))

let stopping () =
  let idle = ref None and working = ref None and late = ref None in
  with_listener
    (fun ~sleep r -> if r.target.path = "/work" then sleep 10.; C.text "ok")
    ~arrivals:(fun client ->
      let a = sending (C.request "/") client and b = sending (C.request "/work") client in
      let c = sending last_request client in
      idle := Some a;
      working := Some b;
      late := Some c;
      [ Client a; Client b; At (7., Client c) ])
    (fun t ->
      t.sleep 5.;
      t.stop ();
      let closed c = C.await_closed (Option.get !c) in
      Alcotest.(check (float 0.)) "between two requests" 5. (closed idle);
      let ended = Eio.Promise.await_exn t.ended in
      (* The client does not close, and could still be sending. *)
      Alcotest.(check (float 0.)) "it returns after the last response"
        (10. +. Limits.default.close) ended;
      Alcotest.(check (list int)) "which is whole" [ 200 ] (statuses (Option.get !working));
      Alcotest.(check int) "nobody new" 0 (Option.get !late).bytes_read;
      check_events "nothing to report" [] t)

(* Whoever stops the listener may close the socket right after that. The error
   can reach the listener before the news of the end does. *)
let closed_socket () =
  let closed, close = Eio.Promise.create () in
  with_listener ok ~arrivals:(fun _ -> [ After (closed, Fails (io_error EBADF)) ]) @@ fun t ->
  t.sleep 5.;
  Eio.Promise.resolve close ();
  t.stop ();
  Alcotest.(check (float 0.)) "it returns" 5. (Eio.Promise.await_exn t.ended);
  check_events "nothing to report" [] t

let leaving () =
  let old = ref None and next = ref None in
  with_listener ok
    ~arrivals:(fun client ->
      let a = sending (C.request "/") client and b = sending (C.request "/") client in
      old := Some a;
      next := Some b;
      [ Client a; At (7., Client b) ])
    (fun t ->
      let connections c = List.map (T.header "connection") (T.responses (C.received c)) in
      let check name expected c =
        Alcotest.(check (list (option string))) name expected (connections (Option.get !c))
      in
      t.sleep 5.;
      check "before" [ None ] old;
      t.leave ();
      t.sleep 10.;
      check "a new client is still served, once" [ Some "close" ] next;
      Alcotest.(check bool) "the old one may stay" false (C.is_closed (Option.get !old));
      C.send (Option.get !old) (C.request "/");
      ignore (C.await_closed (Option.get !old));
      check "until its next response" [ None; Some "close" ] old;
      Alcotest.(check bool) "the listener goes on" false (Eio.Promise.is_resolved t.ended);
      check_events "nothing to report" [] t)

let cancelling () =
  let client = ref None and cancelled = ref false in
  with_listener
    (fun ~sleep:_ _ -> Fun.protect Eio.Fiber.await_cancel ~finally:(fun () -> cancelled := true))
    ~arrivals:(fun new_client ->
      let c = sending (C.request "/") new_client in
      client := Some c;
      [ Client c ])
    (fun t ->
      t.sleep 5.;
      t.cancel ();
      let closed = C.await_closed (Option.get !client) in
      Alcotest.(check (float 0.)) "the connection is closed" 5. closed;
      Alcotest.(check bool) "its handler was cancelled" true !cancelled;
      Alcotest.(check bool) "and so was the listener" true
        (Result.is_error (Eio.Promise.await t.ended));
      check_events "nothing to report" [] t)

(* The options of the socket when the server closes it. *)
let socket_options () =
  let check name ~peer ~domain ~no_delay ~reset response =
    let seen = ref None and client = ref None in
    let fd = ref None in
    with_listener ~peer
      (fun ~sleep:_ _ -> response)
      ~descriptor:(fun () ->
        let descriptor = Unix.socket domain SOCK_STREAM 0 in
        (* It stays open until the end of the test. *)
        fd := Some descriptor;
        descriptor)
      ~arrivals:(fun new_client ->
        let c = sending (C.request ~version:"1.0" "/") new_client in
        client := Some c;
        [ Client c ])
      (fun _ ->
        ignore (C.await_closed (Option.get !client));
        let fd = Option.get !fd in
        let no_delay = domain = Unix.PF_INET && Unix.getsockopt fd TCP_NODELAY in
        seen := Some (no_delay, Unix.getsockopt_optint fd SO_LINGER));
    Alcotest.(check (option (pair bool (option int)))) name
      (Some (no_delay, if reset then Some 0 else None))
      !seen
  in
  let cut = C.stream (fun send -> send "a"; failwith "cut") in
  let whole = C.stream (fun send -> send "a") in
  check "TCP" ~peer:tcp ~domain:PF_INET ~no_delay:true ~reset:false whole;
  check "TCP, cut" ~peer:tcp ~domain:PF_INET ~no_delay:true ~reset:true cut;
  check "a Unix socket" ~peer:(`Unix "") ~domain:PF_UNIX ~no_delay:false ~reset:false whole

(* -- over the network ---------------------------------------------------- *)

let with_server ?(limits = Limits.default) respond fn =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env and mono_clock = Eio.Stdenv.mono_clock env in
  let any_port = `Tcp (Eio.Net.Ipaddr.V4.loopback, 0) in
  let socket = Eio.Net.listen ~reuse_addr:true ~backlog:128 ~sw net any_port in
  let stop, set_stop = Eio.Promise.create () in
  let share sw =
    Connection.share ~sw ~limits ~leaving:stop ~clock ~mono_clock (fun ~peer:_ serve ->
      serve (C.application respond))
  in
  let on_event, events, _ = watch () in
  Eio.Fiber.both
    (fun () ->
      Listener.run share socket ~stop ~mono_clock ~slots:(Listener.slots 1000) ~on_event)
    (fun () ->
      Fun.protect
        ~finally:(fun () -> Eio.Promise.resolve set_stop ())
        (fun () -> fn ~net (Eio.Net.listening_addr socket)));
  Alcotest.(check (list string)) "nothing to report" [] (events ())

let many_clients () =
  let respond (r : Connection.request) =
    C.text (r.target.path ^ Kirin_http.Body.to_string r.body)
  in
  with_server respond @@ fun ~net address ->
  List.init 50 Fun.id
  |> Eio.Fiber.List.iter (fun i ->
       Eio.Switch.run @@ fun sw ->
       let flow = Eio.Net.connect ~sw net address in
       let body n = String.make (n * 10_000) 'x' in
       let request n =
         C.request ~meth:"POST" ~body:(body n) (Printf.sprintf "/%d/%d" i n)
           ~headers:(if n = 5 then C.close else [])
       in
       let responses =
         Eio.Fiber.pair
           (fun () -> List.iter (fun n -> Eio.Flow.copy_string (request n) flow) [ 1; 2; 3; 4; 5 ])
           (fun () -> Eio.Flow.read_all flow)
         |> snd |> T.responses
       in
       Alcotest.(check (list string)) "its own responses"
         (List.map (fun n -> Printf.sprintf "/%d/%d%s" i n (body n)) [ 1; 2; 3; 4; 5 ])
         (List.map T.body responses))

(* The client is still sending when the server refuses its request. *)
let refused_uploads () =
  let limits = { Limits.default with body_size = 1000 } in
  let respond (r : Connection.request) = C.text (Kirin_http.Body.to_string r.body) in
  with_server ~limits respond @@ fun ~net address ->
  for _ = 1 to 20 do
    Eio.Switch.run @@ fun sw ->
    let flow = Eio.Net.connect ~sw net address in
    let upload = C.request ~meth:"POST" ~body:(String.make 3_000_000 'x') "/" in
    let (), response =
      Eio.Fiber.pair
        (fun () -> try Eio.Flow.copy_string upload flow with Eio.Io _ -> ())
        (fun () -> Eio.Flow.read_all flow)
    in
    Alcotest.(check (list int)) "the client learns why" [ 413 ]
      (List.map (fun r -> r.T.status) (T.responses response))
  done

(* An HTTP/1.0 client knows the end of a body by the end of the connection. *)
let cut_until_close () =
  let respond (r : Connection.request) =
    C.stream (fun send -> send "partial"; if r.target.path = "/cut" then failwith "cut")
  in
  with_server respond @@ fun ~net address ->
  let get path =
    Eio.Switch.run @@ fun sw ->
    let flow = Eio.Net.connect ~sw net address in
    Eio.Flow.copy_string (C.request ~version:"1.0" path) flow;
    match Eio.Flow.read_all flow with
    | s -> Ok (List.map T.body (T.responses s))
    | exception Eio.Io (Eio.Net.E (Connection_reset _), _) -> Error `Reset
  in
  Alcotest.(check bool) "a whole one" true (get "/" = Ok [ "partial" ]);
  Alcotest.(check bool) "a part" true (get "/cut" = Error `Reset)

let tests =
  [
    Alcotest.test_case "connections that fail before" `Quick connections_that_fail_before;
    Alcotest.test_case "no resources" `Quick no_resources;
    Alcotest.test_case "a socket that is broken" `Quick broken_socket;
    Alcotest.test_case "the limit of connections" `Quick limited_connections;
    Alcotest.test_case "full again" `Quick full_again;
    Alcotest.test_case "defects" `Quick defects;
    Alcotest.test_case "leaving" `Quick leaving;
    Alcotest.test_case "stopping" `Quick stopping;
    Alcotest.test_case "a socket that is closed after that" `Quick closed_socket;
    Alcotest.test_case "cancelling" `Quick cancelling;
    Alcotest.test_case "options of the socket" `Quick socket_options;
    Alcotest.test_case "many clients" `Quick many_clients;
    Alcotest.test_case "refused uploads" `Quick refused_uploads;
    Alcotest.test_case "cut, until the connection closes" `Quick cut_until_close;
  ]
