(* A server of Kirin whose clients do what a test says, on a clock that needs no
   time. *)

module C = Test_client
module T = Test_responses

(* Many tests of a server read its log and its metrics too. *)
include Test_observed

type t = {
  connect : unit -> C.t;  (* one more client *)
  fail : exn -> unit;  (* what comes instead of the next client *)
  now : unit -> float;
  sleep : float -> unit;
  stop : unit -> unit;
}

(* [handler] gets the function to sleep with. The server stops when [fn] has
   returned. *)
let with_server ?config ?peer handler fn =
  Eio_mock.Backend.run_full @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let mono_clock = Eio.Stdenv.mono_clock env in
  let sleep = Eio.Time.Mono.sleep mono_clock in
  let now () = Int64.to_float (Mtime.to_uint64_ns (Eio.Time.Mono.now mono_clock)) /. 1e9 in
  let socket, arrive = C.socket ~sw ~mono_clock ?peer () in
  let net = Kirin_testing.create ~sw ~env () in
  let connect () =
    let client = C.create net in
    arrive (Client client);
    client
  in
  let stopped, set_stopped = Eio.Promise.create () in
  let stop () = if not (Eio.Promise.is_resolved stopped) then Eio.Promise.resolve set_stopped () in
  let result = ref None in
  Eio.Fiber.both
    (fun () -> Kirin.Server.serve ?config ~stop:stopped ~env ~socket (handler ~sleep))
    (fun () ->
      result := Some (fn { connect; fail = (fun exn -> arrive (Fails exn)); now; sleep; stop });
      stop ());
  Option.get !result

(* What one client gets who sends [wire] and waits for the end of the connection. *)
let exchange ?config ?peer handler wire =
  with_server ?config ?peer handler @@ fun { connect; _ } ->
  let client = connect () in
  C.send client wire;
  ignore (C.await_closed client : float);
  C.received client

let responses ?config ?peer handler wire = T.responses (exchange ?config ?peer handler wire)
