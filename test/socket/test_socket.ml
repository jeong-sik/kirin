(* One loopback connection to a Kirin server, for tests that speak HTTP on a
   real socket. *)

(* Pending connections the listening socket queues. *)
let listen_backlog = 8

(* How long a test waits for the server before it fails. *)
let client_timeout_s = 5.0

(* More than any answer a test reads. *)
let max_answer_size = 64 * 1024 * 1024

(* [with_connection ?config routes f] serves [routes] on a loopback port,
   opens one connection to it and returns [f ~clock flow]; the server stops
   when [f] returns.

   The socket is listening before the server and [f] start, so [f] cannot
   connect too early. A server that listens in its own fiber, as
   [Kirin.Server.run] does, can lose that race: on eio_linux,
   [Eio.Net.listen] suspends the fiber that calls it. *)
let with_connection ?(config = Kirin.Server.default_config) routes f =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  Eio.Switch.run @@ fun sw ->
  let socket =
    Eio.Net.listen net ~sw ~backlog:listen_backlog (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let addr = Eio.Net.listening_addr socket in
  Eio.Fiber.first
    (fun () ->
      Kirin.Server.serve ~config ~env ~socket routes;
      Alcotest.fail "the server stopped before the client finished")
    (fun () -> f ~clock:(Eio.Stdenv.clock env) (Eio.Net.connect ~sw net addr))

(* Writes [wire] on one connection and returns everything the server sends
   until it closes the connection. Fails after [client_timeout_s] seconds. *)
let exchange ?config routes wire =
  with_connection ?config routes @@ fun ~clock flow ->
  Eio.Flow.copy_string wire flow;
  let received = Buffer.create 1024 in
  let rec read_all chunk =
    match Eio.Flow.single_read flow chunk with
    | n ->
      Buffer.add_string received (Cstruct.to_string ~len:n chunk);
      if Buffer.length received > max_answer_size then
        Alcotest.failf "the answer is longer than %d bytes" max_answer_size;
      read_all chunk
    (* A server that closes with request bytes still unread resets the
       connection. *)
    | exception (End_of_file | Eio.Io (Eio.Net.E (Eio.Net.Connection_reset _), _)) -> ()
  in
  match
    Eio.Time.with_timeout clock client_timeout_s (fun () ->
      Ok (read_all (Cstruct.create 65536)))
  with
  | Ok () -> Buffer.contents received
  | Error `Timeout ->
    let got = Buffer.contents received in
    Alcotest.failf "the server kept the connection open for %.0fs after %d bytes: %S"
      client_timeout_s (String.length got)
      (String.sub got 0 (min 400 (String.length got)))

include Test_responses
