(* One loopback connection to a Kirin server, for tests that speak HTTP on a
   real socket. *)

(* Pending connections the listening socket queues. *)
let listen_backlog = 8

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
      Kirin.Server.serve ~config ~sw ~env ~socket routes;
      Alcotest.fail "the server stopped before the client finished")
    (fun () -> f ~clock:(Eio.Stdenv.clock env) (Eio.Net.connect ~sw net addr))
