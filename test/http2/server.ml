(* The server that check.mjs lets programs of others talk to. It speaks HTTP/2 on two
   ports, with TLS and without, and puts the certificates into DIRECTORY.

   usage: server.exe DIRECTORY

   It writes one line to standard output: "TLS 40001, plain 40002". *)

module Certificate = Kirin_tls.Certificate

let sleep = Kirin.Time_compat.sleep

let read_header req =
  Kirin.text (Option.value (Kirin.header (Kirin.param "name" req) req) ~default:"")

(* In pieces that fit to no frame. *)
let long req =
  let length = int_of_string (Kirin.param "length" req) in
  let piece = String.init 1021 (fun i -> Char.chr (32 + (i mod 95))) in
  Kirin.stream ~length @@ fun send ->
  let rec go left =
    if left > 0 then begin
      send (String.sub piece 0 (min left (String.length piece)));
      go (left - String.length piece)
    end
  in
  go length

let listeners = Atomic.make 0

let events _ =
  Kirin.Sse.stream @@ fun send ->
  Atomic.incr listeners;
  Fun.protect ~finally:(fun () -> Atomic.decr listeners) @@ fun () ->
  let rec go i =
    send (Kirin.Sse.data (string_of_int i));
    sleep 0.01;
    go (i + 1)
  in
  go 1

let echo req = Kirin.text (Kirin.body req)

(* h2spec sends a request, and then a frame that is wrong as long as the stream is open. An
   answer before that frame would end the stream, and frames for a stream that has just ended
   are harmless (RFC 9113, section 5.1). *)
let after_a_moment handler req =
  sleep 0.05;
  handler req

let hello _ = Kirin.text "hello, world"

(* Nothing else happens in the domain of [compute] until somebody has asked for [release]. *)
let is_computing = Atomic.make false

let compute _ =
  Atomic.set is_computing true;
  let start = Unix.gettimeofday () in
  while Atomic.get is_computing && Unix.gettimeofday () -. start < 10. do
    Domain.cpu_relax ()
  done;
  Kirin.text (if Atomic.exchange is_computing false then "nobody has asked" else "done")

let release _ =
  while not (Atomic.compare_and_set is_computing true false) do sleep 0.01 done;
  Kirin.text "released"

let pages =
  [
    Kirin.post "/echo" echo;
    Kirin.get "/number/:n" (fun req -> Kirin.text (Kirin.param "n" req));
    Kirin.get "/long/:length" long;
    Kirin.get "/events" events;
  ]

(* The same pages once more, but their handlers run in the domain of [owner]. *)
let routes owner =
  Kirin.router
    (pages
     @ [
         Kirin.get "/" hello;
         Kirin.get "/h2spec" (after_a_moment hello);
         Kirin.post "/h2spec" (after_a_moment echo);
         Kirin.get "/header/:name" read_header;
         Kirin.get "/listeners" (fun _ -> Kirin.text (string_of_int (Atomic.get listeners)));
         Kirin.get "/slow" (fun _ -> sleep 1.; Kirin.text "done");
         Kirin.get "/release" release;
       ]
     @ Kirin.scope "/owner" [ Kirin.Owner.handler owner ] (Kirin.get "/compute" compute :: pages))

(* [fn owner], where [owner] is a domain that does nothing else. *)
let with_owner ~env fn =
  let owner, set_owner = Eio.Promise.create () in
  let be_the_owner () =
    Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) (fun () ->
      Eio.Switch.run (fun sw ->
        Eio.Promise.resolve set_owner (Kirin.Owner.here ~sw);
        Eio.Fiber.await_cancel ()))
  in
  Eio.Fiber.first be_the_owner (fun () -> fn (Eio.Promise.await owner))

let port_of = function
  | `Tcp (_, port) -> port
  | `Unix _ -> failwith "this is no port"

let () =
  let certificate =
    match Certificate.generate ~directory:Sys.argv.(1) [ "localhost"; "127.0.0.1" ] with
    | Ok certificate -> certificate
    | Error error -> failwith (Format.asprintf "%a" Certificate.pp_error error)
  in
  Kirin.Logger.configure ~min_level:Warn ();
  Eio_main.run @@ fun env ->
  with_owner ~env @@ fun owner ->
  Eio.Switch.run @@ fun sw ->
  let secure, set_secure = Eio.Promise.create () in
  let plain, set_plain = Eio.Promise.create () in
  let routes = routes owner in
  let serve ?tls http2 set_address () =
    let config = { Kirin.default_config with port = 0; http2 } in
    Kirin.run ~config ?tls ~on_ready:(Eio.Promise.resolve set_address) ~sw ~env routes
  in
  Eio.Fiber.all
    [
      serve ~tls:(Kirin_tls.server certificate) `With_tls set_secure;
      serve `Always set_plain;
      (fun () ->
        let secure = port_of (Eio.Promise.await secure) in
        Printf.printf "TLS %d, plain %d\n%!" secure (port_of (Eio.Promise.await plain)));
    ]
