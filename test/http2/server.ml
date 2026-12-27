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

let routes =
  Kirin.router
    [
      Kirin.get "/" hello;
      Kirin.post "/echo" echo;
      Kirin.get "/h2spec" (after_a_moment hello);
      Kirin.post "/h2spec" (after_a_moment echo);
      Kirin.get "/number/:n" (fun req -> Kirin.text (Kirin.param "n" req));
      Kirin.get "/header/:name" read_header;
      Kirin.get "/long/:length" long;
      Kirin.get "/events" events;
      Kirin.get "/listeners" (fun _ -> Kirin.text (string_of_int (Atomic.get listeners)));
      Kirin.get "/slow" (fun _ -> sleep 1.; Kirin.text "done");
    ]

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
  Eio.Switch.run @@ fun sw ->
  let secure, set_secure = Eio.Promise.create () in
  let plain, set_plain = Eio.Promise.create () in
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
