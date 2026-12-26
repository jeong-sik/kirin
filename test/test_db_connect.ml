(** Kirin.Db.connect: addresses, time limits, and servers that misbehave. *)

open Alcotest
open Db_support

let in_log log part = check bool (Printf.sprintf "%S in %S" part log) true (contains log part)

let not_in_log log part =
  check bool (Printf.sprintf "no %S in %S" part log) false (contains log part)

let connect_failure ~sw ~env ?config uri =
  match Db.connect ~sw ~env ?config uri with
  | Ok _ -> fail "expected an error"
  | Error (`Connect_failed _ as error) -> (error :> Db.error)
  | Error error -> fail (Db.error_to_string error)

(* {1 Addresses} *)

let test_safe_uri () =
  List.iter
    (fun (address, expected) ->
      check string address expected (Uri.to_string (Db.safe_uri (Uri.of_string address))))
    [
      ("postgresql://app:hush@db.internal:5433/shop?sslmode=require#x",
       "postgresql://db.internal:5433/shop");
      ("postgresql://app:h%5Eu%2Fs%40h@db/shop", "postgresql://db/shop");
      ("postgresql://db", "postgresql://db");
      ("postgresql:///shop?host=db1,db2&password=hush", "postgresql:///shop");
      ("postgresql:?password=hush", "postgresql:");
      ("sqlite3:/var/lib/app@home/data.db?busy_timeout=5", "sqlite3:/var/lib/app@home/data.db");
      ("shop?password=hush", "");
    ]

(* A part of the password is read as a host, a port, a path, a query or a
   fragment, because a character is not percent-encoded, or because the address
   has another form. *)
let misread =
  [
    "postgresql://bob:s3^cret@db/shop";
    "postgresql://bob:s3/cret@db/shop";
    "postgresql://bob:s3#cret@db/shop";
    "postgresql://bob:s3?cret@db/shop";
    "postgresql://bob:s3%cret@db/shop";
    "postgresql://bob:s3@cret@db/shop";
    "postgresql://bob:4711/cret@db/shop";
    "postgresql://bob:4711^cret@db/shop";
    "bob:s3cret@db/shop";
    "//bob:s3cret@db/shop";
    "host=db password=s3cret dbname=shop";
  ]

let test_misread_addresses () =
  in_event_loop @@ fun _ env ->
  Eio.Switch.run @@ fun sw ->
  let no_secret text = List.iter (not_in_log text) [ "s3"; "cret"; "4711" ] in
  List.iter
    (fun address ->
      no_secret (Uri.to_string (Db.safe_uri (Uri.of_string address)));
      match Db.connect ~sw ~env address with
      | Error (`Connect_rejected _ as error) -> no_secret (Db.error_to_string error)
      | Error error -> failf "%S: %s" address (Db.error_to_string error)
      | Ok _ -> failf "%S was accepted" address)
    misread

(* Each is an error, and none is an exception. *)
let test_wrong_addresses () =
  in_event_loop @@ fun _ env ->
  List.iter
    (fun uri ->
      match Eio.Switch.run (fun sw -> Result.map ignore (Db.connect ~sw ~env uri)) with
      | Ok () -> failf "%S was accepted" uri
      | Error (`Load_rejected _ | `Load_failed _ | `Connect_rejected _ | `Connect_failed _) -> ()
      | Error error -> failf "%S: %s" uri (Db.error_to_string error)
      | exception exn -> failf "%S raised %s" uri (Printexc.to_string exn))
    [
      "";
      "shop.db";
      "postgresql://localhost:port/shop";
      "postgresql://localhost/shop?no_such_parameter=1";
      "postgresql://localhost/shop?notice_processing=loud";
      "postgresql:///shop?host=/no/such/folder";
      "sqlite3:/no/such/folder/shop.db";
    ]

let test_missing_driver () =
  in_event_loop @@ fun _ env ->
  Eio.Switch.run @@ fun sw ->
  (match Db.connect ~sw ~env "mariadb://localhost/shop" with
   | Ok _ -> fail "expected an error"
   | Error error -> in_log (Db.error_to_string error) "add caqti-driver-mariadb to the libraries");
  let short_name = Uri.of_string "postgres://localhost/shop" in
  in_log
    (Db.error_to_string (Caqti_error.load_failed ~uri:short_name (Caqti_error.Msg "not found")))
    "add caqti-driver-postgresql to the libraries"

(* {1 Servers} *)

let test_unreachable_server () =
  in_event_loop @@ fun _ env ->
  Eio.Switch.run @@ fun sw ->
  let error =
    connect_failure ~sw ~env "postgresql://bob:s3cret@127.0.0.1:1/shop?sslpassword=hush"
  in
  let log = Db.error_to_string error in
  in_log log "<postgresql://127.0.0.1:1/shop>";
  in_log log "refused";
  not_in_log log "s3cret";
  not_in_log log "hush";
  check string "for a response" "The database is not available." (Db.public_message error)

(* Each opens a domain, and OCaml runs at most 128 of them at one time. *)
let test_again_and_again () =
  in_event_loop @@ fun _ env ->
  Eio.Switch.run @@ fun sw ->
  for _ = 1 to 150 do
    ignore (connect_failure ~sw ~env "postgresql://127.0.0.1:1/shop" : Db.error)
  done

(* A socket on this computer, and the URI of a database there. *)
let listen ~sw env =
  let socket =
    Eio.Net.listen ~sw ~backlog:1 (Eio.Stdenv.net env) (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  match Eio.Net.listening_addr socket with
  | `Unix _ -> fail "not a TCP address"
  | `Tcp (_, port) ->
    ( socket,
      Printf.sprintf "postgresql://app@127.0.0.1:%d/shop?sslmode=disable&gssencmode=disable" port )

let one_second = { Db.default_config with connect_timeout = 1.0 }

(* The kernel accepts the connection, and then nobody answers. *)
let test_connect_timeout () =
  in_event_loop @@ fun full_env env ->
  Eio.Switch.run @@ fun sw ->
  let _, uri = listen ~sw full_env in
  let started = Eio.Time.Mono.now env#mono_clock in
  ignore (connect_failure ~sw ~env ~config:one_second (uri ^ "&connect_timeout=100") : Db.error);
  let took = Mtime.span started (Eio.Time.Mono.now env#mono_clock) in
  check bool "the config counts, and not the address" true
    (Mtime.Span.is_shorter took ~than:Mtime.Span.(50 * s))

(* libpq waits for the first server until its time is up, and then logs in at the
   second one. *)
let test_silent_first_server () =
  with_uri Postgres @@ fun uri ->
  in_event_loop @@ fun full_env env ->
  Eio.Switch.run @@ fun sw ->
  let _, silent = listen ~sw full_env in
  let silent_port = Option.get (Uri.port (Uri.of_string silent)) in
  let host, port = host_and_port uri in
  let uri =
    on_hosts uri ~host:("127.0.0.1," ^ host) ~port:(Printf.sprintf "%d,%s" silent_port port)
  in
  let db = ok (Db.connect ~sw ~env ~config:one_second uri) in
  check int "it answers" 1 (ok (Db.use db (fun (module C) -> C.find Db.ping_req ())))

(* Connect to a server that reads the login request of a client and then calls
   [talk]. The server is a fiber of this domain. It could not answer if the login
   blocked the domain. *)
let connect_to_server ?config ?(change = Fun.id) talk =
  in_event_loop @@ fun full_env env ->
  Eio.Switch.run @@ fun sw ->
  let socket, uri = listen ~sw full_env in
  let serve_one () =
    Eio.Switch.run @@ fun sw ->
    let client, _ = Eio.Net.accept ~sw socket in
    let input = Eio.Buf_read.of_flow client ~max_size:10_000 in
    let length = Int32.to_int (Eio.Buf_read.BE.uint32 input) in
    ignore (Eio.Buf_read.take (length - 4) input : string);
    talk input client
  in
  Eio.Fiber.fork_daemon ~sw (fun () -> while true do serve_one () done; `Stop_daemon);
  Db.connect ~sw ~env ?config (change uri)

let expect_no_connection = function
  | Ok _ -> fail "expected an error"
  | Error ((`Connect_failed _ | `Post_connect _) as error) -> Db.error_to_string error
  | Error error -> fail (Db.error_to_string error)

(* The server asks for the password, and gets it as it was before the encoding. *)
let test_encoded_password () =
  List.iter
    (fun password ->
      let received = ref "" in
      let result =
        connect_to_server
          ~change:(fun uri -> Uri.to_string (Uri.with_password (Uri.of_string uri) (Some password)))
          (fun input client ->
            Eio.Flow.copy_string "R\000\000\000\008\000\000\000\003" client;
            check char "a password message" 'p' (Eio.Buf_read.any_char input);
            let length = Int32.to_int (Eio.Buf_read.BE.uint32 input) in
            received := Eio.Buf_read.take (length - 5) input)
      in
      not_in_log (expect_no_connection result) password;
      check string "it arrives" password !received)
    [ "s3^cret"; "s3/cret"; "s3@cret"; "s3#cret"; "s3?cret"; "s3%cret"; "s3:cret"; "4711/cret" ]

let login_is_ok = "R\000\000\000\008\000\000\000\000"
let version = "S\000\000\000\025server_version\00015.17\000"
let ready = "Z\000\000\000\005I"

(* A proxy whose own server is gone. *)
let test_closed_after_the_login () =
  List.iter
    (fun answer ->
      let result = connect_to_server (fun _ client -> Eio.Flow.copy_string answer client) in
      ignore (expect_no_connection result : string))
    [ login_is_ok ^ version ^ ready; login_is_ok ^ ready ]

(* A proxy that has no server connection for the second statement. The driver
   raises an exception when kirin closes the connection after that. *)
let test_silent_after_the_login () =
  let set_is_done =
    "1\000\000\000\0042\000\000\000\004n\000\000\000\004C\000\000\000\008SET\000" ^ ready
  in
  let result =
    connect_to_server ~config:one_second (fun input client ->
      Eio.Flow.copy_string (login_is_ok ^ version ^ ready) client;
      Eio.Buf_read.ensure input 1;
      Eio.Flow.copy_string set_is_done client;
      Eio.Fiber.await_cancel ())
  in
  in_log (expect_no_connection result) "no answer within 1 seconds"

(* The caller belongs to another switch, so nothing else would end its wait. *)
let test_switch_that_has_failed () =
  in_event_loop @@ fun _ env ->
  Eio.Switch.run @@ fun outer ->
  match
    Eio.Switch.run (fun sw ->
      Eio.Switch.fail sw Exit;
      Eio.Fiber.fork ~sw:outer (fun () ->
        match Db.connect ~sw ~env "sqlite3::memory:" with
        | Ok _ | Error _ -> fail "it returned"
        | exception Eio.Cancel.Cancelled Exit -> ()))
  with
  | () -> fail "the switch did not fail"
  | exception Exit -> ()

(* {1 The config} *)

let test_invalid_config () =
  in_event_loop @@ fun _ env ->
  Eio.Switch.run @@ fun sw ->
  let refused name config =
    match Db.connect ~sw ~env ~config "sqlite3::memory:" with
    | Ok _ | Error _ -> failf "%s was accepted" name
    | exception Invalid_argument _ -> ()
  in
  refused "max_size 0" { Db.default_config with max_size = 0 };
  refused "idle_timeout 0" { Db.default_config with idle_timeout = 0.0 };
  refused "max_age 0" { Db.default_config with max_age = 0.0 };
  refused "acquire_timeout 0" { Db.default_config with acquire_timeout = 0.0 };
  refused "connect_timeout -1" { Db.default_config with connect_timeout = -1.0 };
  refused "statement_timeout nan" { Db.default_config with statement_timeout = nan }

let test_config_replaces_a_parameter () =
  in_event_loop @@ fun _ env ->
  Eio.Switch.run @@ fun sw ->
  let config = { Db.default_config with statement_timeout = 0.05 } in
  let db = ok (Db.connect ~sw ~env ~config "sqlite3::memory:?busy_timeout=7000") in
  check int "milliseconds" 50
    (ok (Db.use db (fun (module C) -> C.find (one_int "PRAGMA busy_timeout") ())))

(* {1 Messages} *)

let test_public_messages () =
  let uri = Uri.of_string "postgresql://bob@db.internal/shop" in
  let secret = Caqti_error.Msg "relation \"salaries\" does not exist" in
  let query = "SELECT * FROM salaries" in
  let expect (error : Db.error) text = check string "message" text (Db.public_message error) in
  expect `Pool_timeout "The database takes too long. Please try again later.";
  expect `Pool_closed "The server is shutting down.";
  expect (Caqti_error.load_failed ~uri secret) "The database is not available.";
  expect (Caqti_error.connect_failed ~uri secret) "The database is not available.";
  expect (Caqti_error.request_failed ~uri ~query secret)
    "The database could not process the request.";
  expect (Caqti_error.response_rejected ~uri ~query secret)
    "The database could not process the request."

let () =
  let case name f = test_case name `Quick f in
  run "Db.connect"
    [
      ( "addresses",
        [
          case "safe_uri" test_safe_uri;
          case "a password that is misread" test_misread_addresses;
          case "an encoded password" test_encoded_password;
          case "wrong addresses" test_wrong_addresses;
          case "a missing driver" test_missing_driver;
        ] );
      ( "servers",
        [
          case "unreachable" test_unreachable_server;
          case "unreachable again and again" test_again_and_again;
          case "connect_timeout" test_connect_timeout;
          case "the first of two is silent" test_silent_first_server;
          case "closed after the login" test_closed_after_the_login;
          case "silent after the login" test_silent_after_the_login;
          case "a switch that has failed" test_switch_that_has_failed;
        ] );
      ( "config",
        [
          case "invalid" test_invalid_config;
          case "it replaces a parameter of the address" test_config_replaces_a_parameter;
        ] );
      ("messages", [ case "for a response" test_public_messages ]);
    ]
