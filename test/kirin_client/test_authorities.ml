(* TLS with a real server on this machine, and the authorities that the operating system
   trusts. *)

open Test_sockets

let certificate =
  match Kirin_tls.Certificate.generate [ "localhost"; "127.0.0.1" ] with
  | Ok certificate -> certificate
  | Error e -> failwith (Fmt.to_to_string Kirin_tls.Certificate.pp_error e)

(* It is the last one of the chain. *)
let authority =
  let chain, _ = Kirin_tls.Certificate.current certificate in
  X509.Certificate.encode_pem (List.nth chain (List.length chain - 1))

let tls _env socket =
  let shows = Kirin_tls.Certificate.current certificate in
  let config = Result.get_ok (Tls.Config.server ~certificates:(`Single shows) ()) in
  let rec answer flow reader =
    if Eio.Buf_read.line reader = "" then Eio.Flow.copy_string hello flow;
    answer flow reader
  in
  Eio.Net.run_server socket ~on_error:ignore (fun socket _ ->
    match Kirin_tls.Flow.server config socket with
    | Ok tls ->
      let flow = Kirin_tls.Flow.flow tls in
      (try answer flow (Eio.Buf_read.of_flow flow ~max_size:10_000) with End_of_file -> ())
    | Error _ -> ())

let get_over_tls ?limits ?(host = "localhost") client port =
  Client.get client (Printf.sprintf "https://%s:%d/" host port) ?limits

let over_tls () =
  with_server tls @@ fun env port ->
  let trust = Result.get_ok (Client.Trust.only authority) in
  with_client env ~trust @@ fun client ->
  List.iter
    (fun host ->
      for _ = 1 to 3 do
        check_outcome host (Ok (200, "hello")) (get_over_tls client port ~host)
      done)
    [ "localhost"; "127.0.0.1" ]

(* {1 The authorities of the operating system} *)

(* The operating system has them in [file], for all that the client knows. *)
let they_are_in file = Unix.putenv "SSL_CERT_FILE" file

let write text file = Out_channel.with_open_bin file (fun channel -> output_string channel text)

(* [make] gets the name of a file that is not there. *)
let with_file make fn =
  let file = Filename.temp_file "kirin-authority" ".pem" in
  Sys.remove file;
  make file;
  Fun.protect ~finally:(fun () -> Sys.remove file) (fun () -> fn file)

let check_there_are_none name = function
  | Error ({ Client.Error.reason = No_authorities _; sent = false } as error) ->
    Test_errors.check_one_line name error
  | Error e -> Alcotest.failf "%s: %s" name (Client.Error.to_string e)
  | Ok (_ : string Client.response) -> Alcotest.failf "%s: a response" name

let authorities_of_the_system () =
  with_file (write authority) @@ fun file ->
  with_file (write "nothing") @@ fun without_any ->
  with_server tls @@ fun env port ->
  let get ?trust () = with_client env ?trust (fun client -> get_over_tls client port) in
  let stranger = Certificates.(authority "Somebody else").pem in
  they_are_in file;
  check_outcome "they are the default" (Ok (200, "hello")) (get ());
  check_outcome "next to others" (Ok (200, "hello"))
    (get () ~trust:(Result.get_ok (Client.Trust.system_and stranger)));
  List.iter
    (fun (name, value) ->
      they_are_in value;
      check_there_are_none name (get ()))
    [
      "a file that is not there", file ^ ".old";
      "a variable without a value", "";
      "a file without certificates", without_any;
    ]

(* The client looks for them again when it found none, and keeps the ones that it has. *)
let authorities_that_come_later () =
  with_file (write authority) @@ fun file ->
  let missing = file ^ ".old" in
  with_server tls @@ fun env port ->
  with_client env @@ fun client ->
  they_are_in missing;
  check_there_are_none "not yet" (get_over_tls client port);
  they_are_in file;
  check_outcome "now" (Ok (200, "hello")) (get_over_tls client port);
  they_are_in missing;
  check_outcome "another connection" (Ok (200, "hello"))
    (get_over_tls client port ~host:"127.0.0.1")

(* Whoever reads a pipe waits until somebody writes into it, and nothing can stop that. A
   request stops waiting for it, and the next one has what came meanwhile. *)
let authorities_that_take_long () =
  with_file (fun pipe -> Unix.mkfifo pipe 0o600) @@ fun pipe ->
  with_server tls @@ fun env port ->
  with_client env @@ fun client ->
  they_are_in pipe;
  check_outcome "nobody has written yet" (Error { reason = Timed_out Connect; sent = false })
    (get_over_tls client port ~limits:{ Client.Limits.default with connect = 0.3 });
  Eio_unix.run_in_systhread (fun () -> write authority pipe);
  check_outcome "later" (Ok (200, "hello")) (get_over_tls client port)

let tests =
  [
    Alcotest.test_case "TLS" `Quick over_tls;
    Alcotest.test_case "the authorities of the system" `Quick authorities_of_the_system;
    Alcotest.test_case "authorities that come later" `Quick authorities_that_come_later;
    Alcotest.test_case "authorities that take long" `Quick authorities_that_take_long;
  ]
