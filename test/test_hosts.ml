(* To which names a server answers. *)

module Finished = Kirin.Finished
module S = Test_served
module T = Test_responses

let ok _req = Kirin.text "ok"

let status ?headers app = Kirin.Response.status_code (app (Kirin.Request.make `GET "/" ?headers))

let check app wanted =
  List.iter (fun host ->
    Alcotest.(check int) host wanted (status app ~headers:[ "host", host ]))

let names () =
  let app = Kirin.hosts [ "Example.com"; "192.0.2.7"; "[2001:db8::7]" ] ok in
  check app 200
    [ "example.com"; "EXAMPLE.COM"; "example.com:8000"; "192.0.2.7"; "192.0.2.7:80"; "[2001:db8::7]";
      "[2001:DB8::7]:8000" ];
  check app 421
    [ "attacker.example"; "www.example.com"; "notexample.com"; "example.com.attacker.example";
      "example.org"; "192.0.2.70"; "[2001:db8::70]"; "localhost"; "127.0.0.1";
      (* Browsers take these two for different sites. *)
      "example.com." ];
  Alcotest.(check int) "a client of HTTP/1.0 may say none" 421 (status app)

(* An address is the same however somebody writes it, here and in the request. *)
let ways_to_write_an_address () =
  let short = "[2001:db8::7]" and long = "[2001:0db8:0:0:0:0:0:7]" in
  List.iter
    (fun name -> check (Kirin.hosts [ name ] ok) 200 [ short; long; "[2001:DB8:0::7]:8000" ])
    [ short; long ];
  check (Kirin.hosts [ "localhost" ] ok) 200 [ "[0:0:0:0:0:0:0:1]" ];
  check (Kirin.hosts [ short ] ok) 421 [ "[2001:db8::7:0]"; "[2001:db8:7]"; "2001:db8::7" ]

let the_own_machine () =
  let app = Kirin.hosts [ "localhost" ] ok in
  check app 200 [ "localhost"; "localhost:8000"; "127.0.0.1:8000"; "[::1]"; "[::1]:8000" ];
  check app 421 [ "localhost.attacker.example"; "127.0.0.1.attacker.example"; "127.0.0.2"; "[::2]" ]

(* The page has a host name that leads to the server. So all that looks at where the page is
   from finds nothing. *)
let dns_rebinding () =
  let page = "attacker.example:8000" in
  let headers =
    [ "host", page; "origin", "http://" ^ page; "sec-fetch-site", "same-origin" ]
  in
  let post = Kirin.Request.make `POST "/" ~headers in
  let app = Kirin.Cross_origin.protect ok in
  Alcotest.(check int) "a request like one of the own pages" 200 (Kirin.Response.status_code (app post));
  Alcotest.(check int) "but for" 421
    (Kirin.Response.status_code (Kirin.hosts [ "localhost" ] app post))

let behind_a_proxy () =
  let app =
    Kirin.behind_proxies ~host:"X-Forwarded-Host" [ "127.0.0.1" ] @@ Kirin.hosts [ "example.com" ] ok
  in
  let from_the_proxy host = [ "host", "10.0.0.5:8000"; "x-forwarded-host", host ] in
  Alcotest.(check int) "the host that the proxy was asked for" 200
    (status app ~headers:(from_the_proxy "example.com"));
  Alcotest.(check int) "another one" 421 (status app ~headers:(from_the_proxy "attacker.example"));
  Alcotest.(check int) "none at all" 421 (status app ~headers:(from_the_proxy "example.com/"))

(* What a client gets, and what the log says. *)
let over_a_connection () =
  let asked = ref 0 and lines = ref [] in
  let config =
    { Kirin.default_config with on_finished = (fun request -> lines := Finished.to_string request :: !lines) }
  in
  let handler ~sleep:_ = Kirin.hosts [ "example.com" ] (fun req -> incr asked; ok req) in
  let received =
    S.exchange ~config handler
      "GET /secret HTTP/1.1\r\nHost: attacker.example:8000\r\nConnection: close\r\n\r\n"
  in
  let status_line = List.hd (String.split_on_char '\r' received) in
  Alcotest.(check string) "the status" "HTTP/1.1 421 Misdirected Request" status_line;
  Alcotest.(check (list string)) "the body"
    [ {|{"title":"Misdirected Request","status":421,"detail":"This server does not answer for this host."}|} ]
    (List.map T.body (T.responses received));
  Alcotest.(check int) "the handler" 0 !asked;
  match !lines with
  | [ line ] ->
    let wanted = "This server does not answer for this host (host: attacker.example:8000)" in
    if not (String.starts_with ~prefix:"GET /secret 421" line && String.ends_with ~suffix:wanted line) then
      Alcotest.fail line
  | lines -> Alcotest.failf "%d lines" (List.length lines)

(* A client can also say it in the first line, and then that is what counts (RFC 9112,
   section 3.2.2). *)
let in_the_target () =
  let handler ~sleep:_ = Kirin.hosts [ "example.com" ] ok in
  let check what wanted ~target ~host =
    let request = Printf.sprintf "GET %s HTTP/1.1\r\nHost: %s\r\nConnection: close\r\n\r\n" target host in
    let statuses = List.map (fun (r : T.response) -> r.status) (S.responses handler request) in
    Alcotest.(check (list int)) what [ wanted ] statuses
  in
  check "another one than in Host" 421 ~target:"http://attacker.example/" ~host:"example.com";
  check "the own one" 200 ~target:"http://example.com/" ~host:"attacker.example"

let names_that_are_none () =
  let refused names =
    match Kirin.hosts names with
    | exception Invalid_argument _ -> ()
    | (_ : Kirin.Middleware.t) -> Alcotest.failf "accepted: %s" (String.concat ", " names)
  in
  refused [];
  List.iter
    (fun name -> refused [ "example.com"; name ])
    [ ""; "https://example.com"; "example.com:8000"; "example.com:"; "*.example.com"; "*"; "exa mple.com";
      "user@example.com"; "example.com/"; "::1"; "[::1"; "[::1]:80"; "a.example,b.example";
      "a.example;b.example"; "ex%61mple.com" ];
  match Kirin.hosts [ "m\u{fc}ller.example" ] with
  | exception Invalid_argument why ->
    if not (T.contains why "xn--") then Alcotest.failf "it does not say what to write: %s" why
  | (_ : Kirin.Middleware.t) -> Alcotest.fail "accepted: letters that no client sends"

let () =
  let test name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "hosts"
    [
      ( "names",
        [ test "of the server, and others" names;
          test "ways to write an address" ways_to_write_an_address;
          test "of the own machine" the_own_machine;
          test "that are none" names_that_are_none ] );
      ( "requests",
        [ test "DNS rebinding" dns_rebinding;
          test "behind a proxy" behind_a_proxy;
          test "over a connection" over_a_connection;
          test "in the target" in_the_target ] );
    ]
