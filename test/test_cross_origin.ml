(** Requests that a page of another site makes a browser send. The cases marked with [go]
    are those of Go's [net/http/csrf_test.go], with the answers that Go gives. *)

open Alcotest
open Auth_support

let handler _req = Kirin.text "done"
let protected = Kirin.Cross_origin.protect handler

let status ?(app = protected) ?(meth = `POST) ?(host = "example.com") headers =
  Kirin.Request.make meth "/" ~headers:(("host", host) :: headers)
  |> app |> Kirin.Response.status_code

let site value = [ "sec-fetch-site", value ]
let origin value = [ "origin", value ]

let check_all ?app ?host cases =
  List.iter
    (fun (what, headers, wanted) -> check int what wanted (status ?app ?host headers))
    cases

let test_sec_fetch_site () =
  check_all
    [
      (* go *)
      "same-origin", site "same-origin", 200;
      "none", site "none", 200;
      "cross-site", site "cross-site", 403;
      "same-site", site "same-site", 403;
      (* It counts more than the host of the origin, which a page at http:// shares. *)
      "same-site, the same host", site "same-site" @ origin "http://example.com", 403;
      "same-origin, another host", site "same-origin" @ origin "https://public.example", 200;
      "a value that nobody knows", site "elsewhere", 403;
      "an empty value", site "", 403;
    ]

let test_origin () =
  check_all
    [
      (* go *)
      "neither field", [], 200;
      "this host", origin "https://example.com", 200;
      "another host", origin "https://attacker.example", 403;
      "null", origin "null", 403;
      "without TLS", origin "http://example.com", 200;
      "in upper case", origin "HTTPS://EXAMPLE.COM", 200;
      "the usual port", origin "https://example.com:443", 200;
      "another port", origin "https://example.com:8443", 403;
      "a subdomain", origin "https://blog.example.com", 403;
      "the host at the end", origin "https://notexample.com", 403;
      "the host in front", origin "https://example.com.attacker.example", 403;
      "a page", origin "https://example.com/", 403;
      "a user name", origin "https://example.com@attacker.example", 403;
      "nothing", origin "", 403;
      "only the host", origin "example.com", 403;
    ];
  check_all ~host:"localhost:8000"
    [
      "the same port", origin "http://localhost:8000", 200;
      "another port", origin "http://localhost:3000", 403;
      "no port", origin "http://localhost", 403;
    ];
  check_all ~host:"Example.com:80"
    [
      "the port that this scheme leaves out", origin "http://example.com", 200;
      "the port of another scheme", origin "https://example.com", 403;
    ];
  check_all ~host:"[::1]:8000" [ "IPv6", origin "http://[::1]:8000", 200 ];
  (* HTTP/1.0 allows a request that does not say for whom it is. *)
  let without_host = Kirin.Request.make `POST "/" ~headers:(origin "https://example.com") in
  check int "no host" 403 (Kirin.Response.status_code (protected without_host))

let test_methods () =
  let from_outside meth = status ~meth (site "cross-site" @ origin "https://attacker.example") in
  List.iter
    (fun meth -> check int (Http.Method.to_string meth) 200 (from_outside meth))
    [ `GET; `HEAD; `OPTIONS ];
  List.iter
    (fun meth -> check int (Http.Method.to_string meth) 403 (from_outside meth))
    [ `POST; `PUT; `PATCH; `DELETE; `Other "PURGE" ]

let test_trusted () =
  let app =
    Kirin.Cross_origin.protect handler
      ~trusted:[ "https://trusted.example"; "http://LOCALHOST:3000" ]
  in
  let from ?(site = []) value = site @ origin value in
  check_all ~app
    [
      (* go *)
      "trusted", from "https://trusted.example", 200;
      "trusted, cross-site", from ~site:(site "cross-site") "https://trusted.example", 200;
      "another one", from "https://attacker.example", 403;
      "another one, cross-site", from ~site:(site "cross-site") "https://attacker.example", 403;
      "this host", from "https://example.com", 200;
      "its usual port", from "https://trusted.example:443", 200;
      "another scheme", from "http://trusted.example", 403;
      "another port", from "https://trusted.example:8443", 403;
      "a subdomain", from "https://a.trusted.example", 403;
      "for development", from "http://localhost:3000", 200;
    ]

let test_not_an_origin () =
  List.iter
    (fun text ->
      match Kirin.Cross_origin.protect ~trusted:[ text ] handler with
      | exception Invalid_argument message -> check bool text true (contains message text)
      | (_ : Kirin.Request.t -> Kirin.Response.t) -> failf "%S was accepted" text)
    [
      (* go *)
      "example.com"; "https://"; "https://@example.com"; "https://foo:bar@example.com";
      "https://example.com/"; "https://example.com/path"; "https://example.com?query=value";
      "https://example.com#fragment"; "https://ex ample.com"; ""; "null";
      "NULL"; "https://*.example.com"; "*"; "//example.com"; "https:/example.com";
      "https://a.example,b.example"; "https://a.example,https://b.example";
    ]

(* Whoever runs the site has to see why a form does not work. *)
let test_refusal () =
  let finished = ref [] in
  let on_finished request = finished := request :: !finished in
  let config = { Kirin.default_config with on_finished } in
  let received =
    Test_served.exchange ~config (fun ~sleep:_ -> protected)
      "POST /pay?card=1234 HTTP/1.1\r\nHost: app:8000\r\nOrigin: https://example.com\r\n\
       Content-Length: 0\r\nConnection: close\r\n\r\n"
  in
  check bool "a problem" true (contains received "A page of another site sent this request");
  match !finished with
  | [ request ] ->
    check (option string) "why"
      (Some "A page of another site sent this request (origin: https://example.com, host: app:8000)")
      request.Kirin.Finished.refused;
    check bool "the query is not in the log" false (contains (Kirin.Finished.to_string request) "1234")
  | requests -> failf "%d requests" (List.length requests)

let test_own_errors () =
  let refused = with_own_errors protected (Kirin.Request.make `POST "/" ~headers:(site "cross-site")) in
  check int "status" 403 (Kirin.Response.status_code refused);
  check string "text" "403 Forbidden" (text refused)

(* The proxy asks for its own name of the server, and says which one the browser has used. *)
let test_behind_a_proxy () =
  let host = "app:8000" in
  let headers name =
    [ "x-forwarded-for", "203.0.113.7"; "x-forwarded-host", name ] @ origin "https://example.com"
  in
  let trusting =
    Kirin.behind_proxies ~host:"X-Forwarded-Host" [ "127.0.0.0/8" ] protected
  in
  check_all ~app:trusting ~host
    [
      "the site itself", headers "example.com", 200;
      "a page of another site", headers "other.example", 403;
    ];
  check_all ~host [ "nobody has named the proxy", headers "example.com", 403 ]

let () =
  run "Kirin.Cross_origin"
    [
      ( "protect",
        [
          test_case "Sec-Fetch-Site" `Quick test_sec_fetch_site;
          test_case "Origin" `Quick test_origin;
          test_case "methods" `Quick test_methods;
          test_case "trusted" `Quick test_trusted;
          test_case "not an origin" `Quick test_not_an_origin;
          test_case "refusal" `Quick test_refusal;
          test_case "errors of the application" `Quick test_own_errors;
          test_case "behind a proxy" `Quick test_behind_a_proxy;
        ] );
    ]
