(** Rate limit tests *)

open Alcotest
open Test_helpers

let test_ratelimit_default_config () =
  let config = Kirin.default_rate_limit_config in
  check (float 0.001) "requests per second" 10.0 config.requests_per_second;
  check int "burst size" 20 config.burst_size

let test_ratelimit_middleware_allows () =
  let config : Kirin.rate_limit_config = {
    requests_per_second = 100.0;  (* High rate for test *)
    burst_size = 100;
  } in
  let handler _req = Kirin.text "OK" in
  let with_limit = Kirin.rate_limit ~config handler in

  let req = make_test_request
    ~headers:[("x-forwarded-for", "127.0.0.1")]
    "/" in
  let resp = with_limit req in

  check int "status 200" 200 (Kirin.Response.status_code resp);
  check bool "has ratelimit header" true
    (Option.is_some (Kirin.Response.header "x-ratelimit-limit" resp))

let test_ratelimit_middleware_limits () =
  let config : Kirin.rate_limit_config = {
    requests_per_second = 0.001;  (* Very low rate *)
    burst_size = 1;               (* Only 1 allowed *)
  } in
  let handler _req = Kirin.text "OK" in
  let with_limit = Kirin.rate_limit ~config
    ~get_key:(fun _ -> "test-limit-client")  (* Fixed key for test *)
    handler in

  let make_req () =
    make_test_request
      ~headers:[("x-forwarded-for", "192.168.1.100")]
      ~meth:`GET
      "/"
  in

  (* First request should pass *)
  let resp1 = with_limit (make_req ()) in
  check int "first request 200" 200 (Kirin.Response.status_code resp1);

  (* Second request should be rate limited *)
  let resp2 = with_limit (make_req ()) in
  check int "second request 429" 429 (Kirin.Response.status_code resp2);
  check bool "has retry-after" true
    (Option.is_some (Kirin.Response.header "retry-after" resp2))

let with_eio_rl f () = Eio_main.run @@ fun _env -> f ()

(* Client keys.  The key is the connection's peer address unless the
   caller says how many proxies append to X-Forwarded-For; any client can
   write that header, so the default must not read it.  The bucket store
   is global, so each test that goes through the middleware uses its own
   peer address. *)

let v4 a b c d port : Eio.Net.Sockaddr.stream =
  `Tcp (Eio.Net.Ipaddr.of_raw (String.init 4 (fun i -> Char.chr [| a; b; c; d |].(i))), port)

let key ?proxy_hops ?(headers = []) peer =
  Kirin.Ratelimit.get_client_id ?proxy_hops (make_test_request ~peer ~headers "/")

let xff value = [("x-forwarded-for", value)]

let test_key_is_peer_by_default () =
  check string "XFF ignored" "192.0.2.10"
    (key ~headers:(xff "1.2.3.4") (v4 192 0 2 10 0));
  check string "port not part of the key" "192.0.2.10" (key (v4 192 0 2 10 54321))

let test_key_ipv6_and_unix_peers () =
  check string "IPv6 loopback" "::1"
    (key (`Tcp (Eio.Net.Ipaddr.V6.loopback, 0)));
  check string "Unix-domain peer" "unix:/run/app.sock" (key (`Unix "/run/app.sock"))

let test_key_one_proxy_hop () =
  let proxy = v4 10 0 0 1 0 in
  check string "entry the proxy appended" "203.0.113.7"
    (key ~proxy_hops:1 ~headers:(xff "203.0.113.7") proxy);
  check string "client-written entries to the left ignored" "203.0.113.7"
    (key ~proxy_hops:1 ~headers:(xff "6.6.6.6, 7.7.7.7, 203.0.113.7") proxy)

let test_key_two_proxy_hops () =
  check string "second entry from the peer" "203.0.113.7"
    (key ~proxy_hops:2 ~headers:(xff "6.6.6.6, 203.0.113.7, 10.0.0.2") (v4 10 0 0 1 0))

let test_key_repeated_xff_lines () =
  (* Two header lines read as one list, in order. *)
  check string "last line is nearest the peer" "203.0.113.7"
    (key ~proxy_hops:1
       ~headers:[("x-forwarded-for", "6.6.6.6"); ("x-forwarded-for", "203.0.113.7")]
       (v4 10 0 0 1 0))

let test_key_short_header () =
  check string "fewer entries than hops: leftmost" "203.0.113.7"
    (key ~proxy_hops:3 ~headers:(xff "203.0.113.7") (v4 10 0 0 1 0));
  check string "no header: peer" "10.0.0.1" (key ~proxy_hops:1 (v4 10 0 0 1 0));
  check string "empty entries skipped" "10.0.0.1"
    (key ~proxy_hops:1 ~headers:(xff " , ,") (v4 10 0 0 1 0))

let test_key_negative_hops () =
  check_raises "negative proxy_hops"
    (Invalid_argument "Ratelimit.get_client_id: proxy_hops must not be negative")
    (fun () -> ignore (key ~proxy_hops:(-1) (v4 192 0 2 11 0)))

let low_rate burst : Kirin.rate_limit_config =
  { requests_per_second = 0.001; (* no refill during the test *) burst_size = burst }

let test_xff_rotation_does_not_bypass_default () =
  let with_limit = Kirin.rate_limit ~config:(low_rate 2) (fun _ -> Kirin.text "OK") in
  let status v =
    Kirin.Response.status_code
      (with_limit (make_test_request ~peer:(v4 192 0 2 20 0) ~headers:(xff v) "/"))
  in
  check int "first" 200 (status "10.0.0.1");
  check int "second" 200 (status "10.0.0.2");
  check int "third limited despite a new XFF value" 429 (status "10.0.0.3")

let test_peers_get_separate_buckets () =
  let with_limit = Kirin.rate_limit ~config:(low_rate 1) (fun _ -> Kirin.text "OK") in
  let status peer = Kirin.Response.status_code (with_limit (make_test_request ~peer "/")) in
  check int "first client" 200 (status (v4 192 0 2 30 0));
  check int "second client is not limited by the first" 200 (status (v4 192 0 2 31 0));
  check int "first client again" 429 (status (v4 192 0 2 30 0))

let tests = [
  test_case "default config" `Quick test_ratelimit_default_config;
  test_case "middleware allows" `Quick (with_eio_rl test_ratelimit_middleware_allows);
  test_case "middleware limits" `Quick (with_eio_rl test_ratelimit_middleware_limits);
  test_case "key is the peer by default" `Quick test_key_is_peer_by_default;
  test_case "IPv6 and Unix peers" `Quick test_key_ipv6_and_unix_peers;
  test_case "one proxy hop" `Quick test_key_one_proxy_hop;
  test_case "two proxy hops" `Quick test_key_two_proxy_hops;
  test_case "repeated XFF lines" `Quick test_key_repeated_xff_lines;
  test_case "XFF shorter than hops" `Quick test_key_short_header;
  test_case "negative hops" `Quick test_key_negative_hops;
  test_case "XFF rotation cannot bypass default" `Quick (with_eio_rl test_xff_rotation_does_not_bypass_default);
  test_case "peers get separate buckets" `Quick (with_eio_rl test_peers_get_separate_buckets);
]
