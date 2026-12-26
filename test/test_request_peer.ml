(* The server puts the address of the accepted connection on the request,
   so a handler sees the real client of a loopback connection. *)

(* How long the client waits for the server to close the connection. *)
let client_timeout_s = 5.0

let routes =
  Kirin.router
    [ Kirin.get "/peer" (fun req ->
        Kirin.text (Option.fold (Kirin.Request.client req) ~none:"" ~some:Kirin.Ip.to_string)) ]

let test_peer_is_the_connection_address () =
  let response =
    Test_socket.with_connection routes @@ fun ~clock flow ->
    Eio.Flow.copy_string "GET /peer HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" flow;
    Eio.Time.with_timeout_exn clock client_timeout_s (fun () ->
      Eio.Buf_read.(parse_exn ~max_size:1_000_000 take_all) flow)
  in
  let body_starts = Str.search_forward (Str.regexp_string "\r\n\r\n") response 0 + 4 in
  Alcotest.(check string) "body is the loopback address" "127.0.0.1"
    (String.sub response body_starts (String.length response - body_starts))

let () =
  Alcotest.run "Request peer"
    [ ("server", [ Alcotest.test_case "peer is the connection address" `Quick
                     test_peer_is_the_connection_address ]) ]
