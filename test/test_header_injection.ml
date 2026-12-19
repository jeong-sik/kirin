(* Response headers built from request data, served over a real loopback
   socket. A CR or LF in a header value ends the header line early, so the
   rest of the value becomes a header of its own (response splitting); no
   such byte may reach the wire. *)

(* How long the client waits for the server to close the connection. *)
let client_timeout_s = 5.0

(* The [v] query value; percent-encoded in the request, decoded by the
   server, so it reaches the handler with a real CR LF in it. *)
let injected = "/x%0d%0aSet-Cookie:%20pwn=1"

let value_of req = Kirin.query "v" req

(* /redir redirects to [v]; /note adds [v] as a header with with_header;
   /raw puts [v] into a header without any Response constructor. *)
let routes =
  Kirin.router
    [ Kirin.get "/redir" (fun req -> Kirin.redirect (value_of req));
      Kirin.get "/note" (fun req -> Kirin.text "ok" |> Kirin.with_header "x-note" (value_of req));
      Kirin.get "/raw" (fun req ->
        let resp = Kirin.text "ok" in
        { resp with
          Kirin.Response.headers =
            Http.Header.add (Kirin.Response.headers resp) "x-note" (value_of req) }) ]

let free_port () =
  let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close s) (fun () ->
    Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
    match Unix.getsockname s with
    | Unix.ADDR_INET (_, port) -> port
    | Unix.ADDR_UNIX _ -> Alcotest.fail "a TCP socket has no port")

(* Sends GET [target] on its own connection and returns everything the
   server sends until it closes the connection. *)
let get target =
  Eio_main.run @@ fun env ->
  let port = free_port () in
  let config = { Kirin.Server.default_config with port } in
  Eio.Switch.run @@ fun sw ->
  Eio.Fiber.first
    (fun () ->
      Kirin.Server.run ~config ~sw ~env routes;
      "")
    (fun () ->
      let flow =
        Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
      in
      Eio.Flow.copy_string
        (Printf.sprintf "GET %s HTTP/1.1\r\nHost: t\r\nConnection: close\r\n\r\n" target)
        flow;
      Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) client_timeout_s (fun () ->
        Eio.Buf_read.(parse_exn ~max_size:1_000_000 take_all) flow))

let contains s needle =
  let n = String.length needle in
  let rec at i = i + n <= String.length s && (String.sub s i n = needle || at (i + 1)) in
  at 0

(* The header lines of the first response in [out], lowercased. *)
let header_lines out =
  let head =
    let rec find i =
      if i + 4 > String.length out then out
      else if String.sub out i 4 = "\r\n\r\n" then String.sub out 0 i
      else find (i + 1)
    in
    find 0
  in
  String.split_on_char '\n' (String.lowercase_ascii head) |> List.map String.trim

let no_injected_header out =
  Alcotest.(check (list string)) "no Set-Cookie header line" []
    (List.filter (fun l -> contains l "set-cookie") (header_lines out))

let test_redirect () =
  let out = get ("/redir?v=" ^ injected) in
  no_injected_header out

let test_with_header () =
  let out = get ("/note?v=" ^ injected) in
  no_injected_header out

let test_header_built_without_constructor () =
  let out = get ("/raw?v=" ^ injected) in
  no_injected_header out;
  Alcotest.(check bool) "500" true (contains out "HTTP/1.1 500 Internal Server Error")

let test_safe_value_passes () =
  let out = get "/note?v=plain" in
  Alcotest.(check bool) "200" true (contains out "HTTP/1.1 200 OK");
  Alcotest.(check bool) "the header is sent" true
    (List.mem "x-note: plain" (header_lines out))

let () =
  Alcotest.run "Response header injection"
    [ ( "headers",
        [ Alcotest.test_case "a redirect target cannot add a header" `Quick test_redirect;
          Alcotest.test_case "a with_header value cannot add a header" `Quick test_with_header;
          Alcotest.test_case "a header built without a constructor is a 500" `Quick
            test_header_built_without_constructor;
          Alcotest.test_case "a plain value is sent" `Quick test_safe_value_passes ] ) ]
