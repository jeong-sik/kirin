(* Redirects: which are followed, and what goes along. *)

open Scripted_server

let names = [ "server.test", [ "192.0.2.1" ]; "other.test", [ "192.0.2.2" ] ]
let other = "http://other.test/there"
let path request = List.nth (String.split_on_char ' ' request.line) 1

(* The server sends a client that asks for ["/"] away, and answers all other requests.
   The result has what the client gets, and the requests in order. *)
let follow ?(status = "302 Found") ?(redirects = 5) ?(headers = []) ?body ~meth location =
  let requests = ref [] in
  let script =
    serve (fun c request ->
      requests := !requests @ [ request ];
      if path request = "/" then respond c ~status ~headers:[ "Location", location ] "away"
      else respond c "there")
  in
  let result =
    run ~names script @@ fun client _ ->
    Client.request client meth url ~redirects ~headers ?body
  in
  result, !requests

let lines requests = List.map (fun request -> request.line) requests
let check_lines name expected requests =
  Alcotest.(check (list string)) name expected (lines requests)

let away status = Ok (status, "away")

let only_when_asked_for () =
  let result, requests = follow ~redirects:0 ~meth:`GET "/there" in
  check_outcome "the redirect is the response" (away 302) result;
  check_int "one request" 1 (List.length requests);
  run (always (response ~status:"302 Found" ~headers:[ "Location", "/" ] "away")) @@ fun client _ ->
  check_outcome "this is the default" (away 302) (Client.get client url)

(* What becomes of the method, and whether the body goes along. *)
let methods () =
  let body = Client.form [ "a", "b" ] in
  let with_body : Http.Method.t list = [ `POST; `PUT; `PATCH; `DELETE; `Other "SEARCH" ] in
  let check status meth ~next =
    let name = status ^ " " ^ Http.Method.to_string meth in
    let has_body = List.mem meth with_body in
    let result, requests =
      follow ~status ~meth ?body:(if has_body then Some body else None) "/there"
    in
    let text = if meth = `HEAD then "" else "there" in
    check_outcome name (Ok (200, text)) result;
    match requests with
    | [ _; { line; headers; body = sent } ] ->
      Alcotest.(check string) name (Http.Method.to_string next ^ " /there HTTP/1.1") line;
      let still_has_it = has_body && next = meth in
      Alcotest.(check string) name (if still_has_it then body.bytes else "") sent;
      Alcotest.(check (option string)) name
        (if still_has_it then Some body.content_type else None)
        (List.assoc_opt "Content-Type" headers)
    | _ -> Alcotest.failf "%s: %d requests" name (List.length requests)
  in
  let unchanged status = List.iter (fun meth -> check status meth ~next:meth) in
  let becomes_get status = List.iter (check status ~next:`GET) in
  let reading : Http.Method.t list = [ `GET; `HEAD ] in
  List.iter (fun status -> unchanged status (reading @ with_body)) [ "307 T"; "308 P" ];
  unchanged "303 S" reading;
  becomes_get "303 S" with_body;
  List.iter
    (fun status ->
      unchanged status (reading @ List.filter (fun meth -> meth <> `POST) with_body);
      becomes_get status [ `POST ])
    [ "301 M"; "302 F" ]

let secrets =
  [
    "Accept", "a/b"; "ACCEPT-LANGUAGE", "ko"; "Accept-Encoding", "identity"; "User-Agent", "me";
    "Authorization", "Bearer 1"; "Cookie", "a=1"; "X-Api-Key", "1"; "Referer", "http://a/?key=1";
  ]

let header_fields () =
  let received location =
    let result, requests = follow ~meth:`GET ~headers:secrets location in
    check_outcome location (Ok (200, "there")) result;
    match requests with
    | [ _; { headers; _ } ] -> List.remove_assoc "Host" headers
    | _ -> Alcotest.failf "%s: %d requests" location (List.length requests)
  in
  let check name expected location =
    Alcotest.(check (list (pair string string))) name expected (received location)
  in
  let harmless = List.filteri (fun i _ -> i < 4) secrets in
  check "the same server" secrets "/there";
  check "the same server, as a whole URL" secrets "http://SERVER.test:80/there";
  check "another host" harmless other;
  check "another port" harmless "http://server.test:81/there"

(* A server cannot make the client send a body somewhere else, or change something there
   without one. *)
let to_another_server () =
  let body = Client.form [ "a", "secret" ] in
  let check name ?status ?body ~meth expected =
    let result, requests = follow ?status ?body ~meth other in
    check_lines name expected requests;
    match expected with
    | [ _ ] -> check_outcome name (away (int_of_string (String.sub (Option.get status) 0 3))) result
    | _ -> check_outcome name (Ok (200, "there")) result
  in
  check "a POST" ~status:"307 T" ~body ~meth:`POST [ "POST / HTTP/1.1" ];
  check "a DELETE" ~status:"302 F" ~meth:`DELETE [ "DELETE / HTTP/1.1" ];
  check "a GET with a body" ~status:"302 F" ~body ~meth:`GET [ "GET / HTTP/1.1" ];
  check "a GET" ~meth:`GET [ "GET / HTTP/1.1"; "GET /there HTTP/1.1" ];
  check "a POST that becomes a GET" ~status:"303 S" ~body ~meth:`POST
    [ "POST / HTTP/1.1"; "GET /there HTTP/1.1" ]

let where_to () =
  let check location expected =
    let result, requests = follow ~meth:`GET location in
    check_lines location [ "GET / HTTP/1.1"; expected ] requests;
    match result with
    | Ok response ->
      let target = List.nth (String.split_on_char ' ' expected) 1 in
      Alcotest.(check string) location ("http://server.test" ^ target)
        (Client.Url.to_string response.url)
    | Error e -> Alcotest.fail (Client.Error.to_string e)
  in
  check "a/b" "GET /a/b HTTP/1.1";
  check "?q=1" "GET /?q=1 HTTP/1.1";
  check "/a/../b/./c#d" "GET /b/c HTTP/1.1";
  check "//server.test/a" "GET /a HTTP/1.1";
  check "/\xc3\xa9" "GET /%C3%A9 HTTP/1.1"

let not_followed () =
  List.iter
    (fun location ->
      let result, requests = follow ~meth:`GET location in
      check_outcome location (away 302) result;
      check_int location 1 (List.length requests))
    [
      "ftp://server.test/there"; "http://a:b@server.test/there"; "http://"; "mailto:a@b"; "/a b"; "/%zz";
    ];
  let check name ~status headers =
    run (always (response ~status ~headers "away")) @@ fun client _ ->
    check_outcome name
      (away (int_of_string (String.sub status 0 3)))
      (Client.get client url ~redirects:5)
  in
  check "no Location" ~status:"302 F" [];
  check "two of them" ~status:"302 F" [ "Location", "/a"; "Location", "/b" ];
  check "no redirect" ~status:"200 OK" [ "Location", "/a" ];
  check "several to choose from" ~status:"300 M" [ "Location", "/a" ];
  check "a new thing" ~status:"201 C" [ "Location", "/a" ]

let how_many () =
  let requests = ref 0 in
  let script =
    serve (fun c _ ->
      incr requests;
      respond c ~status:"302 F" ~headers:[ "Location", "/" ] "away")
  in
  run script @@ fun client server ->
  check_outcome "the last redirect is the response" (away 302) (Client.get client url ~redirects:3);
  check_int "one request and three more" 4 !requests;
  check_int "over one connection" 1 (count server)

(* The connection could be used again, for all that the head of the redirect says. A POST is
   never sent twice, so the client has to find out before it sends this one. *)
let the_server_closes () =
  List.iter
    (fun status ->
      let away c =
        ignore (read_request c);
        respond c ~status ~headers:[ "Location", "/there" ] "away";
        finish c
      in
      run (in_turn [ away; always hello ]) @@ fun client server ->
      check_hello status (Client.post client url ~redirects:1 ~body:(Client.form [ "a", "b" ]));
      check_int status 2 (count server))
    [ "307 T"; "308 P" ]

(* A redirect is no try, and a further try goes to where the redirect has led. *)
let with_retries () =
  let requests = ref [] in
  let script =
    serve (fun c request ->
      requests := !requests @ [ request ];
      match List.length !requests with
      | 1 -> respond c ~status:"302 F" ~headers:[ "Location", "/there" ] "away"
      | 2 -> respond c ~status:"503 L" "later"
      | _ -> respond c "there")
  in
  run script @@ fun client _ ->
  check_outcome "it arrives" (Ok (200, "there")) (Client.get client url ~redirects:1 ~retries:1);
  check_lines "the way" [ "GET / HTTP/1.1"; "GET /there HTTP/1.1"; "GET /there HTTP/1.1" ] !requests

let tests =
  [
    Alcotest.test_case "only when asked for" `Quick only_when_asked_for;
    Alcotest.test_case "methods" `Quick methods;
    Alcotest.test_case "header fields" `Quick header_fields;
    Alcotest.test_case "to another server" `Quick to_another_server;
    Alcotest.test_case "where to" `Quick where_to;
    Alcotest.test_case "not followed" `Quick not_followed;
    Alcotest.test_case "how many" `Quick how_many;
    Alcotest.test_case "the server closes the connection" `Quick the_server_closes;
    Alcotest.test_case "with further tries" `Quick with_retries;
  ]
