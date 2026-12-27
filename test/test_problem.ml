(* Errors: what a handler or a router says about them, and how they look. *)

module Problem = Kirin.Problem
module Response = Kirin.Response

let check_text = Alcotest.(check string)
let check_header name expected response =
  Alcotest.(check (option string)) name expected (Response.header name response)

let refused what fn =
  match fn () with
  | exception Invalid_argument _ -> ()
  | _ -> Alcotest.failf "%s: accepted" what

(* -- The JSON of RFC 9457, and the page ------------------------------------- *)

let as_json () =
  let check expected ~status problem =
    check_text expected expected (Yojson.Safe.to_string (Problem.to_json ~status problem))
  in
  check {|{"title":"Not Found","status":404}|} ~status:`Not_found (Problem.make ());
  check {|{"title":"Error","status":499}|} ~status:(`Code 499) (Problem.make ());
  check
    {|{"type":"https://example.org/out-of-credit","title":"No credit","status":403,"detail":"It costs 50.","balance":30}|}
    ~status:`Forbidden
    (Problem.make ~kind:"https://example.org/out-of-credit" ~title:"No credit" ~detail:"It costs 50."
       ~members:[ ("balance", `Int 30) ] ());
  List.iter
    (fun name -> refused name (fun () -> Problem.make ~members:[ (name, `Null) ] ()))
    [ "type"; "title"; "status"; "detail" ]

let as_a_page () =
  let page = Problem.to_html ~status:`Bad_request (Problem.make ~detail:"<b>&\"" ()) in
  let has text = Alcotest.(check bool) text true (Test_responses.contains page text) in
  has "<title>400 Bad Request</title>";
  has "<h1>400 Bad Request</h1>";
  has "<p>&lt;b&gt;&amp;&quot;</p>";
  Alcotest.(check bool) "nothing for nothing" false
    (Test_responses.contains (Problem.to_html ~status:`Not_found (Problem.make ())) "<p>")

let who_gets_a_page () =
  List.iter
    (fun (accept, expected) -> Alcotest.(check bool) accept expected (Problem.prefers_html accept))
    [ (* Chrome, Safari and Firefox, for a page *)
      ( "text/html,application/xhtml+xml,application/xml;q=0.9,image/avif,image/webp,image/apng,*/*;q=0.8,\
         application/signed-exchange;v=b3;q=0.7",
        true );
      ("text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8", true);
      (* curl, and fetch of a browser *)
      ("*/*", false);
      ("", false);
      ("application/json", false);
      ("application/json, text/plain, */*", false);
      ("text/*", true);
      ("Text/HTML", true);
      ("text/html;q=0", false);
      ("text/html, application/json", false);
      ("text/html, application/problem+json", false);
      ("text/html, application/json;q=0.5", true);
      ("text/html;q=0.4, */*;q=0.5", false);
      ("application/json;charset=utf-8, text/html;q=0.1", false);
      ("application/json;charset=utf-8;q=0.1;ext=1, text/html;level=1", true);
      ("text/html, application/json;q=2", true);
      ("text/html;q =0, application/json;q=0.1", false);
      ("text/html;q=0.5, application/*;q=0.4, */*;q=0.9", true) ]

(* -- A response ------------------------------------------------------------- *)

let a_response () =
  let response = Kirin.problem `Conflict ~detail:"taken" in
  Alcotest.(check int) "status" 409 (Response.status_code response);
  check_header "cache-control" (Some "no-store") response;
  check_header "content-type" None response;
  check_text "for a test" {|{"title":"Conflict","status":409,"detail":"taken"}|}
    (Response.body_to_string response);
  Alcotest.(check (list int)) "the short ones" [ 404; 400; 500 ]
    (List.map Response.status_code [ Kirin.not_found (); Kirin.bad_request (); Kirin.server_error () ]);
  refused "a success" (fun () -> Kirin.problem `OK);
  refused "a redirect" (fun () -> Kirin.problem `Found);
  refused "a success, made of a problem" (fun () -> Response.make (`Problem (Problem.make ())));
  refused "a success afterwards" (fun () -> Response.with_status `OK response);
  Alcotest.(check int) "another error afterwards" 410
    (Response.status_code (Response.with_status `Gone response))

let what_the_server_sends () =
  let response = Kirin.problem `Not_found ~detail:"no such user" |> Response.set_header "x-a" "b" in
  let check ?accept ~content_type expected =
    let sent = Response.to_http ?accept response in
    let header name = Http.Header.get sent.headers name in
    Alcotest.(check int) "status" 404 (Http.Status.to_int sent.status);
    Alcotest.(check (list (option string))) "headers"
      [ Some content_type; Some "accept"; Some "no-store"; Some "b" ]
      (List.map header [ "content-type"; "vary"; "cache-control"; "x-a" ]);
    match sent.body with
    | String text -> Alcotest.(check bool) (expected ^ " in " ^ text) true (Test_responses.contains text expected)
    | Stream _ | Upgrade _ -> Alcotest.fail "not a text"
  in
  let without_tags = Kirin.problem `Not_found ~detail:"<b>" in
  let written = {|{"title":"Not Found","status":404,"detail":"\u003cb\u003e"}|} in
  check_text "no tag in a test" written (Response.body_to_string without_tags);
  (match (Response.to_http without_tags).body with
   | String text -> check_text "and none for a client" written text
   | Stream _ | Upgrade _ -> Alcotest.fail "not a text");
  let json = {|{"title":"Not Found","status":404,"detail":"no such user"}|} in
  check ~content_type:"application/problem+json" json;
  check ~accept:"*/*" ~content_type:"application/problem+json" json;
  check ~accept:"text/html" ~content_type:"text/html; charset=utf-8" "<p>no such user</p>"

(* -- Pages of an application ------------------------------------------------ *)

let request ?(meth = `GET) target = Kirin.Request.make meth target

let page_of name req status problem =
  Kirin.html
    (String.concat " "
       [ name; Kirin.Request.path req; Problem.title ~status problem;
         Option.value problem.Problem.detail ~default:"-" ])

let whose_page () =
  let plain _ = Kirin.text ~status:`Not_found "by hand" in
  let app =
    Kirin.on_problem (page_of "site")
    @@ Kirin.router
         (Kirin.get "/ok" (fun _ -> Kirin.text "ok")
          :: Kirin.get "/by-hand" plain
          :: Kirin.get "/taken" (fun _ -> Kirin.problem `Conflict ~detail:"taken")
          :: Kirin.get "/boom" (fun _ -> failwith "boom")
          :: Kirin.scope "/api"
               [ Kirin.on_problem (fun _ status problem -> Kirin.json (Problem.to_json ~status problem)) ]
               [ Kirin.get "/taken" (fun _ -> Kirin.problem `Conflict);
                 Kirin.get "/boom" (fun _ -> failwith "boom") ])
  in
  let check ?meth ?(app = app) target status expected =
    let response = Kirin.Server.answer app (request ?meth target) in
    Alcotest.(check (pair int string)) target (status, expected)
      (Response.status_code response, Response.body_to_string response)
  in
  check "/ok" 200 "ok";
  check "/by-hand" 404 "by hand";
  check "/taken" 409 "site /taken Conflict taken";
  check "/boom" 500 "site /boom Internal Server Error -";
  check "/nothing" 404 "site /nothing Not Found -";
  check ~meth:`POST "/ok" 405 "site /ok Method Not Allowed -";
  check "/api/taken" 409 {|{"title":"Conflict","status":409}|};
  check "/api/boom" 500 {|{"title":"Internal Server Error","status":500}|};
  check "/api/nothing" 404 {|{"title":"Not Found","status":404}|};
  (* A middleware between the page and the router. *)
  let broken _handler _req = failwith "no session" in
  check "/ok" 500 "site /ok Internal Server Error -"
    ~app:(Kirin.on_problem (page_of "site") @@ broken @@ app)

(* The one outside gets what the one inside does not want. *)
let a_page_that_declines () =
  let only_404 req status problem =
    if status = `Not_found then page_of "inside" req status problem
    else Response.make ~status (`Problem problem)
  in
  let app =
    Kirin.on_problem (page_of "outside")
    @@ Kirin.on_problem only_404
    @@ Kirin.router [ Kirin.get "/taken" (fun _ -> Kirin.problem `Conflict ~detail:"taken") ]
  in
  let body target = Response.body_to_string (app (request target)) in
  check_text "a 404" "inside /nothing Not Found -" (body "/nothing");
  check_text "a 409" "outside /taken Conflict taken" (body "/taken")

(* A page must not turn an error into a success, and what the error says besides
   its text is still true. *)
let the_headers_of_both () =
  let error =
    Kirin.problem `Too_many_requests
    |> Response.set_header "retry-after" "3"
    |> Response.set_header "x-both" "error"
    |> Response.add_header "set-cookie" "a=1"
    |> Response.add_header "vary" "origin"
  in
  let page _ _ _ =
    Kirin.html ~status:`OK "page"
    |> Response.set_header "cache-control" "max-age=5"
    |> Response.set_header "X-Both" "page"
    |> Response.add_header "Set-Cookie" "b=2"
    |> Response.add_header "vary" "cookie"
  in
  let response = Kirin.on_problem page (fun _ -> error) (request "/") in
  Alcotest.(check int) "the status of the error" 429 (Response.status_code response);
  check_header "retry-after" (Some "3") response;
  check_header "content-type" (Some "text/html; charset=utf-8") response;
  let all name = Http.Header.get_multi (Response.headers response) name in
  Alcotest.(check (list (list string))) "one of the page, or both"
    [ [ "max-age=5" ]; [ "page" ]; [ "a=1"; "b=2" ]; [ "origin"; "cookie" ] ]
    (List.map all [ "cache-control"; "x-both"; "set-cookie"; "vary" ])

(* A page with a stream, for whoever renders all pages in the same way. *)
let a_streamed_page () =
  let page _ _ _ = Response.stream (fun send -> send "a"; send "b") in
  let response = Kirin.on_problem page (fun _ -> Kirin.not_found ()) (request "/") in
  Alcotest.(check (pair int string)) "the page" (404, "ab")
    (Response.status_code response, Response.body_to_string response)

(* What the time does is in the tests of the router. *)
let no_time () =
  List.iter
    (fun seconds -> refused (string_of_float seconds) (fun () -> Kirin.time_limit seconds))
    [ 0.; -1.; nan; neg_infinity ]

let () =
  let test_case name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "Problem"
    [ ( "how it looks",
        [ test_case "as JSON" as_json;
          test_case "as a page" as_a_page;
          test_case "who gets a page" who_gets_a_page ] );
      ( "a response",
        [ test_case "in a program" a_response; test_case "on the wire" what_the_server_sends ] );
      ( "on_problem",
        [ test_case "whose page" whose_page;
          test_case "a page that declines" a_page_that_declines;
          test_case "the headers of both" the_headers_of_both;
          test_case "a streamed page" a_streamed_page ] );
      ("time_limit", [ test_case "no time" no_time ]) ]
