(* What pages of other sites can do and read, seen from a browser. *)

module Request = Kirin.Request
module Response = Kirin.Response

let page = "https://app.example.com"

(* -- A browser, as far as the Fetch standard says what a page may do -------- *)

let values name response = Http.Header.get_multi (Response.headers response) name

let members name response =
  values name response |> List.concat_map (String.split_on_char ',') |> List.map String.trim

(* https://fetch.spec.whatwg.org/#cors-check *)
let may_read ~origin ~credentials response =
  match values "access-control-allow-origin" response with
  | [ "*" ] -> not credentials
  | [ allowed ] when String.equal allowed origin ->
    (not credentials) || values "access-control-allow-credentials" response = [ "true" ]
  | _ -> false

(* https://fetch.spec.whatwg.org/#cors-safelisted-method *)
let needs_no_question = [ "GET"; "HEAD"; "POST" ]

(* https://fetch.spec.whatwg.org/#cors-preflight-fetch *)
let may_send app ~origin ~credentials ~target meth names =
  let question =
    [ ("origin", origin); ("access-control-request-method", meth); ("sec-fetch-mode", "cors") ]
    @ if names = [] then [] else [ ("access-control-request-headers", String.concat "," names) ]
  in
  let response = app (Request.make `OPTIONS target ~headers:question) in
  let fits allowed what = List.mem what allowed || ((not credentials) && List.mem "*" allowed) in
  let methods = members "access-control-allow-methods" response in
  let fields =
    List.map String.lowercase_ascii (members "access-control-allow-headers" response)
  in
  let status = Response.status_code response in
  may_read ~origin ~credentials response
  && status >= 200 && status < 300
  && (fits methods meth || List.mem meth needs_no_question)
  && List.for_all (fits fields) names

(* What happens to [fetch] in a page of [origin]. *)
let fetch ?(origin = page) ?(credentials = false) ?(meth = "GET") ?(headers = []) app target =
  let names = List.sort String.compare (List.map fst headers) in
  let is_simple = List.mem meth needs_no_question && names = [] in
  if not (is_simple || may_send app ~origin ~credentials ~target meth names) then "not sent"
  else
    let headers = ("origin", origin) :: ("sec-fetch-mode", "cors") :: headers in
    let response = app (Request.make (Http.Method.of_string meth) target ~headers) in
    if may_read ~origin ~credentials response then
      Printf.sprintf "%d %s" (Response.status_code response) (Response.body_to_string response)
    else "cannot be read"

let check name expected got = Alcotest.(check string) name expected got

(* -- An application --------------------------------------------------------- *)

let routes =
  let answer req = Kirin.text (Http.Method.to_string (Request.meth req)) in
  [ Kirin.get "/" answer; Kirin.post "/" answer; Kirin.delete "/" answer;
    Kirin.get "/broken" (fun _ -> failwith "a secret") ]

let app ?credentials ?expose ?max_age origins =
  Kirin.Server.answer (Kirin.cors ?credentials ?expose ?max_age origins (Kirin.router routes))

(* -- Tests ------------------------------------------------------------------ *)

let some_pages () =
  let app = app (`Only [ page; "https://B.example.com:443"; "http://localhost:3000" ]) in
  let fetch ?origin ?meth ?headers target = fetch ?origin ?meth ?headers app target in
  check "its page" "200 GET" (fetch "/");
  check "with JSON" "200 POST" (fetch "/" ~meth:"POST" ~headers:[ ("content-type", "application/json") ]);
  check "with two fields" "200 DELETE"
    (fetch "/" ~meth:"DELETE" ~headers:[ ("x-a", "1"); ("authorization", "Bearer a") ]);
  check "written in another way" "200 DELETE" (fetch ~origin:"https://b.example.com" "/" ~meth:"DELETE");
  check "with a port" "200 DELETE" (fetch ~origin:"http://localhost:3000" "/" ~meth:"DELETE");
  List.iter
    (fun origin ->
      check ("a read by " ^ origin) "cannot be read" (fetch ~origin "/");
      check ("a change by " ^ origin) "not sent" (fetch ~origin "/" ~meth:"DELETE"))
    [ "https://example.com"; "https://app.example.com.evil.org"; "https://evil-app.example.com";
      "http://app.example.com"; "https://app.example.com:8443"; "http://localhost:3001"; "null" ]

let all_pages () =
  let app = app `Any in
  check "a read" "200 GET" (fetch app "/");
  check "a change" "200 DELETE" (fetch app "/" ~meth:"DELETE" ~headers:[ ("authorization", "Bearer a") ]);
  check "a page without an origin" "200 GET" (fetch app ~origin:"null" "/");
  check "with cookies" "cannot be read" (fetch app ~credentials:true "/");
  Alcotest.(check (list string)) "one response for all" [] (values "vary" (app (Request.make `GET "/")))

let with_cookies () =
  let with_credentials = app ~credentials:true (`Only [ page ]) in
  check "a read" "200 GET" (fetch with_credentials ~credentials:true "/");
  check "a change" "200 DELETE" (fetch with_credentials ~credentials:true "/" ~meth:"DELETE");
  check "without cookies" "200 DELETE" (fetch with_credentials "/" ~meth:"DELETE");
  check "another page" "cannot be read"
    (fetch with_credentials ~credentials:true ~origin:"https://evil.org" "/");
  let without = app (`Only [ page ]) in
  check "not allowed" "cannot be read" (fetch without ~credentials:true "/");
  check "and nothing is changed" "not sent" (fetch without ~credentials:true "/" ~meth:"DELETE")

let errors () =
  let app = app (`Only [ page ]) in
  check "a handler that raises" {|500 {"title":"Internal Server Error","status":500}|}
    (fetch app "/broken");
  check "no route" {|404 {"title":"Not Found","status":404}|} (fetch app "/nothing");
  check "no such method" {|405 {"title":"Method Not Allowed","status":405}|}
    (fetch app "/broken" ~meth:"DELETE")

(* The question comes without cookies, so whoever wants to know who is there would
   always say no. *)
let the_question () =
  let asked = ref [] in
  let log_in handler req =
    asked := Http.Method.to_string (Request.meth req) :: !asked;
    if Request.header "authorization" req = None then Kirin.problem `Unauthorized else handler req
  in
  let app = Kirin.cors (`Only [ page ]) (log_in (Kirin.router routes)) in
  check "with a login inside" "200 DELETE"
    (fetch app "/" ~meth:"DELETE" ~headers:[ ("authorization", "Bearer a") ]);
  Alcotest.(check (list string)) "it was not asked" [ "DELETE" ] !asked;
  let options headers = app (Request.make `OPTIONS "/" ~headers:(("authorization", "a") :: headers)) in
  Alcotest.(check (option string)) "other OPTIONS are for the router"
    (Some "DELETE, GET, HEAD, OPTIONS, POST")
    (Response.header "allow" (options [ ("origin", page) ]))

let what_is_sent () =
  let question app =
    app
      (Request.make `OPTIONS "/"
         ~headers:
           [ ("origin", page); ("access-control-request-method", "PUT");
             ("access-control-request-headers", "x-a,x-b") ])
  in
  let sent response =
    List.filter
      (fun (name, _) -> String.starts_with ~prefix:"access-control-" name)
      (List.map (fun (n, v) -> (String.lowercase_ascii n, v))
         (Http.Header.to_list (Response.headers response)))
    |> List.sort compare
  in
  let check name expected response =
    Alcotest.(check (list (pair string string))) name expected (sent response)
  in
  let response = question (app ~expose:[ "x-total" ] `Any) in
  Alcotest.(check int) "the status" 204 (Response.status_code response);
  check "to a question"
    [ ("access-control-allow-headers", "x-a,x-b"); ("access-control-allow-methods", "PUT");
      ("access-control-allow-origin", "*"); ("access-control-max-age", "7200") ]
    response;
  check "with other settings"
    [ ("access-control-allow-credentials", "true"); ("access-control-allow-headers", "x-a,x-b");
      ("access-control-allow-methods", "PUT"); ("access-control-allow-origin", page);
      ("access-control-max-age", "0") ]
    (question (app ~credentials:true ~max_age:0. (`Only [ page ])));
  let get ?(headers = [ ("origin", page) ]) app = app (Request.make `GET "/" ~headers) in
  check "with a response"
    [ ("access-control-allow-credentials", "true"); ("access-control-allow-origin", page);
      ("access-control-expose-headers", "x-total, link") ]
    (get (app ~credentials:true ~expose:[ "x-total"; "link" ] (`Only [ page ])));
  check "without a page, when some may" [] (get ~headers:[] (app (`Only [ page ])));
  check "without a page, when all may" [ ("access-control-allow-origin", "*") ]
    (get ~headers:[] (app `Any))

(* A cache in between may give a stored response to another request, if all fields
   that the response names in Vary are the same (RFC 9111, section 4.1). *)
let cached app =
  let stored = ref [] in
  fun req ->
    let fits (first, response) =
      Request.path first = Request.path req
      && Request.meth first = Request.meth req
      && List.for_all
           (fun name -> Request.header name first = Request.header name req)
           (List.filter (fun name -> name <> "") (members "vary" response))
    in
    match List.find_opt fits !stored with
    | Some (_, response) -> response
    | None ->
      let response = app req in
      stored := (req, response) :: !stored;
      response

let through_a_cache () =
  let compressed handler req = Response.add_header "vary" "Accept-Encoding" (handler req) in
  let app =
    cached (Kirin.cors (`Only [ page; "https://b.example.com" ]) (compressed (Kirin.router routes)))
  in
  let (_ : Response.t) = app (Request.make `GET "/") in
  check "after a request without a page" "200 GET" (fetch app "/");
  check "after one of another page that may" "200 GET" (fetch app ~origin:"https://b.example.com" "/");
  check "after those that may" "cannot be read" (fetch app ~origin:"https://evil.org" "/");
  let for_all = cached (Kirin.cors `Any (Kirin.router routes)) in
  let (_ : Response.t) = for_all (Request.make `GET "/") in
  check "when all may" "200 GET" (fetch for_all "/");
  Alcotest.(check (list string)) "what the handler has said stays" [ "Accept-Encoding"; "Origin" ]
    (List.sort compare (members "vary" (app (Request.make `GET "/"))))

(* Each part of an application can have its own. *)
let around_some_routes () =
  let ok _ = Kirin.text "ok" in
  let app =
    Kirin.cors (`Only [ page ])
    @@ Kirin.router
         (Kirin.get "/private" ok
          :: Kirin.scope "/public" [ Kirin.cors `Any ] [ Kirin.get "/a" ok; Kirin.delete "/a" ok ])
  in
  let other ?meth target = fetch ~origin:"https://other.org" ?meth app target in
  check "a page may read here" "200 ok" (other "/public/a");
  check "and change something" "200 ok" (other "/public/a" ~meth:"DELETE");
  check "but not there" "cannot be read" (other "/private");
  check "the other one may everywhere" "200 ok" (fetch app "/public/a" ~meth:"DELETE");
  let one_route = Kirin.router (Kirin.get "/b" ok :: Kirin.through [ Kirin.cors `Any ] [ Kirin.get "/a" ok ]) in
  check "one route" "200 ok" (fetch one_route "/a" ~headers:[ ("x-a", "1") ]);
  check "and not the next one" "not sent" (fetch one_route "/b" ~headers:[ ("x-a", "1") ])

let settings_that_make_no_sense () =
  let refused what fn =
    match fn () with
    | exception Invalid_argument _ -> ()
    | _ -> Alcotest.failf "%s: accepted" what
  in
  refused "all pages with the cookies of the user" (fun () -> app ~credentials:true `Any);
  List.iter
    (fun origin -> refused origin (fun () -> app (`Only [ page; origin ])))
    [ "null"; "*"; "https://*.example.com"; "https://example.com/"; "example.com"; "" ];
  refused "no name of a field" (fun () -> app ~expose:[ "x total" ] `Any);
  refused "less than no time" (fun () -> app ~max_age:(-1.) `Any);
  refused "no number" (fun () -> app ~max_age:nan `Any)

(* -- The log ---------------------------------------------------------------- *)

let log_of fn =
  let file = Filename.temp_file "kirin" ".log" in
  let output = open_out file in
  Fun.protect
    ~finally:(fun () ->
      Kirin.Logger.configure ~format:`Json ~output:stderr ();
      close_out_noerr output;
      Sys.remove file)
    (fun () ->
      Kirin.Logger.configure ~format:`Text ~output ();
      fn ();
      flush output;
      In_channel.with_open_text file In_channel.input_all)

let who_is_told () =
  let app = app (`Only [ page ]) in
  let is_logged name expected ?(mode = "cors") ?(site = "cross-site") origin =
    let headers = [ ("origin", origin); ("sec-fetch-mode", mode); ("sec-fetch-site", site) ] in
    let log = log_of (fun () -> ignore (app (Request.make `GET "/" ~headers) : Response.t)) in
    Alcotest.(check bool) (name ^ ": " ^ log) expected (Test_responses.contains log "may not read")
  in
  is_logged "another page" true "https://other.org";
  is_logged "a page that may" false page;
  is_logged "the page of this server" false ~site:"same-origin" "https://api.example.com";
  is_logged "a form, which reads nothing" false ~mode:"navigate" "https://other.org"

let () =
  let test_case name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "CORS"
    [ ( "pages",
        [ test_case "some may" some_pages;
          test_case "all may" all_pages;
          test_case "with the cookies of the user" with_cookies;
          test_case "errors can be read" errors;
          test_case "around some routes" around_some_routes ] );
      ( "responses",
        [ test_case "the question of a browser" the_question;
          test_case "what is sent" what_is_sent;
          test_case "through a cache" through_a_cache ] );
      ( "for the programmer",
        [ test_case "settings that make no sense" settings_that_make_no_sense;
          test_case "who is told" who_is_told ] ) ]
