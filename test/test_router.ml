(* What a router does with a request. Most of it needs no event loop, and neither
   do the tests of an application. *)

module Response = Kirin.Response
module Request = Kirin.Request
module C = Test_client
module T = Test_responses

let mark_field = "x-through"

(* A middleware that leaves its name in the response, the outermost first. *)
let mark name handler req =
  let response : Response.t = handler req in
  let inner =
    Option.fold (Response.header mark_field response) ~none:"" ~some:(fun names -> " " ^ names)
  in
  Response.set_header mark_field (name ^ inner) response

(* A route that says which one it is, and what it got. *)
let route meth pattern =
  Kirin.Router.route meth pattern (fun req ->
    let parameters = List.map (fun (name, value) -> name ^ "=" ^ value) req.Request.params in
    let rest =
      match Kirin.rest req with
      | [] -> []
      | rest -> [ "[" ^ String.concat "|" rest ^ "]" ]
    in
    Kirin.text (String.concat " " ((Http.Method.to_string meth :: pattern :: parameters) @ rest)))

let get = route `GET
let put = route `PUT
let post = route `POST
let delete = route `DELETE

(* The whole answer in one line, such as "405 allow: GET, HEAD, OPTIONS (api)". *)
let answer ?(meth = `GET) ?headers app target =
  let response : Response.t = app (Request.make ?headers meth target) in
  let body =
    match Response.body response with
    | String body -> body
    | Problem _ -> ""
    | Stream _ | Upgrade _ -> "no text"
  in
  let field name =
    Option.fold (Response.header name response) ~none:"" ~some:(fun value -> name ^ ": " ^ value)
  in
  let marks =
    Option.fold (Response.header mark_field response) ~none:"" ~some:(fun names -> "(" ^ names ^ ")")
  in
  [ string_of_int (Response.status_code response); body; field "allow"; field "location"; marks ]
  |> List.filter (fun part -> part <> "")
  |> String.concat " "

let check ?meth ?headers app target expected =
  Alcotest.(check string) target expected (answer ?meth ?headers app target)

let check_all app = List.iter (fun (target, expected) -> check app target expected)

(* -- Patterns --------------------------------------------------------------- *)

let refused what why make =
  match make () with
  | exception Invalid_argument message ->
    Alcotest.(check bool) (Printf.sprintf "%S: %S in %S" what why message) true (T.contains message why)
  | _ -> Alcotest.failf "%S was accepted" what

let refused_patterns () =
  let check (pattern, why) = refused pattern why (fun () -> get pattern) in
  List.iter check
    [ ("", "does not begin with a slash");
      ("users", "does not begin with a slash");
      ("*", "does not begin with a slash");
      ("//", "two slashes in a row");
      ("/a//b", "two slashes in a row");
      ("//*", "two slashes in a row");
      ("/*/a", "a star that is not its last segment");
      ("/a*", "a star that is not its last segment");
      ("/:", "a parameter whose name");
      ("/:name.json", "a parameter whose name");
      ("/:path*", "a parameter whose name");
      ("/:a/b/:a", "two parameters with the same name");
      ("/a?b", "ends before the ?");
      ("/a#b", "ends before the ?");
      ("/a%20b", "the character instead of its code");
      ("/.", "a segment that no request has");
      ("/a/../b", "a segment that no request has") ]

let refused_prefixes () =
  let check prefix why = refused prefix why (fun () -> Kirin.scope prefix [] [ get "/x/:id" ]) in
  check "" "does not begin with a slash";
  check "/" "ends with a slash";
  check "/a/" "ends with a slash";
  check "/a/*" "ends with a star";
  check "/:id" "two parameters with the same name"

(* -- Which route ------------------------------------------------------------ *)

let the_most_specific_route () =
  let routes =
    List.map get
      [ "/"; "/users"; "/users/new"; "/users/:id"; "/users/:id/posts"; "/files/*";
        "/files/index.html"; "/:page" ]
  in
  let check_order routes =
    check_all (Kirin.router routes)
      [ ("/", "200 GET /");
        ("/users", "200 GET /users");
        ("/users/new", "200 GET /users/new");
        ("/users/7", "200 GET /users/:id id=7");
        ("/users/new/posts", "200 GET /users/:id/posts id=new");
        ("/users/7/photos", "404");
        ("/files/index.html", "200 GET /files/index.html");
        ("/files/index.html/a", "200 GET /files/* [index.html|a]");
        ("/files/css/a.css", "200 GET /files/* [css|a.css]");
        ("/files/", "200 GET /files/* []");
        ("/files", "200 GET /:page page=files");
        ("/about", "200 GET /:page page=about");
        ("/about/us", "404") ]
  in
  check_order routes;
  check_order (List.rev routes)

(* A pattern has the characters, and a path their codes. *)
let decoded_paths () =
  check_all
    (Kirin.router (List.map get [ "/café"; "/a b"; "/users/:name"; "/files/*" ]))
    [ ("/caf%C3%A9", "200 GET /café");
      ("/a%20b", "200 GET /a b");
      ("/users/a%20b", "200 GET /users/:name name=a b");
      ("/users/a%2Fb", "200 GET /users/:name name=a/b");
      ("/users/%ED%95%9C", "200 GET /users/:name name=한");
      ("/users/", "404");
      ("/files/a%2F..%2Fb/c", "200 GET /files/* [a/../b|c]");
      ("/files//a/", "200 GET /files/* [|a|]") ]

let a_star_for_everything () =
  check_all
    (Kirin.router [ get "/*" ])
    [ ("/", "200 GET /* []"); ("/a/b", "200 GET /* [a|b]"); ("//a", "200 GET /* [|a]") ]

(* -- Methods ---------------------------------------------------------------- *)

let methods () =
  let purge = `Other "PURGE" in
  let app =
    Kirin.router
      [ get "/a"; post "/a"; get "/b"; route `HEAD "/b"; route `OPTIONS "/b"; delete "/c";
        route purge "/c" ]
  in
  check app ~meth:`HEAD "/a" "200 GET /a";
  check app ~meth:`HEAD "/b" "200 HEAD /b";
  check app ~meth:`OPTIONS "/a" "204 allow: GET, HEAD, OPTIONS, POST";
  check app ~meth:`OPTIONS "/b" "200 OPTIONS /b";
  check app ~meth:`PUT "/a" "405 allow: GET, HEAD, OPTIONS, POST";
  check app "/c" "405 allow: DELETE, OPTIONS, PURGE";
  check app ~meth:`HEAD "/c" "405 allow: DELETE, OPTIONS, PURGE";
  check app ~meth:purge "/c" "200 PURGE /c";
  check app ~meth:(`Other "purge") "/c" "405 allow: DELETE, OPTIONS, PURGE";
  check app ~meth:`OPTIONS "/d" "404"

(* The handler for GET can tell the two apart, and leave out what is only for the
   body. *)
let head_stays_head () =
  let app =
    Kirin.router
      [ Kirin.get "/" (fun req -> Kirin.text (Http.Method.to_string (Request.meth req))) ]
  in
  check app ~meth:`HEAD "/" "200 HEAD"

(* The path of an action can look like a parameter to another method. *)
let the_most_specific_route_with_the_method () =
  let app = Kirin.router [ get "/users/:id"; post "/users/export"; put "/*" ] in
  check app "/users/export" "200 GET /users/:id id=export";
  check app ~meth:`POST "/users/export" "200 POST /users/export";
  check app ~meth:`PUT "/users/export" "200 PUT /* [users|export]";
  check app ~meth:`DELETE "/users/export" "405 allow: GET, HEAD, OPTIONS, POST, PUT"

(* -- A slash at the end ----------------------------------------------------- *)

let the_other_spelling () =
  let app = Kirin.router [ get "/a"; get "/b/"; post "/c"; get "/:x/d"; get "/files/*" ] in
  check_all app
    [ ("/a/", "308 location: /a");
      ("/b", "308 location: /b/");
      ("/a/?q=1&r=%20", "308 location: /a?q=1&r=%20");
      ("/b?", "308 location: /b/?");
      ("/a%20b/d/", "308 location: /a%20b/d");
      ("/files", "308 location: /files/");
      ("/c/", "308 location: /c");
      ("/a//", "404");
      ("//", "404");
      ("//a/", "404");
      ("/", "404") ];
  check app ~meth:`POST "/c/" "308 location: /c";
  let response = app (Request.make `GET "/a/") in
  Alcotest.(check (option string)) "no browser keeps it" (Some "no-cache")
    (Response.header "cache-control" response)

(* -- Groups ----------------------------------------------------------------- *)

let scopes () =
  let app =
    mark "outer"
    @@ Kirin.router
         (get "/"
          :: Kirin.scope "/api" [ mark "api"; mark "inner" ]
               ([ get "/"; get "/users" ]
                @ Kirin.through [ mark "slow" ] [ get "/report" ]
                @ Kirin.scope "/teams/:team" [ mark "team" ] [ get "/users/:id"; get "/files/*" ]))
  in
  check_all app
    [ ("/", "200 GET / (outer)");
      ("/api", "200 GET / (outer api inner)");
      ("/api/users", "200 GET /users (outer api inner)");
      ("/api/report", "200 GET /report (outer api inner slow)");
      ("/api/teams/a/users/7", "200 GET /users/:id team=a id=7 (outer api inner team)");
      ("/api/teams/a/files/x/y", "200 GET /files/* team=a [x|y] (outer api inner team)");
      ("/nothing", "404 (outer)");
      ("/apis", "404 (outer)");
      ("/api/nothing", "404 (outer api inner)");
      ("/api/teams", "404 (outer api inner)");
      ("/api/teams/a", "404 (outer api inner team)");
      ("/api/teams/a/nothing", "404 (outer api inner team)");
      ("/api/", "308 location: /api (outer api inner)");
      ("/api/users/", "308 location: /api/users (outer api inner)") ];
  check app ~meth:`PUT "/api/users" "405 allow: GET, HEAD, OPTIONS (outer api inner)"

let which_scope () =
  check_all
    (Kirin.router
       (Kirin.scope "/a" [ mark "one" ] [ get "/x" ]
        @ Kirin.scope "/a" [ mark "two" ] [ get "/y" ]
        @ Kirin.scope "/:any" [ mark "any" ] [ get "/z" ]))
    [ ("/a/x", "200 GET /x (one)");
      ("/a/y", "200 GET /y (two)");
      ("/a/z", "200 GET /z any=a (any)");
      ("/a/nothing", "404 (one)");
      ("/a/y/nothing", "404 (one)");
      ("/b/nothing", "404 (any)");
      ("/", "404") ]

(* A middleware that looks up the team needs it on every path below. *)
let the_parameters_of_a_prefix () =
  let seen = ref [] in
  let note handler req =
    seen := Kirin.param "team" req :: !seen;
    handler req
  in
  let app = Kirin.router (Kirin.scope "/teams/:team" [ note ] [ get "/"; get "/:id" ]) in
  check app "/teams/a" "200 GET / team=a";
  check app "/teams/b/c/d" "404";
  check app "/teams/e/f/" "308 location: /teams/e/f";
  check app ~meth:`PUT "/teams/g/h" "405 allow: GET, HEAD, OPTIONS";
  check app ~meth:`OPTIONS "/teams/i" "204 allow: GET, HEAD, OPTIONS";
  Alcotest.(check (list string)) "the teams" [ "a"; "b"; "e"; "g"; "i" ] (List.rev !seen)

(* What is not for one route goes through the middlewares that all routes of the
   path have. *)
let through () =
  let app =
    Kirin.router (Kirin.through [ mark "some" ] [ get "/a"; put "/a"; get "/b" ] @ [ post "/b"; get "/c" ])
  in
  check_all app
    [ ("/a", "200 GET /a (some)"); ("/b", "200 GET /b (some)"); ("/c", "200 GET /c"); ("/d", "404") ];
  check app ~meth:`POST "/b" "200 POST /b";
  check app ~meth:`POST "/a" "405 allow: GET, HEAD, OPTIONS, PUT (some)";
  check app ~meth:`OPTIONS "/a" "204 allow: GET, HEAD, OPTIONS, PUT (some)";
  check app ~meth:`PUT "/b" "405 allow: GET, HEAD, OPTIONS, POST"

(* A browser asks for one method, so the middlewares of that route answer. *)
let preflights () =
  let app =
    Kirin.router
      (Kirin.through [ mark "read" ] [ get "/a" ] @ Kirin.through [ mark "write" ] [ put "/a" ])
  in
  let ask meth = [ ("origin", "https://example.org"); ("access-control-request-method", meth) ] in
  let check_ask meth marks =
    check app ~meth:`OPTIONS ~headers:(ask meth) "/a" ("204 allow: GET, HEAD, OPTIONS, PUT" ^ marks)
  in
  check app ~meth:`OPTIONS "/a" "204 allow: GET, HEAD, OPTIONS, PUT";
  check_ask "GET" " (read)";
  check_ask "HEAD" " (read)";
  check_ask "PUT" " (write)";
  check_ask "DELETE" "";
  check app ~headers:(ask "PUT") "/a" "200 GET /a (read)";
  let app = Kirin.router (Kirin.scope "/api" [ Kirin.cors `Any ] [ put "/a" ]) in
  let response = app (Request.make `OPTIONS "/api/a" ~headers:(ask "PUT")) in
  Alcotest.(check bool) "the middleware for CORS gets it" true
    (Option.is_some (Response.header "access-control-allow-origin" response))

(* A middleware may keep something from one request to the next. *)
let made_once () =
  let made = ref 0 in
  let count handler = incr made; handler in
  let app = Kirin.router (Kirin.scope "/a" [ count ] [ get "/x"; post "/x" ]) in
  let before = !made in
  Alcotest.(check bool) "with the router" true (before > 0);
  List.iter
    (fun meth -> List.iter (fun target -> ignore (answer app ~meth target : string)) [ "/a/x"; "/a/y" ])
    [ `GET; `PUT; `OPTIONS ];
  Alcotest.(check int) "and never again" before !made

let conflicts () =
  let check name routes expected =
    match Kirin.router routes with
    | (_ : Kirin.handler) -> Alcotest.(check string) name expected ""
    | exception Invalid_argument message -> Alcotest.(check string) name expected message
  in
  check "all of them"
    ([ get "/a/:x"; get "/b"; get "/c/*"; get "/a/:y"; get "/c/*" ] @ Kirin.scope "/b" [] [ get "/" ])
    "Kirin.router: two routes for the same requests:\n\
    \  GET /a/:x and GET /a/:y\n\
    \  GET /b and GET /b\n\
    \  GET /c/* and GET /c/*";
  let app = Kirin.router [ get "/a/:x"; post "/a/:y"; get "/a/*"; get "/a" ] in
  check_all app [ ("/a/7", "200 GET /a/:x x=7"); ("/a", "200 GET /a") ];
  let routes = [ get "/a/:x"; post "/a/:y"; route `HEAD "/a/:z" ] in
  let app = Kirin.router routes in
  List.iter
    (fun (meth, expected) ->
      Alcotest.(check string) "each has its own names" expected (answer app ~meth "/a/7"))
    [ (`GET, "200 GET /a/:x x=7"); (`POST, "200 POST /a/:y y=7"); (`HEAD, "200 HEAD /a/:z z=7") ]

(* -- What a request says about its route ------------------------------------ *)

let the_route () =
  let seen = ref None in
  let note handler req =
    let response = handler req in
    seen := Request.route req;
    response
  in
  let copy handler req = handler (Request.with_ctx (Request.ctx req) req) in
  let app = note (copy (Kirin.router (get "/users/:id" :: Kirin.scope "/a" [ copy ] [ get "/:x" ]))) in
  let check ?meth target expected =
    ignore (answer app ?meth target : string);
    Alcotest.(check (option string)) target expected !seen
  in
  check "/users/7" (Some "/users/:id");
  check "/a/b" (Some "/a/:x");
  check "/b" None;
  check "/a/b/c" None;
  check ~meth:`PUT "/users/7" None

let a_parameter_that_is_not_there () =
  let message fn =
    match fn () with
    | (_ : string) -> "a value"
    | exception Invalid_argument message -> message
  in
  let app =
    Kirin.router
      [ Kirin.get "/users/:id" (fun req -> Kirin.text (message (fun () -> Kirin.param "name" req))) ]
  in
  check app "/users/7" {|200 Kirin.param: there is no parameter "name" in the pattern "/users/:id"|};
  Alcotest.(check string) "without a router"
    {|Kirin.param: there is no parameter "id" in this request, because no router has found a route for it|}
    (message (fun () -> Kirin.param "id" (Request.make `GET "/")))

let looking_at_a_route () =
  let show route = Http.Method.to_string (Kirin.Router.meth route) ^ " " ^ Kirin.Router.pattern route in
  Alcotest.(check (list string)) "with its prefixes"
    [ "GET /a/:b"; "POST /a/:b/c"; "GET /d" ]
    (List.map show (Kirin.scope "/a" [] (Kirin.scope "/:b" [] [ get "/"; post "/c" ]) @ [ get "/d" ]))

(* -- Failures --------------------------------------------------------------- *)

exception Out_of_stock

let boom _ = raise Out_of_stock

let exceptions () =
  let broken _handler _req = raise Out_of_stock in
  let app =
    mark "outer"
    @@ Kirin.router
         (Kirin.get "/" boom
          :: Kirin.scope "/a" [ mark "a" ]
               (Kirin.get "/" boom :: Kirin.through [ broken; mark "b" ] [ get "/b" ]))
  in
  check_all app
    [ ("/", "500 (outer)"); ("/a", "500 (outer a)"); ("/a/b", "500 (outer a)") ];
  let response = app (Request.make `GET "/") in
  Alcotest.(check bool) "it says nothing about the reason" false
    (T.contains (Response.body_to_string response) "Out_of_stock")

let exceptions_of_an_application () =
  let on_exception req exn backtrace =
    match exn with
    | Out_of_stock -> Kirin.problem `Conflict ~detail:(Request.path req)
    | exn -> Kirin.Router.on_exception req exn backtrace
  in
  let app = Kirin.router ~on_exception [ Kirin.get "/a" boom; Kirin.get "/b" (fun _ -> failwith "b") ] in
  check_all app [ ("/a", "409"); ("/b", "500") ]

(* Nobody waits for the response any more, and the server has to know that the
   handler has ended. *)
let a_client_that_leaves () =
  Eio_mock.Backend.run @@ fun () ->
  let called = ref false in
  let on_exception _ _ _ = called := true; Kirin.text "" in
  let app = Kirin.router ~on_exception [ Kirin.get "/" (fun _ -> Eio.Fiber.await_cancel ()) ] in
  let first =
    Eio.Fiber.first
      (fun () -> answer app "/")
      (fun () -> Eio.Fiber.yield (); "the client has left")
  in
  Alcotest.(check string) "the handler ends" "the client has left" first;
  Alcotest.(check bool) "and that is no failure" false !called

(* A limit may end so much too late. *)
let latest = 1.

(* The time of a handler is over, and the middlewares around it see the answer. *)
let too_slow () =
  let check name ?(middlewares = fun ~sleep:_ -> []) ~takes expected at =
    let app ~sleep =
      mark "outer"
      @@ Kirin.router
           (Kirin.scope "/a" (mark "a" :: middlewares ~sleep)
              [ Kirin.get "/" (fun _ -> sleep takes; Kirin.text "") ])
    in
    let respond ~sleep request = Response.to_http (app ~sleep (Request.of_connection request)) in
    C.with_client respond @@ fun c ->
    C.send c (C.request ~headers:C.close "/a");
    ignore (C.await_closed c : float);
    (match T.responses (C.received c) with
     | [ response ] ->
       Alcotest.(check (pair int (option string))) name expected
         (response.T.status, T.header mark_field response)
     | responses -> Alcotest.failf "%s: %d responses" name (List.length responses));
    let answered = fst (List.hd (List.rev c.writes)) in
    if answered < at || answered > at +. latest then
      Alcotest.failf "%s: at %gs, not at %gs" name answered at
  in
  let limit seconds ~sleep:_ = [ Kirin.time_limit seconds ] in
  let slow_one seconds ~sleep = [ (fun handler req -> sleep seconds; handler req); mark "b" ] in
  check "in time" ~takes:29. (200, Some "outer a") 29.;
  check "too slow" ~takes:100. (504, Some "outer a") 30.;
  check "with more time" ~middlewares:(limit 100.) ~takes:90. (200, Some "outer a") 90.;
  check "with less" ~middlewares:(limit 5.) ~takes:20. (504, Some "outer a") 5.;
  check "without an end" ~middlewares:(limit infinity) ~takes:1000. (200, Some "outer a") 1000.;
  check "a middleware counts" ~middlewares:(slow_one 20.) ~takes:15. (504, Some "outer a b") 30.;
  check "and can be too slow itself" ~middlewares:(slow_one 100.) ~takes:0. (504, Some "outer") 30.

(* -- The tree and a plain search -------------------------------------------- *)

module Plain = struct
  type segment = Literal of string | Parameter | Star

  let rec fits pattern path =
    match pattern, path with
    | [], [] -> true
    | [ Star ], _ :: _ -> true
    | Literal a :: pattern, b :: path -> String.equal a b && fits pattern path
    | Parameter :: pattern, b :: path -> b <> "" && fits pattern path
    | [], _ :: _ | _ :: _, [] | Star :: _, _ :: _ -> false

  let rank = function Literal _ -> 0 | Parameter -> 1 | Star -> 2
  let more_specific (_, a) (_, b) = List.compare (fun a b -> Int.compare (rank a) (rank b)) a b

  let text pattern =
    let segment i = function
      | Literal s -> s
      | Parameter -> Printf.sprintf ":p%d" i
      | Star -> "*"
    in
    "/" ^ String.concat "/" (List.mapi segment pattern)

  let path_text path = "/" ^ String.concat "/" path

  let other_spelling path =
    match List.rev path with
    | [ "" ] | [] -> None
    | "" :: before -> Some (List.rev before)
    | _ :: _ -> Some (path @ [ "" ])

  let answer routes meth path =
    let fitting path = List.filter (fun (_, pattern) -> fits pattern path) routes in
    let here = fitting path in
    let with_method = List.filter (fun (other, _) -> other = meth) here in
    match List.sort more_specific with_method, here, other_spelling path with
    | (_, pattern) :: _, _, _ -> Printf.sprintf "200 %s" (text pattern)
    | [], _ :: _, _ -> "405"
    | [], [], Some other when fitting other <> [] -> "308 location: " ^ path_text other
    | [], [], (Some _ | None) -> "404"
end

let the_tree_and_a_plain_search =
  let open QCheck2 in
  let one_of values = Gen.oneof (List.map Gen.pure values) in
  let segment = one_of Plain.[ Literal "a"; Literal "b"; Parameter ] in
  let last = one_of Plain.[ []; []; [ Literal "" ]; [ Star ] ] in
  let pattern =
    Gen.map2
      (fun segments last -> match segments @ last with [] -> [ Plain.Literal "" ] | pattern -> pattern)
      Gen.(list_size (int_range 0 3) segment)
      last
  in
  let meth = one_of [ `GET; `POST ] in
  let path = Gen.list_size (Gen.int_range 1 4) (one_of [ "a"; "b"; "c"; "" ]) in
  let show_route (meth, pattern) = Http.Method.to_string meth ^ " " ^ Plain.text pattern in
  let print (routes, requests) =
    String.concat ", " (List.map show_route routes)
    ^ " / "
    ^ String.concat ", "
        (List.map (fun (meth, path) -> Http.Method.to_string meth ^ " " ^ Plain.path_text path) requests)
  in
  Test.make ~name:"the tree finds what a plain search finds" ~count:2000 ~print
    Gen.(pair (list_size (int_range 0 8) (pair meth pattern)) (list_size (int_range 1 20) (pair meth path)))
    (fun (routes, requests) ->
      let routes = List.sort_uniq compare routes in
      let app =
        Kirin.router
          (List.map
             (fun (meth, pattern) ->
               let text = Plain.text pattern in
               Kirin.Router.route meth text (fun _ -> Kirin.text text))
             routes)
      in
      List.for_all
        (fun (meth, path) ->
          let expected = Plain.answer routes meth path in
          let got = answer app ~meth (Plain.path_text path) in
          let got = if String.starts_with ~prefix:"405" got then "405" else got in
          String.equal expected got
          || Test.fail_reportf "%s %s: %s, not %s" (Http.Method.to_string meth)
               (Plain.path_text path) got expected)
        requests)

let () =
  let test_case name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "Router"
    [ ( "patterns",
        [ test_case "refused" refused_patterns; test_case "refused as a prefix" refused_prefixes ] );
      ( "which route",
        [ test_case "the most specific one" the_most_specific_route;
          test_case "decoded paths" decoded_paths;
          test_case "a star for everything" a_star_for_everything;
          QCheck_alcotest.to_alcotest the_tree_and_a_plain_search ] );
      ( "methods",
        [ test_case "HEAD, OPTIONS and 405" methods;
          test_case "HEAD stays HEAD" head_stays_head;
          test_case "the most specific route with the method" the_most_specific_route_with_the_method ] );
      ("slashes", [ test_case "the other spelling" the_other_spelling ]);
      ( "groups",
        [ test_case "scopes" scopes;
          test_case "which scope" which_scope;
          test_case "the parameters of a prefix" the_parameters_of_a_prefix;
          test_case "through" through;
          test_case "preflights" preflights;
          test_case "middlewares are made once" made_once;
          test_case "conflicts" conflicts ] );
      ( "the route",
        [ test_case "in the request" the_route;
          test_case "a parameter that is not there" a_parameter_that_is_not_there;
          test_case "looking at a route" looking_at_a_route ] );
      ( "failures",
        [ test_case "exceptions" exceptions;
          test_case "exceptions of an application" exceptions_of_an_application;
          test_case "a client that leaves" a_client_that_leaves;
          test_case "too slow" too_slow ] ) ]
