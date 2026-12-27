(* What a router does with a request. Most of it needs no event loop, and neither
   do the tests of an application. *)

module Response = Kirin.Response
module Request = Kirin.Request
module C = Test_client
module T = Test_responses

let mark_field = "x-through"

(* A middleware that leaves its name in every response, the outermost first. *)
let mark name =
  Kirin.on_response @@ fun _ response ->
  let inner =
    Option.fold (Response.header mark_field response) ~none:"" ~some:(fun names -> " " ^ names)
  in
  Response.set_header mark_field (name ^ inner) response

(* A handler that says who it is, and what it got. *)
let say name req =
  let parameters = List.map (fun (name, value) -> name ^ "=" ^ value) req.Request.params in
  let rest =
    match Kirin.rest req with
    | [] -> []
    | rest -> [ "[" ^ String.concat "|" rest ^ "]" ]
  in
  Kirin.text (String.concat " " ((name :: parameters) @ rest))

let route meth pattern =
  Kirin.Router.route meth pattern (say (Http.Method.to_string meth ^ " " ^ pattern))

let get = route `GET
let put = route `PUT
let post = route `POST
let delete = route `DELETE

(* The whole answer in one line, such as "405 allow: GET, HEAD, OPTIONS (api)". *)
let answer ?(meth = `GET) ?headers app target =
  let response = Kirin.Server.answer app (Request.make ?headers meth target) in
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
      ("/caf\xe9", "a segment that no request has");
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
    (Response.header "cache-control" response);
  (* It is an answer of the route that the client is sent to. *)
  check_all
    (Kirin.router
       (get "/about" :: Kirin.scope "/:shop" [ mark "shop" ] [ get "/"; get "/items" ]
        @ Kirin.through [ mark "new" ] [ get "/news" ]))
    [ ("/about/", "308 location: /about");
      ("/news/", "308 location: /news (new)");
      ("/a/", "308 location: /a (shop)");
      ("/a/items/", "308 location: /a/items (shop)");
      ("/about/us", "404 (shop)") ]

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
      ("/a/z", "404 (one)");
      ("/b/z", "200 GET /z any=b (any)");
      ("/a/nothing", "404 (one)");
      ("/a/y/nothing", "404 (one)");
      ("/b/nothing", "404 (any)");
      ("/", "404") ]

(* Whatever there is outside, a path below the prefix goes through the middlewares. *)
let nothing_past_a_scope () =
  let app =
    Kirin.router
      ([ get "/*"; put "/files/*"; get "/:a/:b"; get "/admin/login"; get "/:team/admin/x" ]
       @ Kirin.scope "/files/private" [ mark "members" ] [ get "/:name" ]
       @ Kirin.scope "/admin" [ mark "admins" ] [ get "/users" ]
       @ Kirin.scope "/:team/admin" [ mark "team" ] [ get "/users" ])
  in
  check_all app
    [ ("/files/a.pdf", "200 GET /:a/:b a=files b=a.pdf");
      ("/files/private/a.pdf", "200 GET /:name name=a.pdf (members)");
      ("/files/private/2027/a.pdf", "404 (members)");
      ("/files/private", "404 (members)");
      ("/admin/users", "200 GET /users (admins)");
      ("/admin/invoices", "404 (admins)");
      ("/admin", "404 (admins)");
      ("/admin/admin/users", "404 (admins)");
      ("/admins", "200 GET /* [admins]");
      ("/a/admin/users", "200 GET /users team=a (team)");
      ("/a/admin", "404 (team)");
      (* These have a pattern that begins with the prefix. *)
      ("/admin/login", "200 GET /admin/login");
      ("/a/admin/x", "200 GET /:team/admin/x team=a") ];
  check app ~meth:`PUT "/files/a.pdf" "200 PUT /files/* [a.pdf]";
  check app ~meth:`PUT "/files/private/a.pdf" "405 allow: GET, HEAD, OPTIONS (members)";
  check app ~meth:`PUT "/admin/login" "405 allow: GET, HEAD, OPTIONS"

(* Two modules of an application can have a scope each for the same prefix. *)
let other_methods_of_several_scopes () =
  let app =
    Kirin.router
      (Kirin.scope "/admin" [ mark "outer" ]
         (Kirin.scope "/users" [ mark "one" ] [ get "/list" ]
          @ Kirin.scope "/users" [ mark "two" ] [ post "/list" ]
          @ [ get "/news" ])
       @ Kirin.scope "/admin" [ mark "other" ] [ post "/news" ]
       @ [ get "/a/x" ]
       @ Kirin.scope "/:any" [ mark "any" ] [ post "/x" ])
  in
  List.iter
    (fun (meth, status) ->
      let check target marks =
        check app ~meth target (status ^ " allow: GET, HEAD, OPTIONS, POST (" ^ marks ^ ")")
      in
      check "/admin/users/list" "outer one";
      check "/admin/news" "outer";
      check "/a/x" "any")
    [ (`DELETE, "405"); (`OPTIONS, "204") ]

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

(* Each of them has its own value, also when no route is found, or only for other methods. *)
let several_parameters_of_a_prefix () =
  let seen = ref [] in
  let note handler req =
    seen := (Kirin.param "shop" req ^ " " ^ Kirin.param "team" req) :: !seen;
    handler req
  in
  let prefix = "/:shop/teams/:team" in
  let app =
    Kirin.router (Kirin.scope prefix [ note ] [ get "/" ] @ Kirin.scope prefix [] [ post "/" ])
  in
  check app "/a/teams/b" "200 GET / shop=a team=b";
  check app "/c/teams/d/nothing" "404";
  check app ~meth:`PUT "/e/teams/f" "405 allow: GET, HEAD, OPTIONS, POST";
  Alcotest.(check (list string)) "shop and team" [ "a b"; "c d"; "e f" ] (List.rev !seen)

(* One that looks up what a route is about gets requests without a route, too. *)
let the_parameters_of_a_route () =
  let failures = ref 0 in
  let on_exception req exn backtrace =
    incr failures;
    Kirin.Router.on_exception req exn backtrace
  in
  let load_item handler req =
    if Kirin.param "id" req = "7" then handler req else Kirin.not_found ~detail:"no such item" ()
  in
  let app =
    Kirin.router ~on_exception
      (Kirin.scope "/items" [ mark "items"; load_item ] [ get "/:id" ]
       @ [ Kirin.get "/wrong/:id" (fun req -> Kirin.text (Kirin.param "name" req)) ])
  in
  check_all app
    [ ("/items/7", "200 GET /:id id=7 (items)");
      ("/items/8", "404 (items)");
      ("/items/7/", "308 location: /items/7 (items)");
      ("/items", "404 (items)");
      ("/items/7/x", "404 (items)") ];
  check app ~meth:`PUT "/items/7" "405 allow: GET, HEAD, OPTIONS (items)";
  Alcotest.(check int) "none of these is a failure" 0 !failures;
  check app "/wrong/7" "500";
  Alcotest.(check int) "but this is a mistake" 1 !failures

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

(* What a middleware makes when it gets its handler is there once for the group. *)
let made_once () =
  let made = ref 0 in
  let at_most n handler =
    incr made;
    let left = ref n in
    fun req ->
      if !left = 0 then Kirin.problem `Too_many_requests
      else begin
        decr left;
        handler req
      end
  in
  let app =
    Kirin.router
      (Kirin.scope "/a" [ at_most 6 ]
         (Kirin.through [ at_most 2 ] [ get "/x"; post "/x" ] @ Kirin.scope "/b" [] [ get "/y" ]))
  in
  Alcotest.(check int) "with the groups" 2 !made;
  check app "/a/x" "200 GET /x";
  check app ~meth:`POST "/a/x" "200 POST /x";
  check app "/a/x" "429";
  check app "/a/nothing" "404";
  check app ~meth:`OPTIONS "/a/b/y" "204 allow: GET, HEAD, OPTIONS";
  check app "/a/b/y" "200 GET /y";
  check app "/a/b/y" "429";
  Alcotest.(check int) "and never again" 2 !made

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
    | exception (Request.No_parameter _ as exn) -> Printexc.to_string exn
  in
  let app =
    Kirin.router
      [ Kirin.get "/users/:id" (fun req -> Kirin.text (message (fun () -> Kirin.param "name" req))) ]
  in
  check app "/users/7" {|200 Kirin.param: there is no parameter "name" in the pattern "/users/:id"|};
  Alcotest.(check string) "without a router"
    {|Kirin.param: there is no parameter "id" in a request without a route|}
    (message (fun () -> Kirin.param "id" (Request.make `GET "/")))

let looking_at_a_route () =
  let show route = Http.Method.to_string (Kirin.Router.meth route) ^ " " ^ Kirin.Router.pattern route in
  Alcotest.(check (list string)) "with its prefixes"
    [ "GET /a/:b"; "POST /a/:b/c"; "GET /d" ]
    (List.map show (Kirin.scope "/a" [] (Kirin.scope "/:b" [] [ get "/"; post "/c" ]) @ [ get "/d" ]))

(* -- Failures --------------------------------------------------------------- *)

exception Out_of_stock

let boom _ = raise Out_of_stock
let broken _handler _req = raise Out_of_stock

let exceptions () =
  let app =
    mark "outer"
    @@ Kirin.router
         (Kirin.get "/" boom
          :: Kirin.scope "/a" [ mark "a" ]
               (Kirin.get "/" boom :: Kirin.through [ broken; mark "b" ] [ get "/b" ]))
  in
  check_all app
    [ ("/", "500 (outer)"); ("/a", "500 (outer a)"); ("/a/b", "500 (outer a)") ];
  check (mark "outer" @@ broken @@ mark "inner" @@ app) "/" "500 (outer)";
  let response = Kirin.Server.answer app (Request.make `GET "/") in
  Alcotest.(check bool) "it says nothing about the reason" false
    (T.contains (Response.body_to_string response) "Out_of_stock")

(* What a middleware for a transaction does. *)
let in_transaction outcomes handler req =
  match handler req with
  | response ->
    outcomes := "commit" :: !outcomes;
    response
  | exception exn ->
    let backtrace = Printexc.get_raw_backtrace () in
    outcomes := "rollback" :: !outcomes;
    Printexc.raise_with_backtrace exn backtrace

(* A failure must not look like a success to a middleware, wherever it stands. *)
let transactions () =
  let outcomes = ref [] in
  let app =
    in_transaction outcomes
    @@ mark "outer"
    @@ Kirin.router
         (Kirin.scope "/a" [ in_transaction outcomes; mark "a"; in_transaction outcomes ]
            [ get "/good"; Kirin.get "/bad" boom ])
  in
  let check target expected outcome =
    outcomes := [];
    check app target expected;
    Alcotest.(check (list string)) target [ outcome; outcome; outcome ] !outcomes
  in
  check "/a/good" "200 GET /good (outer a)" "commit";
  check "/a/bad" "500 (outer a)" "rollback"

let exceptions_of_an_application () =
  let requests = ref [] in
  let on_exception (req : Request.t) exn backtrace =
    requests := (Request.route req, List.length req.params) :: !requests;
    match exn with
    | Out_of_stock -> Kirin.problem `Conflict
    | exn -> Kirin.Router.on_exception req exn backtrace
  in
  let app =
    mark "outer"
    @@ Kirin.router ~on_exception
         (Kirin.get "/a/:id" boom
          :: Kirin.get "/b" (fun _ -> failwith "b")
          :: Kirin.scope "/c/:id" [ mark "c" ] [ Kirin.get "/" boom ])
  in
  check_all app [ ("/a/7", "409 (outer)"); ("/b", "500 (outer)"); ("/c/7", "409 (outer c)") ];
  Alcotest.(check (list (pair (option string) int))) "asked once for each, whoever wants to know"
    [ (Some "/a/:id", 0); (Some "/b", 0); (Some "/c/:id", 0) ]
    (List.rev !requests);
  let broken_alarm _ _ _ = failwith "the alarm is broken" in
  check (mark "outer" @@ Kirin.router ~on_exception:broken_alarm [ Kirin.get "/" boom ]) "/" "500 (outer)"

let a_router_in_a_router () =
  let conflict _ _ _ = Kirin.problem `Conflict and gone _ _ _ = Kirin.problem `Gone in
  let inner =
    Kirin.router ~on_exception:conflict
      (Kirin.scope "/in" [ mark "inner" ] [ Kirin.get "/a" boom; get "/b" ])
  in
  let app =
    Kirin.router ~on_exception:gone
      (Kirin.through [ mark "outer" ] [ Kirin.get "/in/*" inner; Kirin.get "/c" boom ])
  in
  check_all app
    [ ("/in/a", "409 (outer inner)");
      ("/in/b", "200 GET /b (outer inner)");
      ("/in/d", "404 (outer inner)");
      ("/c", "410 (outer)") ]

(* A middleware can do something about an exception itself. *)
let middlewares_that_know_better () =
  let app = mark "inner" @@ Kirin.router [ Kirin.get "/" boom ] in
  let instead handler req = try handler req with Out_of_stock -> Kirin.problem `Conflict in
  check (mark "outer" @@ instead @@ app) "/" "409 (outer)";
  let once_more handler req = try handler req with Out_of_stock -> handler req in
  check (mark "outer" @@ once_more @@ app) "/" "500 (outer inner)"

(* Nobody waits for the response any more, and the server has to know that the
   handler has ended. *)
let a_client_that_leaves () =
  Eio_mock.Backend.run @@ fun () ->
  let called = ref [] in
  let note name = called := name :: !called in
  let on_exception _ _ _ = note "on_exception"; Kirin.text "" in
  let app =
    Kirin.on_response (fun _ response -> note "on_response"; response)
    @@ Kirin.router ~on_exception [ Kirin.get "/" (fun _ -> Eio.Fiber.await_cancel ()) ]
  in
  let first =
    Eio.Fiber.first
      (fun () -> answer app "/")
      (fun () -> Eio.Fiber.yield (); "the client has left")
  in
  Alcotest.(check string) "the handler ends" "the client has left" first;
  Alcotest.(check (list string)) "and that is no failure" [] !called

(* A limit may end so much too late. *)
let latest = 1.

(* The time of a handler is over. It is cancelled, and that is a failure for the
   middlewares around it. *)
let too_slow () =
  let check name ?(mark = mark) ?(middlewares = fun ~sleep:_ -> []) ~takes (status, marks) at =
    let outcomes = ref [] in
    let app ~sleep =
      in_transaction outcomes
      @@ mark "outer"
      @@ Kirin.router
           (Kirin.scope "/a" (mark "a" :: in_transaction outcomes :: middlewares ~sleep)
              [ Kirin.get "/" (fun _ -> sleep takes; Kirin.text "") ])
    in
    let respond ~sleep request =
      Response.to_http (Kirin.Server.answer (app ~sleep) (Request.of_connection request))
    in
    C.with_client respond @@ fun c ->
    C.send c (C.request ~headers:C.close "/a");
    ignore (C.await_closed c : float);
    (match T.responses (C.received c) with
     | [ response ] ->
       Alcotest.(check (pair int (option string))) name (status, marks)
         (response.T.status, T.header mark_field response)
     | responses -> Alcotest.failf "%s: %d responses" name (List.length responses));
    let outcome = if status = 200 then "commit" else "rollback" in
    Alcotest.(check (list string)) name [ outcome; outcome ] !outcomes;
    let answered = fst (List.hd (List.rev c.writes)) in
    if answered < at || answered > at +. latest then
      Alcotest.failf "%s: at %gs, not at %gs" name answered at
  in
  let limit seconds ~sleep:_ = [ Kirin.time_limit seconds ] in
  let slow_one seconds ~sleep = [ (fun handler req -> sleep seconds; handler req); mark "b" ] in
  let no_mark _ handler = handler in
  check "in time" ~takes:29. (200, Some "outer a") 29.;
  check "too slow" ~takes:100. (504, Some "outer a") 30.;
  check "too slow, and no middleware asks" ~mark:no_mark ~takes:100. (504, None) 30.;
  check "with more time" ~middlewares:(limit 100.) ~takes:90. (200, Some "outer a") 90.;
  check "with less" ~middlewares:(limit 5.) ~takes:20. (504, Some "outer a") 5.;
  check "without an end" ~middlewares:(limit infinity) ~takes:1000. (200, Some "outer a") 1000.;
  check "a middleware counts" ~middlewares:(slow_one 20.) ~takes:15. (504, Some "outer a b") 30.;
  check "and can be too slow itself" ~middlewares:(slow_one 100.) ~takes:0. (504, Some "outer a") 30.

(* -- The tree and a plain search -------------------------------------------- *)

(* What the router should answer, found by looking at all routes and all scopes. *)
module Plain = struct
  type segment = Literal of string | Parameter | Star

  type item =
    | Route of Http.Method.t * segment list
    | Scope of segment list * item list

  (* Of the whole path. The marks are those of the scopes around it. *)
  type route = { meth : Http.Method.t; pattern : segment list; marks : string list }
  type scope = { prefix : segment list; marks : string list }

  let below prefix pattern = if prefix <> [] && pattern = [ Literal "" ] then prefix else prefix @ pattern

  (* Two routes for the same requests are an error. *)
  let without_conflicts items =
    let seen = Hashtbl.create 16 in
    let is_new key = (not (Hashtbl.mem seen key)) && (Hashtbl.add seen key (); true) in
    let rec go prefix items =
      List.filter_map
        (function
          | Scope (own, items) -> Some (Scope (own, go (prefix @ own) items))
          | Route (meth, pattern) as route ->
            if is_new (meth, below prefix pattern) then Some route else None)
        items
    in
    go [] items

  let rec flatten ~prefix ~marks items =
    let one i = function
      | Route (meth, pattern) -> ([ { meth; pattern = below prefix pattern; marks } ], [])
      | Scope (own, items) ->
        let prefix = prefix @ own and marks = marks @ [ string_of_int i ] in
        let routes, scopes = flatten ~prefix ~marks items in
        (* A scope without a route is nothing but an empty list. *)
        (routes, if routes = [] then [] else { prefix; marks } :: scopes)
    in
    let routes, scopes = List.split (List.mapi one items) in
    (List.concat routes, List.concat scopes)

  (* A parameter is called after its place in the whole pattern. *)
  let text ?(from = 0) pattern =
    let segment i = function
      | Literal s -> s
      | Parameter -> Printf.sprintf ":p%d" (from + i)
      | Star -> "*"
    in
    "/" ^ String.concat "/" (List.mapi segment pattern)

  let path_text path = "/" ^ String.concat "/" path

  let rec fits pattern path =
    match pattern, path with
    | [], [] -> true
    | [ Star ], _ :: _ -> true
    | Literal a :: pattern, b :: path -> String.equal a b && fits pattern path
    | Parameter :: pattern, b :: path -> b <> "" && fits pattern path
    | [], _ :: _ | _ :: _, [] | Star :: _, _ :: _ -> false

  let rec begins prefix path =
    match prefix, path with
    | [], _ -> true
    | Literal a :: prefix, b :: path -> String.equal a b && begins prefix path
    | Parameter :: prefix, b :: path -> b <> "" && begins prefix path
    | Star :: _, _ | _ :: _, [] -> false

  let rank = function Literal _ -> 0 | Parameter -> 1 | Star -> 2

  (* From left to right, the more exact one first. Of a scope and one inside it, that
     is the one inside. *)
  let rec compare_exactness a b =
    match a, b with
    | [], [] -> 0
    | _ :: _, [] -> -1
    | [], _ :: _ -> 1
    | a :: more_of_a, b :: more_of_b -> (
        match Int.compare (rank a) (rank b) with
        | 0 -> compare_exactness more_of_a more_of_b
        | order -> order)

  (* Whether a scope that has a path hides a route that fits it as well: when the
     route is less exact where the two part. A route below the prefix is not
     hidden. *)
  let rec hides prefix pattern =
    match prefix, pattern with
    | [], _ | _ :: _, [] -> false
    | a :: prefix, b :: pattern -> (
        match Int.compare (rank a) (rank b) with
        | 0 -> hides prefix pattern
        | order -> order < 0)

  let rec values i pattern path =
    match pattern, path with
    | Parameter :: pattern, value :: path -> Printf.sprintf "p%d=%s" i value :: values (i + 1) pattern path
    | Literal _ :: pattern, _ :: path -> values (i + 1) pattern path
    | Star :: _, rest -> [ "[" ^ String.concat "|" rest ^ "]" ]
    | [], _ | (Parameter | Literal _) :: _, [] -> []

  let other_spelling path =
    match List.rev path with
    | [ "" ] | [] -> None
    | "" :: before -> Some (List.rev before)
    | _ :: _ -> Some (path @ [ "" ])

  let line parts marks =
    let marks = if marks = [] then [] else [ "(" ^ String.concat " " marks ^ ")" ] in
    String.concat " " (parts @ marks)

  let answer items =
    let routes, scopes = flatten ~prefix:[] ~marks:[] items in
    let scopes_of path = List.filter (fun { prefix; _ } -> begins prefix path) scopes in
    let routes_of path =
      let is_hidden { pattern; _ } =
        List.exists (fun { prefix; _ } -> hides prefix pattern) (scopes_of path)
      in
      List.filter (fun route -> fits route.pattern path && not (is_hidden route)) routes
      |> List.stable_sort (fun a b -> compare_exactness a.pattern b.pattern)
    in
    let route_for meth path =
      List.find_opt
        (fun route -> route.meth = meth || (meth = `HEAD && route.meth = `GET))
        (routes_of path)
    in
    let marks_of_scope path =
      match List.stable_sort (fun a b -> compare_exactness a.prefix b.prefix) (scopes_of path) with
      | [] -> []
      | { marks; _ } :: _ -> marks
    in
    let marks_of_all path =
      match List.sort_uniq compare (List.map (fun (route : route) -> route.marks) (routes_of path)) with
      | [ marks ] -> marks
      | [] | _ :: _ :: _ -> marks_of_scope path
    in
    fun meth path ->
      match route_for meth path, routes_of path, other_spelling path with
      | Some { meth; pattern; marks }, _, _ ->
        line ("200" :: Http.Method.to_string meth :: text pattern :: values 0 pattern path) marks
      | None, (_ :: _ as others), _ ->
        let methods = List.map (fun route -> Http.Method.to_string route.meth) others in
        let automatic = if List.mem "GET" methods then [ "HEAD"; "OPTIONS" ] else [ "OPTIONS" ] in
        let allowed = List.sort_uniq String.compare (automatic @ methods) in
        line
          [ (if meth = `OPTIONS then "204" else "405"); "allow: " ^ String.concat ", " allowed ]
          (marks_of_all path)
      | None, [], Some other when routes_of other <> [] ->
        line
          [ "308"; "location: " ^ path_text other ]
          (match route_for meth other with
           | Some (route : route) -> route.marks
           | None -> marks_of_all other)
      | None, [], (Some _ | None) -> line [ "404" ] (marks_of_scope path)
end

let rec routes_of_plain prefix items =
  let from = List.length prefix in
  let one i = function
    | Plain.Route (meth, pattern) ->
      let name = Http.Method.to_string meth ^ " " ^ Plain.text (Plain.below prefix pattern) in
      [ Kirin.Router.route meth (Plain.text ~from pattern) (say name) ]
    | Plain.Scope (own, items) ->
      Kirin.scope (Plain.text ~from own) [ mark (string_of_int i) ]
        (routes_of_plain (prefix @ own) items)
  in
  List.concat (List.mapi one items)

let the_tree_and_a_plain_search =
  let open QCheck2 in
  let one_of values = Gen.oneof (List.map Gen.pure values) in
  let segment = one_of Plain.[ Literal "a"; Literal "b"; Parameter ] in
  let route =
    let last = one_of Plain.[ []; []; [ Literal "" ]; [ Star ] ] in
    let pattern segments last =
      match segments @ last with
      | [] -> [ Plain.Literal "" ]
      | pattern -> pattern
    in
    Gen.map2
      (fun meth pattern -> Plain.Route (meth, pattern))
      (one_of [ `GET; `POST ])
      (Gen.map2 pattern Gen.(list_size (int_range 0 2) segment) last)
  in
  let rec items depth =
    let item =
      if depth = 0 then route
      else
        let scope =
          Gen.map2
            (fun prefix items -> Plain.Scope (prefix, items))
            Gen.(list_size (int_range 1 2) segment)
            (items (depth - 1))
        in
        Gen.oneof [ route; route; scope ]
    in
    Gen.(list_size (int_range 0 5) item)
  in
  let request =
    Gen.pair
      (one_of [ `GET; `POST; `HEAD; `OPTIONS ])
      (Gen.list_size (Gen.int_range 1 5) (one_of [ "a"; "b"; "c"; "" ]))
  in
  let show_request (meth, path) = Http.Method.to_string meth ^ " " ^ Plain.path_text path in
  let rec show_item = function
    | Plain.Route (meth, pattern) -> Http.Method.to_string meth ^ " " ^ Plain.text pattern
    | Plain.Scope (prefix, items) -> Plain.text prefix ^ " [" ^ show_items items ^ "]"
  and show_items items = String.concat ", " (List.map show_item items) in
  let print (items, requests) =
    show_items items ^ " / " ^ String.concat ", " (List.map show_request requests)
  in
  Test.make ~name:"the tree finds what a plain search finds" ~count:2000 ~print
    Gen.(pair (items 2) (list_size (int_range 1 20) request))
    (fun (items, requests) ->
      let items = Plain.without_conflicts items in
      let app = Kirin.router (routes_of_plain [] items) and plain = Plain.answer items in
      List.for_all
        (fun (meth, path) ->
          let expected = plain meth path and got = answer app ~meth (Plain.path_text path) in
          String.equal expected got
          || Test.fail_reportf "%s: %s, not %s" (show_request (meth, path)) got expected)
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
          test_case "nothing past a scope" nothing_past_a_scope;
          test_case "other methods of several scopes" other_methods_of_several_scopes;
          test_case "the parameters of a prefix" the_parameters_of_a_prefix;
          test_case "several parameters of a prefix" several_parameters_of_a_prefix;
          test_case "the parameters of a route" the_parameters_of_a_route;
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
          test_case "transactions" transactions;
          test_case "exceptions of an application" exceptions_of_an_application;
          test_case "a router in a router" a_router_in_a_router;
          test_case "middlewares that know better" middlewares_that_know_better;
          test_case "a client that leaves" a_client_that_leaves;
          test_case "too slow" too_slow ] ) ]
