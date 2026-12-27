(** Checks in front of handlers. Those of sessions are in {!Test_session}. *)

open Alcotest
open Auth_support
module Auth = Kirin_auth.Auth
module Response = Kirin.Response

type role = Member | Admin
type user = { name : string; role : role }

let ann = { name = "ann"; role = Admin }
let bob = { name = "bob"; role = Member }

let user_of_token = function
  | "ann-token" -> Ok ann
  | "bob-token" -> Ok bob
  | _ -> Error Auth.Unknown

let by_token = Auth.bearer user_of_token

let by_key =
  Auth.api_key (fun key ->
    if Kirin.Secret.equal key "bob-key" then Ok bob else Error Auth.Unknown)

let is_admin user = user.role = Admin
let greet user _req = Kirin.text ("hello " ^ user.name)
let request ?(meth = `GET) ?(target = "/") headers = Kirin.Request.make meth target ~headers
let bearer token = [ "authorization", "Bearer " ^ token ]
let challenges = header_lines "www-authenticate"

(* The status, the text and the challenges. *)
let check_answer what (status, wanted, wanted_challenges) resp =
  check int (what ^ ": status") status (Response.status_code resp);
  check string (what ^ ": text") wanted (text resp);
  check (list string) (what ^ ": challenges") wanted_challenges (challenges resp)

let unknown challenges = 401, "You have to log in first.", challenges
let forbidden = 403, "You may not do this.", []
let hello name = 200, "hello " ^ name, []

(* {1 Checks} *)

let test_bearer () =
  let no_token = unknown [ {|Bearer realm="api"|} ]
  and wrong_token = unknown [ {|Bearer realm="api", error="invalid_token"|} ] in
  List.iter
    (fun (what, headers, wanted) ->
      check_answer what wanted (Auth.require by_token greet (request headers)))
    [
      "a token", bearer "ann-token", hello "ann";
      "in lower case", [ "authorization", "bearer ann-token" ], hello "ann";
      "more spaces", [ "Authorization", "BEARER   ann-token" ], hello "ann";
      "nothing", [], no_token;
      "a wrong token", bearer "eve-token", wrong_token;
      "a token with more behind it", bearer "ann-token x", wrong_token;
      "another scheme", [ "authorization", "Basic YTpi" ], no_token;
      "only the scheme", [ "authorization", "Bearer" ], no_token;
      "two of them", bearer "ann-token" @ bearer "bob-token", no_token;
    ]

let test_api_key () =
  let ask headers = Auth.require by_key greet (request headers) in
  let refused = unknown [ {|ApiKey header="X-API-Key"|} ] in
  check_answer "a key" (hello "bob") (ask [ "x-api-key", "bob-key" ]);
  check_answer "a wrong key" refused (ask [ "x-api-key", "bob-kex" ]);
  check_answer "nothing" refused (ask []);
  let in_another_header = Auth.api_key ~header:"X-Token" user_of_token in
  let ask headers = Auth.require in_another_header greet (request headers) in
  check_answer "another header" (hello "ann") (ask [ "x-token", "ann-token" ]);
  check_answer "not in the usual one"
    (unknown [ {|ApiKey header="X-Token"|} ])
    (ask [ "x-api-key", "ann-token" ])

let test_challenge () =
  let ask parameters = Auth.require (Auth.bearer ~parameters user_of_token) greet (request []) in
  let metadata = "https://example.com/.well-known/oauth-protected-resource" in
  check (list string) "of the caller"
    [ Printf.sprintf {|Bearer resource_metadata="%s"|} metadata ]
    (challenges (ask [ "resource_metadata", metadata ]));
  check (list string) "quotes" [ {|Bearer realm="a \"b\" \\ c"|} ]
    (challenges (ask [ "realm", {|a "b" \ c|} ]));
  let refused what make =
    match make () with
    | exception Invalid_argument _ -> ()
    | (_ : user Auth.check) -> failf "%s was accepted" what
  in
  refused "no parameter" (fun () -> Auth.bearer ~parameters:[] user_of_token);
  refused "a line break" (fun () -> Auth.bearer ~parameters:[ "realm", "a\r\nb: c" ] user_of_token);
  refused "a name with a space" (fun () -> Auth.bearer ~parameters:[ "a b", "" ] user_of_token);
  refused "a header with a space" (fun () -> Auth.api_key ~header:"X Token" user_of_token);
  let make ~reads ~challenge () = Auth.make ~reads ~challenge (fun _ -> Error Auth.Unknown) in
  refused "a scheme with a space" (make ~reads:[] ~challenge:("My scheme", []));
  refused "a colon in what it reads" (make ~reads:[ "Cookie:" ] ~challenge:("Mine", []))

(* {1 Combining them} *)

let test_combine () =
  let admin = Auth.only is_admin by_token in
  let ask token = Auth.require admin greet (request (bearer token)) in
  check_answer "an admin" (hello "ann") (ask "ann-token");
  check_answer "a member" forbidden (ask "bob-token");
  let not_banned =
    Auth.and_then (fun user -> if user.name = "bob" then Error Auth.Unknown else Ok user.name) by_token
  in
  let ask token = Auth.require not_banned (fun name _ -> Kirin.text name) (request (bearer token)) in
  check_answer "another type" (200, "ann", []) (ask "ann-token");
  check_answer "refused by the function"
    (unknown [ {|Bearer realm="api", error="invalid_token"|} ])
    (ask "bob-token")

let test_first () =
  let either = Auth.first [ by_token; by_key ] in
  let ask check headers = Auth.require check greet (request headers) in
  let key = [ "x-api-key", "bob-key" ] in
  check_answer "the first" (hello "ann") (ask either (bearer "ann-token"));
  check_answer "the second" (hello "bob") (ask either key);
  check_answer "both" (hello "ann") (ask either (bearer "ann-token" @ key));
  check_answer "a wrong token, and a key" (hello "bob") (ask either (bearer "eve-token" @ key));
  check_answer "nobody"
    (unknown [ {|Bearer realm="api"|}; {|ApiKey header="X-API-Key"|} ])
    (ask either []);
  let admin_or_key = Auth.first [ Auth.only is_admin by_token; by_key ] in
  check_answer "a member, but with a key" (hello "bob") (ask admin_or_key (bearer "bob-token" @ key));
  check_answer "a member" forbidden (ask admin_or_key (bearer "bob-token"));
  let down = Error (Auth.Answer (Kirin.Response.text ~status:`Service_unavailable "down")) in
  let broken = Auth.api_key (fun _ -> down) in
  check_answer "what the first one says that knows more" (503, "down", [])
    (ask (Auth.first [ by_token; broken; Auth.only is_admin by_key ]) key);
  match Auth.first ([] : user Auth.check list) with
  | exception Invalid_argument _ -> ()
  | (_ : user Auth.check) -> fail "no checks at all"

(* For code that writes its own answers. *)
let test_run () =
  let says what wanted headers =
    check string what wanted
      (match Auth.run (Auth.only is_admin by_token) (request headers) with
       | Ok user -> user.name
       | Error Auth.Unknown -> "unknown"
       | Error Auth.Forbidden -> "forbidden"
       | Error (Auth.Answer _) -> "another answer")
  in
  says "an admin" "ann" (bearer "ann-token");
  says "a member" "forbidden" (bearer "bob-token");
  says "a wrong token" "unknown" (bearer "eve-token");
  says "nothing" "unknown" []

(* The application decides how a refusal looks. What a client has to know stays. *)
let test_own_errors () =
  let app = with_own_errors (Auth.require (Auth.only is_admin by_token) greet) in
  let nobody = app (request []) in
  check_answer "nobody" (401, "401 Unauthorized", [ {|Bearer realm="api"|} ]) nobody;
  check (list string) "Vary" [ "authorization" ] (names "vary" nobody);
  check_answer "a member" (403, "403 Forbidden", []) (app (request (bearer "bob-token")));
  check_answer "an admin" (hello "ann") (app (request (bearer "ann-token")))

(* {1 The login page} *)

let navigate = [ "sec-fetch-mode", "navigate" ]
let html = [ "accept", "text/html,application/xhtml+xml;q=0.9,*/*;q=0.8" ]
let to_login ?(login = "/login") = Auth.require ~login by_token greet

let check_redirect what wanted resp =
  check int (what ^ ": status") 303 (Response.status_code resp);
  check (option string) (what ^ ": location") (Some wanted) (Response.header "location" resp)

let test_login_page () =
  let target = "/a/b?x=1&y=%20%26" in
  let resp = to_login (request ~target navigate) in
  check_redirect "a page" "/login?next=%2Fa%2Fb%3Fx%3D1%26y%3D%2520%2526" resp;
  let login_page = request ~target:(Option.get (Response.header "location" resp)) [] in
  check (option string) "the page is in the query" (Some target)
    (Kirin.Request.query "next" login_page);
  check (option string) "HEAD has the same fields" (Response.header "location" resp)
    (Response.header "location" (to_login (request ~meth:`HEAD ~target navigate)));
  check_redirect "a login page with a query" "/login?lang=ko&next=%2F"
    (to_login ~login:"/login?lang=ko" (request navigate));
  check_redirect "a form" "/login" (to_login (request ~meth:`POST ~target navigate));
  check_redirect "a browser that does not say it" "/login?next=%2F" (to_login (request html));
  check_redirect "a wrong token" "/login?next=%2F" (to_login (request (navigate @ bearer "x")));
  let not_a_page headers = check int "status" 401 (Response.status_code (to_login (request headers))) in
  List.iter not_a_page
    [
      []; [ "accept", "*/*" ]; [ "accept", "application/json" ];
      ("sec-fetch-mode", "cors") :: html; ("sec-fetch-mode", "same-origin") :: html;
    ];
  check int "without a login page" 401
    (Response.status_code (Auth.require by_token greet (request navigate)));
  check_answer "somebody who may not" forbidden
    (Auth.require ~login:"/login" (Auth.only is_admin by_token) greet
       (request (navigate @ bearer "bob-token")))

let test_not_a_login_page () =
  List.iter
    (fun login ->
      match Auth.require ~login by_token greet with
      | exception Invalid_argument _ -> ()
      | (_ : Kirin.Request.t -> Response.t) -> failf "%S was accepted" login)
    [ "https://other.example/login"; "//other.example"; "/\\other.example"; "login"; "" ]

(* {1 Caches} *)

let cache_control = header_lines "cache-control"

let test_caches () =
  let with_cache_control value _user _req =
    Kirin.text "" |> Kirin.Response.set_header "cache-control" value
  in
  let ask handler = Auth.require by_token handler (request (bearer "ann-token")) in
  check (list string) "nothing said" [ "private, no-store" ] (cache_control (ask greet));
  List.iter
    (fun (said, wanted) ->
      check (list string) said [ wanted ] (cache_control (ask (with_cache_control said))))
    [
      "public, max-age=60", "private, no-store";
      "max-age=60", "private, no-store";
      "s-maxage=60", "private, no-store";
      "private, max-age=60", "private, max-age=60";
      "Private", "Private";
      "no-cache", "no-cache";
      "no-store", "no-store";
    ];
  check (list string) "two lines" [ "private, no-store" ]
    (cache_control
       (ask (fun user req ->
          with_cache_control "max-age=60" user req |> Response.add_header "cache-control" "public")));
  let refused = Auth.require (Auth.only is_admin by_token) greet in
  check bool "a 401" true (is_private (refused (request [])));
  check bool "a 403" true (is_private (refused (request (bearer "bob-token"))));
  check bool "the way to the login page" true (is_private (to_login (request navigate)));
  let either = Auth.require (Auth.first [ by_token; by_key ]) in
  check (list string) "Vary" [ "authorization"; "x-api-key" ] (names "vary" (either greet (request [])));
  let with_vary _user _req = Kirin.text "" |> Response.add_header "vary" "Accept, X-API-Key" in
  check (list string) "Vary of the handler too" [ "Accept, X-API-Key"; "Authorization" ]
    (header_lines "vary" (either with_vary (request (bearer "ann-token"))))

let test_optional () =
  let page user _req =
    Kirin.text (Option.fold user ~none:"hello" ~some:(fun user -> "hello " ^ user.name))
  in
  let for_all user req = page user req |> Response.set_header "cache-control" "public, max-age=60" in
  let ask ?(check = by_token) handler headers = Auth.optional check handler (request headers) in
  check_answer "nobody" (200, "hello", []) (ask page []);
  check_answer "somebody" (hello "ann") (ask page (bearer "ann-token"));
  check_answer "a wrong token" (200, "hello", []) (ask page (bearer "x"));
  check_answer "somebody who may not" (200, "hello", [])
    (ask ~check:(Auth.only is_admin by_token) page (bearer "bob-token"));
  let down = Auth.bearer (fun _ -> Error (Auth.Answer (Kirin.Response.empty `Service_unavailable))) in
  check_answer "another answer" (503, "", []) (ask ~check:down page (bearer "x"));
  check (list string) "the same page for everybody" [ "public, max-age=60" ]
    (cache_control (ask for_all []));
  check bool "nothing said about it" true (is_private (ask page []));
  check bool "the page of one user" true (is_private (ask for_all (bearer "ann-token")));
  check (list string) "Vary" [ "authorization" ] (names "vary" (ask for_all []))

exception No_article of string

(* A page about an exception can say as much about the user as any other one, and a shared
   cache may keep a 404 that does not forbid it. *)
let test_exceptions () =
  let on_exception req exn backtrace =
    match exn with
    | No_article name -> Kirin.html ~status:`Not_found (name ^ " has no such article")
    | exn -> Kirin.Router.on_exception req exn backtrace
  in
  let ask rule headers =
    let article user _req = raise (No_article user.name) in
    let app = Kirin.router ~on_exception [ Kirin.get "/" (rule article) ] in
    Kirin.Server.answer app (request headers)
  in
  let for_somebody handler = Auth.optional by_token (fun user -> handler (Option.value user ~default:bob)) in
  let check_private what resp =
    check_answer what (404, "ann has no such article", []) resp;
    check (list string) (what ^ ": Cache-Control") [ "private, no-store" ] (cache_control resp);
    check (list string) (what ^ ": Vary") [ "authorization" ] (names "vary" resp)
  in
  check_private "require" (ask (Auth.require by_token) (bearer "ann-token"));
  check_private "optional" (ask for_somebody (bearer "ann-token"));
  check bool "nobody" true (is_private (ask for_somebody []))

(* {1 Routes} *)

(* The functions of the documentation. With them, a route without a rule is no
   program. *)
let get path rule handler = Kirin.get path (rule handler)

let test_routes () =
  let runs = ref 0 in
  let account user req = incr runs; greet user req in
  let app =
    Kirin.router
      [
        get "/" Auth.everyone (fun _req -> Kirin.text "hello");
        get "/account" (Auth.require ~login:"/login" by_token) account;
      ]
  in
  let ask target headers = app (request ~target headers) in
  check_answer "everybody" (200, "hello", []) (ask "/" []);
  check bool "it can be cached" true (cache_control (ask "/" []) = []);
  check int "refused" 401 (Response.status_code (ask "/account" []));
  check int "the handler did not run" 0 !runs;
  check_answer "let in" (hello "bob") (ask "/account" (bearer "bob-token"));
  check int "once" 1 !runs

(* One check in front of many routes, whose handlers do not ask who it is. *)
let test_scope () =
  let admins_only handler = Auth.require (Auth.only is_admin by_token) (fun _admin -> handler) in
  let app =
    Kirin.router
      (Kirin.get "/" (fun _req -> Kirin.text "hello")
       :: Kirin.scope "/admin" [ admins_only ]
            [ Kirin.get "/users" (fun _req -> Kirin.text "ann, bob") ])
  in
  let ask target headers = app (request ~target headers) in
  check_answer "outside" (200, "hello", []) (ask "/" []);
  check_answer "nobody" (unknown [ {|Bearer realm="api"|} ]) (ask "/admin/users" []);
  check_answer "a member" forbidden (ask "/admin/users" (bearer "bob-token"));
  check_answer "an admin" (200, "ann, bob", []) (ask "/admin/users" (bearer "ann-token"))

(* {1 Routes that say who may ask} *)

module Api = Kirin.Api

let route_for check = Api.get "/" (Auth.input check) ~answers:[ Api.data ~content_type:"text/plain" `OK ] greet

let test_input () =
  let ask check headers = Kirin.router [ route_for check ] (request headers) in
  check_answer "somebody" (hello "ann") (ask by_token (bearer "ann-token"));
  check_answer "nobody" (unknown [ {|Bearer realm="api"|} ]) (ask by_token []);
  check_answer "a member" forbidden (ask (Auth.only is_admin by_token) (bearer "bob-token"));
  check bool "no other user gets the answer" true (is_private (ask by_token (bearer "ann-token")))

(* What the document says that a request needs: one of these lists, and all names in it. *)
let test_credentials () =
  let check_credentials what wanted check_of_user =
    let requirements =
      Yojson.Safe.Util.(
        Api.to_json ~title:"" ~version:"" [ route_for check_of_user ]
        |> member "paths" |> member "/" |> member "get" |> member "security" |> to_list
        |> List.map (fun requirement -> List.map fst (to_assoc requirement)))
    in
    check (list (list string)) what wanted requirements
  in
  let mine ?credentials reads =
    Auth.make ?credentials ~reads ~challenge:("Negotiate", []) (fun _ -> Error Auth.Unknown)
  in
  check_credentials "a token" [ [ "authorization_bearer" ] ] by_token;
  check_credentials "a key" [ [ "header_x-api-key" ] ] by_key;
  check_credentials "one of the two" [ [ "authorization_bearer" ]; [ "header_x-api-key" ] ]
    (Auth.first [ by_token; by_key ]);
  check_credentials "with conditions" [ [ "authorization_bearer" ] ]
    (Auth.only is_admin (Auth.and_then Result.ok by_token));
  check_credentials "the scheme of the challenge" [ [ "authorization_negotiate" ] ] (mine [ "authorization" ]);
  check_credentials "what the application says" [ [ "cookie_me" ] ]
    (mine [ "Authorization" ] ~credentials:[ Api.Cookie "me" ]);
  List.iter
    (fun (what, unknown) ->
      match Auth.input unknown with
      | (_ : user Api.input) -> failf "%s: accepted" what
      | exception Invalid_argument _ -> ())
    [
      "another header", mine [ "X-Ticket" ];
      "two headers", mine [ "Authorization"; "X-Ticket" ];
      "one of several", Auth.first [ by_token; mine [ "X-Ticket" ] ];
      "with a condition", Auth.only is_admin (mine [ "X-Ticket" ]);
    ]

let () =
  run "Kirin_auth.Auth"
    [
      ( "checks",
        [
          test_case "bearer" `Quick test_bearer;
          test_case "API key" `Quick test_api_key;
          test_case "challenge" `Quick test_challenge;
        ] );
      ( "combined",
        [
          test_case "and_then, only" `Quick test_combine;
          test_case "first" `Quick test_first;
          test_case "run" `Quick test_run;
        ] );
      ("refusals", [ test_case "errors of the application" `Quick test_own_errors ]);
      ( "login page",
        [
          test_case "who is sent there" `Quick test_login_page;
          test_case "not a path" `Quick test_not_a_login_page;
        ] );
      ( "caches",
        [
          test_case "require" `Quick test_caches;
          test_case "optional" `Quick test_optional;
          test_case "exceptions" `Quick test_exceptions;
        ] );
      ( "routes",
        [
          test_case "each has a rule" `Quick test_routes;
          test_case "a scope" `Quick test_scope;
          test_case "an input" `Quick test_input;
          test_case "credentials in the document" `Quick test_credentials;
        ] );
    ]
