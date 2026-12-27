(** {!Kirin.Api}: what a route reads, what the router does with it, and what a test can ask
    about an answer. The document is in [test_openapi.ml]. *)

open Alcotest
module Api = Kirin.Api
module Request = Kirin.Request
module Response = Kirin.Response
module Schema = Kirin.Schema

let in_text = [ Api.data ~content_type:"text/plain" `OK ]
let say text _req = Kirin.text text

(* A body of JSON, with the header that says so. *)
let sends ?(headers = []) body = (("content-type", "application/json") :: headers, body)

let ask (app : Kirin.handler) ?(sends = ([], "")) meth target =
  let headers, body = sends in
  app (Request.make meth target ~headers ~body)

(* Which fields are wrong, and how, such as "id type_error". *)
let mistakes response =
  match Response.body response with
  | Problem problem ->
    let open Yojson.Safe.Util in
    Kirin.Problem.to_json ~status:(Response.status response) problem
    |> member "errors" |> to_list
    |> List.map (fun error -> to_string (member "path" error) ^ " " ^ to_string (member "code" error))
  | String _ | Stream _ | Upgrade _ -> fail "no problem"

let check_text what expected response =
  check (pair int string) what (200, expected) (Response.status_code response, Response.body_to_string response)

let check_refused what expected response =
  check int (what ^ ": status") 400 (Response.status_code response);
  check (list string) what expected (mistakes response)

(* {1 Reading} *)

let rename =
  Api.put "/teams/:team/users/:id"
    Api.(
      let+ team, id =
        path
          Schema.(
            let+ id = field "id" (int ~minimum:1 ())
            and+ team = field "team" (string ()) in
            (team, id))
      and+ dry_run = query Schema.(field ~default:false "dry_run" bool)
      and+ trace = header Schema.(optional_field "X-Trace" (string ()))
      and+ name =
        json
          Schema.(
            obj
              (let+ first = field "first" (string ())
               and+ last = field "last" (string ()) in
               first ^ " " ^ last))
      in
      Printf.sprintf "%s %d %b %s %s" team id dry_run (Option.value trace ~default:"-") name)
    ~answers:in_text say

let ann = sends {|{"first":"Ann","last":"Lee"}|}

let every_part () =
  let app = Kirin.router [ rename ] in
  check_text "all of them" "a 7 true t1 Ann Lee"
    (ask app `PUT "/teams/a/users/7?dry_run=true"
       ~sends:(sends ~headers:[ ("x-trace", "t1") ] {|{"first":"Ann","last":"Lee"}|}));
  check_text "what may be missing" "a b 7 false - Ann Lee" (ask app `PUT "/teams/a%20b/users/7" ~sends:ann)

let one_input_after_the_other () =
  let app = Kirin.router [ rename ] in
  check_refused "the path is the first one" [ "id type_error" ]
    (ask app `PUT "/teams/a/users/x?dry_run=5" ~sends:(sends "[]"));
  check_refused "then the query" [ "dry_run type_error" ]
    (ask app `PUT "/teams/a/users/7?dry_run=5" ~sends:(sends "[]"));
  check_refused "all errors of one input" [ "first type_error"; "last required_field" ]
    (ask app `PUT "/teams/a/users/7" ~sends:(sends {|{"first":1}|}))

let header_fields () =
  let app =
    Kirin.router [ Api.get "/" Api.(header Schema.(field "X-Count" (int ()))) ~answers:in_text (fun n -> say (string_of_int n)) ]
  in
  let sent headers = ask app `GET "/" ~sends:(headers, "") in
  check_text "their names ignore case" "3" (sent [ ("x-COUNT", "3") ]);
  check_refused "missing" [ "X-Count required_field" ] (sent []);
  check_refused "twice" [ "X-Count repeated_field" ] (sent [ ("x-count", "3"); ("X-Count", "4") ])

let a_form () =
  let photo =
    Api.(
      form
        Schema.(
          let+ title = field "title" (string ())
          and+ file = field "photo" file in
          title ^ ": " ^ file.Kirin.Multipart.content))
  in
  let app = Kirin.router [ Api.post "/" photo ~answers:in_text say ] in
  let part name more content =
    Printf.sprintf "--b\r\nContent-Disposition: form-data; name=\"%s\"%s\r\n\r\n%s\r\n" name more content
  in
  let send parts =
    let body = String.concat "" parts ^ "--b--\r\n" in
    ask app `POST "/" ~sends:([ ("content-type", "multipart/form-data; boundary=b") ], body)
  in
  let photo = part "photo" "; filename=\"cat.png\"" "bytes" in
  check_text "a file" "A cat: bytes" (send [ part "title" "" "A cat"; photo ]);
  check_text "a script that gives each part a type" "A cat: bytes"
    (send [ part "title" "; filename=\"blob\"\r\nContent-Type: text/plain" "A cat"; photo ]);
  check_refused "a form without files" [ "photo required_field" ]
    (ask app `POST "/" ~sends:([ ("content-type", "application/x-www-form-urlencoded") ], "title=A+cat"));
  check int "another type" 415 (Response.status_code (ask app `POST "/" ~sends:(sends "{}")))

(* A rule of an application, which counts how often it was asked. *)
let your_own () =
  let asked = ref 0 and reads = ref 0 in
  let shop =
    Api.custom (fun continue req ->
      incr asked;
      match Request.header "x-shop" req with
      | Some shop -> continue shop req |> Response.set_header "x-shop" shop
      | None -> Kirin.not_found ())
  in
  let counted = Schema.map (fun value -> incr reads; Ok value) Schema.bool in
  let route =
    Api.post "/"
      Api.(
        let+ shop = shop
        and+ value = json counted in
        Printf.sprintf "%s %b" shop value)
      ~answers:in_text say
  in
  let app = Kirin.router [ route ] in
  let response = ask app `POST "/" ~sends:(sends ~headers:[ ("x-shop", "a") ] "true") in
  check_text "its value" "a true" response;
  check (option string) "what it does with the answer" (Some "a") (Response.header "x-shop" response);
  check int "its own answer" 404 (Response.status_code (ask app `POST "/" ~sends:(sends "true")));
  check int "each request" 2 !asked;
  check int "nothing is read after it has answered" 1 !reads

(* {1 The router} *)

let marked = Kirin.on_response (fun _req response -> Response.set_header "x-scope" "a" response)

(* The routes of an application, made in one of the two ways. *)
let routes route =
  [ route `GET "/" []; route `GET "/users/" []; route `DELETE "/users/:id" [ "id" ]; route `GET "/users/new" [] ]
  @ Kirin.scope "/teams/:team" [ marked ]
      [ route `GET "/" [ "team" ]; route `POST "/users/:id" [ "team"; "id" ] ]
  @ Kirin.through [ marked ] [ route `HEAD "/only-head" []; route `GET "/users/:id/photo" [ "id" ] ]

let show_params (req : Request.t) =
  Kirin.text (String.concat " " (List.map (fun (name, value) -> name ^ "=" ^ value) req.params))

let as_a_plain_route () =
  let described =
    routes (fun meth pattern names ->
      let one before name = Schema.(let+ () = before and+ _ = field name (string ()) in ()) in
      Api.route meth pattern
        (Api.path (List.fold_left one (Schema.return ()) names))
        ~answers:in_text
        (fun () -> show_params))
  and plain = routes (fun meth pattern _names -> Kirin.Router.route meth pattern show_params) in
  let response routes meth target =
    let response = ask (Kirin.router routes) meth target in
    ( (Response.status_code response, Response.body_to_string response),
      List.sort compare (Http.Header.to_list (Response.headers response)) )
  in
  List.iter
    (fun meth ->
      List.iter
        (fun target ->
          check
            (pair (pair int string) (list (pair string string)))
            (Http.Method.to_string meth ^ " " ^ target)
            (response plain meth target) (response described meth target))
        [ "/"; "/users"; "/users/"; "/users/7"; "/users/new"; "/users/a%2Fb/photo"; "/teams/3"; "/teams/3/";
          "/teams/3/users/7"; "/teams/3/nothing"; "/only-head"; "/nothing" ])
    [ `GET; `HEAD; `POST; `DELETE; `OPTIONS ]

(* {1 What a test can ask about an answer} *)

let user =
  Schema.(
    obj
      (let+ id = field "id" (int ())
       and+ name = field "name" (string ()) in
       (id, name)))

(* What is wrong when a route with these answers makes this response. *)
let difference ?(meth = `GET) ?(around = Fun.id) answers response =
  let input = Api.path Schema.(field "id" (int ())) in
  let routes = Kirin.through [ around ] [ Api.get "/users/:id" input ~answers (fun _id _req -> response) ] in
  let req = Request.make meth "/users/7" in
  let response = Kirin.router routes req in
  Api.differs routes req response

let has_answered = {|GET "/users/:id" has answered |}

let answers_that_differ () =
  let as_user = [ Api.answer `OK user ] in
  let check_difference what answers response expected =
    check (option string) what (Some (has_answered ^ expected)) (difference answers response)
  in
  check_difference "another status" (Api.empty `Created :: as_user) (Kirin.empty `No_content)
    "204, and has declared only 201, 200";
  check_difference "a value that does not fit" as_user
    (Kirin.json (`Assoc [ ("id", `String "7") ]))
    "200 with a body that does not fit its schema: id must be a whole number, name is required";
  check_difference "no JSON" as_user (Kirin.json_string "{")
    "200 with a body that is not JSON: byte 1: the text ends too early";
  check_difference "another type" as_user (Kirin.text "7") "200 with text/plain, and has declared application/json";
  check_difference "not in the range"
    [ Api.data ~content_type:"image/*" `OK ]
    (Kirin.text "7") "200 with text/plain, and has declared image/*";
  check_difference "no body" as_user (Kirin.empty `OK) "200 without a content type, and has declared application/json";
  check_difference "a body" [ Api.empty `OK ] (Kirin.text "7") "200 with a body, and has declared none";
  check_difference "a body that is a stream" [ Api.empty `OK ]
    (Kirin.stream (fun send -> send "7"))
    "200 with a body, and has declared none";
  check_difference "an error in words" as_user
    (Kirin.text ~status:`Bad_gateway "Oh.")
    "502 with text/plain, and has declared application/problem+json";
  check_difference "a problem and something else"
    [ Api.problem `Conflict ]
    (Kirin.json ~status:`Conflict (`Assoc []))
    "409 with application/json, and has declared application/problem+json";
  check_difference "a problem with errors of its own" as_user
    (Kirin.problem `Conflict ~members:[ ("errors", `String "seat") ])
    "409 with a body that does not fit its schema: errors must be a list";
  check_difference "a problem that a middleware has written" as_user
    (Kirin.data ~status:`Conflict ~content_type:"application/problem+json" {|{"status":409}|})
    "409 with a body that does not fit its schema: title is required"

let answers_that_do_not () =
  let as_user = [ Api.answer `OK user ] in
  let ann = `Assoc [ ("id", `Int 7); ("name", `String "Ann") ] in
  let check_none what found = check (option string) what None found in
  check_none "as declared" (difference as_user (Kirin.json ann));
  check_none "more than one answer" (difference (Api.empty `Accepted :: as_user) (Kirin.empty `Accepted));
  check_none "a type in the range" (difference [ Api.data ~content_type:"image/*" `OK ] (Kirin.data ~content_type:"image/png" "."));
  check_none "parameters of the type"
    (difference [ Api.data ~content_type:"text/csv; header=present" `OK ] (Kirin.data ~content_type:"Text/CSV" "a"));
  check_none "a problem" (difference as_user (Kirin.not_found ()));
  check_none "a problem in the place of another error"
    (difference [ Api.answer `Conflict user ] (Kirin.problem `Conflict));
  check_none "a problem with the errors of an input"
    (difference as_user (Kirin.Input.response (Invalid (Result.get_error (Schema.decode user `Null)))));
  check_none "a page for people who meet an error" (difference as_user (Kirin.html ~status:`Conflict "<p>Taken.</p>"));
  check_none "an error of its own" (difference [ Api.answer `Conflict user ] (Kirin.json ~status:`Conflict ann));
  check_none "a stream" (difference as_user (Kirin.stream ~headers:[ ("content-type", "application/json") ] (fun send -> send "{")));
  check_none "a compressed body"
    (difference as_user (Kirin.json_string (Kirin.Compress.(encode gzip) "{}") |> Response.set_header "content-encoding" "gzip"))

(* The router sends a HEAD to the route for GET, and a middleware answers some requests with
   less than a 200. *)
let answers_of_the_library () =
  check (option string) "HEAD" None (difference ~meth:`HEAD in_text (Kirin.empty `OK));
  check (option string) "HEAD of an error" None
    (difference ~meth:`HEAD in_text (Kirin.data ~status:`Conflict ~content_type:"application/problem+json" ""));
  check (option string) "HEAD with another status"
    (Some (has_answered ^ "202, and has declared only 200"))
    (difference ~meth:`HEAD in_text (Kirin.empty `Accepted));
  let routes = Kirin.through [ Kirin.etag ] [ Api.get "/" Api.nothing ~answers:in_text (fun () -> say "0123456789") ] in
  let ask headers =
    let req = Request.make `GET "/" ~headers in
    let response = Kirin.router routes req in
    (response, Api.differs routes req response)
  in
  let check_condition what headers status =
    let response, difference = ask headers in
    check int (what ^ ": status") status (Response.status_code response);
    check (option string) what None difference
  in
  let tag = Option.get (Response.header "etag" (fst (ask []))) in
  check_condition "a page that the client has" [ ("if-none-match", tag) ] 304;
  check_condition "a part of a page" [ ("range", "bytes=2-4") ] 206

let which_route () =
  let nothing = [ Api.empty `No_content ] in
  let described = Api.get "/a" Api.nothing ~answers:nothing (fun () -> say "a") in
  let head = Api.route `HEAD "/a" Api.nothing ~answers:in_text (fun () _req -> Kirin.empty `Accepted) in
  let routes = [ described; head; Kirin.get "/plain" (say "b") ] in
  let app = Kirin.router routes in
  let differs meth target =
    let req = Request.make meth target in
    let response = app req in
    Api.differs routes req response
  in
  check (option string) "its own" (Some {|GET "/a" has answered 200, and has declared only 204|}) (differs `GET "/a");
  check (option string) "one for HEAD" (Some {|HEAD "/a" has answered 202, and has declared only 200|})
    (differs `HEAD "/a");
  check (option string) "one that has declared nothing" None (differs `GET "/plain");
  check (option string) "none" None (differs `GET "/nothing");
  let below = Kirin.scope "/v1" [] routes in
  let req = Request.make `GET "/v1/a" in
  let response = Kirin.router below req in
  check (option string) "the list that the router gets" (Some {|GET "/v1/a" has answered 200, and has declared only 204|})
    (Api.differs below req response);
  check (option string) "a list without the prefix does not have the route" None (Api.differs routes req response);
  let refuses _handler _req = Kirin.text ~status:`Forbidden "No." in
  check (option string) "a middleware of the route"
    (Some (has_answered ^ "403 with text/plain, and has declared application/problem+json"))
    (difference ~around:refuses nothing (Kirin.empty `No_content))

let () =
  let quick name test = test_case name `Quick test in
  run "Kirin.Api"
    [
      ( "reading",
        [
          quick "every part of a request" every_part;
          quick "one input after the other" one_input_after_the_other;
          quick "headers" header_fields; quick "a form" a_form; quick "a rule of your own" your_own;
        ] );
      ("the router", [ quick "as a plain route" as_a_plain_route ]);
      ( "differs",
        [
          quick "answers that differ" answers_that_differ; quick "answers that do not" answers_that_do_not;
          quick "answers of the library" answers_of_the_library; quick "which route" which_route;
        ] );
    ]
