(* GraphQL over HTTP: methods, media types, statuses, and who may change something. *)

open Graphql_support

(* -- an application ------------------------------------------------------------------------ *)

(* It counts how often its mutation ran, and how often a context was made. The context is the
   name of the user, from a header. *)
type app = {
  ask : Kirin.Request.t -> Kirin.Response.t;
  runs : int ref;
  contexts : int ref;
}

let schema runs =
  let constant name typ value = G.field name ~typ ~args:G.Arg.[] ~resolve:(fun _ () -> value) in
  let user =
    G.obj "User"
      ~fields:
        [ constant "id" (G.non_null G.int) 1;
          G.field "name" ~typ:(G.non_null G.string) ~args:G.Arg.[]
            ~resolve:(fun info () -> info.ctx) ]
  in
  let breaking = G.Arg.scalar "Breaking" ~coerce:(fun _ -> failwith "a secret") in
  let no = Error (G.error "no") in
  G.schema
    [ constant "me" (G.non_null user) ();
      G.field "hello" ~typ:(G.non_null G.string)
        ~args:G.Arg.[ arg' "name" ~typ:string ~default:(`String "everybody") ]
        ~resolve:(fun info () whom -> Printf.sprintf "%s says hello to %s" info.ctx whom);
      G.io_field "no" ~typ:G.int ~args:G.Arg.[] ~resolve:(fun _ () -> no);
      G.io_field "never" ~typ:(G.non_null G.int) ~args:G.Arg.[] ~resolve:(fun _ () -> no);
      G.field "breaking" ~typ:G.int
        ~args:G.Arg.[ arg "value" ~typ:breaking ]
        ~resolve:(fun _ () _ -> None) ]
    ~mutations:
      [ G.field "count" ~typ:(G.non_null G.int) ~args:G.Arg.[] ~resolve:(fun _ () ->
          incr runs;
          !runs) ]

let path = "/graphql"

let app ?limits ?introspection () =
  let runs = ref 0 and contexts = ref 0 in
  let context req =
    incr contexts;
    Option.value (Kirin.Request.header "x-user" req) ~default:"nobody"
  in
  let routes = G.routes path ?limits ?introspection ~context (schema runs) in
  { ask = Kirin.router routes; runs; contexts }

(* -- requests ------------------------------------------------------------------------------ *)

let get ?(meth = `GET) ?headers parameters =
  let parameter (name, value) = name ^ "=" ^ encode value in
  Kirin.Request.make ?headers meth
    (path ^ "?" ^ String.concat "&" (List.map parameter parameters))

let query ?meth ?headers document = get ?meth ?headers [ ("query", document) ]

let with_body ?(headers = []) ?(content_type = Some "application/json") ?(meth = `POST) body =
  let content_type = Option.map (fun value -> ("Content-Type", value)) content_type in
  Kirin.Request.make ~headers:(Option.to_list content_type @ headers) ~body meth path

let request ?(more = []) document = to_text (`Assoc (("query", `String document) :: more))
let post ?headers ?more document = with_body ?headers (request ?more document)
let accept media_type = [ ("Accept", media_type) ]

(* -- what they get ------------------------------------------------------------------------- *)

let json = "application/json"
let graphql = "application/graphql-response+json"
let bad_request = refusal "BAD_REQUEST"

let check name (status, media_type, expected) response =
  Alcotest.(check int) (name ^ ", status") status (Kirin.Response.status_code response);
  Alcotest.(check (option string)) (name ^ ", media type")
    (Some (media_type ^ "; charset=utf-8"))
    (Kirin.Response.header "content-type" response);
  Alcotest.(check (option string)) (name ^ ", for caches") (Some "accept")
    (Kirin.Response.header "vary" response);
  check_json name expected (Yojson.Safe.from_string (Kirin.Response.body_to_string response))

let check_header name header expected response =
  Alcotest.(check (option string)) (name ^ ", " ^ header) (Some expected)
    (Kirin.Response.header header response)

(* -- answers ------------------------------------------------------------------------------- *)

let get_and_post () =
  let app = app () in
  let check name ?headers ?(variables = "{}") ?(operation_name = "") document expected =
    let expected = (200, json, data expected) in
    check (name ^ ", GET") expected
      (app.ask
         (get ?headers
            [ ("query", document); ("variables", variables); ("operationName", operation_name) ]));
    let more =
      [ ("variables", Yojson.Safe.from_string variables);
        ("operationName", `String operation_name) ]
    in
    check (name ^ ", POST") expected (app.ask (post ?headers document ~more))
  in
  check "a query" "{ hello }" {|{"hello": "nobody says hello to everybody"}|};
  check "the context" "{ hello me { name } }" ~headers:[ ("x-user", "Ann") ]
    {|{"hello": "Ann says hello to everybody", "me": {"name": "Ann"}}|};
  check "variables" "query ($n: String!) { hello(name: $n) }" ~variables:{|{"n": "100%, + 가"}|}
    {|{"hello": "nobody says hello to 100%, + 가"}|};
  check "a name" "query a { hello } query b { me { id } }" ~operation_name:"b"
    {|{"me": {"id": 1}}|}

(* What is optional can be empty in a query string and null in JSON. *)
let nothing () =
  let app = app () in
  let expected = (200, json, data {|{"me": {"id": 1}}|}) in
  let document = "{ me { id } }" in
  check "in a query string" expected
    (app.ask
       (get
          [ ("query", document); ("variables", ""); ("operationName", ""); ("extensions", "") ]));
  check "null in a query string" expected
    (app.ask (get [ ("query", document); ("variables", "null") ]));
  check "null" expected
    (app.ask
       (post document
          ~more:[ ("variables", `Null); ("operationName", `Null); ("extensions", `Null) ]));
  check "what nobody knows" expected
    (app.ask
       (post document
          ~more:[ ("extensions", `Assoc [ ("persistedQuery", `Int 1) ]); ("id", `Int 7) ]))

(* Each row is one of the outcomes, with the status for application/json and that for
   application/graphql-response+json. Whatever is no 2xx has the second media type. *)
let statuses () =
  let app = app () in
  let no path = error "no" ~path in
  let v = "query ($v: Int!) { me { id } }" in
  let two = "query a { hello } query b { hello }" in
  List.iter
    (fun (name, req, for_json, for_graphql, expected) ->
      let check media_type status =
        let answered_as = if status < 300 then media_type else graphql in
        check (name ^ ", " ^ media_type) (status, answered_as, expected)
          (app.ask (req (accept media_type)))
      in
      check json for_json;
      check graphql for_graphql)
    [ ( "data", (fun headers -> post "{ me { id } }" ~headers), 200, 200,
        data {|{"me": {"id": 1}}|} );
      ( "an error and data", (fun headers -> post "{ no }" ~headers), 200, 294,
        partial [ no {|["no"]|} ] {|{"no": null}|} );
      ( "an error and no data", (fun headers -> post "{ never }" ~headers), 200, 294,
        partial [ no {|["never"]|} ] "null" );
      ( "no JSON", (fun headers -> with_body "{" ~headers), 400, 400,
        bad_request "The body is not JSON: byte 1: the text ends too early" );
      ( "no request", (fun headers -> with_body "{}" ~headers), 422, 422,
        bad_request "query is missing" );
      ( "no document", (fun headers -> post "{" ~headers), 400, 400,
        refusal "GRAPHQL_PARSE_FAILED" "Line 1 col 2: Syntax error" );
      ( "an empty one", (fun headers -> query "" ~headers), 400, 400,
        refusal "GRAPHQL_PARSE_FAILED" "Line 1 col 1: Syntax error" );
      ( "not of this schema", (fun headers -> query "{ you }" ~headers), 422, 422,
        invalid "Query has no field you" );
      ( "no operation", (fun headers -> post two ~headers), 422, 422,
        refusal "OPERATION_RESOLUTION_FAILURE"
          "The document has several operations, so operationName has to say which" );
      ( "wrong variables", (fun headers -> post v ~headers), 422, 422,
        refusal "BAD_USER_INPUT" "The variable $v is required" );
      ( "a mistake of the application",
        (fun headers -> post "{ breaking(value: 1) }" ~headers), 500, 500,
        refusal "INTERNAL_SERVER_ERROR" "Internal server error" ) ]

let media_types () =
  let app = app () in
  let ask headers = app.ask (query "{ me { id } }" ~headers) in
  let answered_as media_type accept_header =
    check accept_header (200, media_type, data {|{"me": {"id": 1}}|}) (ask (accept accept_header))
  in
  check "no Accept" (200, json, data {|{"me": {"id": 1}}|}) (ask []);
  List.iter (answered_as json)
    [ "*/*"; "application/*"; "application/json"; "text/html, */*;q=0.1";
      "Application/JSON; q=0.5";
      "application/graphql-response+json;q=0.5, application/json" ];
  List.iter (answered_as graphql)
    [ "application/graphql-response+json";
      "application/graphql-response+json, application/json;q=0.9";
      "application/graphql-response+json; charset=utf-8, application/json; charset=utf-8" ];
  List.iter
    (fun accept_header ->
      check accept_header
        ( 406, graphql,
          bad_request
            "Accept has none of the media types application/json, \
             application/graphql-response+json, text/event-stream" )
        (ask (accept accept_header)))
    [ "text/html"; "application/xml, image/*"; "*/*;q=0" ]

(* -- requests that are none ---------------------------------------------------------------- *)

let wrong_parameters () =
  let app = app () in
  let mutation = "mutation { count }" in
  let refused name message req = check name (422, graphql, bad_request message) (app.ask req) in
  List.iter
    (fun value ->
      let name = to_text value in
      List.iter
        (fun field ->
          refused (field ^ ": " ^ name) (field ^ " has to be an object")
            (post mutation ~more:[ (field, value) ]);
          refused (field ^ " in a query string: " ^ name) (field ^ " has to be an object")
            (get [ ("query", "{ hello }"); (field, name) ]))
        [ "variables"; "extensions" ])
    [ `String {|{"name": "Ann"}|}; `List []; `Int 0; `Bool false ];
  List.iter
    (fun value ->
      refused ("operationName: " ^ to_text value) "operationName has to be a text"
        (post mutation ~more:[ ("operationName", value) ]))
    [ `Int 0; `List [ `String "a" ]; `Assoc [] ];
  refused "query" "query has to be a text" (with_body {|{"query": ["mutation { count }"]}|});
  refused "null" "query is missing" (with_body {|{"query": null}|});
  refused "no query" "query is missing" (Kirin.Request.make `GET path);
  refused "no object" "A request has to be an object, with the document as query"
    (with_body {|"mutation { count }"|});
  (* Somebody in front of this server may have looked at the other one. *)
  refused "two in JSON" "query is there more than once"
    (with_body {|{"query": "{ hello }", "query": "mutation { count }"}|});
  refused "two in a query string" "variables is there more than once"
    (get [ ("query", "{ hello }"); ("variables", "{}"); ("variables", "{}") ]);
  check "variables that are not JSON"
    (400, graphql, bad_request "variables is not JSON: byte 1: the text ends too early")
    (app.ask (get [ ("query", "{ hello }"); ("variables", "{") ]));
  Alcotest.(check (pair int int)) "nothing ran" (0, 0) (!(app.runs), !(app.contexts))

(* An answer is JSON also for a document with characters that none has. *)
let other_characters () =
  let app = app () in
  check "a letter"
    (400, graphql, refusal "GRAPHQL_PARSE_FAILED" {|Line 1 col 4: Unexpected char: \195|})
    (app.ask (post "{ ä }"));
  check "bytes that are no character"
    (400, graphql, bad_request "The body is not JSON: byte 11: not valid UTF-8")
    (app.ask (with_body "{\"query\": \"\xff\"}"))

(* -- who may change something -------------------------------------------------------------- *)

let mutation = "mutation { count }"
let both = "query a { hello } mutation b { count }"

let only_a_post_changes () =
  let app = app () in
  let check_refused name req =
    let response = app.ask req in
    check name (405, graphql, bad_request "A mutation has to be a POST") response;
    check_header name "allow" "POST" response;
    Alcotest.(check (pair int int)) (name ^ ", nothing ran") (0, 0) (!(app.runs), !(app.contexts))
  in
  check_refused "GET" (query mutation);
  check_refused "HEAD" (query mutation ~meth:`HEAD);
  check_refused "a wrong one" (query "mutation { nonsense }");
  check_refused "one of two operations" (get [ ("query", both); ("operationName", "b") ]);
  check "a GET with a body" (422, graphql, bad_request "query is missing")
    (app.ask (with_body (request mutation) ~meth:`GET));
  Alcotest.(check int) "still nothing ran" 0 !(app.runs);
  check "a POST" (200, json, data {|{"count": 1}|}) (app.ask (post mutation))

let other_methods () =
  let app = app () in
  let ask meth = app.ask (query "{ hello }" ~meth) in
  Alcotest.(check int) "HEAD" 200 (Kirin.Response.status_code (ask `HEAD));
  List.iter
    (fun (meth, status) ->
      let name = Http.Method.to_string meth and response = ask meth in
      Alcotest.(check int) name status (Kirin.Response.status_code response);
      check_header name "allow" "GET, HEAD, OPTIONS, POST" response)
    [ (`OPTIONS, 204); (`PUT, 405); (`DELETE, 405) ];
  let alone = G.handler ~context:(fun _ -> "") (schema (ref 0)) in
  let response = alone (query "{ hello }" ~meth:`PUT) in
  let expected = (405, graphql, bad_request "A request has to be a GET or a POST") in
  check "the handler alone" expected response;
  check_header "the handler alone" "allow" "GET, HEAD, POST" response

(* What a page of another site can send with the cookies of a user: a form has one of three
   types, and a script may leave the type out. This is the body of
   <form enctype="text/plain"> whose field has a name that ends in ["x":"] and the value ["}]. *)
let form_with_json = {|{"query":"mutation { count }","x":"="}|} ^ "\r\n"

let only_json () =
  let app = app ~limits:{ G.default_limits with batch = 2 } () in
  let array = "[" ^ form_with_json ^ "]" in
  List.iter
    (fun content_type ->
      let name = Option.value content_type ~default:"no type" in
      List.iter
        (fun body ->
          let response = app.ask (with_body body ~content_type) in
          check name (415, graphql, bad_request "The Content-Type has to be application/json")
            response;
          check_header name "accept" json response)
        [ form_with_json; array ])
    [ None; Some "text/plain"; Some "application/x-www-form-urlencoded";
      Some "multipart/form-data; boundary=x"; Some "text/plain; application/json";
      Some "application/jsonl"; Some "application/graphql"; Some "" ];
  Alcotest.(check int) "nothing ran" 0 !(app.runs);
  List.iteri
    (fun before content_type ->
      check content_type
        (200, json, data (Printf.sprintf {|{"count": %d}|} (before + 1)))
        (app.ask (with_body form_with_json ~content_type:(Some content_type))))
    [ "application/json"; "application/json; charset=utf-8"; "Application/JSON ;charset=UTF-8" ]

(* -- the schema, and the application ------------------------------------------------------- *)

let introspection () =
  let off = app ~introspection:false () and on = app () in
  let refused =
    (422, graphql, invalid "This server does not answer questions about its schema")
  in
  List.iter
    (fun document ->
      check (document ^ ", GET") refused (off.ask (query document));
      check (document ^ ", POST") refused (off.ask (post document));
      Alcotest.(check int) (document ^ ", when it is on") 200
        (Kirin.Response.status_code (on.ask (post document))))
    [ "{ __schema { queryType { name } } }"; {|{ __type(name: "User") { name } }|};
      "{ hello s: __schema { queryType { name } } }";
      "{ ... { ... { __schema { queryType { name } } } } }";
      "{ ...f } fragment f on Query { __schema { queryType { name } } }" ];
  check "the names of types are no secret"
    (200, json, data {|{"__typename": "Query", "me": {"__typename": "User"}}|})
    (off.ask (post "{ __typename me { __typename } }"));
  check "neither is the word"
    (200, json, data {|{"hello": "nobody says hello to __schema"}|})
    (off.ask (post {|{ hello(name: "__schema") }|}))

(* Inside of hx-boost a click on a link is enough, and htmx puts the answer into the page. *)
let no_elements () =
  let app = app () in
  let whom = "<img src=x onerror='a && b'>" in
  let answer = app.ask (query (Printf.sprintf "{ hello(name: %s) }" (quoted whom))) in
  let greeting = quoted ("nobody says hello to " ^ whom) in
  check "whoever reads JSON gets the same value"
    (200, json, data (Printf.sprintf {|{"hello": %s}|} greeting))
    answer;
  Alcotest.(check bool) "and there is no element in it" false
    (String.exists (String.contains "<>&") (Kirin.Response.body_to_string answer))

(* The routes are inside of [Kirin.compress], and what a client gets depends on two of its
   headers then. *)
let behind_compress () =
  let app = Kirin.compress (app ()).ask in
  let whom = repeat 200 "0123456789" in
  let document = Printf.sprintf "{ hello(name: %s) }" (quoted whom) in
  let expected = data (Printf.sprintf {|{"hello": "nobody says hello to %s"}|} whom) in
  List.iter
    (fun media_type ->
      let headers = ("Accept-Encoding", "gzip") :: accept media_type in
      let response = app (post document ~headers) in
      check_header media_type "content-encoding" "gzip" response;
      check_header media_type "vary" "accept, Accept-Encoding" response;
      check_json media_type expected
        (Yojson.Safe.from_string
           (Test_responses.gunzip (Kirin.Response.body_to_string response))))
    [ json; graphql ]

exception Not_logged_in

(* An application may refuse a request here, so this is no error of a field. *)
let context_that_raises () =
  let runs = ref 0 in
  let routes = G.routes path ~context:(fun _ -> raise Not_logged_in) (schema runs) in
  let on_exception _ exn _ =
    match exn with
    | Not_logged_in -> Kirin.Response.problem `Unauthorized
    | _ -> Kirin.Response.problem `Internal_server_error
  in
  let ask = Kirin.Server.answer (Kirin.router ~on_exception routes) in
  Alcotest.(check int) "a mutation" 401 (Kirin.Response.status_code (ask (post mutation)));
  Alcotest.(check int) "nothing ran" 0 !runs;
  check "what does not run needs no context" (422, graphql, invalid "Query has no field you")
    (ask (post "{ you }"))

let () =
  Alcotest.run "GraphQL over HTTP"
    [ ( "answers",
        [ case "GET and POST" get_and_post; case "nothing" nothing; case "statuses" statuses;
          case "media types" media_types; case "no elements" no_elements;
          case "behind compress" behind_compress ] );
      ( "refused",
        [ case "wrong parameters" wrong_parameters;
          case "other characters" other_characters ] );
      ( "changes",
        [ case "only a POST changes something" only_a_post_changes;
          case "other methods" other_methods;
          case "a POST has to be JSON" only_json ] );
      ( "the application",
        [ case "introspection" introspection; case "context" context_that_raises ] ) ]
