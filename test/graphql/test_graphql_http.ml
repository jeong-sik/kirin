(* GraphQL over HTTP: who may change something, and what a document may ask for. *)

module G = Kirin_graphql

(* A schema that counts how often its mutation and its subscription ran. The context is the
   name of the user, from a header. *)
type app = {
  answer : Kirin.Request.t -> Kirin.Response.t;
  runs : int ref;
}

let user_of_request req = Option.value (Kirin.Request.header "x-user" req) ~default:"nobody"

let schema runs =
  let name { G.Schema.ctx; _ } _ = ctx in
  let user =
    G.obj "User"
      ~fields:
        [ G.field "id" ~typ:(G.non_null G.int) ~args:G.Arg.[] ~resolve:(fun _ () -> 1);
          G.field "name" ~typ:(G.non_null G.string) ~args:G.Arg.[] ~resolve:name ]
  in
  let greeting { G.Schema.ctx; _ } () whom =
    Printf.sprintf "%s says hello to %s" ctx (Option.value whom ~default:"everybody")
  in
  let count () =
    incr runs;
    !runs
  in
  G.schema
    ~mutations:
      [ G.field "count" ~typ:(G.non_null G.int) ~args:G.Arg.[] ~resolve:(fun _ () -> count ()) ]
    ~subscriptions:
      [ G.subscription_field "counts" ~typ:(G.non_null G.int) ~args:G.Arg.[]
          ~resolve:(fun _ -> Ok (Seq.return (count ()))) ]
    [ G.field "me" ~typ:(G.non_null user) ~args:G.Arg.[] ~resolve:(fun _ () -> ());
      G.field "hello" ~typ:(G.non_null G.string)
        ~args:G.Arg.[ arg "name" ~typ:string ]
        ~resolve:greeting ]

let app ?enable_introspection () =
  let runs = ref 0 in
  { answer = G.handler ?enable_introspection (schema runs) ~context:user_of_request; runs }

(* -- requests ---------------------------------------------------------------- *)

let encode text =
  String.to_seq text
  |> Seq.map (fun c -> Printf.sprintf "%%%02X" (Char.code c))
  |> List.of_seq |> String.concat ""

let path = "/graphql"

let in_query ?(meth = `GET) ?headers ?operation_name ?variables document =
  let parameter (name, value) =
    Option.map (fun value -> Printf.sprintf "%s=%s" name (encode value)) value
  in
  let parameters =
    [ ("query", Some document); ("operationName", operation_name); ("variables", variables) ]
  in
  Kirin.Request.make ?headers meth
    (path ^ "?" ^ String.concat "&" (List.filter_map parameter parameters))

let request ?operation_name ?variables document : Yojson.Safe.t =
  let field name = Option.map (fun value -> (name, value)) in
  `Assoc
    (("query", `String document)
     :: List.filter_map Fun.id
          [ field "operationName" (Option.map (fun name -> `String name) operation_name);
            field "variables" (Option.map Yojson.Safe.from_string variables) ])

let with_body ?(headers = []) ?content_type meth body =
  let content_type = Option.map (fun value -> ("Content-Type", value)) content_type in
  Kirin.Request.make ~headers:(Option.to_list content_type @ headers) ~body meth path

let post_json ?headers json =
  with_body ?headers ~content_type:"application/json" `POST (Yojson.Safe.to_string json)

let post ?headers ?operation_name ?variables document =
  post_json ?headers (request ?operation_name ?variables document)

let body response =
  match Kirin.Response.body response with
  | String body -> body
  | Stream _ | Upgrade _ | Problem _ -> Alcotest.fail "the body is not a string"

let check_answer name (status, expected) response =
  Alcotest.(check (pair int string)) name (status, expected)
    (Kirin.Response.status_code response, body response)

let error message = Printf.sprintf {|{"errors":[{"message":%s}]}|} (Yojson.Safe.to_string (`String message))

(* -- who may change something ------------------------------------------------ *)

let check_needs_post name app req =
  let response = app.answer req in
  check_answer name (405, error "A mutation needs a POST") response;
  Alcotest.(check (option string)) (name ^ ", the method to use") (Some "POST")
    (Kirin.Response.header "allow" response);
  Alcotest.(check int) (name ^ ", nothing ran") 0 !(app.runs)

let mutation = "mutation { count }"
let both = "query a { hello } mutation b { count }"

let only_a_post_changes () =
  let app = app () in
  List.iter
    (fun meth -> check_needs_post (Http.Method.to_string meth) app (in_query ~meth mutation))
    [ `GET; `HEAD; `PUT; `DELETE; `OPTIONS ];
  check_needs_post "one of two operations" app (in_query both ~operation_name:"b");
  check_answer "the other one" (200, {|{"data":{"hello":"nobody says hello to everybody"}}|})
    (app.answer (in_query both ~operation_name:"a"));
  (* A GET may have a body. *)
  let send meth =
    app.answer
      (with_body meth ~content_type:"application/json" (Yojson.Safe.to_string (request mutation)))
  in
  check_answer "not from its body" (400, error "Invalid GraphQL request") (send `GET);
  Alcotest.(check int) "still nothing ran" 0 !(app.runs);
  check_answer "a POST runs it" (200, {|{"data":{"count":1}}|}) (send `POST)

(* What a page of another site can send with the cookies of a user: a form has one of three
   types, and a script may leave the type out. This is the body of
   <form enctype="text/plain"> whose field has a name that ends in ["x":"] and the value ["}]. *)
let form_with_json = {|{"query":"mutation { count }","x":"="}|} ^ "\r\n"

let only_json () =
  let runs = ref 0 in
  let schema = schema runs and context = user_of_request in
  let refused = (415, error "The Content-Type of a POST has to be application/json") in
  let check name answer body expected =
    let send content_type = answer (with_body ?content_type `POST body) in
    runs := 0;
    check_answer (name ^ ", no type") refused (send None);
    List.iter
      (fun content_type -> check_answer (name ^ ", " ^ content_type) refused (send (Some content_type)))
      [ "text/plain"; "application/x-www-form-urlencoded"; "multipart/form-data; boundary=x";
        "text/plain; application/json"; "application/jsonl"; "application/graphql"; "" ];
    Alcotest.(check int) (name ^ ", nothing ran") 0 !runs;
    List.iteri
      (fun before content_type ->
        check_answer (name ^ ", " ^ content_type) (200, expected (before + 1))
          (send (Some content_type)))
      [ "application/json"; "application/json; charset=utf-8"; "Application/JSON ;charset=UTF-8" ]
  in
  let one = Printf.sprintf {|{"data":{"count":%d}}|} in
  let batched = G.batched_handler schema ~context in
  check "handler" (G.handler schema ~context) form_with_json one;
  check "middleware" (G.middleware schema ~context (fun _ -> Kirin.text "another page")) form_with_json one;
  check "batched_handler" batched form_with_json one;
  check "a batch" batched ("[" ^ form_with_json ^ "]") (fun count -> "[" ^ one count ^ "]")

let no_subscriptions () =
  let app = app () in
  let document = "subscription { counts }" in
  let refused = (400, error "Subscriptions are not served over HTTP") in
  check_answer "GET" refused (app.answer (in_query document));
  check_answer "POST" refused (app.answer (post document));
  Alcotest.(check int) "nothing ran" 0 !(app.runs)

(* The library would run the last one of these, whatever was looked at before. *)
let two_with_one_name () =
  let app = app () in
  let document = "query a { hello } mutation a { count }" in
  let refused = (400, error {|Several operations are named "a"|}) in
  check_answer "GET" refused (app.answer (in_query document ~operation_name:"a"));
  check_answer "POST" refused (app.answer (post document ~operation_name:"a"));
  Alcotest.(check int) "nothing ran" 0 !(app.runs)

(* -- what both methods answer ------------------------------------------------- *)

let same_answers () =
  let app = app () in
  let check ?headers ?operation_name ?variables name document expected =
    check_answer (name ^ ", GET") expected
      (app.answer (in_query ?headers ?operation_name ?variables document));
    check_answer (name ^ ", POST") expected
      (app.answer (post ?headers ?operation_name ?variables document))
  in
  check "a query" "{ hello }" (200, {|{"data":{"hello":"nobody says hello to everybody"}}|});
  check "the context" "{ hello me { name } }" ~headers:[ ("x-user", "Ann") ]
    (200, {|{"data":{"hello":"Ann says hello to everybody","me":{"name":"Ann"}}}|});
  check "variables" "query($n: String) { hello(name: $n) }" ~variables:{|{"n":"100%, 가"}|}
    (200, {|{"data":{"hello":"nobody says hello to 100%, 가"}}|});
  check "a name" "query a { hello } query b { me { id } }" ~operation_name:"b"
    (200, {|{"data":{"me":{"id":1}}}|});
  check "fragments" "{ me { ...f } } fragment f on User { ...g name } fragment g on User { id }"
    (200, {|{"data":{"me":{"id":1,"name":"nobody"}}}|});
  check "a fragment of another type" "{ me { ...f name } } fragment f on Dog { id }"
    (200, {|{"data":{"me":{"name":"nobody"}}}|});
  check "a fragment that is left out"
    "query($x: Boolean!) { me { ...f @include(if: $x) name } } fragment f on User { id }"
    ~variables:{|{"x":false}|}
    (200, {|{"data":{"me":{"name":"nobody"}}}|});
  check_answer "empty parameters are none" (200, {|{"data":{"me":{"id":1}}}|})
    (app.answer (in_query "{ me { id } }" ~operation_name:"" ~variables:""));
  List.iter
    (fun (name, req) -> check_answer name (400, error "Invalid GraphQL request") (app.answer req))
    [ ("no query", Kirin.Request.make `GET path);
      ("an empty one", in_query "");
      ("variables that are not JSON", in_query "{ hello }" ~variables:"{");
      ("a body that is not JSON", with_body ~content_type:"application/json" `POST "{");
      ("a body without a query", post_json (`Assoc [])) ]

(* What has the wrong type is not left out: the request means something else then. *)
let wrong_types () =
  let app = app () in
  let send fields = app.answer (post_json (`Assoc (("query", `String mutation) :: fields))) in
  let not_an_object = (400, error "variables must be an object") in
  List.iter
    (fun value ->
      let name = Yojson.Safe.to_string value in
      check_answer ("variables: " ^ name) not_an_object (send [ ("variables", value) ]);
      check_answer ("variables of a GET: " ^ name) not_an_object
        (app.answer (in_query "{ hello }" ~variables:name)))
    [ `String {|{"name":"Ann"}|}; `List []; `Int 0; `Bool false ];
  List.iter
    (fun value ->
      check_answer ("operationName: " ^ Yojson.Safe.to_string value)
        (400, error "Invalid GraphQL request")
        (send [ ("operationName", value) ]))
    [ `Int 0; `List [ `String "a" ]; `Bool false; `Assoc [] ];
  Alcotest.(check int) "nothing ran" 0 !(app.runs);
  check_answer "null is as good as nothing" (200, {|{"data":{"count":1}}|})
    (send [ ("variables", `Null); ("operationName", `Null) ]);
  check_answer "also in a GET" (200, {|{"data":{"me":{"id":1}}}|})
    (app.answer (in_query "{ me { id } }" ~variables:"null"))

(* -- documents ----------------------------------------------------------------- *)

let refused_documents () =
  let app = app () in
  let check ?operation_name name document message =
    check_answer name (400, error message) (app.answer (post ?operation_name document))
  in
  check "no operation" "fragment f on User { id }" "The document has no operation";
  check "several" both
    "The document has several operations, so operationName has to say which";
  check "another name" both ~operation_name:"c" {|There is no operation "c"|};
  check "a missing fragment" "{ me { ...f } }" {|There is no fragment "f"|};
  check "a fragment in itself" "{ me { ...f } } fragment f on User { id ...f }"
    {|The fragment "f" contains itself|};
  check "by way of another one"
    "{ me { ...f } } fragment f on User { ...g } fragment g on User { ... { ...f } }"
    {|The fragment "f" contains itself|};
  check "a fragment that is there twice"
    "{ me { ...f } } fragment f on User { id } fragment f on User { name }"
    {|Several fragments are named "f"|};
  let long = "{ hello }" in
  let of_length n = long ^ String.make (n - String.length long) ' ' in
  check "too long" (of_length 1_000_001) "The document has more than 1000000 bytes";
  check_answer "as long as it may be" (200, {|{"data":{"hello":"nobody says hello to everybody"}}|})
    (app.answer (post (of_length 1_000_000)))

(* -- introspection --------------------------------------------------------------- *)

let introspection () =
  let about_the_schema =
    [ "{ __schema { queryType { name } } }";
      {|{ __type(name: "User") { name } }|};
      "{ hello s: __schema { queryType { name } } }";
      "{ ... { ... { __schema { queryType { name } } } } }";
      "{ ...f } fragment f on query { __schema { queryType { name } } }" ]
  in
  let harmless =
    [ ( "{ __typename me { __typename name } }",
        {|{"data":{"__typename":"query","me":{"__typename":"User","name":"nobody"}}}|} );
      ( {|{ hello(name: "__schema") }|},
        {|{"data":{"hello":"nobody says hello to __schema"}}|} ) ]
  in
  let off = app ~enable_introspection:false () and on = app () in
  let forbidden = (403, error "Introspection is disabled") in
  List.iter
    (fun document ->
      check_answer (document ^ ", GET") forbidden (off.answer (in_query document));
      check_answer (document ^ ", POST") forbidden (off.answer (post document));
      Alcotest.(check int) (document ^ ", when it is on") 200
        (Kirin.Response.status_code (on.answer (post document))))
    about_the_schema;
  List.iter
    (fun (document, expected) ->
      check_answer document (200, expected) (off.answer (post document)))
    harmless

(* -- the middleware and batches ----------------------------------------------------- *)

let middleware () =
  let runs = ref 0 in
  let other _ = Kirin.text "another page" in
  let serve ?enable_introspection () =
    G.middleware ~path:"/api" ?enable_introspection (schema runs) ~context:user_of_request other
  in
  let answer = serve () in
  let make meth target = Kirin.Request.make meth target in
  check_answer "another path" (200, "another page") (answer (make `GET "/graphql"));
  check_answer "a query" (200, {|{"data":{"me":{"id":1}}}|})
    (answer (make `GET ("/api?query=" ^ encode "{ me { id } }")));
  check_answer "no mutation" (405, error "A mutation needs a POST")
    (answer (make `GET ("/api?query=" ^ encode mutation)));
  Alcotest.(check int) "nothing ran" 0 !runs;
  check_answer "a POST" (200, {|{"data":{"count":1}}|})
    (answer
       (Kirin.Request.make `POST "/api"
          ~headers:[ ("Content-Type", "application/json") ]
          ~body:(Yojson.Safe.to_string (request mutation))));
  let page = answer (make `GET "/api") in
  Alcotest.(check (option string)) "without a query it is a page" (Some "text/html; charset=utf-8")
    (Kirin.Response.header "content-type" page);
  Alcotest.(check bool) "that asks the right address" true
    (Test_responses.contains (body page) "endpoint: \"/api\"");
  let nasty = G.playground_handler ~endpoint:"</script><b>" (make `GET "/api") in
  Alcotest.(check bool) "and the address cannot end the script" false
    (Test_responses.contains (body nasty) "</script><b>");
  let put = answer (make `PUT "/api") in
  Alcotest.(check (pair int (option string))) "another method" (405, Some "GET, HEAD, POST")
    (Kirin.Response.status_code put, Kirin.Response.header "allow" put);
  check_answer "no page without introspection" (403, error "Introspection is disabled")
    (serve ~enable_introspection:false () (make `GET "/api"))

let batches () =
  let runs = ref 0 in
  let answer = G.batched_handler (schema runs) ~context:user_of_request in
  let batch = `List [ request mutation; request "{"; request "{ me { name } }" ] in
  check_answer "not from a GET" (400, error "Invalid GraphQL request")
    (answer (with_body ~content_type:"application/json" `GET (Yojson.Safe.to_string batch)));
  Alcotest.(check int) "nothing ran" 0 !runs;
  let answers = answer (post_json batch ~headers:[ ("x-user", "Ann") ]) in
  (match Yojson.Safe.from_string (body answers) with
   | `List [ first; `Assoc [ ("errors", _) ]; last ] ->
     Alcotest.(check string) "the first" {|{"data":{"count":1}}|} (Yojson.Safe.to_string first);
     Alcotest.(check string) "the last" {|{"data":{"me":{"name":"Ann"}}}|}
       (Yojson.Safe.to_string last)
   | other -> Alcotest.failf "not three answers: %s" (Yojson.Safe.to_string other));
  check_answer "one request that is no array" (200, {|{"data":{"count":2}}|})
    (answer (post mutation));
  check_answer "one in the query string" (405, error "A mutation needs a POST")
    (answer (in_query mutation))

(* What the handler refuses, a batch refuses in its place. *)
let refused_in_a_batch () =
  let runs = ref 0 in
  let answer = G.batched_handler (schema runs) ~enable_introspection:false ~context:user_of_request in
  let about_the_schema = "{ __schema { queryType { name } } }" in
  let requests, answers =
    List.split
      [ (request "{ me { id } }", {|{"data":{"me":{"id":1}}}|});
        (request about_the_schema, error "Introspection is disabled");
        (request "subscription { counts }", error "Subscriptions are not served over HTTP");
        (request mutation ~variables:"[]", error "variables must be an object");
        (`Assoc [ ("query", `String mutation); ("operationName", `Int 1) ],
          error "Invalid GraphQL request");
        (`String mutation, error "Invalid GraphQL request") ]
  in
  check_answer "a batch" (200, "[" ^ String.concat "," answers ^ "]") (answer (post_json (`List requests)));
  check_answer "one request that is no array" (403, error "Introspection is disabled")
    (answer (post about_the_schema));
  check_answer "one in the query string" (403, error "Introspection is disabled")
    (answer (in_query about_the_schema));
  Alcotest.(check int) "nothing ran" 0 !runs

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "GraphQL over HTTP"
    [ ( "changes",
        [ case "only a POST changes something" only_a_post_changes;
          case "a POST has to be JSON" only_json;
          case "no subscriptions" no_subscriptions;
          case "two operations with one name" two_with_one_name ] );
      ("answers", [ case "GET and POST" same_answers; case "wrong types" wrong_types ]);
      ( "documents",
        [ case "refused" refused_documents; case "introspection" introspection ] );
      ( "mounting",
        [ case "middleware" middleware;
          case "batches" batches;
          case "refused in a batch" refused_in_a_batch ] ) ]
