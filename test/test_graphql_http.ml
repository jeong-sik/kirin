(* GraphQL over HTTP: who may change something, and what a document may ask for. *)

module G = Kirin.Graphql

(* A schema that counts how often its mutation ran. The context is the name of the
   user, from a header. *)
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
  let count _ () =
    incr runs;
    !runs
  in
  G.schema
    ~mutations:[ G.field "count" ~typ:(G.non_null G.int) ~args:G.Arg.[] ~resolve:count ]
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

let post_json ?headers json =
  Kirin.Request.make ?headers ~body:(Yojson.Safe.to_string json) `POST path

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
  let with_a_body meth =
    Kirin.Request.make ~body:(Yojson.Safe.to_string (request mutation)) meth path
  in
  check_answer "not from its body" (400, error "Invalid GraphQL request")
    (app.answer (with_a_body `GET));
  Alcotest.(check int) "still nothing ran" 0 !(app.runs);
  check_answer "a POST runs it" (200, {|{"data":{"count":1}}|})
    (app.answer (with_a_body `POST))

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
      ("a body that is not JSON", Kirin.Request.make ~body:"{" `POST path);
      ("a body without a query", post_json (`Assoc [])) ]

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

let too_much = error "The operation selects more than 5000 fields, with its fragments written out"

(* Each fragment has the next one twice, and the last one has a field. That are
   1, 4, 10, 22 and so on selections: 3,070 for ten steps, 6,142 for eleven. *)
let doubling steps =
  let fragment k =
    if k = 0 then "fragment f0 on User { id }"
    else Printf.sprintf "fragment f%d on User { ...f%d ...f%d }" k (k - 1) (k - 1)
  in
  Printf.sprintf "{ me { ...f%d } } %s" steps
    (String.concat " " (List.init (steps + 1) fragment))

let size () =
  let app = app () in
  let fields n = "{" ^ String.concat " " (List.init n (Printf.sprintf "a%d: hello")) ^ "}" in
  let check name document expected =
    let response = app.answer (post document) in
    Alcotest.(check int) name (fst expected) (Kirin.Response.status_code response);
    Option.iter (fun text -> Alcotest.(check string) name text (body response)) (snd expected)
  in
  check "as many fields as there may be" (fields 5_000) (200, None);
  check "one more" (fields 5_001) (400, Some too_much);
  check "fragments that double" (doubling 10) (200, Some {|{"data":{"me":{"id":1}}}|});
  check "once more" (doubling 11) (400, Some too_much);
  (* 2^200 fields. Nobody lives to see them counted. *)
  check "many times" (doubling 200) (400, Some too_much)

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
  let make ?body meth target = Kirin.Request.make ?body meth target in
  check_answer "another path" (200, "another page") (answer (make `GET "/graphql"));
  check_answer "a query" (200, {|{"data":{"me":{"id":1}}}|})
    (answer (make `GET ("/api?query=" ^ encode "{ me { id } }")));
  check_answer "no mutation" (405, error "A mutation needs a POST")
    (answer (make `GET ("/api?query=" ^ encode mutation)));
  Alcotest.(check int) "nothing ran" 0 !runs;
  check_answer "a POST" (200, {|{"data":{"count":1}}|})
    (answer (make `POST "/api" ~body:(Yojson.Safe.to_string (request mutation))));
  let page = answer (make `GET "/api") in
  Alcotest.(check (option string)) "without a query it is a page" (Some "text/html; charset=utf-8")
    (Kirin.Response.header "content-type" page);
  Alcotest.(check bool) "that asks the right address" true
    (Test_responses.contains (body page) "endpoint: '/api'");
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
    (answer (Kirin.Request.make ~body:(Yojson.Safe.to_string batch) `GET path));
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

let () =
  let case name f = Alcotest.test_case name `Quick f in
  Alcotest.run "GraphQL over HTTP"
    [ ( "changes",
        [ case "only a POST changes something" only_a_post_changes;
          case "two operations with one name" two_with_one_name ] );
      ("answers", [ case "GET and POST" same_answers ]);
      ( "documents",
        [ case "refused" refused_documents;
          case "size" size;
          case "introspection" introspection ] );
      ("mounting", [ case "middleware" middleware; case "batches" batches ]) ]
