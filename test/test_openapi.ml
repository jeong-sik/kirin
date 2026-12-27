(** The OpenAPI document that {!Kirin.Api} makes of routes, part by part. Whether a schema in
    it says what the server does is the question of [test_api_qcheck.ml]. *)

open Alcotest
module Api = Kirin.Api
module Response = Kirin.Response
module Schema = Kirin.Schema

let json : Yojson.Safe.t testable = testable (Yojson.Safe.pretty_print ~std:false) Yojson.Safe.equal
let at = Json_schema.at

(* A route about which only one thing is of interest. *)
let route ?(meth = `GET) ?id ?(answers = [ Api.empty `No_content ]) pattern input =
  Api.route meth ?id pattern input ~answers (fun _ _req -> Kirin.empty `No_content)

let document routes = Api.to_json ~title:"Books" ~version:"1" routes

(* What the document of one route has at one place. *)
let check_part path what route expected =
  check json what (Yojson.Safe.from_string expected) (at path (document [ route ]))

(* {1 The API} *)

let about_the_api () =
  let without_components document =
    match document with
    | `Assoc members -> `Assoc (List.remove_assoc "components" members)
    | _ -> document
  in
  check json "what has to be there"
    (`Assoc
      [
        ("openapi", `String "3.1.1");
        ("info", `Assoc [ ("title", `String "Books"); ("version", `String "1") ]);
        ("paths", `Assoc []);
      ])
    (without_components (document []));
  check json "a description and servers"
    (`Assoc
      [
        ("openapi", `String "3.1.1");
        ( "info",
          `Assoc
            [ ("title", `String "Books"); ("version", `String "2.1"); ("description", `String "All of them.") ] );
        ( "servers",
          `List [ `Assoc [ ("url", `String "https://a.example") ]; `Assoc [ ("url", `String "/v2") ] ] );
        ("paths", `Assoc []);
      ])
    (without_components
       (Api.to_json ~title:"Books" ~version:"2.1" ~description:"All of them."
          ~servers:[ "https://a.example"; "/v2" ] []))

let as_a_handler () =
  let routes = [ route "/books" Api.nothing ] in
  let handler = Api.document ~title:"Books" ~version:"1" routes in
  let response = handler (Kirin.Request.make `GET "/openapi.json") in
  check int "status" 200 (Response.status_code response);
  check (option string) "type" (Some "application/json; charset=utf-8")
    (Response.header "content-type" response);
  check json "body" (document routes) (Yojson.Safe.from_string (Response.body_to_string response))

(* {1 Paths} *)

(* Each path of a document with its methods. *)
let paths_of document =
  match at [ "paths" ] document with
  | `Assoc paths ->
    List.map
      (fun (path, operations) ->
        match operations with
        | `Assoc operations -> (path, List.map fst operations)
        | _ -> failf "%s has no operations" path)
      paths
  | _ -> fail "no paths"

let paths () =
  let team = Api.path Schema.(field "team" (int ())) in
  let member =
    Api.path
      Schema.(
        let+ _ = field "team" (int ())
        and+ _ = field "name" (string ()) in
        ())
  in
  let below_a_scope =
    [ route "/" team; route ~meth:`POST "/" team; Kirin.get "/plain" (fun _req -> Kirin.text ""); route "/members/:name" member ]
  in
  let routes =
    (route ~meth:`DELETE "/z/" Api.nothing
     :: Kirin.scope "/teams/:team" [] (Kirin.through [ Fun.id ] below_a_scope))
    @ [ route "/" Api.nothing; route "/a b/café/{x}/50" Api.nothing; route "/z/" Api.nothing ]
  in
  check
    (list (pair string (list string)))
    "each once, where it comes first"
    [
      ("/z/", [ "delete"; "get" ]);
      ("/teams/{team}", [ "get"; "post" ]);
      ("/teams/{team}/members/{name}", [ "get" ]);
      ("/", [ "get" ]);
      ("/a%20b/caf%C3%A9/%7Bx%7D/50", [ "get" ]);
    ]
    (paths_of (document routes))

let ids () =
  let id_of ?(others = []) route path meth =
    match at [ "paths"; path; meth; "operationId" ] (document (others @ [ route ])) with
    | `String id -> id
    | _ -> fail "no id"
  in
  let user = Api.path Schema.(field "id" (int ())) in
  let one = route ~meth:`PUT "/users/:id" user in
  check string "of the method and the pattern" "put_users_by_id" (id_of one "/users/{id}" "put");
  check string "the same, whatever else is there" "put_users_by_id"
    (id_of one "/users/{id}" "put" ~others:[ route "/users/:id" user; route ~meth:`PUT "/users" Api.nothing ]);
  check string "the first path" "get" (id_of (route "/" Api.nothing) "/" "get");
  check string "other characters" "get_v1_2_user_info" (id_of (route "/v1.2/user-info" Api.nothing) "/v1.2/user-info" "get");
  check string "of your own" "rename" (id_of (route ~id:"rename" "/" Api.nothing) "/" "get")

let words () =
  let route =
    Api.get "/" Api.nothing ~summary:"Finds books" ~description:"The *newest* first." ~tags:[ "books"; "public" ]
      ~answers:[ Api.empty `No_content ]
      (fun () _req -> Kirin.empty `No_content)
  in
  let check_word name expected = check_part [ "paths"; "/"; "get"; name ] name route expected in
  check_word "summary" {|"Finds books"|};
  check_word "description" {|"The *newest* first."|};
  check_word "tags" {|["books","public"]|}

(* {1 What a route reads} *)

let parameters () =
  let check_one ?(path = "/") ?(pattern = "/") what input expected =
    check_part [ "paths"; path; "get"; "parameters" ] what (route pattern input) expected
  in
  let in_path what input = check_one ~path:"/{a}" ~pattern:"/:a" what input in
  in_path "one of the path" Api.(path Schema.(field "a" (int ~minimum:1 ())))
    {|[{"name":"a","in":"path","required":true,"schema":{"type":"integer","minimum":1}}]|};
  in_path "one of the path is always there" Api.(path Schema.(optional_field "a" (int ())))
    {|[{"name":"a","in":"path","required":true,"schema":{"type":"integer"}}]|};
  check_one "one that has to be there" Api.(query Schema.(field "a" ~description:"What for" bool))
    {|[{"name":"a","in":"query","description":"What for","required":true,"schema":{"type":"boolean"}}]|};
  check_one "one with a default" Api.(query Schema.(field ~default:1 "a" (int ())))
    {|[{"name":"a","in":"query","schema":{"type":"integer"}}]|};
  check_one "one that may be missing" Api.(query Schema.(optional_field "a" (int ())))
    {|[{"name":"a","in":"query","schema":{"type":"integer"}}]|};
  check_one "a list is the name several times" Api.(query Schema.(optional_field "a" (list (int ()))))
    {|[{"name":"a","in":"query","style":"form","explode":true,"schema":{"type":"array","items":{"type":"integer"}}}]|};
  (* An empty list is a name that is not there. *)
  let check_list what schema expected =
    check_one what
      (Api.query (Schema.field "a" schema))
      (Printf.sprintf {|[{"name":"a","in":"query","required":true,"style":"form","explode":true,"schema":%s}]|} expected)
  in
  check_list "a list that has to be there" Schema.(list bool)
    {|{"type":"array","items":{"type":"boolean"},"minItems":1}|};
  check_list "a list that says it may be empty" Schema.(list ~min_items:0 bool)
    {|{"type":"array","items":{"type":"boolean"},"minItems":1}|};
  check_list "a list of two" Schema.(list ~min_items:2 bool)
    {|{"type":"array","items":{"type":"boolean"},"minItems":2}|};
  check_list "a list with a name" Schema.(named "Answers" (list bool))
    {|{"$ref":"#/components/schemas/Answers","minItems":1}|};
  (* An empty text in a path is no segment, and the request goes to another route. *)
  let check_text what schema expected =
    in_path what
      (Api.path (Schema.field "a" schema))
      (Printf.sprintf {|[{"name":"a","in":"path","required":true,"schema":%s}]|} expected)
  in
  check_text "a text in the path" Schema.(string ()) {|{"type":"string","minLength":1}|};
  check_text "one that says it may be empty" Schema.(string ~min_length:0 ~max_length:9 ())
    {|{"type":"string","maxLength":9,"minLength":1}|};
  check_text "one of two characters" Schema.(string ~min_length:2 ()) {|{"type":"string","minLength":2}|};
  check_text "one that cannot be empty" Schema.(string ~pattern:"^a" ()) {|{"type":"string","pattern":"^a"}|};
  check_text "one of some texts" Schema.(enum [ ("a", ()) ]) {|{"type":"string","enum":["a"]}|};
  check_text "an empty one of some texts" Schema.(enum [ ("a", ()); ("", ()) ])
    {|{"type":"string","enum":["a",""],"minLength":1}|};
  check_text "one with a name" Schema.(named "Name" (string ())) {|{"$ref":"#/components/schemas/Name","minLength":1}|};
  check_text "a text or a number" Schema.(any_of [ map (fun _ -> Ok "") (int ()); string () ])
    {|{"anyOf":[{"type":"integer"},{"type":"string"}],"minLength":1}|};
  check_one "an empty text in the query" Api.(query Schema.(field "a" (string ())))
    {|[{"name":"a","in":"query","required":true,"schema":{"type":"string"}}]|};
  check_one "an object is JSON" Api.(query Schema.(optional_field "a" (obj (field "b" bool))))
    {|[{"name":"a","in":"query","content":{"application/json":{"schema":
         {"type":"object","properties":{"b":{"type":"boolean"}},"required":["b"]}}}}]|};
  check_one "a header" Api.(header Schema.(optional_field "X-Trace" (string ())))
    {|[{"name":"X-Trace","in":"header","schema":{"type":"string"}}]|};
  check_one "all of them, in their order"
    Api.(
      let+ _ = header Schema.(field "X-Trace" bool)
      and+ _ =
        query
          Schema.(
            let+ _ = field "b" bool
            and+ _ = field "a" bool in
            ())
      in
      ())
    {|[{"name":"X-Trace","in":"header","required":true,"schema":{"type":"boolean"}},
       {"name":"b","in":"query","required":true,"schema":{"type":"boolean"}},
       {"name":"a","in":"query","required":true,"schema":{"type":"boolean"}}]|}

let bodies () =
  let check_body what input expected =
    check_part [ "paths"; "/"; "post"; "requestBody" ] what (route ~meth:`POST "/" input) expected
  in
  check_body "JSON" Api.(json Schema.(list bool))
    {|{"required":true,"content":{"application/json":{"schema":{"type":"array","items":{"type":"boolean"}}}}}|};
  check_body "a form, as a browser sends it in two ways" Api.(form Schema.(field "a" (string ())))
    {|{"required":true,"content":{
        "application/x-www-form-urlencoded":{"schema":{"type":"object","properties":{"a":{"type":"string"}},"required":["a"]}},
        "multipart/form-data":{"schema":{"type":"object","properties":{"a":{"type":"string"}},"required":["a"]}}}}|};
  check_body "a file has only one of them" Api.(form Schema.(field "a" file))
    {|{"required":true,"content":{
        "multipart/form-data":{"schema":{"type":"object",
          "properties":{"a":{"contentMediaType":"application/octet-stream"}},"required":["a"]}}}}|};
  let lists =
    Schema.(
      let+ _ = field "files" ~description:"All of them" (list file)
      and+ _ = field "more" ~default:[] (list bool) in
      ())
  in
  check_body "a list that has to be there has an item" (Api.form lists)
    {|{"required":true,"content":{
        "multipart/form-data":{"schema":{"type":"object",
          "properties":{
            "files":{"type":"array","items":{"contentMediaType":"application/octet-stream"},"minItems":1,"description":"All of them"},
            "more":{"type":"array","items":{"type":"boolean"}}},
          "required":["files"]}}}}|};
  check_body "in JSON it can be empty" Api.(json Schema.(obj (field "a" (list bool))))
    {|{"required":true,"content":{"application/json":{"schema":{"type":"object",
        "properties":{"a":{"type":"array","items":{"type":"boolean"}}},"required":["a"]}}}}|}

(* How a field of a form is written, where that is not what OpenAPI takes it for. *)
let encodings () =
  let check_encoding what fields ~urlencoded ~multipart =
    let content =
      at [ "paths"; "/"; "post"; "requestBody"; "content" ]
        (document [ route ~meth:`POST "/" (Api.form fields) ])
    in
    let check_type media_type expected =
      check (option json) (what ^ ", " ^ media_type)
        (Option.map (fun text -> Yojson.Safe.from_string text) expected)
        (Option.bind (Json_schema.find media_type content) (Json_schema.find "encoding"))
    in
    check_type "application/x-www-form-urlencoded" urlencoded;
    check_type "multipart/form-data" multipart
  in
  let text = Schema.string () in
  check_encoding "a text" Schema.(field "a" text) ~urlencoded:None ~multipart:None;
  check_encoding "a list is the name several times"
    Schema.(field "a" (list text))
    ~urlencoded:(Some {|{"a":{"style":"form","explode":true}}|}) ~multipart:None;
  check_encoding "an object is JSON"
    Schema.(field "a" (obj (field "b" text)))
    ~urlencoded:(Some {|{"a":{"contentType":"application/json"}}|})
    ~multipart:(Some {|{"a":{"contentType":"application/json"}}|});
  check_encoding "a list of objects is one part for each"
    Schema.(field "a" (list (obj (field "b" text))))
    ~urlencoded:None
    ~multipart:(Some {|{"a":{"contentType":"application/json"}}|});
  check_encoding "a constant has a type" Schema.(field "a" (const (`String "yes"))) ~urlencoded:None ~multipart:None;
  check_encoding "and so has a text with a name"
    Schema.(field "a" (named "Name" (string ())))
    ~urlencoded:None ~multipart:None;
  let union = Schema.(any_of [ const (`Int 1); const (`String "one") ]) in
  check_encoding "a union has none, and is no file" (Schema.field "a" union)
    ~urlencoded:(Some {|{"a":{"contentType":"text/plain"}}|})
    ~multipart:(Some {|{"a":{"contentType":"text/plain"}}|});
  check_encoding "a list of them"
    Schema.(field "a" (named "Ones" (list (named "One" union))))
    ~urlencoded:(Some {|{"a":{"style":"form","explode":true}}|})
    ~multipart:(Some {|{"a":{"contentType":"text/plain"}}|})

(* {1 Who asks} *)

let credentials () =
  let token = Api.Authorization "Bearer" and key = Api.Header "X-API-Key" and cookie = Api.Cookie "login" in
  let one_of credentials = Api.custom ~credentials (fun continue -> continue ()) in
  let both one other =
    Api.(
      let+ () = one
      and+ () = other in
      ())
  in
  let check_security what input expected =
    check_part [ "paths"; "/"; "get"; "security" ] what (route "/" input) expected
  in
  check_security "one" (one_of [ token ]) {|[{"authorization_bearer":[]}]|};
  check_security "one of two" (one_of [ token; key ]) {|[{"authorization_bearer":[]},{"header_x-api-key":[]}]|};
  check_security "two at once" (both (one_of [ cookie ]) (one_of [ token ]))
    {|[{"authorization_bearer":[],"cookie_login":[]}]|};
  check_security "one of two, and another one" (both (one_of [ token; key ]) (one_of [ cookie ]))
    {|[{"authorization_bearer":[],"cookie_login":[]},{"cookie_login":[],"header_x-api-key":[]}]|};
  check_security "the same one twice" (both (one_of [ token ]) (one_of [ token ])) {|[{"authorization_bearer":[]}]|};
  check_part [ "components"; "securitySchemes" ] "what they are"
    (route "/" (both (one_of [ token; key ]) (one_of [ cookie ])))
    {|{"authorization_bearer":{"type":"http","scheme":"bearer"},
       "cookie_login":{"type":"apiKey","in":"cookie","name":"login"},
       "header_x-api-key":{"type":"apiKey","in":"header","name":"X-API-Key"}}|};
  let anybody = document [ route "/" (one_of []) ] in
  check (option json) "a rule that says nothing about it" None
    (Json_schema.find "security" (at [ "paths"; "/"; "get" ] anybody));
  check (option json) "then there are no schemes" None
    (Json_schema.find "securitySchemes" (at [ "components" ] anybody))

(* {1 What a route answers} *)

let answers () =
  let check_answer what answer code expected =
    check_part [ "paths"; "/"; "get"; "responses"; code ] what (route "/" Api.nothing ~answers:[ answer ]) expected
  in
  check_answer "JSON" (Api.answer `OK (Schema.int ())) "200"
    {|{"description":"OK","content":{"application/json":{"schema":{"type":"integer"}}}}|};
  check_answer "no body" (Api.empty `No_content) "204" {|{"description":"No Content"}|};
  check_answer "something else" (Api.data ~content_type:"image/*" `OK) "200"
    {|{"description":"OK","content":{"image/*":{}}}|};
  check_answer "a problem" (Api.problem `Not_found) "404"
    {|{"$ref":"#/components/responses/Problem","description":"Not Found"}|};
  check_answer "in other words" (Api.problem ~description:"There is no such book." `Not_found) "404"
    {|{"$ref":"#/components/responses/Problem","description":"There is no such book."}|};
  check_answer "a status without a name" (Api.empty (`Code 299)) "299" {|{"description":"299"}|};
  (* Kirin answers with a problem itself, whatever a route has for the same status. *)
  check_answer "an error in JSON" (Api.answer `Bad_request (Schema.int ())) "400"
    {|{"description":"Bad Request","content":{
        "application/json":{"schema":{"type":"integer"}},
        "application/problem+json":{"schema":{"$ref":"#/components/schemas/ProblemDetails"}},
        "text/html":{"schema":{"type":"string"}}}}|};
  check_answer "an error as a page" (Api.data ~content_type:"text/html" `Not_found) "404"
    {|{"description":"Not Found","content":{
        "text/html":{},
        "application/problem+json":{"schema":{"$ref":"#/components/schemas/ProblemDetails"}}}}|};
  check_answer "an error without a body" (Api.empty `Unauthorized) "401"
    {|{"$ref":"#/components/responses/Problem","description":"Unauthorized"}|};
  check_answer "any other error" (Api.empty `No_content) "default" {|{"$ref":"#/components/responses/Problem"}|}

(* The document has one schema for all errors. *)
let problems () =
  let types = at [ "components"; "responses"; "Problem"; "content" ] (document []) in
  let schema = at [ "application/problem+json"; "schema" ] types in
  let check_problem what expected (response : Response.t) =
    match response.body with
    | Problem problem ->
      check bool what expected
        (Json_schema.is_valid (document []) schema (Kirin.Problem.to_json ~status:response.status problem))
    | String _ | Stream _ | Upgrade _ -> failf "%s: no problem" what
  in
  let errors schema text =
    match Schema.decode schema (Yojson.Safe.from_string text) with
    | Ok _ -> fail "no errors"
    | Error errors -> Kirin.Input.response (Invalid errors)
  in
  check_problem "without words" true (Kirin.problem `Not_found);
  check_problem "with everything" true
    (Kirin.problem `Conflict ~kind:"https://a.example/taken" ~title:"Taken" ~detail:"Somebody was faster."
       ~members:[ ("by", `Assoc [ ("id", `Int 1) ]) ]);
  check_problem "of an input" true (errors Schema.(list (obj (field "a" bool))) {|[{"a":1},{}]|});
  check_problem "of a whole input" true (errors Schema.bool "1");
  check_problem "with other errors" false (Kirin.problem `Bad_request ~members:[ ("errors", `Assoc []) ]);
  List.iter
    (fun accept ->
      let sent = Response.to_http ~accept (Kirin.problem `Not_found) in
      let media_type =
        match Http.Header.get sent.headers "content-type" with
        | Some value -> List.hd (String.split_on_char ';' value)
        | None -> "none"
      in
      check bool (Printf.sprintf "%s for a client that asks for %s" media_type accept) true
        (Option.is_some (Json_schema.find media_type types)))
    [ "application/json"; "text/html" ]

(* {1 Schemas with names} *)

let names () =
  let author = Schema.(named "Author" (obj (field "name" (string ())))) in
  let tree =
    Schema.(recursive "Tree" (fun tree -> obj (let+ _ = field ~default:[] "below" (list tree) in ())))
  in
  let routes =
    [
      route "/" Api.nothing ~answers:[ Api.answer `OK (Schema.list author) ];
      route ~meth:`POST "/" (Api.json author);
      route "/tree" Api.nothing ~answers:[ Api.answer `OK tree ];
    ]
  in
  let document = document routes in
  let check_at what path expected = check json what (Yojson.Safe.from_string expected) (at path document) in
  check (list string) "each of them once, next to the one of all errors" [ "Author"; "ProblemDetails"; "Tree" ]
    (List.map fst (Yojson.Safe.Util.to_assoc (at [ "components"; "schemas" ] document)));
  check_at "an object" [ "components"; "schemas"; "Author" ]
    {|{"type":"object","properties":{"name":{"type":"string"}},"required":["name"]}|};
  check_at "one that contains itself" [ "components"; "schemas"; "Tree" ]
    {|{"type":"object","properties":{"below":{"type":"array","items":{"$ref":"#/components/schemas/Tree"}}}}|};
  check_at "in an answer"
    [ "paths"; "/"; "get"; "responses"; "200"; "content"; "application/json"; "schema" ]
    {|{"type":"array","items":{"$ref":"#/components/schemas/Author"}}|};
  check_at "in a body"
    [ "paths"; "/"; "post"; "requestBody"; "content"; "application/json"; "schema" ]
    {|{"$ref":"#/components/schemas/Author"}|}

(* {1 What OpenAPI asks of every document}

   What its JSON Schema can say is checked by that, see ci.yml. *)

let everything () =
  let document = Openapi_routes.document in
  let operations =
    List.concat_map
      (fun (path, methods) -> List.map (fun meth -> (path, meth, at [ "paths"; path; meth ] document)) methods)
      (paths_of document)
  in
  check int "routes" 12 (List.length operations);
  List.iter
    (fun (name, value) ->
      match name, value with
      | "$ref", `String reference -> ignore (Json_schema.resolve document reference : Yojson.Safe.t)
      | _, _ -> ())
    (Json_schema.members document);
  let id_of (_, _, operation) = Yojson.Safe.to_string (at [ "operationId" ] operation) in
  check int "ids" (List.length operations)
    (List.length (List.sort_uniq String.compare (List.map id_of operations)));
  List.iter
    (fun (path, meth, operation) ->
      let what = meth ^ " " ^ path in
      let in_braces =
        List.filter_map
          (fun segment ->
            if String.starts_with ~prefix:"{" segment then Some (String.sub segment 1 (String.length segment - 2))
            else None)
          (String.split_on_char '/' path)
      in
      let described =
        match Json_schema.find "parameters" operation with
        | Some (`List parameters) ->
          List.filter (fun one -> at [ "in" ] one = `String "path" && at [ "required" ] one = `Bool true) parameters
          |> List.map (fun one -> Yojson.Safe.Util.to_string (at [ "name" ] one))
        | Some _ | None -> []
      in
      check (list string) (what ^ ": the parameters of the path") in_braces described;
      (match at [ "responses" ] operation with
       | `Assoc (_ :: _) -> ()
       | _ -> failf "%s has no responses" what);
      match Json_schema.find "security" operation with
      | Some (`List requirements) ->
        List.iter
          (fun requirement ->
            List.iter
              (fun (name, _) -> ignore (at [ "components"; "securitySchemes"; name ] document : Yojson.Safe.t))
              (Yojson.Safe.Util.to_assoc requirement))
          requirements
      | Some _ | None -> ())
    operations

let () =
  let quick name test = test_case name `Quick test in
  run "The document of Kirin.Api"
    [
      ("the API", [ quick "about it" about_the_api; quick "as a handler" as_a_handler ]);
      ("routes", [ quick "paths" paths; quick "ids" ids; quick "words" words ]);
      ( "what they read",
        [
          quick "parameters" parameters; quick "bodies" bodies; quick "encodings" encodings;
          quick "credentials" credentials;
        ] );
      ("what they answer", [ quick "answers" answers; quick "problems" problems ]);
      ("all together", [ quick "schemas with names" names; quick "everything" everything ]);
    ]
