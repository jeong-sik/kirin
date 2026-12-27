(** Declarations of {!Kirin.Api} that cannot be right, and are refused when the program
    starts. *)

open Alcotest
module Api = Kirin.Api
module Schema = Kirin.Schema

let nothing = [ Api.empty `No_content ]
let no_content _ _req = Kirin.empty `No_content

(* The text names the route, and says what is wrong. *)
let check_mistake (what, why, declare) =
  match declare () with
  | () -> failf "%s: accepted" what
  | exception Invalid_argument message ->
    let says text = Test_responses.contains message text in
    if not (says {|"/books|} && says why) then failf "%s: %S does not say %S" what message why

let a schema = Schema.field "a" schema

let two one other =
  Api.(
    let+ _ = one
    and+ _ = other in
    ())

let route ?(meth = `GET) ?(pattern = "/books") ?(answers = nothing) input () =
  ignore (Api.route meth pattern input ~answers no_content : Kirin.route)

let inputs () =
  List.iter check_mistake
    [
      ("a body for GET", "with this method has none", route (Api.json Schema.bool));
      ("a body for HEAD", "with this method has none", route ~meth:`HEAD (Api.json Schema.bool));
      ("a body for TRACE", "with this method has none", route ~meth:`TRACE (Api.form (a Schema.bool)));
      ("two bodies", "reads two bodies", route ~meth:`POST (two (Api.json Schema.bool) (Api.form (a Schema.bool))));
      ( "a parameter twice",
        {|reads the parameter "a" of the query twice|},
        route (two (Api.query (a Schema.bool)) (Api.query (a (Schema.int ())))) );
      ( "a header twice",
        {|reads the header "x-a" twice|},
        route (two (Api.header (Schema.field "X-A" Schema.bool)) (Api.header (Schema.field "x-a" Schema.bool))) );
      ("a header of OpenAPI", "describes in another place", route (Api.header (Schema.field "Accept" Schema.bool)));
      ("another one", "describes in another place", route (Api.header (Schema.field "authorization" Schema.bool)));
      ("a third one", "describes in another place", route (Api.header (Schema.field "Content-Type" Schema.bool)));
      ("the last one", "describes in another place", route (Api.header (Schema.field "Cookie" Schema.bool)));
      ("no header", "a name that no header has", route (Api.header (Schema.field "a b" Schema.bool)));
      ("a star", "ends with a star", route ~pattern:"/books/*" Api.nothing);
    ];
  (* These look like one of them. *)
  route ~meth:`DELETE (Api.json Schema.bool) ();
  route ~pattern:"/books/:a" (two (Api.path (a Schema.bool)) (Api.query (a Schema.bool))) ();
  route (two (Api.query (a Schema.bool)) (Api.query (Schema.field "A" Schema.bool))) ()

(* What OpenAPI has no words for. *)
let fields () =
  let mixed = Schema.(any_of [ map (fun _ -> Ok ()) bool; map (fun _ -> Ok ()) (list bool) ]) in
  List.iter check_mistake
    [
      ("a file in JSON", "the body has a file in it", route ~meth:`POST (Api.json (Schema.list Schema.file)));
      ("a file in the query", {|the parameter "a" of the query has a file in it|}, route (Api.query (a Schema.file)));
      ( "a file in JSON of a form",
        {|the field "a" of the form is JSON with a file in it|},
        route ~meth:`POST (Api.form (a (Schema.obj (a Schema.file)))) );
      ( "null in the query",
        {|the parameter "a" of the query can be null|},
        route (Api.query (a (Schema.nullable Schema.bool))) );
      ( "null in a form",
        {|the field "a" of the form can be null|},
        route ~meth:`POST (Api.form (a (Schema.nullable Schema.bool))) );
      ("a list in a header", {|the header "a" is a list|}, route (Api.header (a (Schema.list Schema.bool))));
      ( "a list in the path",
        {|the parameter "a" of the path is a list|},
        route ~pattern:"/books/:a" (Api.path (a (Schema.list Schema.bool))) );
      ( "a list of objects in the query",
        "is a list of values that are JSON",
        route (Api.query (a (Schema.list Schema.json))) );
      ("one value, or several", "a plain text for some of its values", route (Api.query (a mixed)));
    ];
  route ~meth:`POST (Api.form (a (Schema.list Schema.json))) ();
  route ~meth:`POST (Api.form (a (Schema.list Schema.file))) ();
  route ~meth:`POST (Api.json (Schema.nullable mixed)) ()

let answers () =
  let route answers = route ~answers Api.nothing in
  List.iter check_mistake
    [
      ("none", "does not say what it answers", route []);
      ( "a status twice",
        "says twice what it answers with 404",
        route [ Api.empty `Not_found; Api.empty `OK; Api.problem `Not_found ] );
      ("no status", "answers with 600, which is no status", route [ Api.empty (`Code 600) ]);
      ("no status either", "answers with 99, which is no status", route [ Api.empty (`Code 99) ]);
      ( "a status before the real one",
        "answers with 103, and that is not the status of a final response",
        route [ Api.empty `OK; Api.empty (`Code 103) ] );
      ("a body for 204", "a body and the status 204, which has none", route [ Api.answer `No_content Schema.bool ]);
      ( "a problem that is none",
        "a problem and the status 302, which is no error",
        route [ Api.empty `OK; Api.problem `Found ] );
      ("no media type", {|the content type "csv", which is none|}, route [ Api.data ~content_type:"csv" `OK ]);
      ( "a file",
        "the answer with 200 has a file in it",
        route [ Api.answer `OK (Schema.nullable Schema.file) ] );
    ];
  route [ Api.empty `Switching_protocols; Api.empty `Not_modified; Api.problem `Bad_request; Api.empty (`Code 599) ] ()

(* Only with the prefixes of its scopes a pattern is complete, so these are the first to know. *)
let paths () =
  let route pattern fields = Api.get pattern (Api.path fields) ~answers:nothing no_content in
  let check what why routes =
    check_mistake (what ^ ", for the router", why, fun () -> ignore (Kirin.router routes : Kirin.handler));
    check_mistake
      ( what ^ ", for the document",
        why,
        fun () -> ignore (Api.document ~title:"" ~version:"" routes : Kirin.handler) )
  in
  check "nobody reads it" {|"/books/:a" has the parameter "a", and no Api.path reads it|}
    [ route "/books/:a" (Schema.return ()) ];
  check "nobody reads the one of the scope" {|"/books/:id/pages/:a" has the parameter "id", and no Api.path|}
    (Kirin.scope "/books/:id" [] [ route "/pages/:a" (a Schema.bool) ]);
  check "it is not there" {|"/books" has an Api.path that reads "a", which is no parameter of it|}
    [ route "/books" (a Schema.bool) ];
  ignore (Kirin.router (Kirin.scope "/books/:a" [] [ route "/pages" (a Schema.bool) ]) : Kirin.handler)

let documents () =
  let route ?id pattern name =
    Api.get ?id pattern (Api.path (Schema.field name Schema.bool)) ~answers:nothing no_content
  in
  let document routes () = ignore (Api.document ~title:"" ~version:"" routes : Kirin.handler) in
  let plain pattern = Api.get pattern Api.nothing ~answers:nothing no_content in
  (* The first and the last one of these have two schemas with this name. *)
  let with_two_named name =
    let answers_with pattern schema =
      Api.get pattern Api.nothing ~answers:[ Api.answer `OK (Schema.list schema) ] no_content
    in
    let one = Schema.named name Schema.bool in
    [ answers_with "/books" one; answers_with "/books/new" one; answers_with "/books/old" (Schema.named name Schema.bool) ]
  in
  List.iter check_mistake
    [
      ( "one id for two",
        {|GET "/books/:a" and GET "/books/:a/x" have the same id|},
        document [ route "/books/:a" "a" ~id:"book"; route "/books/:a/x" "a" ~id:"book" ] );
      ( "one id for two that say nothing about it",
        {|GET "/books/new" and GET "/books-new" have the same id. Give one of them another ~id|},
        document [ plain "/books/new"; plain "/books-new" ] );
      ( "one name for two schemas",
        {|two schemas have the name "Book", in GET "/books" and in GET "/books/old"|},
        document (with_two_named "Book") );
      ( "the name of the schema of all errors",
        {|two schemas have the name "ProblemDetails", in the errors of all routes and in GET "/books"|},
        document (with_two_named "ProblemDetails") );
      ( "one path for two",
        {|GET "/books/:a" and DELETE "/books/:b" have one path|},
        document
          [
            route "/books/:a" "a";
            Api.delete "/books/:b" (Api.path (Schema.field "b" Schema.bool)) ~answers:nothing no_content;
          ] );
    ];
  document [ plain "/books/new"; Api.get "/books-new" ~id:"new_books" Api.nothing ~answers:nothing no_content ] ()

let credentials () =
  List.iter
    (fun (what, credentials) ->
      match Api.custom ~credentials:[ Api.Header "X-Key"; credentials ] (fun continue -> continue ()) with
      | (_ : unit Api.input) -> failf "%s: accepted" what
      | exception Invalid_argument _ -> ())
    [
      ("a space", Api.Authorization "My scheme"); ("a tilde", Api.Header "a~b"); ("a slash", Api.Cookie "a/b");
      ("nothing", Api.Cookie "");
    ]

let () =
  let quick name test = test_case name `Quick test in
  run "Mistakes in a declaration of Kirin.Api"
    [
      ( "routes",
        [
          quick "what they read" inputs; quick "fields without words" fields; quick "what they answer" answers;
          quick "credentials" credentials;
        ] );
      ("lists of routes", [ quick "paths" paths; quick "documents" documents ]);
    ]
