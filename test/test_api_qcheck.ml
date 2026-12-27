(** What the document of {!Kirin.Api} says is what the server does. For declarations and
    requests that nobody has chosen, {!Json_schema} asks the document whether a request is
    right, and the router says what the server makes of it. *)

open Any_schema
module Api = Kirin.Api
module Request = Kirin.Request
module Response = Kirin.Response
module Test = QCheck2.Test

let json_type = "application/json"
let form_type = "application/x-www-form-urlencoded"
let no_content () _req = Kirin.empty `No_content
let accepted = [ Api.empty `No_content ]
let document routes = Api.to_json ~title:"Any" ~version:"1" routes

(* 204 for what the document allows, and 400 for everything else. *)
let agrees ~is_right response =
  match is_right, Response.status_code response with
  | true, 204 | false, 400 -> true
  | true, status -> Test.fail_reportf "right for the document, and the server says %d" status
  | false, status -> Test.fail_reportf "wrong for the document, and the server says %d" status

(* {1 A body of JSON, and an answer} *)

let shape_and_value =
  Gen.bind (shape 2) (fun shape -> Gen.map (fun value -> (shape, value)) (value shape))

let show_shape shape = Yojson.Safe.to_string (Schema.json_schema (schema_of (fresh_names ()) shape))

let routes_with shape value =
  let schema = schema_of (fresh_names ()) shape in
  [
    Api.post "/" (Api.json schema) ~answers:accepted no_content;
    Api.get "/" Api.nothing ~answers:[ Api.answer `OK schema ] (fun () _req -> Kirin.json value);
  ]

let json_bodies =
  Test.make ~name:"a body of JSON, and an answer" ~count:3000
    ~print:(fun (shape, value) -> show_shape shape ^ "\n" ^ Yojson.Safe.to_string value)
    shape_and_value
    (fun (shape, value) ->
      let routes = routes_with shape value in
      let app = Kirin.router routes and document = document routes in
      let is_valid place =
        let path = List.concat [ [ "paths"; "/" ]; place; [ "content"; json_type; "schema" ] ] in
        Json_schema.is_valid document (Json_schema.at path document) value
      in
      let body = Yojson.Safe.to_string value in
      let sent = Request.make `POST "/" ~headers:[ ("content-type", json_type) ] ~body in
      let asked = Request.make `GET "/" in
      let answer = app asked in
      agrees ~is_right:(is_valid [ "post"; "requestBody" ]) (app sent)
      && (is_valid [ "get"; "responses"; "200" ] = Option.is_none (Api.differs routes asked answer)
          || Test.fail_report "the document and Api.differs do not agree about the answer"))

(* {1 Texts in a path, a query, headers and a form} *)

type place = In_path | In_query | In_header | In_form

let places = [ In_path; In_query; In_header; In_form ]

let place_name = function
  | In_path -> "path"
  | In_query -> "query"
  | In_header -> "headers"
  | In_form -> "form"

(* As a client writes it that follows the document. In a text, the server reads some things
   that no document says: 1 is true, and an empty text is something that is not there. And
   a whole number has digits alone, while 2.0 is one for JSON Schema. *)
let text_of shape (value : json) =
  match shape, value with
  | _, `String "" -> "ab"
  | _, `String text -> text
  | Float _, (`Int _ | `Float _) -> Yojson.Safe.to_string value
  | _, `Int (0 | 1) -> "5"
  | _, `Float n when Float.is_integer n -> string_of_int (Float.to_int n)
  | _, value -> Yojson.Safe.to_string value

(* The texts that are sent for one name. *)
let texts_for place { name; need; shape } =
  let one shape = Gen.map (text_of shape) (value shape) in
  let count =
    match place, shape, need with
    | In_path, _, _ -> Gen.pure 1
    | (In_query | In_header | In_form), List _, _ -> Gen.int_range 0 3
    | (In_query | In_header | In_form), _, Required -> one_of [ 0; 1; 1; 1; 1; 1; 1 ]
    | (In_query | In_header | In_form), _, (With_default | Optional) -> Gen.int_range 0 1
  in
  let text = match shape with List { item; _ } -> one item | shape -> one shape in
  Gen.map (fun texts -> (name, texts)) (Gen.list_size count text)

let members_and_texts place =
  let open Gen in
  let one =
    oneof
      [
        simple;
        simple;
        map (fun shape -> Named shape) simple;
        map2 (fun one other -> Any_of [ one; other ]) simple simple;
        map (fun members -> Object { additional = true; members }) (members_of simple);
      ]
  in
  let shape =
    match place with
    | In_path | In_header -> one
    | In_query | In_form -> oneof [ one; one; list_of simple ]
  in
  let* members = members_of shape in
  map (fun texts -> (members, texts)) (all (List.map (texts_for place) members))

let route_for place members =
  let fields = fields_of (fresh_names ()) members in
  let segment { name; _ } = ":" ^ name in
  let pattern, input =
    match place with
    | In_path -> ("/" ^ String.concat "/" (List.map segment members), Api.path fields)
    | In_query -> ("/", Api.query fields)
    | In_header -> ("/", Api.header fields)
    | In_form -> ("/", Api.form fields)
  in
  Api.post pattern input ~answers:accepted no_content

(* Each byte as its code, which is right in a path, in a query and in a form. *)
let encoded text =
  String.to_seq text
  |> Seq.map (fun c -> Printf.sprintf "%%%02X" (Char.code c))
  |> List.of_seq |> String.concat ""

let request_for place texts =
  let pairs = List.concat_map (fun (name, texts) -> List.map (fun text -> (name, text)) texts) texts in
  let query = String.concat "&" (List.map (fun (name, text) -> name ^ "=" ^ encoded text) pairs) in
  match place with
  | In_path ->
    Request.make `POST ("/" ^ String.concat "/" (List.map (fun (_, text) -> encoded text) pairs))
  | In_query -> Request.make `POST ("/?" ^ query)
  | In_header -> Request.make `POST "/" ~headers:pairs
  | In_form -> Request.make `POST "/" ~headers:[ ("content-type", form_type) ] ~body:query

(* What the document says about one name. *)
type described = { name : string; is_required : bool; is_json : bool; schema : json }

let described_in_form operation =
  let form = Json_schema.at [ "requestBody"; "content"; form_type ] operation in
  let schema = Json_schema.at [ "schema" ] form in
  let is_required name =
    match Json_schema.find "required" schema with
    | Some (`List names) -> List.mem (`String name) names
    | Some _ | None -> false
  and is_json name =
    let encoding = Option.bind (Json_schema.find "encoding" form) (Json_schema.find name) in
    Option.bind encoding (Json_schema.find "contentType") = Some (`String json_type)
  in
  match Json_schema.at [ "properties" ] schema with
  | `Assoc properties ->
    List.map
      (fun (name, schema) -> { name; is_required = is_required name; is_json = is_json name; schema })
      properties
  | _ -> []

let described_as_parameters operation =
  let one parameter =
    let is_json, schema =
      match Json_schema.find "schema" parameter with
      | Some schema -> (false, schema)
      | None -> (true, Json_schema.at [ "content"; json_type; "schema" ] parameter)
    in
    {
      name = Yojson.Safe.Util.to_string (Json_schema.at [ "name" ] parameter);
      is_required = Json_schema.find "required" parameter = Some (`Bool true);
      is_json;
      schema;
    }
  in
  match Json_schema.find "parameters" operation with
  | Some (`List parameters) -> List.map one parameters
  | Some _ | None -> []

(* A text is a text, and for a schema that asks for a number or for true it is that. *)
let readings text : json list =
  match Kirin.Json.parse text with
  | Ok ((`Int _ | `Float _ | `Bool _) as value) -> [ `String text; value ]
  | Ok _ | Error _ -> [ `String text ]

let rec readings_of_all = function
  | [] -> [ [] ]
  | text :: others ->
    let others = readings_of_all others in
    List.concat_map (fun value -> List.map (List.cons value) others) (readings text)

let is_right document texts { name; is_required; is_json; schema } =
  let is_valid = Json_schema.is_valid document schema in
  match List.assoc name texts with
  | [] -> not is_required
  | [ text ] when is_json ->
    (match Kirin.Json.parse text with Ok json -> is_valid json | Error _ -> false)
  | texts when Json_schema.find "type" schema = Some (`String "array") ->
    List.exists (fun items -> is_valid (`List items)) (readings_of_all texts)
  | [ text ] -> List.exists is_valid (readings text)
  | _ :: _ :: _ -> false

let document_and_server_agree (place, (members, texts)) =
  let route = route_for place members in
  let document = document [ route ] in
  let operation =
    match Json_schema.at [ "paths" ] document with
    | `Assoc [ (_, path) ] -> Json_schema.at [ "post" ] path
    | _ -> Test.fail_report "one route has one path"
  in
  let described =
    match place with
    | In_form -> described_in_form operation
    | In_path | In_query | In_header -> described_as_parameters operation
  in
  (List.compare_lengths described members = 0
   || Test.fail_report "the document does not have all of them")
  && agrees
       ~is_right:(List.for_all (is_right document texts) described)
       (Kirin.router [ route ] (request_for place texts))

let texts =
  let show (place, (members, texts)) =
    let one (name, texts) = Printf.sprintf "%s: %s" name (String.concat " | " texts) in
    String.concat "\n"
      (place_name place
       :: Yojson.Safe.to_string (document [ route_for place members ])
       :: List.map one texts)
  in
  let anywhere =
    Gen.bind (one_of places) (fun place ->
      Gen.map (fun members_and_texts -> (place, members_and_texts)) (members_and_texts place))
  in
  Test.make ~name:"texts in a path, a query, headers and a form" ~count:4000 ~print:show anywhere
    document_and_server_agree

(* {1 Whether the generators are worth something} *)

(* If nearly all requests were right, or nearly all wrong, the document and the server would
   agree about them whatever it says. *)
let both_happen () =
  let count = 1000 in
  let check what gen is_right =
    let cases = Gen.generate ~rand:(Random.State.make [| 1 |]) ~n:count gen in
    let right = List.length (List.filter is_right cases) in
    if right < count / 5 || right > count * 4 / 5 then
      Alcotest.failf "%s: %d of %d are right" what right count
  in
  check "bodies" shape_and_value (fun (shape, value) ->
    Result.is_ok (Schema.decode (schema_of (fresh_names ()) shape) value));
  List.iter
    (fun place ->
      check (place_name place) (members_and_texts place) (fun (members, texts) ->
        let app = Kirin.router [ route_for place members ] in
        Response.status_code (app (request_for place texts)) = 204))
    places

let () =
  Alcotest.run "Kirin.Api, for any declaration"
    [
      ( "what is described is what is served",
        [
          Alcotest.test_case "both happen" `Quick both_happen;
          QCheck_alcotest.to_alcotest json_bodies;
          QCheck_alcotest.to_alcotest texts;
        ] );
    ]
