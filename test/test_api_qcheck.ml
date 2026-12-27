(** What the document of {!Kirin.Api} says is what the server does. The client here has only
    the document, for declarations that nobody has chosen: it makes values for the schemas in
    it, and writes them as it says. {!Json_schema} tells whether a value is right, and the
    router what the server makes of the request. *)

open Any_schema
module Api = Kirin.Api
module Request = Kirin.Request
module Response = Kirin.Response
module Test = QCheck2.Test

let json_type = "application/json"
let page_type = "text/html"
let text_type = "text/plain"
let binary_type = "application/octet-stream"
let no_content () _req = Kirin.empty `No_content
let accepted = Api.empty `No_content
let document routes = Api.to_json ~title:"Any" ~version:"1" routes

(* 204 for what the document allows, and [otherwise] for everything else. *)
let agrees ?(otherwise = 400) ~is_right response =
  let status = Response.status_code response in
  if is_right then
    status = 204 || Test.fail_reportf "right for the document, and the server says %d" status
  else
    status = otherwise || Test.fail_reportf "wrong for the document, and the server says %d" status

(* {1 A body of JSON, and an answer} *)

let show_shape shape = Yojson.Safe.to_string (Schema.json_schema (schema_of (fresh_names ()) shape))

let routes_with shape value =
  let schema = schema_of (fresh_names ()) shape in
  [
    Api.post "/" (Api.json schema) ~answers:[ accepted ] no_content;
    Api.get "/" Api.nothing ~answers:[ Api.answer `OK schema ] (fun () _req -> Kirin.json value);
  ]

(* What the document has at a place of the only path. *)
let schema_at place document =
  Json_schema.at (List.concat [ [ "paths"; "/" ]; place; [ "content"; json_type; "schema" ] ]) document

let in_the_body = schema_at [ "post"; "requestBody" ]
let in_the_answer = schema_at [ "get"; "responses"; "200" ]

let shape_and_value =
  Gen.bind (shape 2) (fun shape ->
    let document = document (routes_with shape `Null) in
    Gen.map (fun value -> (shape, value)) (value document (in_the_body document)))

let json_bodies =
  Test.make ~name:"a body of JSON, and an answer" ~count:3000
    ~print:(fun (shape, value) -> show_shape shape ^ "\n" ^ Yojson.Safe.to_string value)
    shape_and_value
    (fun (shape, value) ->
      let routes = routes_with shape value in
      let app = Kirin.router routes and document = document routes in
      let is_valid schema = Json_schema.is_valid document schema value in
      let body = Yojson.Safe.to_string value in
      let sent = Request.make `POST "/" ~headers:[ ("content-type", json_type) ] ~body in
      let asked = Request.make `GET "/" in
      let answer = app asked in
      agrees ~is_right:(is_valid (in_the_body document)) (app sent)
      && (is_valid (in_the_answer document) = Option.is_none (Api.differs routes asked answer)
          || Test.fail_report "the document and Api.differs do not agree about the answer"))

(* {1 Values in a path, a query, headers and a form} *)

type place = In_path | In_query | In_header | In_urlencoded | In_multipart

let places = [ In_path; In_query; In_header; In_urlencoded; In_multipart ]

let place_name = function
  | In_path -> "path"
  | In_query -> "query"
  | In_header -> "headers"
  | In_urlencoded -> "application/x-www-form-urlencoded"
  | In_multipart -> "multipart/form-data"

let shapes place =
  let open Gen in
  let one =
    oneof
      [
        simple; simple; named simple; pure Json; object_of simple;
        map2 (fun one other -> Any_of [ one; other ]) simple simple;
      ]
  and several item = oneof [ list_of item; named (list_of item) ] in
  match place with
  | In_path | In_header -> one
  | In_query | In_urlencoded -> oneof [ one; one; several simple ]
  | In_multipart ->
    let file = oneof [ pure File; several (pure File) ] in
    oneof [ one; one; several simple; several (object_of simple); file ]

(* What a route can say about the status with which Kirin refuses a request itself. *)
let refusals =
  [
    [];
    [ Api.problem `Bad_request ];
    [ Api.empty `Bad_request ];
    [ Api.answer `Bad_request Schema.bool ];
    [ Api.data ~content_type:"text/csv" `Bad_request ];
  ]

let route_for place members refusals =
  let fields = fields_of (fresh_names ()) members in
  let segment { name; _ } = ":" ^ name in
  let pattern, input =
    match place with
    | In_path -> ("/" ^ String.concat "/" (List.map segment members), Api.path fields)
    | In_query -> ("/", Api.query fields)
    | In_header -> ("/", Api.header fields)
    | In_urlencoded | In_multipart -> ("/", Api.form fields)
  in
  Api.post pattern input ~answers:(accepted :: refusals) no_content

(* {2 What the document says about each name} *)

type described = {
  name : string;
  is_required : bool;
  schema : json;
  content_type : string;  (** Of the value, or of each item when it is a list. *)
}

let items_of document schema =
  let schema = Json_schema.resolved document schema in
  if Json_schema.find "type" schema = Some (`String "array") then
    Some (Json_schema.at [ "items" ] schema)
  else None

(* https://spec.openapis.org/oas/v3.1.1.html#encoding-object: what a field of a form is when
   the document does not say it. *)
let rec usual_type document schema =
  match items_of document schema, Json_schema.find "type" (Json_schema.resolved document schema) with
  | Some item, _ -> usual_type document item
  | None, None -> binary_type
  | None, Some (`String "object") -> json_type
  | None, Some _ -> text_type

let in_a_form document media_type operation =
  let form = Json_schema.at [ "requestBody"; "content"; media_type ] operation in
  List.map
    (fun (name, is_required, schema) ->
      let encoding = Option.bind (Json_schema.find "encoding" form) (Json_schema.find name) in
      let said what = Option.bind encoding (Json_schema.find what) in
      let content_type =
        match said "style", said "contentType" with
        | Some _, _ -> text_type
        | None, Some (`String content_type) -> content_type
        | None, (Some _ | None) -> usual_type document schema
      in
      { name; is_required; schema; content_type })
    (Json_schema.properties (Json_schema.at [ "schema" ] form))

let as_parameters operation =
  let one parameter =
    let content_type, schema =
      match Json_schema.find "schema" parameter with
      | Some schema -> (text_type, schema)
      | None -> (json_type, Json_schema.at [ "content"; json_type; "schema" ] parameter)
    in
    {
      name = Yojson.Safe.Util.to_string (Json_schema.at [ "name" ] parameter);
      is_required = Json_schema.find "required" parameter = Some (`Bool true);
      schema;
      content_type;
    }
  in
  match Json_schema.find "parameters" operation with
  | Some (`List parameters) -> List.map one parameters
  | Some _ | None -> []

(* {2 A client that does what the document says} *)

(* A field of a page has neither a type nor the name of a file, and a [Blob] of a script has
   both. Other programs can give a part a type alone. *)
type style = Field | Typed | Blob

type request = {
  place : place;
  route : Kirin.route;
  document : json;
  operation : json;
  values : (described * json option) list;  (** [None] for a name that is left out. *)
  style : style;
}

let request place =
  let open Gen in
  let* members = members_of (shapes place) in
  let* refusals = one_of refusals in
  let route = route_for place members refusals in
  let document = document [ route ] in
  let operation =
    match Json_schema.at [ "paths" ] document with
    | `Assoc [ (_, path) ] -> Json_schema.at [ "post" ] path
    | _ -> failwith "one route has one path"
  in
  let described =
    match place with
    | In_path | In_query | In_header -> as_parameters operation
    | In_urlencoded | In_multipart -> in_a_form document (place_name place) operation
  in
  if List.compare_lengths described members <> 0 then failwith "the document does not have all of them";
  let value_for ({ is_required; schema; _ } as described) =
    let+ is_there =
      match place with
      | In_path -> pure true
      | In_query | In_header | In_urlencoded | In_multipart ->
        if is_required then map (fun n -> n > 0) (int_range 0 9) else bool
    and+ value = value document schema in
    (described, if is_there then Some value else None)
  in
  let+ values = all (List.map value_for described)
  and+ style = one_of [ Field; Typed; Blob ] in
  { place; route; document; operation; values; style }

(* A whole number has digits alone, unless the schema is for all numbers. The document says
   that 2.0 is one, and the server does not take it, see {!Kirin.Api.document}. *)
let text_of schema (value : json) =
  match value with
  | `String text -> text
  | `Float n when Float.is_integer n && Json_schema.find "type" schema <> Some (`String "number") ->
    Printf.sprintf "%.0f" n
  | value -> Yojson.Safe.to_string value

(* A list is its name once for each item in a query and a form, and one text in a path and a
   header. JSON is one text, but a form has a part for each item of a list. *)
let texts_of document place { schema; content_type; _ } (value : json) =
  let items = items_of document schema in
  let single = Json_schema.resolved document (Option.value items ~default:schema) in
  let text value =
    if content_type = json_type then Yojson.Safe.to_string value else text_of single value
  in
  match value, place with
  | `List values, (In_query | In_urlencoded | In_multipart)
    when content_type <> json_type || Option.is_some items ->
    List.map text values
  | `List values, (In_path | In_header) when content_type <> json_type ->
    [ String.concat "," (List.map text values) ]
  | value, (In_path | In_query | In_header | In_urlencoded | In_multipart) -> [ text value ]

(* Each name with its type and the texts that are sent for it. *)
let sent { place; document; values; _ } =
  List.map
    (fun (described, value) ->
      (described, Option.fold value ~none:[] ~some:(texts_of document place described)))
    values

(* Each byte as its code, which is right in a path, in a query and in a form. *)
let encoded text =
  String.to_seq text
  |> Seq.map (fun c -> Printf.sprintf "%%%02X" (Char.code c))
  |> List.of_seq |> String.concat ""

let part style ({ name; content_type; _ }, text) =
  let filename = {|; filename="blob"|} and with_type = "\r\ncontent-type: " ^ content_type in
  let more =
    match style with
    | Field when content_type <> binary_type -> ""
    | Typed when content_type <> binary_type -> with_type
    | Field | Typed | Blob -> filename ^ with_type
  in
  Printf.sprintf "--b\r\ncontent-disposition: form-data; name=\"%s\"%s\r\n\r\n%s\r\n" name more text

let written ({ place; style; _ } as request) =
  let sent = List.concat_map (fun (one, texts) -> List.map (fun text -> (one, text)) texts) (sent request) in
  let query = String.concat "&" (List.map (fun ({ name; _ }, text) -> name ^ "=" ^ encoded text) sent) in
  let post_form parameters body =
    Request.make `POST "/" ~headers:[ ("content-type", place_name place ^ parameters) ] ~body
  in
  match place with
  | In_path ->
    Request.make `POST ("/" ^ String.concat "/" (List.map (fun (_, text) -> encoded text) sent))
  | In_query -> Request.make `POST ("/?" ^ query)
  | In_header ->
    Request.make `POST "/" ~headers:(List.map (fun ({ name; _ }, text) -> (name, text)) sent)
  | In_urlencoded -> post_form "" query
  | In_multipart -> post_form "; boundary=b" (String.concat "" (List.map (part style) sent) ^ "--b--\r\n")

(* {2 Whether a request is right} *)

(* A text is a text, and for a schema that asks for a number or for true it is that. The
   server has more words for true, see {!Kirin.Schema.decode_pairs}. *)
let readings text : json list =
  match text, Kirin.Json.parse text with
  | "1", _ -> [ `String text; `Int 1; `Bool true ]
  | "0", _ -> [ `String text; `Int 0; `Bool false ]
  | _, Ok ((`Int _ | `Float _ | `Bool _) as value) -> [ `String text; value ]
  | _, (Ok _ | Error _) -> [ `String text ]

let rec combinations = function
  | [] -> [ [] ]
  | choices :: others ->
    let others = combinations others in
    List.concat_map (fun one -> List.map (List.cons one) others) choices

(* A right value stays right when it is written. The text of a wrong one can be that of a
   right one, such as "7" for a number, and then the server cannot know. *)
let is_right document ({ is_required; schema; content_type; _ }, value) texts =
  let is_valid = Json_schema.is_valid document schema in
  (* An input that nobody has filled in sends an empty text, and an empty file is one. *)
  let is_nothing = texts = [] || (texts = [ "" ] && content_type <> binary_type) in
  let read text =
    if content_type = json_type then Result.to_list (Kirin.Json.parse text)
    else if content_type = binary_type then [ `String text ]
    else readings text
  in
  match value, items_of document schema, texts with
  | None, _, _ -> not is_required
  | Some value, _, _ when is_valid value -> true
  | Some _, _, _ when is_nothing && not is_required -> true
  | Some _, Some _, _ ->
    List.exists (fun items -> is_valid (`List items)) (combinations (List.map read texts))
  | Some _, None, [ text ] -> List.exists is_valid (read text)
  | Some _, None, ([] | _ :: _ :: _) -> false

(* A client finds the answer under its status, or under [default], then the type, and there a
   schema that fits. *)
let is_described { document; operation; _ } response accept =
  let answers = Json_schema.at [ "responses" ] operation in
  let answer =
    match Json_schema.find (string_of_int (Response.status_code response)) answers with
    | Some answer -> answer
    | None -> Json_schema.at [ "default" ] answers
  in
  let sent = Response.to_http ~accept response in
  let content_type =
    match Http.Header.get sent.headers "content-type" with
    | Some value -> List.hd (String.split_on_char ';' value)
    | None -> "no type"
  in
  let content = Json_schema.find "content" (Json_schema.resolved document answer) in
  match Option.bind content (Json_schema.find content_type), sent.body with
  | None, _ -> Test.fail_reportf "the document does not say that the answer can be %s" content_type
  | Some media_type, String text ->
    let value = if content_type = page_type then `String text else Yojson.Safe.from_string text in
    let fits schema = Json_schema.is_valid document schema value in
    Option.fold ~none:true ~some:fits (Json_schema.find "schema" media_type)
    || Test.fail_reportf "the document says something else about %s" text
  | Some _, (Stream _ | Upgrade _) -> Test.fail_report "an answer without a text"

let document_and_server_agree ({ place; route; document; values; _ } as request) =
  let texts = List.map snd (sent request) in
  let response = Kirin.router [ route ] (written request) in
  let is_right = List.for_all2 (is_right document) values texts in
  (* An empty segment leads somewhere else. *)
  let otherwise = if place = In_path && List.mem [ "" ] texts then 404 else 400 in
  agrees ~is_right ~otherwise response
  && (Response.status_code response <> 400
      || List.for_all (is_described request response) [ json_type; page_type ])

let texts =
  let show ({ place; document; _ } as request) =
    let one ({ name; _ }, texts) = Printf.sprintf "%s: %s" name (String.concat " | " texts) in
    String.concat "\n"
      (place_name place :: Yojson.Safe.to_string document :: List.map one (sent request))
  in
  Test.make ~name:"values in a path, a query, headers and a form" ~count:5000 ~print:show
    (Gen.bind (one_of places) request)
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
      check (place_name place) (request place) (fun request ->
        Response.status_code (Kirin.router [ request.route ] (written request)) = 204))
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
