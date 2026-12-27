open Operation

(* [read continue] is a handler: it goes on with [continue] and the value, or answers
   itself. *)
type 'a input = {
  parts : part list;
  read : ('a -> Router.handler) -> Router.handler;
}

let nothing = { parts = []; read = (fun continue req -> continue () req) }
let ( let+ ) input f = { input with read = (fun continue -> input.read (fun value -> continue (f value))) }

let ( and+ ) one other =
  {
    parts = one.parts @ other.parts;
    read =
      (fun continue ->
        one.read (fun first -> other.read (fun second -> continue (first, second))));
  }

let reading part read =
  {
    parts = [ part ];
    read =
      (fun continue req ->
        match read req with
        | Ok value -> continue value req
        | Error error -> Input.response error);
  }

let pairs place fields pairs_of =
  reading (Parameters (place, fields)) (fun req ->
    Schema.decode_pairs fields (pairs_of req)
    |> Result.map_error (fun errors -> Input.Invalid errors))

let path fields = pairs In_path fields (fun (req : Request.t) -> req.params)
let query fields = reading (Parameters (In_query, fields)) (Input.query fields)

let header fields =
  let names = List.map (fun (field : Schema.Private.field) -> field.name) (Schema.Private.fields fields) in
  pairs In_header fields (fun req ->
    List.concat_map
      (fun name ->
        List.map (fun value -> (name, value)) (Http.Header.get_multi (Request.headers req) name))
      names)

let json schema = reading (Json schema) (Input.json schema)
let form fields = reading (Form fields) (Input.form fields)

type credentials = Operation.credentials =
  | Authorization of string
  | Header of string
  | Cookie of string

let custom ?(credentials = []) rule =
  List.iter check_credentials credentials;
  { parts = [ One_of credentials ]; read = rule }

type answer = Operation.answer

let with_content content ?description status = { status; description; content }
let answer ?description status schema = with_content (Json_content (Any schema)) ?description status
let empty ?description status = with_content Nothing ?description status

let data ?description ~content_type status =
  with_content (Other_content content_type) ?description status

let problem ?description status = with_content Problem ?description status

type 'a declaration =
  ?summary:string ->
  ?description:string ->
  ?tags:string list ->
  ?id:string ->
  string ->
  'a input ->
  answers:answer list ->
  ('a -> Router.handler) ->
  Router.route

let route (meth : meth) ?summary ?description ?tags ?id pattern input ~answers handler =
  let route = Router.route (meth :> Http.Method.t) pattern (input.read handler) in
  let operation = make meth ~pattern ?summary ?description ?tags ?id input.parts answers in
  Router.Private.describe operation route

let get ?summary = route `GET ?summary
let post ?summary = route `POST ?summary
let put ?summary = route `PUT ?summary
let patch ?summary = route `PATCH ?summary
let delete ?summary = route `DELETE ?summary

let to_json = Openapi.document

let document ?description ?servers ~title ~version routes =
  let text = Yojson.Safe.to_string (to_json ?description ?servers ~title ~version routes) in
  fun _req -> Response.json_string text

(* Comparing an answer with what was declared *)

(* The router has the same rule for HEAD. *)
let route_of routes req =
  Option.bind (Request.route req) (fun pattern ->
    let with_method meth =
      List.find_opt
        (fun route -> Router.meth route = meth && String.equal (Router.pattern route) pattern)
        routes
    in
    match with_method (Request.meth req), Request.meth req with
    | None, `HEAD -> with_method `GET
    | route, _ -> route)

let sent_type (response : Response.t) =
  match response.body with
  | Problem _ -> Some Problem.json_type
  | String _ | Stream _ | Upgrade _ ->
    Option.map Header_value.main (Response.header "content-type" response)

(* What is declared can be a range, such as [image/*]. *)
let is_in declared media_type =
  let fits range name = String.equal range "*" || String.equal range name in
  match
    String.split_on_char '/' (Header_value.main declared), String.split_on_char '/' media_type
  with
  | [ kind; name ], [ sent_kind; sent_name ] -> fits kind sent_kind && fits name sent_name
  | _, _ -> false

let value_differs schema json =
  match Schema.decode schema json with
  | Ok _ -> None
  | Error errors ->
    let in_words error = Schema.Error.summary [ error ] in
    Some
      (" with a body that does not fit its schema: "
       ^ String.concat ", " (List.map in_words errors))

let text_differs schema (response : Response.t) text =
  if Http.Header.mem response.headers "content-encoding" then None
  else
    match Json.parse text with
    | Error error -> Some (" with a body that is not JSON: " ^ Json.error_message error)
    | Ok json -> value_differs schema json

let body_differs (content : content) (response : Response.t) =
  match content, response.body with
  | Nothing, (String "" | Upgrade _) -> None
  | Nothing, (String _ | Stream _ | Problem _) -> Some " with a body, and has declared none"
  | Json_content (Any schema), String text -> text_differs schema response text
  | Problem, String text -> text_differs problem_schema response text
  | Problem, Problem problem ->
    value_differs problem_schema (Problem.to_json ~status:response.status problem)
  | Other_content _, (String _ | Stream _ | Upgrade _ | Problem _)
  | (Json_content _ | Problem), (Stream _ | Upgrade _)
  | Json_content _, Problem _ ->
    None

let content_differs content response =
  match media_type content, sent_type response with
  | Some declared, Some sent when not (is_in declared sent) ->
    Some (Printf.sprintf " with %s, and has declared %s" sent declared)
  | Some declared, None ->
    Some (Printf.sprintf " without a content type, and has declared %s" declared)
  | Some _, Some _ | None, (Some _ | None) -> body_differs content response

(* What a middleware such as {!Conditional} makes of a 200, for a request that asks for it. *)
let is_for_a_condition status =
  List.mem (Http.Status.to_int status)
    [ Http.Status.to_int `Partial_content; Http.Status.to_int `Not_modified ]

let answer_differs { answers; _ } req (response : Response.t) =
  let code = Response.status_code response in
  let declared =
    List.find_map
      (fun { status; content; _ } ->
        if Http.Status.to_int status = code then Some content else None)
      answers
  in
  let is_error = is_error response.status in
  let sends_an_error_as media_type = is_error && sent_type response = Some media_type in
  match declared with
  | None when is_for_a_condition response.status -> None
  | None when not is_error ->
    let codes = List.map (fun { status; _ } -> string_of_int (Http.Status.to_int status)) answers in
    Some (", and has declared only " ^ String.concat ", " codes)
  | Some _ | None when Request.meth req = `HEAD -> None
  (* The document has these two types for every error. *)
  | Some _ | None when sends_an_error_as Problem.json_type -> body_differs Problem response
  | Some _ | None when sends_an_error_as problem_page_type -> None
  | Some content -> content_differs content response
  | None -> content_differs Problem response

let differs routes req response =
  Option.bind (route_of routes req) (fun route ->
    Option.bind (Router.Private.operation route) (fun operation ->
      Option.map
        (fun how ->
          Printf.sprintf "%s %S has answered %d%s"
            (Http.Method.to_string (Router.meth route))
            (Router.pattern route) (Response.status_code response) how)
        (answer_differs operation req response)))
