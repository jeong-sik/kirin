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
      List.find_opt (fun route -> Router.meth route = meth && Router.pattern route = pattern) routes
    in
    match with_method (Request.meth req), Request.meth req with
    | None, `HEAD -> with_method `GET
    | route, _ -> route)

let media_type (response : Response.t) =
  match response.body with
  | Problem _ -> Some Problem.json_type
  | String _ | Stream _ | Upgrade _ ->
    Option.map Header_value.main (Response.header "content-type" response)

(* [declared] can be a range, such as [image/*]. *)
let is_in declared media_type =
  let fits range name = range = "*" || range = name in
  match String.split_on_char '/' (Header_value.main declared), String.split_on_char '/' media_type with
  | [ main; sub ], [ sent_main; sent_sub ] -> fits main sent_main && fits sub sent_sub
  | _, _ -> false

let refused_json (Any schema) text =
  match Json.parse text with
  | Error error -> Some (" with a body that is not JSON: " ^ Json.error_message error)
  | Ok json ->
    (match Schema.decode schema json with
     | Ok _ -> None
     | Error errors ->
       let words = List.map (fun error -> Schema.Error.summary [ error ]) errors in
       Some (" with a body that its schema refuses: " ^ String.concat ", " words))

let content_differs declared (response : Response.t) =
  let is_encoded = Http.Header.mem response.headers "content-encoding" in
  match content_type declared, media_type response, response.body with
  | None, _, (String "" | Upgrade _) -> None
  | None, _, (String _ | Stream _ | Problem _) -> Some " with a body, and has declared none"
  | Some expected, None, _ -> Some (Printf.sprintf " without a content type, and has declared %s" expected)
  | Some expected, Some sent, _ when not (is_in expected sent) ->
    Some (Printf.sprintf " with %s, and has declared %s" sent expected)
  | Some _, Some _, String text when not is_encoded ->
    (match declared with
     | Json_content schema -> refused_json schema text
     | Nothing | Other_content _ | Problem -> None)
  | Some _, Some _, (String _ | Stream _ | Upgrade _ | Problem _) -> None

let answer_differs { answers; _ } req (response : Response.t) =
  let code = Http.Status.to_int response.status in
  let codes = List.map (fun { status; _ } -> Http.Status.to_int status) answers in
  let declared = List.find_opt (fun { status; _ } -> Http.Status.to_int status = code) answers in
  match declared, response.status with
  | _ when code >= 400 && media_type response = Some Problem.json_type -> None
  | None, (`Partial_content | `Not_modified) -> None
  | None, _ ->
    Some (", and has declared only " ^ String.concat ", " (List.map string_of_int codes))
  | Some _, _ when Request.meth req = `HEAD -> None
  | Some { content; _ }, _ -> content_differs content response

let differs routes req response =
  Option.bind (route_of routes req) (fun route ->
    Option.bind (Router.Private.operation route) (fun operation ->
      answer_differs operation req response
      |> Option.map (fun how ->
           Printf.sprintf "%s %S has answered %d%s"
             (Http.Method.to_string (Router.meth route))
             (Router.pattern route) (Response.status_code response) how)))
