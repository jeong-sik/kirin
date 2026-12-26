open Oauth2_type
module Schema = Kirin.Schema

let ( let* ) = Result.bind

type secret_in = [ `Header | `Body ]

let bad_answer url why = Bad_answer (Printf.sprintf "%s answered %s" url why)

let does_not_fit url errors =
  bad_answer url ("JSON that does not fit: " ^ Log_text.schema_errors errors)

let read url schema json = Result.map_error (does_not_fit url) (Schema.decode schema json)

let optional name schema =
  Schema.(
    let+ value = optional_field name (nullable schema) in
    Option.join value)

(* RFC 6749 section 5.2. *)
let refusal =
  Schema.(
    obj
      (let+ code = field "error" (string ())
       and+ description = optional "error_description" (string ()) in
       Refused { code; description }))

let send (http : http) request = Result.map_error (fun why -> Unreachable why) (http request)

(* GitHub reports an error with the status 200. *)
let json_of url (status, body) =
  match Kirin.Json.parse body with
  | Error _ -> Error (bad_answer url (Printf.sprintf "%d, without JSON" status))
  | Ok json -> (
    match Schema.decode refusal json with
    | Ok refused -> Error refused
    | Error _ when status = 200 -> Ok json
    | Error _ -> Error (bad_answer url (string_of_int status)))

(* {1 Tokens} *)

(* RFC 6749 section 7.1: a client must not use a token of a type that it does not
   know. *)
let bearer =
  Schema.(
    map
      (fun kind ->
        if String.equal (String.lowercase_ascii kind) "bearer" then Ok ()
        else Error "is not Bearer")
      (string ()))

(* A number (RFC 6749 section 5.1). Some providers send a text, such as Naver. *)
let seconds =
  Schema.(
    any_of
      [
        int ();
        map (fun text -> Option.to_result (int_of_string_opt text) ~none:"is no number") (string ());
      ])

let token_answer =
  Schema.(
    obj
      (let+ access_token = field "access_token" (string ~min_length:1 ())
       and+ () = field "token_type" bearer
       and+ refresh_token = optional "refresh_token" (string ())
       and+ expires_in = optional "expires_in" seconds
       and+ scope = optional "scope" (string ())
       and+ id_token = optional "id_token" (string ()) in
       ({ access_token; refresh_token; expires_in; scope }, id_token)))

let get_tokens http ~url { id; secret; redirect_uri = _ } secret_in parameters =
  let credentials, parameters =
    match secret_in with
    | `Body -> ([], parameters @ [ ("client_id", id); ("client_secret", secret) ])
    | `Header ->
      (* RFC 6749 section 2.3.1: both are form-encoded first. So the only "=" here is
         the one between them. *)
      let pair =
        Kirin.Urlencoded.encode [ (id, secret) ] |> String.map (function '=' -> ':' | c -> c)
      in
      ([ ("authorization", "Basic " ^ Base64.encode_string pair) ], parameters)
  in
  let headers =
    ("accept", "application/json")
    :: ("content-type", "application/x-www-form-urlencoded")
    :: credentials
  in
  let* answer = send http { meth = `POST; url; headers; body = Kirin.Urlencoded.encode parameters } in
  let* json = json_of url answer in
  read url token_answer json

(* GitHub refuses a request that does not say which program it is from. *)
let user_agent = "kirin"

let send_get http ~access_token url =
  let headers =
    [
      ("accept", "application/json");
      ("authorization", "Bearer " ^ access_token);
      ("user-agent", user_agent);
    ]
  in
  send http { meth = `GET; url; headers; body = "" }

let get http ~access_token url = Result.bind (send_get http ~access_token url) (json_of url)

let get_if_allowed http ~access_token url =
  let* status, body = send_get http ~access_token url in
  match status with
  | 403 | 404 -> Ok None
  | _ -> Result.map Option.some (json_of url (status, body))
