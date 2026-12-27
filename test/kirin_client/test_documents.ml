(* The examples of README.md and docs/API.md, letter by letter, and what they do. *)

open Scripted_server
module Oauth2 = Kirin_oauth.Oauth2

(* {1 README.md} *)

let weather client req =
  let query = [ "city", Kirin.param "city" req ] in
  match Client.get client "https://api.example.com/weather" ~query ~retries:2 with
  | Ok { status = `OK; body; _ } -> Kirin.json_string body
  | Ok _ -> Kirin.problem `Bad_gateway
  | Error error ->
    Kirin.Logger.warn "%s" (Client.Error.to_string error);
    Kirin.problem `Bad_gateway

(* {1 docs/API.md} *)

let export client spans =
  let json = Kirin.Trace.otlp spans ~resource:[ ("service.name", `String "shop") ] in
  match
    Client.post client "http://localhost:4318/v1/traces" ~body:(Client.json json) ~retries:2
  with
  | Ok { status = `OK; _ } -> ()
  | Ok { status; _ } -> failwith ("the collector says " ^ Http.Status.to_string status)
  | Error error -> failwith ("no collector: " ^ Client.Error.to_string error)

let http client { Oauth2.meth; url; headers; body } =
  let body =
    match meth with
    | `GET -> None
    | `POST -> Some { Client.content_type = "application/x-www-form-urlencoded"; bytes = body }
  in
  match Client.request client (meth :> Http.Method.t) url ~headers ?body with
  | Ok { status; body; _ } -> Ok (Http.Status.to_int status, body)
  | Error error -> Error (Client.Error.to_string error)

let last_release client req =
  let part name = Client.Url.encode (Kirin.param name req) in
  let url =
    Printf.sprintf "https://api.github.com/repos/%s/%s/releases/latest" (part "owner")
      (part "project")
  in
  match Client.get client url ~retries:2 with
  | Ok { status = `OK; body; _ } -> Kirin.json_string body
  | Ok { status = `Not_found; _ } -> Kirin.not_found ()
  | Ok _ -> Kirin.problem `Bad_gateway
  | Error error ->
    Kirin.Logger.warn "%s" (Client.Error.to_string error);
    Kirin.problem `Bad_gateway

let patient = { Client.Limits.default with whole = 120. }

let messages client ~name ~password =
  let user = Client.with_cookies client in
  let fields = Client.form [ "name", name; "password", password ] in
  match Client.post user "https://forum.example.com/login" ~body:fields with
  | Ok _ -> Client.get user "https://forum.example.com/messages"
  | Error error -> Error error

let save client url path =
  Client.with_response client `GET url (fun response ->
    match response.status with
    | `OK ->
      Eio.Path.with_open_out ~create:(`Or_truncate 0o600) path (fun file ->
        Eio.Flow.copy (Client.Body.source response.body) file);
      Ok ()
    | status -> Error status)

let ask client ~key question ~on_word =
  let headers = [ "Authorization", "Bearer " ^ key ] in
  let body = Client.json (`Assoc [ "prompt", `String question; "stream", `Bool true ]) in
  Client.with_response client `POST "https://models.example.com/v1/answers" ~headers ~body
    (fun response ->
      match response.status with
      | `OK ->
        Client.Events.iter
          (fun event -> on_word event.data)
          (Client.Events.of_body response.body);
        Ok ()
      | status -> Error (status, Client.Body.to_string response.body))

let client_for_database ~sw ~env pem =
  match Client.Trust.system_and pem with
  | Ok trust -> Client.create ~sw ~env ~trust ()
  | Error why -> failwith why

let client_for_previews ~sw ~env =
  Client.create ~sw ~env ~allow:Client.Address.is_public ()

(* {1 What they do} *)

(* [answer] is a server for [host], with a certificate for that name. *)
let with_api host ?limits answer fn =
  let shows = Certificates.(server_for host ~by:trusted) in
  let script = Test_https.with_tls ~shows (serve answer) in
  Test_https.run ~names:[ host, [ "192.0.2.1" ] ] ?limits script fn

let check_response name (status, body) response =
  check_int name status (Kirin.Response.status_code response);
  Option.iter
    (fun body -> Alcotest.(check string) name body (Kirin.Response.body_to_string response))
    body

let handlers () =
  let answer c (request : request) =
    match request.line with
    | "GET /weather?city=a%20b HTTP/1.1" -> respond c {|{"rain":true}|}
    | _ -> respond c ~status:"500 Broken" "no"
  in
  with_api "api.example.com" answer (fun client _ ->
    let app = Kirin.router [ Kirin.get "/weather/:city" (weather client) ] in
    let get path = Kirin.Server.answer app (Kirin.Request.make `GET path) in
    check_response "the weather" (200, Some {|{"rain":true}|}) (get "/weather/a%20b");
    check_response "a server that is broken" (502, None) (get "/weather/c"));
  let answer c (request : request) =
    match request.line with
    | "GET /repos/a/b%2Fc/releases/latest HTTP/1.1" -> respond c "{}"
    | _ -> respond c ~status:"404 Not Found" "no"
  in
  with_api "api.github.com" answer (fun client _ ->
    let app = Kirin.router [ Kirin.get "/releases/:owner/:project" (last_release client) ] in
    let get path = Kirin.Server.answer app (Kirin.Request.make `GET path) in
    check_response "a release" (200, Some "{}") (get "/releases/a/b%2Fc");
    check_response "none" (404, None) (get "/releases/a/c"))

let forum () =
  let log_in req =
    let answer = Kirin.text (Kirin.Request.body req) in
    Kirin.Response.add_header "Set-Cookie" "user=ann; Secure; HttpOnly" answer
  in
  let messages_of req = Kirin.text (Option.value (Kirin.header "cookie" req) ~default:"") in
  Kirin_testing.run @@ fun t ->
  Kirin_testing.serve t "https://forum.example.com"
    (Kirin.router [ Kirin.post "/login" log_in; Kirin.get "/messages" messages_of ]);
  let result = messages (Kirin_testing.client t) ~name:"ann" ~password:"secret" in
  check_outcome "with the cookie" (Ok (200, "user=ann")) result

let language_model () =
  let answer (c : connection) (request : request) =
    if List.assoc_opt "Authorization" request.headers = Some "Bearer right" then begin
      c.sleep 100.;
      send c "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n";
      send c "12\r\ndata: a\n\ndata: b\n\n\r\n0\r\n\r\n"
    end
    else respond c ~status:"401 Unauthorized" request.body
  in
  with_api "models.example.com" ~limits:patient answer @@ fun client _ ->
  let words = ref [] in
  let ask key = ask client ~key "why?" ~on_word:(fun word -> words := word :: !words) in
  Alcotest.(check bool) "the answer" true (ask "right" = Ok (Ok ()));
  Alcotest.(check (list string)) "its words" [ "a"; "b" ] (List.rev !words);
  Alcotest.(check bool) "no" true
    (ask "wrong" = Ok (Error (`Unauthorized, {|{"prompt":"why?","stream":true}|})))

let one_span =
  {
    Kirin.Trace.trace_id = String.make 32 'a';
    span_id = String.make 16 'b';
    parent_id = None;
    state = [];
    name = "send mail";
    kind = Internal;
    began = 1_798_286_400_000_000_000;
    ended = 1_798_286_400_000_000_001;
    attributes = [ "order.id", `Int 7 ];
    error = None;
  }

let a_collector () =
  let names = [ "localhost", [ "127.0.0.1" ] ] in
  let got = ref [] in
  let busy_at_first c request =
    got := request :: !got;
    respond c "{}" ~status:(if List.length !got = 1 then "503 Service Unavailable" else "200 OK")
  in
  run ~names (serve busy_at_first) (fun client server ->
    export client [ one_span ];
    Alcotest.(check (list int)) "the usual port" [ 4318 ]
      (List.map (fun (_, _, port) -> port) server.attempts));
  (match !got with
   | [ { line; headers; body }; _ ] ->
     Alcotest.(check string) "where they go" "POST /v1/traces HTTP/1.1" line;
     Alcotest.(check (option string)) "their type" (Some "application/json")
       (List.assoc_opt "Content-Type" headers);
     let json = Kirin.Trace.otlp [ one_span ] ~resource:[ "service.name", `String "shop" ] in
     Alcotest.(check string) "the spans" (Yojson.Safe.to_string json) body
   | requests -> Alcotest.failf "%d requests" (List.length requests));
  List.iter
    (fun (name, script) ->
      run ~names script @@ fun client _ ->
      match export client [ one_span ] with
      | () -> Alcotest.failf "%s: nobody hears that the spans are lost" name
      | exception Failure _ -> ())
    [ "it refuses them", always (response ~status:"400 Bad Request" "{}"); "it is gone", finish ]

let login () =
  let is_type (name, _) = String.lowercase_ascii name = "content-type" in
  let answer c (request : request) =
    match request.line, List.filter is_type request.headers, request.body with
    | ( "POST /token HTTP/1.1",
        [ (_, "application/x-www-form-urlencoded") ],
        "grant_type=refresh_token&refresh_token=old" ) ->
      respond c {|{"access_token":"new","token_type":"Bearer"}|}
    | "GET /me HTTP/1.1", [], "" -> respond c "me"
    | _ -> respond c ~status:"400 Bad Request" {|{"error":"invalid_request"}|}
  in
  with_api "login.example.com" answer @@ fun client _ ->
  let http = http client in
  let provider =
    Oauth2.openid ~name:"example" ~issuer:"https://login.example.com"
      ~authorize_url:"https://login.example.com/authorize"
      ~token_url:"https://login.example.com/token"
      { id = "shop"; secret = "s3cret"; redirect_uri = "https://shop.example.com/login/done" }
  in
  (match Oauth2.refresh ~http provider "old" with
   | Ok { access_token; _ } -> Alcotest.(check string) "a token" "new" access_token
   | Error error -> Alcotest.fail (Oauth2.error_message error));
  let get url = http { meth = `GET; url; headers = []; body = "" } in
  Alcotest.(check (result (pair int string) string)) "a GET" (Ok (200, "me"))
    (get "https://login.example.com/me");
  Alcotest.(check bool) "nobody there" true (Result.is_error (get "https://example.com/"))

let files_and_addresses () =
  let open Test_sockets in
  let file = Filename.temp_file "kirin-client" ".txt" in
  Fun.protect ~finally:(fun () -> Sys.remove file) @@ fun () ->
  with_server (kirin ()) @@ fun env port ->
  Eio.Switch.run @@ fun sw ->
  let client = Client.create ~sw ~env () in
  let path = Eio.Path.(env#fs / file) in
  let check name expected target =
    Alcotest.(check bool) name true (save client (url port target) path = Ok expected);
    Alcotest.(check string) (name ^ ": what is in the file") "text" (Eio.Path.load path)
  in
  check "saved" (Ok ()) "/?q=text";
  check "nothing to save" (Error `Not_found) "/nothing";
  match Client.get (client_for_previews ~sw ~env) (url port "/") with
  | Error { reason = Forbidden_address; sent = false } -> ()
  | Error e -> Alcotest.fail (Client.Error.to_string e)
  | Ok _ -> Alcotest.fail "a response from this machine"

let tests =
  [
    Alcotest.test_case "handlers" `Quick handlers;
    Alcotest.test_case "a forum" `Quick forum;
    Alcotest.test_case "a language model" `Quick language_model;
    Alcotest.test_case "a collector of spans" `Quick a_collector;
    Alcotest.test_case "a login" `Quick login;
    Alcotest.test_case "files and addresses" `Quick files_and_addresses;
  ]
