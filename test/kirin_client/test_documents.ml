(* The examples of README.md and docs/API.md, letter by letter, and what they do. *)

open Scripted_server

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
    Eio.Path.with_open_out ~create:(`Or_truncate 0o600) path (fun file ->
      Eio.Flow.copy (Client.Body.source response.body) file))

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
  check_int name status (Kirin.response_status response);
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

let files_and_addresses () =
  let open Test_sockets in
  let file = Filename.temp_file "kirin-client" ".txt" in
  Fun.protect ~finally:(fun () -> Sys.remove file) @@ fun () ->
  with_server (kirin ()) @@ fun env port ->
  Eio.Switch.run @@ fun sw ->
  let client = Client.create ~sw ~env () in
  let path = Eio.Path.(env#fs / file) in
  Alcotest.(check (result unit error)) "saved" (Ok ()) (save client (url port "/?q=text") path);
  Alcotest.(check string) "the text" "text" (Eio.Path.load path);
  match Client.get (client_for_previews ~sw ~env) (url port "/") with
  | Error { reason = Forbidden_address; sent = false } -> ()
  | Error e -> Alcotest.fail (Client.Error.to_string e)
  | Ok _ -> Alcotest.fail "a response from this machine"

let tests =
  [
    Alcotest.test_case "handlers" `Quick handlers;
    Alcotest.test_case "a forum" `Quick forum;
    Alcotest.test_case "a language model" `Quick language_model;
    Alcotest.test_case "files and addresses" `Quick files_and_addresses;
  ]
