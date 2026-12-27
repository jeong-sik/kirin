(* The examples of the documentation, letter by letter, with an application for each. *)

module Client = Kirin_client
module T = Kirin_testing

(* {1 kirin_testing.mli, README.md and docs/API.md} *)

module Login = struct
  module My_app = struct
    type login = { name : string }

    let login =
      Kirin.Schema.(
        let+ name = field "name" (string ()) in
        { name })

    let routes ~client =
      let open Kirin in
      let open Kirin_auth in
      let logins =
        Session.create
          ~store:(Session_store.memory ())
          ~idle:(30 * 86_400) ~lifetime:(90 * 86_400)
          ~to_json:(fun { name } -> `Assoc [ "name", `String name ])
          (Schema.obj login) "login"
      in
      let ask name = Client.get client "https://accounts.example/name" ~query:[ "of", name ] in
      let log_in { name } req =
        match ask name with
        | Ok { status = `OK; body; _ } ->
          Session.start logins req { name = body } (redirect "/")
        | Ok { status = `Not_found; _ } -> problem `Unauthorized
        | Ok _ | Error _ -> problem `Bad_gateway
      in
      let home user _req =
        match user with
        | Some { name } -> text ("Hello, " ^ name)
        | None -> redirect "/login"
      in
      router
        [
          get "/" (Auth.optional (Session.check logins) home);
          post "/login" (validated_form login log_in);
        ]
  end

  let fake_accounts req =
    match Kirin.query "of" req with
    | Some "ann" -> Kirin.text "ann"
    | Some _ | None -> Kirin.not_found ()

  let a_login () =
    T.run @@ fun t ->
    T.serve t "https://accounts.example" fake_accounts;
    T.serve t "http://localhost" (My_app.routes ~client:(T.client t));
    let ann = T.visitor t in
    let fields = Client.form [ "name", "ann" ] in
    let page = T.ok (Client.post ann "http://localhost/login" ~body:fields ~redirects:1) in
    assert (page.body = "Hello, ann");
    T.sleep t (31. *. 86_400.);
    let page = T.ok (Client.get ann "http://localhost/") in
    assert (page.status = `See_other)

  let accounts_that_fail () =
    T.run @@ fun t ->
    T.serve t "https://accounts.example" (fun _ -> Kirin.problem `Service_unavailable);
    T.serve t "http://localhost" (My_app.routes ~client:(T.client t));
    let log_in () =
      let fields = Client.form [ "name", "ann" ] in
      T.ok (Client.post (T.client t) "http://localhost/login" ~body:fields)
    in
    assert ((log_in ()).status = `Bad_gateway);
    T.stop t "https://accounts.example";
    assert ((log_in ()).status = `Bad_gateway)

  let half_a_name () =
    T.run @@ fun t ->
    T.serve_by_hand t "https://accounts.example" (fun flow ->
      Eio.Flow.copy_string "HTTP/1.1 200 OK\r\nContent-Length: 3\r\n\r\nan" flow);
    T.serve t "http://localhost" (My_app.routes ~client:(T.client t));
    let fields = Client.form [ "name", "ann" ] in
    let page = T.ok (Client.post (T.client t) "http://localhost/login" ~body:fields) in
    assert (page.status = `Bad_gateway)
end

module New_user = struct
  module My_app = struct
    let create_tables db =
      let table = Kirin.Db.exec_req "CREATE TABLE users (name TEXT NOT NULL)" in
      Result.get_ok (Kirin.Db.use db (fun (module C) -> C.exec table ()))

    let insert_user =
      Kirin.Db.Infix.(Kirin.Db.Type.(string ->. unit)) "INSERT INTO users (name) VALUES (?)"

    let routes db =
      let add_user name _req =
        match Kirin.Db.use db (fun (module C) -> C.exec insert_user name) with
        | Ok () -> Kirin.empty `Created
        | Error error -> failwith (Kirin.Db.error_to_string error)
      in
      let name = Kirin.Schema.(field "name" (string ())) in
      Kirin.router [ Kirin.post "/users" (Kirin.validated_form name add_user) ]
  end

  let a_new_user () =
    Eio_main.run @@ fun env ->
    Eio.Switch.run @@ fun sw ->
    let db = Result.get_ok (Kirin.Db.connect ~sw ~env "sqlite3::memory:") in
    My_app.create_tables db;
    let t = T.create ~sw ~env () in
    T.serve t "http://localhost" (My_app.routes db);
    let fields = Client.form [ "name", "ann" ] in
    let answer = T.ok (Client.post (T.client t) "http://localhost/users" ~body:fields) in
    assert (answer.status = `Created)
end

(* {1 BREAKING-CHANGES.md} *)

module Profile = struct
  module My_app = struct
    let routes ~client =
      let name = Kirin.Schema.(obj (field "name" (string ()))) in
      let profile req =
        let url = "https://users.example/users/" ^ Client.Url.encode (Kirin.param "id" req) in
        let user = T.ok (Client.get client url) in
        match Kirin.Schema.decode name (Yojson.Safe.from_string user.body) with
        | Ok name -> Kirin.text name
        | Error _ -> Kirin.problem `Bad_gateway
      in
      Kirin.router [ Kirin.get "/profile/:id" profile ]
  end

  let a_profile () =
    T.run @@ fun t ->
    let user _req = Kirin.json (`Assoc [ "name", `String "Ann" ]) in
    T.serve t "https://users.example" (Kirin.router [ Kirin.get "/users/7" user ]);
    T.serve t "http://localhost" (My_app.routes ~client:(T.client t));
    let page = T.ok (Client.get (T.client t) "http://localhost/profile/7") in
    assert (page.status = `OK);
    assert (page.body = "Ann")
end

(* {1 docs/API.md and docs/MIGRATION-FROM-DREAM.md} *)

let app =
  Kirin.router [ Kirin.get "/users/:id" (fun req -> Kirin.text ("user " ^ Kirin.param "id" req)) ]

let a_page () =
  let answer = Kirin.Server.answer app (Kirin.Request.make `GET "/users/7") in
  assert (Kirin.Response.status_code answer = 200);
  assert (Kirin.Response.body_to_string answer = "user 7")

let a_mail () =
  T.run @@ fun t ->
  let mails = ref [] in
  let sign_up req =
    Kirin.Request.background req (fun () -> mails := "Welcome" :: !mails);
    Kirin.empty `Accepted
  in
  T.serve t "http://localhost" sign_up;
  ignore (T.ok (Client.get (T.client t) "http://localhost/"));
  T.sleep t 0.;
  assert (!mails = [ "Welcome" ])

let an_echo () =
  T.run @@ fun t ->
  T.serve t "http://localhost" (fun req ->
    Kirin.Websocket.upgrade req (fun ws -> Kirin.Websocket.iter (Kirin.Websocket.send ws) ws));
  let ws = T.Websocket.connect t "ws://localhost/" in
  T.Websocket.send ws (Text "hello");
  assert (T.Websocket.receive ws = Some (Text "hello"));
  T.stop t "http://localhost";
  assert (T.Websocket.closed ws = (1001, ""))

let half_a_request () =
  T.run @@ fun t ->
  T.serve t "http://localhost" (fun _ -> Kirin.text "hello");
  let c = T.Connection.connect t "http://localhost" in
  T.Connection.send c "GET / HT";
  let start = T.now t in
  assert (T.Connection.await_closed c >= start +. Kirin.Limits.default.head);
  assert (String.starts_with ~prefix:"HTTP/1.1 408 " (T.Connection.received c))

let on_a_real_port () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let address, set_address = Eio.Promise.create () in
  let stop, set_stop = Eio.Promise.create () in
  let server () =
    Kirin.run app ~port:0 ~stop ~on_ready:(Eio.Promise.resolve set_address) ~sw ~env
  in
  let test () =
    match Eio.Promise.await address with
    | `Unix _ -> assert false
    | `Tcp (_, port) ->
      let url = Printf.sprintf "http://localhost:%d/users/7" port in
      let page = T.ok (Client.get (Client.create ~sw ~env ()) url) in
      assert (page.body = "user 7");
      Eio.Promise.resolve set_stop ()
  in
  Eio.Fiber.both server test

let tests =
  [
    "a login", `Quick, Login.a_login;
    "accounts that fail", `Quick, Login.accounts_that_fail;
    "half a name", `Quick, Login.half_a_name;
    "a new user", `Quick, New_user.a_new_user;
    "a profile", `Quick, Profile.a_profile;
    "a page", `Quick, a_page;
    "a mail", `Quick, a_mail;
    "an echo", `Quick, an_echo;
    "half a request", `Quick, half_a_request;
    "on a real port", `Quick, on_a_real_port;
  ]
