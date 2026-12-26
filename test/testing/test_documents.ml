(* The examples of the documentation, letter by letter, with an application for each. *)

module Client = Kirin_client
module T = Kirin_testing

(* {1 kirin_testing.mli} *)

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
          Session.start logins req { name = body } (redirect ~status:`See_other "/")
        | Ok _ -> problem `Unauthorized
        | Error _ -> problem `Bad_gateway
      in
      let home user _req =
        match user with
        | Some { name } -> text ("Hello, " ^ name)
        | None -> redirect ~status:`See_other "/login"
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

let tests =
  [ "a login", `Quick, Login.a_login; "a new user", `Quick, New_user.a_new_user ]
