(* A visitor of a site with a login. The rules for cookies are in test/kirin_client. *)

module T = Kirin_testing
module Client = Kirin_client

type login = { name : string }

let site ?(protect = Kirin.Cross_origin.protect ?trusted:None) () =
  let open Kirin in
  let open Kirin_auth in
  let logins =
    Session.create
      ~store:(Session_store.memory ())
      ~idle:(30 * 60) ~lifetime:(12 * 60 * 60)
      ~to_json:(fun { name } -> `Assoc [ "name", `String name ])
      Schema.(
        obj
          (let+ name = field "name" (string ()) in
           { name }))
      "login"
  in
  let log_in req =
    match form_body req with
    | Ok [ ("name", name) ] -> Session.start logins req { name } (redirect "/")
    | Ok _ | Error _ -> bad_request ()
  in
  let home = Auth.require (Session.check logins) (fun { name } _req -> text ("Hello, " ^ name)) in
  protect
    (router
       [
         get "/" home;
         post "/login" log_in;
         post "/logout" (fun req -> Session.stop logins req (redirect "/bye"));
         get "/bye" (fun _req -> text "Goodbye");
       ])

let home = "http://localhost"
let form = Client.form [ "name", "ann" ]

let page result =
  let response = T.ok result in
  Http.Status.to_int response.Client.status, response.body

let check_page name expected result = Alcotest.(check (pair int string)) name expected (page result)
let check_status name expected result = Alcotest.(check int) name expected (fst (page result))
let log_in client = Client.post client (home ^ "/login") ~body:form ~redirects:1

let run ?protect fn =
  T.run @@ fun t ->
  T.serve t home (site ?protect ());
  fn t

(* The cookie comes with the redirect, and the page behind it needs it already. *)
let who_has_logged_in () =
  run @@ fun t ->
  let ann = T.visitor t and bob = T.visitor t in
  check_status "nobody is known at first" 401 (Client.get ann home);
  check_page "the page after the login" (200, "Hello, ann") (log_in ann);
  check_page "and the next one" (200, "Hello, ann") (Client.get ann home);
  check_status "another visitor" 401 (Client.get bob home);
  T.sleep t (31. *. 60.);
  check_status "the session is over" 401 (Client.get ann home);
  ignore (log_in ann);
  check_page "after the logout" (200, "Goodbye")
    (Client.post ann (home ^ "/logout") ~body:form ~redirects:1);
  check_status "nobody again" 401 (Client.get ann home)

let without_cookies () =
  run @@ fun t ->
  let client = T.client t in
  check_status "the page after the login" 401 (log_in client);
  check_status "and later" 401 (Client.get client home)

let logout = home ^ "/logout"

let another_site () =
  run @@ fun t ->
  let ann = T.visitor t in
  ignore (log_in ann);
  let log_out headers = Client.post ann logout ~body:form ~headers in
  check_status "a form of another site" 403 (log_out (T.from_another_site ann logout));
  check_page "has not logged her out" (200, "Hello, ann") (Client.get ann home);
  check_status "one of this site" 303 (log_out (T.from_the_site_itself logout));
  check_status "has" 401 (Client.get ann home)

(* The cookie of a login is [SameSite=Lax], and still it goes with the form. Otherwise this
   site would look protected. *)
let without_protection () =
  run ~protect:Fun.id @@ fun t ->
  let ann = T.visitor t in
  ignore (log_in ann);
  let headers = T.from_another_site ann logout in
  check_status "it takes the form of another site" 303
    (Client.post ann logout ~body:form ~headers);
  check_status "and the session is over" 401 (Client.get ann home)

let what_a_browser_adds () =
  T.run @@ fun t ->
  let ann = T.visitor t in
  let check name expected fields =
    Alcotest.(check (list (pair string string))) name expected fields
  in
  let fields origin site =
    [
      "Origin", origin; "Sec-Fetch-Site", site; "Sec-Fetch-Mode", "navigate";
      "Sec-Fetch-Dest", "document";
    ]
  in
  let url = "https://shop.example:8443/pay?id=1" in
  let strangers = fields "https://another-site.example" "cross-site" in
  check "without a cookie" strangers (T.from_another_site ann url);
  T.serve t "https://shop.example:8443" (fun _ ->
    Kirin.text "hello"
    |> Kirin.add_header "Set-Cookie" "a=1; SameSite=Strict"
    |> Kirin.add_header "Set-Cookie" "b=2; Path=/pay");
  ignore (T.ok (Client.get ann "https://shop.example:8443"));
  check "with all of them" (strangers @ [ "Cookie", "b=2; a=1" ]) (T.from_another_site ann url);
  check "the site itself" (fields "https://shop.example:8443" "same-origin")
    (T.from_the_site_itself url);
  List.iter
    (fun fn ->
      match fn "shop.example" with
      | (_ : (string * string) list) -> Alcotest.fail "this is no URL"
      | exception Invalid_argument _ -> ())
    [ T.from_another_site ann; T.from_the_site_itself ]

(* The application gets to know who it is from another server, sets its cookie, and sends
   the visitor to a page that needs it. In a real login the other server shows a page of its
   own on the way, so for a browser it is that one from which the visitor comes. *)
let a_login_over_another_site () =
  let who same_site =
    T.run @@ fun t ->
    let app = "https://app.example" and accounts = "https://accounts.example" in
    let handler req =
      match Kirin.Request.path req with
      | "/login" -> Kirin.redirect accounts
      | "/callback" ->
        let cookie = "id=ann; Secure; SameSite=" ^ same_site in
        Kirin.add_header "Set-Cookie" cookie (Kirin.redirect "/")
      | _ -> Kirin.text (Option.value (Kirin.header "cookie" req) ~default:"nobody")
    in
    T.serve t app handler;
    T.serve t accounts (fun _ -> Kirin.redirect (app ^ "/callback"));
    let ann = T.visitor t in
    let first = T.ok (Client.get ann (app ^ "/login") ~redirects:3) in
    let later = T.ok (Client.get ann app) in
    first.body, later.body
  in
  let check = Alcotest.(check (pair string string)) in
  check "Lax" ("id=ann", "id=ann") (who "Lax");
  check "Strict comes too late" ("nobody", "id=ann") (who "Strict")

let tests =
  [
    "who has logged in", `Quick, who_has_logged_in;
    "a client without cookies", `Quick, without_cookies;
    "a form of another site", `Quick, another_site;
    "a site without protection", `Quick, without_protection;
    "what a browser adds", `Quick, what_a_browser_adds;
    "a login over another site", `Quick, a_login_over_another_site;
  ]
