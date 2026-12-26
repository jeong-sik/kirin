(* A visitor of a site with a login. The rules for cookies are in test/kirin_client. *)

module T = Kirin_testing
module Client = Kirin_client

type login = { name : string }

let site () =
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
  let to_page path = redirect ~status:`See_other path in
  let log_in req =
    match form_body req with
    | Ok [ ("name", name) ] -> Session.start logins req { name } (to_page "/")
    | Ok _ | Error _ -> bad_request ()
  in
  let home = Auth.require (Session.check logins) (fun { name } _req -> text ("Hello, " ^ name)) in
  Cross_origin.protect
    (router
       [
         get "/" home;
         post "/login" log_in;
         post "/logout" (fun req -> Session.stop logins req (to_page "/bye"));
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

let run fn =
  T.run @@ fun t ->
  T.serve t home (site ());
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

let another_site () =
  run @@ fun t ->
  let ann = T.visitor t in
  ignore (log_in ann);
  let log_out headers = Client.post ann (home ^ "/logout") ~body:form ~headers in
  check_status "a form of another site" 403 (log_out T.from_another_site);
  check_page "has not logged her out" (200, "Hello, ann") (Client.get ann home);
  check_status "one of this site" 303
    (log_out [ "Origin", home; "Sec-Fetch-Site", "same-origin" ]);
  check_status "has" 401 (Client.get ann home)

let tests =
  [
    "who has logged in", `Quick, who_has_logged_in;
    "a client without cookies", `Quick, without_cookies;
    "a form of another site", `Quick, another_site;
  ]
