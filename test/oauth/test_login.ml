(** A whole site with a login, as a browser meets it. The bytes go through a connection of the
    server, and {!Cookie_jar} keeps the cookies. docs/API.md shows the same code. *)

open Alcotest
open Auth_support

(* {1 The site} *)

type role = Member | Admin
type user = { id : int; name : string; role : role }
type login = { user_id : int }

let users = [ { id = 1; name = "ann"; role = Admin }; { id = 2; name = "bob"; role = Member } ]
let find_user id = List.find_opt (fun user -> user.id = id) users

(* A real site asks [Password.verify]. *)
let check_password name password =
  List.find_opt (fun user -> user.name = name && password = name ^ "'s password") users

let api_key = Kirin_oauth.Jwt.hs256 (String.make 32 'k')
let issuer = "https://example.com"
let audience = "https://example.com/api"
let day = 24 * 60 * 60

let make_site ~clock ~publish =
  let open Kirin in
  let open Kirin_auth in
  let open Kirin_oauth in
  let store = Session_store.memory () in
  let to_json { user_id } = `Assoc [ ("user_id", `Int user_id) ] in
  let schema =
    Schema.(
      obj
        (let+ user_id = field "user_id" (int ()) in
         { user_id }))
  in
  let sessions =
    Session.create ~clock ~store ~idle:(30 * 60) ~lifetime:(12 * 60 * 60) ~to_json schema "login"
  in
  let remembered =
    Session.create ~clock ~store ~idle:(30 * day) ~lifetime:(90 * day)
      ~cookie:(Cookie.make ~max_age:(90 * day) "__Host-remembered")
      ~to_json schema "remembered login"
  in
  let messages =
    Session.create ~clock ~store ~idle:(30 * 60) ~lifetime:(12 * 60 * 60)
      ~cookie:(Cookie.make "__Host-messages")
      ~to_json:(fun texts -> `List (List.map (fun text -> `String text) texts))
      Schema.(list (string ()))
      "messages"
  in
  let known user_id = Option.to_result (find_user user_id) ~none:Auth.Unknown in
  let user =
    Auth.first [ Session.check sessions; Session.check remembered ]
    |> Auth.and_then (fun { user_id } -> known user_id)
  in
  let by_token =
    Auth.bearer (fun token ->
      match
        Jwt.verify ~clock [ api_key ] ~issuer ~audience Schema.(obj (field "user_id" (int ()))) token
      with
      | Ok user_id -> known user_id
      | Error error ->
        Logger.info "A token was refused: %s" (Jwt.error_message error);
        Error Auth.Unknown)
  in
  let admin = Auth.only (fun user -> user.role = Admin) (Auth.first [ user; by_token ]) in
  let login_page message =
    html (Printf.sprintf {|<form method="post">%s <input name="name"> ...</form>|} message)
  in
  let credentials =
    Schema.(
      let+ name = field "name" (string ())
      and+ password = field "password" (string ())
      and+ remember = field ~default:false "remember" bool in
      (name, password, remember))
  in
  let log_in (name, password, remember) req =
    match check_password name password with
    | Some user ->
      let wanted, other = if remember then (remembered, sessions) else (sessions, remembered) in
      redirect_local ~status:`See_other ~default:"/account" (query "next" req)
      |> Session.stop other req
      |> Session.start wanted req { user_id = user.id }
    | None -> login_page "Wrong name or password."
  in
  let log_out req =
    redirect ~status:`See_other "/" |> Session.stop sessions req |> Session.stop remembered req
  in
  let home user _req =
    text (Option.fold user ~none:"Hello" ~some:(fun user -> "Hello " ^ user.name))
  in
  let account user req =
    text (Printf.sprintf "%s, tab %s" user.name (Option.value (query "tab" req) ~default:"1"))
  in
  let add_article user _req =
    publish user.name;
    empty `Created
  in
  let save_settings _user req =
    Session.update messages req ~initial:[]
      (fun texts -> ("Saved" :: texts, ()))
      (fun _ -> redirect ~status:`See_other "/settings")
  in
  let settings _user req =
    Session.update messages req
      (fun texts -> ([], texts))
      (fun texts -> text (String.concat ", " (Option.value texts ~default:[])))
  in
  let error_page _req status (problem : Problem.t) =
    html (Problem.title ~status problem ^ ": " ^ Option.value problem.detail ~default:"")
  in
  let get path rule handler = get path (rule handler)
  and post path rule handler = post path (rule handler) in
  on_problem error_page
  @@ Cross_origin.protect
  @@ router
       [
         get "/" (Auth.optional user) home;
         get "/login" Auth.everyone (fun _req -> login_page "");
         post "/login" Auth.everyone (validated_form credentials log_in);
         post "/logout" Auth.everyone log_out;
         get "/account" (Auth.require ~login:"/login" user) account;
         get "/settings" (Auth.require ~login:"/login" user) settings;
         post "/settings" (Auth.require user) save_settings;
         post "/articles" (Auth.require admin) add_article;
       ]

(* {1 The browser} *)

type browser = { jar : Cookie_jar.t; site : Kirin.Request.t -> Kirin.Response.t }

(* One request over a connection of its own. The address of the site is https://t. *)
let send browser ?(headers = []) ?(form = []) meth target =
  let content_type =
    if form = [] then [] else [ "Content-Type", "application/x-www-form-urlencoded" ]
  in
  let headers =
    List.concat
      [ Test_client.close; content_type; Cookie_jar.headers browser.jar target; headers ]
  in
  let received =
    Test_client.with_client (fun ~sleep:_ request ->
      Kirin.Response.to_http (browser.site (Kirin.Request.of_connection request)))
    @@ fun client ->
    Test_client.send client
      (Test_client.request ~meth ~headers ~body:(Kirin.Urlencoded.encode form) target);
    ignore (Test_client.await_closed client);
    Test_client.received client
  in
  let resp = Test_responses.only_response received in
  let receive jar (name, value) =
    if name = "set-cookie" then Cookie_jar.receive_line jar value else jar
  in
  resp, { browser with jar = List.fold_left receive browser.jar resp.headers }

(* What a browser says when somebody opens a page, and when a page of [site] sends a
   form. *)
let open_page browser target =
  send browser "GET" target ~headers:[ "Sec-Fetch-Site", "none"; "Sec-Fetch-Mode", "navigate" ]

let send_form ?(origin = "https://t") ?(site = "same-origin") browser target form =
  send browser "POST" target ~form
    ~headers:
      [ "Origin", origin; "Sec-Fetch-Site", site; "Sec-Fetch-Mode", "navigate" ]

let check_page what (status, wanted) (resp : Test_responses.response) =
  check int (what ^ ": status") status resp.status;
  check string (what ^ ": text") wanted (Test_responses.body resp)

let check_redirect what wanted (resp : Test_responses.response) =
  check int (what ^ ": status") 303 resp.status;
  check (option string) (what ^ ": location") (Some wanted) (Test_responses.header "location" resp)

let start_time = 1_800_000_000.

let with_site f =
  let clock = at start_time and published = ref [] in
  let site = make_site ~clock ~publish:(fun name -> published := name :: !published) in
  f ~clock ~published { jar = Cookie_jar.empty ~https:true; site }

let form name = [ "name", name; "password", name ^ "'s password" ]
let log_in browser name = snd (send_form browser "/login" (form name))

(* {1 Tests} *)

let test_login () =
  with_site @@ fun ~clock:_ ~published:_ visitor ->
  let resp, visitor = open_page visitor "/" in
  check_page "a visitor" (200, "Hello") resp;
  let resp, visitor = open_page visitor "/account?tab=2" in
  let login_page = "/login?next=%2Faccount%3Ftab%3D2" in
  check_redirect "the account" login_page resp;
  let resp, visitor = open_page visitor login_page in
  check int "the login page" 200 resp.status;
  let resp, visitor = send_form visitor login_page [ "name", "ann"; "password", "x" ] in
  check bool "a wrong password" true (contains (Test_responses.body resp) "Wrong");
  check int "no cookie so far" 0 (List.length (Cookie_jar.headers visitor.jar "/"));
  let resp, user = send_form visitor login_page (form "ann") in
  check_redirect "back to the page" "/account?tab=2" resp;
  let resp, user = open_page user "/account?tab=2" in
  check_page "the account" (200, "ann, tab 2") resp;
  check (option string) "no cache keeps it" (Some "private, no-store")
    (Test_responses.header "cache-control" resp);
  check_page "the first page" (200, "Hello ann") (fst (open_page user "/"));
  let resp, afterwards = send_form user "/logout" [] in
  check_redirect "logged out" "/" resp;
  check_page "a visitor again" (200, "Hello") (fst (open_page afterwards "/"));
  check_redirect "a copy of the cookie" "/login?next=%2Faccount" (fst (open_page user "/account"))

let test_end () =
  with_site @@ fun ~clock ~published:_ visitor ->
  let user = log_in visitor "bob" in
  Eio_mock.Clock.set_time clock (start_time +. 1799.);
  check_page "in time" (200, "bob, tab 1") (fst (open_page user "/account"));
  Eio_mock.Clock.set_time clock (start_time +. 3599.);
  check_redirect "half an hour later" "/login?next=%2Faccount" (fst (open_page user "/account"))

(* Whoever ticks "remember me" is still logged in when the browser was closed. *)
let test_remember () =
  with_site @@ fun ~clock ~published:_ visitor ->
  let close browser = { browser with jar = Cookie_jar.close browser.jar } in
  let check_account what wanted browser =
    let resp, _ = open_page browser "/account" in
    check string what wanted
      (if resp.status = 200 then Test_responses.body resp else string_of_int resp.status)
  in
  check_account "not ticked" "303" (close (log_in visitor "ann"));
  let _, ann = send_form visitor "/login" (("remember", "on") :: form "ann") in
  check_account "ticked" "ann, tab 1" (close ann);
  (* The next one uses the same browser, and does not tick it. *)
  let bob = log_in ann "bob" in
  check_account "the last login counts" "bob, tab 1" bob;
  check_account "the one of before has ended" "303" (close bob);
  let _, ann = send_form visitor "/login" (("remember", "on") :: form "ann") in
  let days n = Eio_mock.Clock.set_time clock (start_time +. float_of_int (n * day)) in
  days 29;
  check_account "a month later" "ann, tab 1" ann;
  check_account "logged out" "303" (snd (send_form ann "/logout" []));
  check_account "a copy of the cookie" "303" ann

(* What a form says to the next page is there once. *)
let test_message () =
  with_site @@ fun ~clock:_ ~published:_ visitor ->
  let user = log_in visitor "ann" in
  let resp, user = send_form user "/settings" [ "color", "blue" ] in
  check_redirect "after the form" "/settings" resp;
  let resp, user = open_page user "/settings" in
  check_page "the next page" (200, "Saved") resp;
  check_page "the one after it" (200, "") (fst (open_page user "/settings"))

let test_roles () =
  with_site @@ fun ~clock ~published visitor ->
  let add_article browser = fst (send_form browser "/articles" [ "title", "x" ]) in
  check_page "a visitor" (401, "Unauthorized: You have to log in first.") (add_article visitor);
  check_page "a member" (403, "Forbidden: You may not do this.") (add_article (log_in visitor "bob"));
  check (list string) "nothing yet" [] !published;
  check int "an admin" 201 (add_article (log_in visitor "ann")).status;
  check (list string) "published" [ "ann" ] !published;
  let with_token user_id =
    let token =
      Kirin_oauth.Jwt.sign ~clock api_key ~issuer ~audience ~valid_for:60 [ "user_id", `Int user_id ]
    in
    fst (send visitor "POST" "/articles" ~headers:[ "Authorization", "Bearer " ^ token ])
  in
  check int "a program of an admin" 201 (with_token 1).status;
  check int "a program of a member" 403 (with_token 2).status

(* The browser of an admin opens a page of somebody else, which sends a form. A cookie with
   [SameSite=Lax] stays at home when the page is on another site, but not when it is on
   another subdomain. *)
let test_other_sites () =
  with_site @@ fun ~clock:_ ~published visitor ->
  let user = log_in visitor "ann" in
  let from origin site =
    let resp, user = send_form ~origin ~site user "/articles" [ "title", "x" ] in
    check_page origin (403, "Forbidden: A page of another site sent this request.") resp;
    check_page "still logged in" (200, "ann, tab 1") (fst (open_page user "/account"))
  in
  from "https://evil.example" "cross-site";
  from "https://blog.t" "same-site";
  from "null" "cross-site";
  check (list string) "nothing was published" [] !published;
  (* The victim would use the account of the attacker, and not notice it. *)
  let resp, victim =
    send_form ~origin:"https://evil.example" ~site:"cross-site" visitor "/login" (form "bob")
  in
  check int "a login" 403 resp.status;
  check int "nobody has logged in" 0 (List.length (Cookie_jar.headers victim.jar "/"))

let () =
  run "A site with a login"
    [
      ( "over a connection",
        [
          test_case "log in and out" `Quick test_login;
          test_case "the session ends" `Quick test_end;
          test_case "remember me" `Quick test_remember;
          test_case "a message for the next page" `Quick test_message;
          test_case "roles" `Quick test_roles;
          test_case "other sites" `Quick test_other_sites;
        ] );
    ]
