(** Sessions as a browser meets them, on a clock that the test moves. {!Cookie_jar} is the
    browser, and shares no code with kirin. *)

open Alcotest
open Auth_support
module Auth = Kirin_auth.Auth
module Session = Kirin_auth.Session
module Store = Kirin_auth.Session_store
module Response = Kirin.Response
module Schema = Kirin.Schema

type login = { name : string; count : int }

let schema =
  Schema.(
    obj
      (let+ name = field "name" (string ())
       and+ count = field "count" (int ()) in
       { name; count }))

let to_json { name; count } = `Assoc [ "name", `String name; "count", `Int count ]
let ann = { name = "ann"; count = 0 }
let show { name; count } = Kirin.text (Printf.sprintf "%s %d" name count)

(* A change for [Session.update] whose result is what it stores. *)
let changed login = login, login
let one_more login = changed { login with count = login.count + 1 }

(* An application with one kind of session, and the clock of its server. *)
type app = {
  clock : Eio_mock.Clock.t;
  store : Store.t;
  logins : login Session.t;
  handle : Kirin.Request.t -> Response.t;
}

let start_time = 1_800_000_000.

let make_app ?(store = Store.memory ()) ?(idle = 600) ?(lifetime = 3600) () =
  let clock = at start_time in
  let logins = Session.create ~clock ~store ~idle ~lifetime ~to_json schema "login" in
  let greet login _req = Option.fold login ~none:(Kirin.text "hello") ~some:show in
  let handle =
    Kirin.router
      [
        Kirin.get "/" (Auth.optional (Session.check logins) greet);
        Kirin.get "/account" (Auth.require (Session.check logins) (fun login _req -> show login));
        Kirin.post "/login" (fun req -> Session.start logins req ann (Kirin.redirect "/account"));
        Kirin.post "/logout" (fun req -> Session.stop logins req (Kirin.redirect "/"));
        Kirin.post "/count" (fun req ->
          Session.update logins req one_more (Option.fold ~none:(Kirin.text "nobody") ~some:show));
      ]
  in
  { clock; store; logins; handle }

(* So many seconds after the start. *)
let at_second app seconds =
  Eio_mock.Clock.set_time app.clock (start_time +. float_of_int seconds)

let new_browser = Cookie_jar.empty ~https:true

let request ?(meth = `GET) jar target =
  Kirin.Request.make meth target ~headers:(Cookie_jar.headers jar target)

(* What the browser gets, and its cookies afterwards. *)
let send meth app jar target =
  let resp = app.handle (request ~meth jar target) in
  resp, Cookie_jar.receive jar resp

let get = send `GET
let post = send `POST
let log_in ?(jar = new_browser) app = snd (post app jar "/login")
let text resp = Response.body_to_string resp
let set_cookies = header_lines "set-cookie"

(* What the page of the account says, or the status if it says nothing. *)
let account app jar =
  let resp, _ = get app jar "/account" in
  match Response.status_code resp with 200 -> text resp | status -> string_of_int status

let check_account app what wanted jar = check string what wanted (account app jar)

(* The id that the browser has. *)
let id_of jar =
  match Cookie_jar.headers jar "/" with
  | [ (_, cookie) ] ->
    let name = "__Host-session=" in
    check bool "the name of the cookie" true (String.starts_with ~prefix:name cookie);
    String.sub cookie (String.length name) (String.length cookie - String.length name)
  | headers -> failf "%d Cookie headers" (List.length headers)

let with_id id = Kirin.Request.make `GET "/account" ~headers:[ "cookie", "__Host-session=" ^ id ]

(* The key of its session in the store: the purpose and the id, each after its length. *)
let key_of jar = Digestif.SHA256.(to_hex (digest_string ("5:login43:" ^ id_of jar)))

(* {1 The cookie} *)

(* Nothing is asked of the store, either. *)
let test_visitor () =
  let store =
    {
      Store.find = (fun _ -> fail "find");
      add = (fun ~now:_ _ _ -> fail "add");
      replace = (fun _ ~version:_ _ -> fail "replace");
      remove = (fun _ -> fail "remove");
    }
  in
  let app = make_app ~store () in
  let check_visit send target status =
    let resp, _ = send app new_browser target in
    check int target status (Response.status_code resp);
    check (list string) (target ^ ": no cookie") [] (set_cookies resp)
  in
  check_visit get "/" 200;
  check_visit get "/account" 401;
  check_visit post "/count" 200

let test_cookie () =
  let app = make_app () in
  let resp, jar = post app new_browser "/login" in
  (match set_cookies resp with
   | [ line ] ->
     check (list string) "attributes" [ "Path=/"; "Secure"; "HttpOnly"; "SameSite=Lax" ]
       (List.tl (List.map String.trim (String.split_on_char ';' line)))
   | lines -> failf "%d cookies" (List.length lines));
  check bool "no cache keeps it" true (List.mem "no-store" (names "cache-control" resp));
  check int "256 random bits" 43 (String.length (id_of jar));
  (* The browser sends it all the time, and gets no other one. *)
  let resp, _ = get app jar "/account" in
  check (list string) "reading" [] (set_cookies resp);
  let resp, _ = post app jar "/count" in
  check (list string) "changing" [] (set_cookies resp)

(* What the handler of the login stored is there in the next request. *)
let test_login () =
  let app = make_app () in
  check_account app "before" "401" new_browser;
  let jar = log_in app in
  check_account app "after" "ann 0" jar;
  let resp, _ = get app jar "/" in
  check string "a page for everybody" "ann 0" (text resp)

let test_new_id () =
  let app = make_app () in
  let planted = "an-id-that-somebody-has-planted-in-the-browser" in
  let resp =
    app.handle
      (Kirin.Request.make `POST "/login" ~headers:[ "cookie", "__Host-session=" ^ planted ])
  in
  let jar = Cookie_jar.receive new_browser resp in
  check bool "another id" false (String.equal planted (id_of jar));
  check int "the planted one" 401 (Response.status_code (app.handle (with_id planted)));
  let again = log_in app ~jar in
  check bool "a new id each time" false (String.equal (id_of jar) (id_of again));
  check_account app "the one of before has ended" "401" jar;
  check_account app "the new one" "ann 0" again

(* Somebody has a copy of the store. *)
let test_only_a_hash () =
  let copy = ref [] in
  let memory = Store.memory () in
  let store =
    { memory with add = (fun ~now key entry -> copy := (key, entry) :: !copy; memory.add ~now key entry) }
  in
  let app = make_app ~store () in
  let jar = log_in app in
  match !copy with
  | [ (key, { value; _ }) ] ->
    check string "SHA-256" (key_of jar) key;
    check bool "the id is not in the data" false (contains value (id_of jar));
    check int "it opens nothing" 401 (Response.status_code (app.handle (with_id key)))
  | entries -> failf "%d entries" (List.length entries)

(* {1 The end} *)

let test_idle () =
  let app = make_app () in
  let jar = log_in app in
  let check_at second wanted =
    at_second app second;
    check_account app (Printf.sprintf "at %d" second) wanted jar
  in
  check_at 599 "ann 0";
  check_at 1198 "ann 0";
  check_at 1797 "ann 0";
  check_at 2397 "401";
  check_at 2398 "401"

let test_not_every_use_is_noted () =
  let writes = ref 0 in
  let memory = Store.memory () in
  let store =
    { memory with replace = (fun key ~version entry -> incr writes; memory.replace key ~version entry) }
  in
  let app = make_app ~store () in
  let jar = log_in app in
  for second = 1 to 120 do
    at_second app second;
    check_account app "used" "ann 0" jar
  done;
  check int "writes" 2 !writes;
  at_second app 719;
  check_account app "ten minutes after the last note" "ann 0" jar

let test_lifetime () =
  let app = make_app () in
  let jar = log_in app in
  for i = 1 to 7 do
    at_second app (i * 500);
    check_account app (Printf.sprintf "at %d" (i * 500)) (Printf.sprintf "ann %d" (i - 1)) jar;
    ignore (post app jar "/count")
  done;
  at_second app 3599;
  check_account app "the last second" "ann 7" jar;
  at_second app 3600;
  check_account app "after an hour" "401" jar

(* A session for ever, on the paper. *)
let test_longest_times () =
  let app = make_app ~idle:max_int ~lifetime:max_int () in
  let jar = log_in app in
  at_second app 2_000_000_000;
  check_account app "in sixty years" "ann 0" jar

(* Somebody logs in, and then comes a release with other times and the same store. *)
let next_release ?idle ?lifetime () =
  let before = make_app () in
  let jar = log_in before in
  make_app ~store:before.store ?idle ?lifetime (), jar

let test_shorter_times () =
  let check_after_a_minute what (app, jar) =
    at_second app 60;
    check_account app what "401" jar
  in
  check_after_a_minute "idle" (next_release ~idle:60 ());
  check_after_a_minute "lifetime" (next_release ~lifetime:60 ())

(* The first request after the release has to be noted, however soon it comes: every login
   removes what has ended. *)
let test_longer_times () =
  let app, jar = next_release ~idle:86_400 ~lifetime:864_000 () in
  at_second app 30;
  check_account app "before the old end" "ann 0" jar;
  at_second app 650;
  ignore (log_in app);
  check_account app "after the old end" "ann 0" jar;
  at_second app 86_429;
  check_account app "a day later" "ann 0" jar

(* The same whether somebody else has logged in since or not. *)
let test_longer_times_too_late () =
  let app, jar = next_release ~idle:1200 () in
  at_second app 600;
  check_account app "it had ended" "401" jar

(* An application declares its sessions first, and the server sets the clock when it starts. *)
let test_clock_of_the_server () =
  let logins =
    Session.create ~store:(Store.memory ()) ~idle:600 ~lifetime:3600 ~to_json schema "login"
  in
  let clock = at start_time in
  in_server clock (fun () ->
    let resp = Session.start logins (request new_browser "/") ann (Kirin.text "") in
    let jar = Cookie_jar.receive new_browser resp in
    let check_after seconds wanted =
      Eio_mock.Clock.set_time clock (start_time +. seconds);
      let resp = Auth.require (Session.check logins) (fun login _ -> show login) (request jar "/") in
      check int (Printf.sprintf "after %g seconds" seconds) wanted (Response.status_code resp)
    in
    check_after 599. 200;
    check_after 1199. 401)

let test_logout () =
  let app = make_app () in
  let jar = log_in app in
  let resp, afterwards = post app jar "/logout" in
  check int "the answer of the handler" 303 (Response.status_code resp);
  check bool "no cache keeps it" true (List.mem "no-store" (names "cache-control" resp));
  check int "the browser has no cookie" 0 (List.length (Cookie_jar.headers afterwards "/"));
  check_account app "a copy of the cookie" "401" jar;
  let resp, _ = post app afterwards "/logout" in
  check int "once more" 303 (Response.status_code resp)

(* {1 Changing the data} *)

let test_update () =
  let app = make_app () in
  let jar = log_in app in
  let resp, _ = post app jar "/count" in
  check string "the answer knows it" "ann 1" (text resp);
  check_account app "and so does the next request" "ann 1" jar;
  let respond_first_sees = ref "" in
  let resp =
    Session.update app.logins (request jar "/") one_more (fun login ->
      respond_first_sees := account app jar;
      Option.fold login ~none:(Kirin.text "nobody") ~some:show)
  in
  check string "stored before the answer is made" (text resp) !respond_first_sees;
  let resp, _ = post app new_browser "/count" in
  check string "nobody" "nobody" (text resp)

let test_update_starts () =
  let app = make_app () in
  let count req =
    Session.update app.logins req one_more ~initial:ann
      (Option.fold ~none:(Kirin.text "nobody") ~some:show)
  in
  let resp = count (request new_browser "/") in
  let jar = Cookie_jar.receive new_browser resp in
  check string "the first time" "ann 1" (text resp);
  check bool "no cache keeps it" true (List.mem "no-store" (names "cache-control" resp));
  check_account app "a session" "ann 1" jar;
  let resp = count (request jar "/") in
  check string "the second time" "ann 2" (text resp);
  check (list string) "the same session" [] (set_cookies resp)

let test_two_domains () =
  let app = make_app () in
  let jar = log_in app and times = 5_000 in
  let count () = for _ = 1 to times do ignore (post app jar "/count") done in
  List.iter Domain.join (List.init 2 (fun _ -> Domain.spawn count));
  check_account app "every change counts" (Printf.sprintf "ann %d" (2 * times)) jar

(* Another request is faster. It runs while the first one computes its change. *)
let test_overtaken () =
  let app = make_app () in
  let jar = log_in app in
  let calls = ref 0 and answers = ref 0 in
  let change login =
    incr calls;
    if !calls = 1 then ignore (post app jar "/count");
    changed { login with count = login.count + 10 }
  in
  let resp =
    Session.update app.logins (request jar "/") change (fun login ->
      incr answers;
      Option.fold login ~none:(Kirin.text "nobody") ~some:show)
  in
  check string "both changes" "ann 11" (text resp);
  check int "computed again" 2 !calls;
  check int "answered once" 1 !answers

(* Two requests take something out at the same time: the second one runs while the first one
   computes its change. *)
let test_taken_once () =
  let app = make_app () in
  let jar = log_in app in
  ignore (post app jar "/count");
  let take ~meanwhile =
    let taken = ref None in
    let change login = meanwhile (); { login with count = 0 }, login.count in
    let respond count = taken := count; Kirin.text "" in
    ignore (Session.update app.logins (request jar "/") change respond);
    !taken
  in
  let second = ref None in
  let first = take ~meanwhile:(fun () -> if !second = None then second := take ~meanwhile:ignore) in
  check (option int) "the second one got it" (Some 1) !second;
  check (option int) "and the first one did not" (Some 0) first

let test_ended_meanwhile () =
  let check_end what target =
    let app = make_app () in
    let jar = log_in app in
    let change login = ignore (post app jar target); one_more login in
    let resp =
      Session.update app.logins (request jar "/") change
        (Option.fold ~none:(Kirin.text "nobody") ~some:show)
    in
    check string (what ^ ": the answer") "nobody" (text resp);
    check_account app (what ^ ": it does not come back") "401" jar
  in
  check_end "logged out" "/logout";
  check_end "logged in again" "/login"

(* A request notes its use after another one has changed the data. *)
let test_late_note () =
  let memory = Store.memory () in
  let overtake = ref ignore in
  let store =
    { memory with
      replace =
        (fun key ~version entry ->
          let run = !overtake in
          overtake := ignore;
          run ();
          memory.replace key ~version entry);
    }
  in
  let app = make_app ~store () in
  let jar = log_in app in
  at_second app 300;
  overtake := (fun () -> ignore (post app jar "/count"));
  check_account app "what it has read" "ann 0" jar;
  check_account app "the change is still there" "ann 1" jar

(* {1 What is stored} *)

(* Two releases of an application with one store. The older one knows no [count]. *)
type releases = {
  time : Eio_mock.Clock.t;
  older : string Session.t;
  newer : login Schema.t -> login Session.t;
}

let two_releases () =
  let store = Store.memory () and time = at start_time in
  let release to_json schema =
    Session.create ~clock:time ~store ~idle:600 ~lifetime:3600 ~to_json schema "login"
  in
  {
    time;
    older = release (fun name -> `Assoc [ "name", `String name ]) Schema.(obj (field "name" (string ())));
    newer = release to_json;
  }

let with_default default count =
  Schema.(
    obj
      (let+ name = field "name" (string ())
       and+ count = field ~default "count" count in
       { name; count }))

let start_in sessions data =
  Session.start sessions (request new_browser "/") data (Kirin.text "")
  |> Cookie_jar.receive new_browser

(* The status, the page and the log of a request [second] seconds after the login. *)
let visit { time; _ } sessions show ~second jar =
  Eio_mock.Clock.set_time time (start_time +. float_of_int second);
  let handler = Auth.require (Session.check sessions) (fun data _ -> show data) in
  let resp = ref (Kirin.text "") in
  let log = logged (fun () -> resp := handler (request jar "/")) in
  Response.status_code !resp, text !resp, log

let test_other_release () =
  let releases = two_releases () in
  let jar = start_in releases.older "secret-ann" in
  let status, _, log = visit releases (releases.newer schema) show ~second:0 jar in
  check int "a new field" 401 status;
  check bool "the log names it" true (contains log "count");
  check bool "without the data" false (contains log "secret-ann");
  let status, body, log = visit releases (releases.newer (with_default 7 (Schema.int ()))) show ~second:0 jar in
  check int "a new field with a default" 200 status;
  check string "the default" "secret-ann 7" body;
  check string "nothing to log" "" log

(* It stays in the store for the other release, and the log is silent once it has ended. *)
let test_end_of_warnings () =
  let releases = two_releases () in
  let jar = start_in releases.older "ann" in
  let log_at second =
    let _, _, log = visit releases (releases.newer schema) show ~second jar in
    log
  in
  check bool "while it runs" true (contains (log_at 599) "does not fit");
  check string "after its end" "" (log_at 600)

(* A server that still has the older release notes the use of a session. *)
let test_older_release_reads () =
  let releases = two_releases () in
  let newer = releases.newer (with_default 0 (Schema.int ())) in
  let jar = start_in newer { name = "ann"; count = 3 } in
  let _, body, _ = visit releases releases.older Kirin.text ~second:60 jar in
  check string "the older one reads what it knows" "ann" body;
  let _, body, _ = visit releases newer show ~second:61 jar in
  check string "and leaves the rest as it is" "ann 3" body

(* The schema takes the default as it is, and would refuse it as a value. *)
let test_default_that_does_not_fit () =
  let releases = two_releases () in
  let newer = releases.newer (with_default 0 (Schema.int ~minimum:1 ())) in
  let jar = start_in releases.older "ann" in
  let status, body, _ = visit releases newer show ~second:60 jar in
  check int "a page after a minute" 200 status;
  check string "with the default" "ann 0" body

let test_damaged () =
  List.iter
    (fun value ->
      let app = make_app () in
      let jar = log_in app in
      check bool "changed" true
        (app.store.replace (key_of jar) ~version:1 { value; version = 1; expires_at = max_int }
         = Ok true);
      let log = logged (fun () -> check_account app value "401" jar) in
      check bool "a warning" true (contains log "does not fit"))
    [
      ""; "{"; "7"; "{}";
      {|{"started_at":1800000000,"used_at":1800000000}|};
      {|{"started_at":"a","used_at":1800000000,"data":{"name":"ann","count":0}}|};
    ]

(* [to_json] and the schema do not belong together. It shows when the data are stored,
   and not in the next request. *)
let test_wrong_codec () =
  let store = Store.memory () in
  let clock = at start_time in
  let negative_is_refused =
    Schema.(
      obj
        (let+ name = field "name" (string ())
         and+ count = field "count" (int ~minimum:0 ()) in
         { name; count }))
  in
  let logins =
    Session.create ~clock ~store ~idle:600 ~lifetime:3600 ~to_json negative_is_refused "login"
  in
  let start req count = Session.start logins req { ann with count } (Kirin.text "") in
  let jar = Cookie_jar.receive new_browser (start (request new_browser "/") 3) in
  let raises what f =
    match f () with
    | exception Invalid_argument _ -> ()
    | (_ : Response.t) -> failf "%s: it was stored" what
  in
  raises "start" (fun () -> start (request jar "/") (-1));
  raises "update" (fun () ->
    Session.update logins (request jar "/")
      (fun login -> changed { login with count = -1 })
      (fun _ -> Kirin.text ""));
  let resp = Auth.require (Session.check logins) (fun login _ -> show login) (request jar "/") in
  check string "the session is as before" "ann 3" (text resp);
  let shares =
    Session.create ~clock ~store ~idle:600 ~lifetime:3600
      ~to_json:(fun share -> `Float share)
      Schema.(float ())
      "share"
  in
  raises "a number that JSON does not have" (fun () ->
    Session.start shares (request new_browser "/") Float.nan (Kirin.text ""))

(* {1 The store cannot answer} *)

let test_store_is_down () =
  let memory = Store.memory () in
  let is_down = ref false in
  let ask f = if !is_down then Error "connection refused" else f () in
  let store =
    {
      Store.find = (fun key -> ask (fun () -> memory.find key));
      add = (fun ~now key entry -> ask (fun () -> memory.add ~now key entry));
      replace = (fun key ~version entry -> ask (fun () -> memory.replace key ~version entry));
      remove = (fun key -> ask (fun () -> memory.remove key));
    }
  in
  let app = make_app ~store () in
  let jar = log_in app in
  is_down := true;
  let check_answer send jar target =
    let resp = ref (Kirin.text "") in
    let log = logged (fun () -> resp := fst (send app jar target)) in
    check int target 503 (Response.status_code !resp);
    check (list string) (target ^ ": the cookie") [] (set_cookies !resp);
    check bool (target ^ ": no cache keeps it") true (is_private !resp);
    check string (target ^ ": the client reads") "Please try again later." (Auth_support.text !resp);
    check bool (target ^ ": the client does not see why") false (contains (text !resp) "refused");
    check bool (target ^ ": the log does") true (contains log "connection refused")
  in
  check_answer get jar "/account";
  check_answer get jar "/";
  check_answer post new_browser "/login";
  check_answer post jar "/login";
  check_answer post jar "/count";
  check_answer post jar "/logout";
  is_down := false;
  check_account app "afterwards" "ann 0" jar

(* The page is there, and only the time of its use is lost. *)
let test_note_fails () =
  let memory = Store.memory () in
  let app = make_app ~store:{ memory with replace = (fun _ ~version:_ _ -> Error "read-only") } () in
  let jar = log_in app in
  at_second app 300;
  let answer = ref "" in
  let log = logged (fun () -> answer := account app jar) in
  check string "the page" "ann 0" !answer;
  check bool "a warning" true (contains log "read-only")

(* The store has made the change, and the connection breaks before it can say so. *)
let test_lost_answer () =
  let memory = Store.memory () in
  let replace key ~version entry =
    Result.bind (memory.replace key ~version entry) (fun (_ : bool) -> Error "connection reset")
  in
  let app = make_app ~store:{ memory with replace } () in
  let jar = log_in app in
  let status = ref 0 in
  let log = logged (fun () -> status := Response.status_code (fst (post app jar "/count"))) in
  check int "nobody is told that it is done" 503 !status;
  check bool "why" true (contains log "connection reset");
  check_account app "it is done all the same" "ann 1" jar

(* For somebody without a session, the store is asked for the first time when one starts. *)
let test_full_disk () =
  let store = { (Store.memory ()) with Store.add = (fun ~now:_ _ _ -> Error "disk full") } in
  let app = make_app ~store () in
  let check_answer what resp =
    check int what 503 (Response.status_code resp);
    check (list string) (what ^ ": the cookie") [] (set_cookies resp)
  in
  let log =
    logged (fun () ->
      check_answer "a login" (fst (post app new_browser "/login"));
      check_answer "a change"
        (Session.update app.logins (request new_browser "/") ~initial:ann one_more (fun _ ->
           fail "there is no session")))
  in
  check bool "why" true (contains log "disk full")

(* {1 With others} *)

let test_two_kinds () =
  let app = make_app () in
  let carts =
    Session.create ~clock:app.clock ~store:app.store ~idle:600 ~lifetime:3600
      ~cookie:(Kirin.Cookie.make "__Host-cart")
      ~to_json:(fun items -> `List (List.map (fun item -> `String item) items))
      Schema.(list (string ()))
      "cart"
  in
  let add item jar =
    let resp =
      Session.update carts (request jar "/") ~initial:[]
        (fun items -> item :: items, String.concat "," (item :: items))
        (Option.fold ~none:(Kirin.text "") ~some:Kirin.text)
    in
    text resp, Cookie_jar.receive jar resp
  in
  let _, jar = add "tea" new_browser in
  let jar = log_in app ~jar in
  let items, jar = add "milk" jar in
  check string "the login keeps the cart" "milk,tea" items;
  check_account app "the cart keeps the login" "ann 0" jar;
  let _, jar = post app jar "/logout" in
  check string "and so does the logout" "salt,milk,tea" (fst (add "salt" jar))

let test_caches () =
  let app = make_app () in
  let jar = log_in app in
  let check_page what jar target =
    let resp, _ = get app jar target in
    check bool (what ^ ": private") true (is_private resp);
    check (list string) (what ^ ": Vary") [ "cookie" ] (names "vary" resp)
  in
  check_page "with a session" jar "/account";
  check_page "without one" new_browser "/account";
  check_page "for everybody" new_browser "/";
  check bool "a change" true (is_private (fst (post app jar "/count")))

(* A browser drops what is [Secure] when it comes without HTTPS. *)
let test_development () =
  let clock = at start_time in
  let logins =
    Session.create ~clock ~store:(Store.memory ()) ~idle:600 ~lifetime:3600
      ~cookie:(Kirin.Cookie.make ~secure:false "session") ~to_json schema "login"
  in
  let jar = Cookie_jar.empty ~https:false in
  let jar = Cookie_jar.receive jar (Session.start logins (request jar "/") ann (Kirin.text "")) in
  let resp = Auth.require (Session.check logins) (fun login _ -> show login) (request jar "/") in
  check string "over plain HTTP" "ann 0" (text resp)

let test_declaration () =
  let refused what ~idle ~lifetime =
    match Session.create ~store:(Store.memory ()) ~idle ~lifetime ~to_json schema "login" with
    | exception Invalid_argument _ -> ()
    | (_ : login Session.t) -> failf "%s was accepted" what
  in
  refused "no idle time" ~idle:0 ~lifetime:60;
  refused "no lifetime" ~idle:60 ~lifetime:0

(* The document of a route says which cookie a client has to send. *)
let test_document () =
  let cookie = Kirin.Cookie.make ~secure:false "me" in
  let logins =
    Session.create ~cookie ~store:(Store.memory ()) ~idle:600 ~lifetime:3600 ~to_json schema "login"
  in
  let account =
    Kirin.Api.get "/account" (Auth.input (Session.check logins))
      ~answers:[ Kirin.Api.data ~content_type:"text/plain" `OK ]
      (fun login _req -> show login)
  in
  let schemes =
    Yojson.Safe.Util.(
      Kirin.Api.to_json ~title:"" ~version:"" [ account ] |> member "components" |> member "securitySchemes")
  in
  check string "the cookie of these sessions"
    {|{"cookie_me":{"type":"apiKey","in":"cookie","name":"me"}}|}
    (Yojson.Safe.to_string schemes)

let () =
  run "Kirin_auth.Session"
    [
      ( "cookie",
        [
          test_case "a visitor has none" `Quick test_visitor;
          test_case "attributes" `Quick test_cookie;
          test_case "login" `Quick test_login;
          test_case "a new id" `Quick test_new_id;
          test_case "the store has a hash of it" `Quick test_only_a_hash;
        ] );
      ( "end",
        [
          test_case "idle" `Quick test_idle;
          test_case "not every use is noted" `Quick test_not_every_use_is_noted;
          test_case "lifetime" `Quick test_lifetime;
          test_case "longest times" `Quick test_longest_times;
          test_case "shorter times" `Quick test_shorter_times;
          test_case "longer times" `Quick test_longer_times;
          test_case "longer times, too late" `Quick test_longer_times_too_late;
          test_case "the clock of the server" `Quick test_clock_of_the_server;
          test_case "logout" `Quick test_logout;
        ] );
      ( "update",
        [
          test_case "stored first" `Quick test_update;
          test_case "starts a session" `Quick test_update_starts;
          test_case "two domains" `Quick test_two_domains;
          test_case "overtaken" `Quick test_overtaken;
          test_case "taken once" `Quick test_taken_once;
          test_case "ended meanwhile" `Quick test_ended_meanwhile;
          test_case "a late note" `Quick test_late_note;
        ] );
      ( "data",
        [
          test_case "another release" `Quick test_other_release;
          test_case "the end of the warnings" `Quick test_end_of_warnings;
          test_case "an older release reads" `Quick test_older_release_reads;
          test_case "a default that does not fit" `Quick test_default_that_does_not_fit;
          test_case "damaged" `Quick test_damaged;
          test_case "a wrong codec" `Quick test_wrong_codec;
        ] );
      ( "store",
        [
          test_case "down" `Quick test_store_is_down;
          test_case "a note fails" `Quick test_note_fails;
          test_case "a lost answer" `Quick test_lost_answer;
          test_case "a full disk" `Quick test_full_disk;
        ] );
      ( "with others",
        [
          test_case "two kinds" `Quick test_two_kinds;
          test_case "caches" `Quick test_caches;
          test_case "development" `Quick test_development;
          test_case "declaration" `Quick test_declaration;
          test_case "a document" `Quick test_document;
        ] );
    ]
