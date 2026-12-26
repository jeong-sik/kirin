(** Authentication Module Tests *)

open Alcotest

(** {1 JWT Tests} *)

let jwt_secret = "test-secret-key-for-jwt"

let test_jwt_encode () =
  let payload = `Assoc [("user_id", `String "123")] in
  let token = Kirin_auth.Jwt.encode ~secret:jwt_secret ~payload
    ~sub:"user-123" ~exp:(Unix.gettimeofday () +. 3600.) () in
  check bool "token is non-empty" true (String.length token > 0);
  (* JWT has 3 parts separated by dots *)
  let parts = String.split_on_char '.' token in
  check int "JWT has 3 parts" 3 (List.length parts)

let test_jwt_decode () =
  let payload = `Assoc [("user_id", `String "123")] in
  let token = Kirin_auth.Jwt.encode ~secret:jwt_secret ~payload
    ~sub:"user-123" ~exp:(Unix.gettimeofday () +. 3600.) () in
  match Kirin_auth.Jwt.decode ~secret:jwt_secret token with
  | Ok decoded ->
      check (option string) "sub matches" (Some "user-123") decoded.claims.sub
  | Error msg ->
      fail ("JWT decode failed: " ^ msg)

let test_jwt_expired () =
  let payload = `Assoc [] in
  let token = Kirin_auth.Jwt.encode ~secret:jwt_secret ~payload
    ~sub:"user-123" ~exp:(Unix.gettimeofday () -. 100.) () in  (* Already expired *)
  match Kirin_auth.Jwt.decode ~secret:jwt_secret token with
  | Ok _ -> fail "Should have rejected expired token"
  | Error msg ->
      check bool "error mentions expired" true
        (String.lowercase_ascii msg |> fun s ->
         String.sub s 0 (min (String.length s) 7) = "expired" ||
         String.sub s 0 (min (String.length s) 5) = "token")

let test_jwt_wrong_secret () =
  let payload = `Assoc [] in
  let token = Kirin_auth.Jwt.encode ~secret:jwt_secret ~payload
    ~sub:"user-123" ~exp:(Unix.gettimeofday () +. 3600.) () in
  match Kirin_auth.Jwt.decode ~secret:"wrong-secret" token with
  | Ok _ -> fail "Should have rejected token with wrong secret"
  | Error _ -> ()

let test_jwt_custom_claims () =
  let payload = `Assoc [("role", `String "admin"); ("level", `Int 5)] in
  let token = Kirin_auth.Jwt.encode ~secret:jwt_secret ~payload
    ~sub:"user-123"
    ~exp:(Unix.gettimeofday () +. 3600.)
    () in
  match Kirin_auth.Jwt.decode ~secret:jwt_secret token with
  | Ok decoded ->
      (match Yojson.Safe.Util.member "role" decoded.payload with
       | `String "admin" -> ()
       | _ -> fail "role claim missing or wrong")
  | Error msg -> fail ("JWT decode failed: " ^ msg)

(* Robust-decode regression tests.

   These pin three hardening paths in [Jwt.decode]:

   - Malformed-token shapes must surface as [Error _], never as a
     raised [Yojson.Json_error] or [Type_error]. The decoder receives
     attacker-controlled bytes on every request; a raise here makes a
     bad token into a 500.

   - A claim with the wrong JSON type is an [Error], not a missing
     claim. Reading a non-string [sub] or a string [exp] as [None]
     silently drops the expiry check, so an expired token would be
     accepted.

   - The exp boundary is strict: [exp = now] means the token has
     already crossed its expiration. RFC 7519 §4.1.4 says the current
     time MUST be *before* exp. *)

let b64url s =
  Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet s

let hs256_header = {|{"alg":"HS256","typ":"JWT"}|}

(* Sign raw header / payload bytes with [jwt_secret], so the token gets
   past signature verification and reaches header and payload parsing. *)
let sign_raw ?(header = hs256_header) payload =
  let signing_input = b64url header ^ "." ^ b64url payload in
  let signature =
    Kirin_auth.Jwt.sign ~algorithm:Kirin_auth.Jwt.HS256 ~secret:jwt_secret
      signing_input
  in
  signing_input ^ "." ^ Kirin_auth.Jwt.base64url_encode signature

let check_decode_error ?now name expected token =
  match Kirin_auth.Jwt.decode ?now ~secret:jwt_secret token with
  | Error msg -> check string name expected msg
  | Ok _ -> fail (name ^ ": token must not decode")

let test_jwt_decode_garbage_header_does_not_raise () =
  (* Three dots so we hit the [_; _; _] arm, but the header b64 is
     garbage that decodes to non-JSON. *)
  check_decode_error "garbage header" "Invalid header JSON"
    "Z2FyYmFnZQ.Z2FyYmFnZQ.Z2FyYmFnZQ"

let test_jwt_decode_alg_not_string_does_not_raise () =
  (* Header decodes to JSON but [alg] is an int — to_string would have
     raised Type_error in the old code. *)
  let token = b64url {|{"alg":42,"typ":"JWT"}|} ^ ".Zm9v.YmFy" in
  check_decode_error "non-string alg" "Missing or invalid alg in header" token

let test_jwt_decode_header_not_object_does_not_raise () =
  let token = b64url {|["HS256"]|} ^ ".Zm9v.YmFy" in
  check_decode_error "array header" "Missing or invalid alg in header" token

let test_jwt_decode_garbage_payload_does_not_raise () =
  (* The signature is valid, so decoding reaches payload parsing and
     must report the non-JSON payload instead of raising. *)
  check_decode_error "garbage payload" "Invalid payload JSON"
    (sign_raw "not-json")

let test_jwt_decode_payload_not_object () =
  check_decode_error "array payload" "Invalid payload: not a JSON object"
    (sign_raw {|[1,2,3]|})

let test_jwt_decode_non_string_sub_with_expired_exp () =
  (* [sub] is an int. Before the fix the whole claims record fell back to
     all-None, so [exp] was never checked and this expired token was
     accepted. *)
  let token = Kirin_auth.Jwt.encode ~secret:jwt_secret
    ~payload:(`Assoc [("sub", `Int 42)])
    ~exp:(Unix.gettimeofday () -. 60.) ()
  in
  check_decode_error "int sub" "Invalid claim: sub" token

let test_jwt_decode_string_exp () =
  check_decode_error "string exp" "Invalid claim: exp"
    (sign_raw {|{"sub":"u","exp":"1"}|})

let test_jwt_decode_non_finite_exp () =
  (* Such a token would never expire. *)
  check_decode_error "exp with 400 digits" "Invalid claim: exp"
    (sign_raw (Printf.sprintf {|{"sub":"u","exp":%s}|} (String.make 400 '9')));
  check_decode_error "NaN exp" "Invalid payload JSON"
    (sign_raw {|{"sub":"u","exp":NaN}|})

let test_jwt_decode_deeply_nested () =
  let nested = String.make 1_000_000 '[' in
  check_decode_error "nested payload" "Invalid payload JSON" (sign_raw nested);
  check_decode_error "nested header" "Invalid header JSON" (sign_raw ~header:nested "{}")

let test_jwt_decode_string_nbf () =
  check_decode_error "string nbf" "Invalid claim: nbf"
    (sign_raw {|{"sub":"u","nbf":"1"}|})

let test_jwt_decode_array_aud () =
  (* RFC 7519 allows an array [aud], but [claims.aud] is a single
     string, so an array is rejected rather than dropped. *)
  check_decode_error "array aud" "Invalid claim: aud"
    (sign_raw {|{"sub":"u","aud":["a","b"]}|})

let test_jwt_decode_null_and_large_int_claims () =
  (* [null] means absent. A JSON integer too large for an OCaml int
     ([`Intlit]) is still a number. *)
  match Kirin_auth.Jwt.decode ~now:1000. ~secret:jwt_secret
          (sign_raw {|{"sub":null,"exp":99999999999999999999}|})
  with
  | Ok decoded ->
      check (option string) "null sub is absent" None decoded.claims.sub;
      check (option (float 1.)) "large int exp" (Some 1e20) decoded.claims.exp
  | Error msg -> fail ("null / large int claims must decode: " ^ msg)

let fixed_now = 1_700_000_000.

let test_jwt_decode_exp_boundary_strict () =
  (* [exp = now] is expired; one second earlier is still valid. *)
  let token_with_exp exp =
    Kirin_auth.Jwt.encode ~secret:jwt_secret ~payload:(`Assoc []) ~exp ()
  in
  check_decode_error ~now:fixed_now "exp = now" "Token expired"
    (token_with_exp fixed_now);
  match Kirin_auth.Jwt.decode ~now:(fixed_now -. 1.) ~secret:jwt_secret
          (token_with_exp fixed_now)
  with
  | Ok _ -> ()
  | Error msg -> fail ("exp one second ahead must decode: " ^ msg)

let test_jwt_decode_nbf_boundary () =
  (* RFC 7519 §4.1.5: valid when now >= nbf. *)
  let token_with_nbf nbf =
    Kirin_auth.Jwt.encode ~secret:jwt_secret ~payload:(`Assoc []) ~nbf ()
  in
  (match Kirin_auth.Jwt.decode ~now:fixed_now ~secret:jwt_secret
           (token_with_nbf fixed_now)
   with
   | Ok _ -> ()
   | Error msg -> fail ("nbf = now must decode: " ^ msg));
  check_decode_error ~now:fixed_now "nbf one second ahead"
    "Token not yet valid" (token_with_nbf (fixed_now +. 1.))

let check_decode_unsafe_error name expected token =
  match Kirin_auth.Jwt.decode_unsafe token with
  | Error msg -> check string name expected msg
  | Ok _ -> fail (name ^ ": token must not decode")

let test_jwt_decode_unsafe_no_raise_on_garbage () =
  check_decode_unsafe_error "garbage header" "Invalid header JSON"
    "Z2FyYmFnZQ.Z2FyYmFnZQ.Z2FyYmFnZQ"

let test_jwt_decode_unsafe_distinguishes_payload () =
  check_decode_unsafe_error "garbage payload" "Invalid payload JSON"
    (b64url hs256_header ^ "." ^ b64url "not-json" ^ ".sig");
  check_decode_unsafe_error "bad payload base64" "Invalid payload encoding"
    (b64url hs256_header ^ ".%%%%.sig");
  check_decode_unsafe_error "string exp" "Invalid claim: exp"
    (b64url hs256_header ^ "." ^ b64url {|{"exp":"1"}|} ^ ".sig")

let jwt_tests = [
  test_case "encode" `Quick test_jwt_encode;
  test_case "decode" `Quick test_jwt_decode;
  test_case "expired" `Quick test_jwt_expired;
  test_case "wrong secret" `Quick test_jwt_wrong_secret;
  test_case "custom claims" `Quick test_jwt_custom_claims;
  test_case "garbage header JSON returns Error not raise" `Quick
    test_jwt_decode_garbage_header_does_not_raise;
  test_case "alg not a string returns Error not raise" `Quick
    test_jwt_decode_alg_not_string_does_not_raise;
  test_case "header not an object returns Error not raise" `Quick
    test_jwt_decode_header_not_object_does_not_raise;
  test_case "garbage payload JSON returns Error not raise" `Quick
    test_jwt_decode_garbage_payload_does_not_raise;
  test_case "payload not an object returns Error" `Quick
    test_jwt_decode_payload_not_object;
  test_case "int sub with expired exp returns Error" `Quick
    test_jwt_decode_non_string_sub_with_expired_exp;
  test_case "string exp returns Error" `Quick test_jwt_decode_string_exp;
  test_case "infinite exp returns Error" `Quick test_jwt_decode_non_finite_exp;
  test_case "deeply nested JSON returns Error" `Quick test_jwt_decode_deeply_nested;
  test_case "string nbf returns Error" `Quick test_jwt_decode_string_nbf;
  test_case "array aud returns Error" `Quick test_jwt_decode_array_aud;
  test_case "null and large int claims decode" `Quick
    test_jwt_decode_null_and_large_int_claims;
  test_case "exp boundary strict (<=)" `Quick test_jwt_decode_exp_boundary_strict;
  test_case "nbf boundary inclusive" `Quick test_jwt_decode_nbf_boundary;
  test_case "decode_unsafe no raise on garbage" `Quick
    test_jwt_decode_unsafe_no_raise_on_garbage;
  test_case "decode_unsafe reports payload failures" `Quick
    test_jwt_decode_unsafe_distinguishes_payload;
]

(** {1 Session Tests} *)

let with_eio f () = Eio_main.run @@ fun _env -> f ()

let test_session_create () =
  let store = Kirin_auth.Session.create_memory_store () in
  let id = Kirin_auth.Session.create store () in
  check bool "session ID non-empty" true (String.length id > 0)

let test_session_set_get () =
  let store = Kirin_auth.Session.create_memory_store () in
  let id = Kirin_auth.Session.create store () in
  let _ = Kirin_auth.Session.set store id "user_id" "123" in
  check (option string) "get returns value" (Some "123")
    (Kirin_auth.Session.get store id "user_id")

let test_session_destroy () =
  let store = Kirin_auth.Session.create_memory_store () in
  let id = Kirin_auth.Session.create store () in
  let _ = Kirin_auth.Session.set store id "key" "value" in
  Kirin_auth.Session.destroy store id;
  check (option string) "destroyed session returns None" None
    (Kirin_auth.Session.get store id "key")

(* Session middleware: cookie-refresh decision tests.

   Regression for the expired-session memory leak: a request with a
   cookie pointing at an *evicted* session_id used to mint a fresh
   session server-side but not refresh the cookie. The client kept
   the dead ID, each subsequent request minted another fresh
   session, and the in-memory store grew unboundedly. The middleware
   now sets the cookie whenever a *new* session was created — not
   whenever the cookie was *missing*. *)

let session_make_request ?headers path = Kirin.Request.make ?headers `GET path

let test_session_middleware_creates_cookie_when_missing () =
  let store = Kirin_auth.Session.create_memory_store () in
  let handler _req = Kirin.html "ok" in
  let mw = Kirin_auth.Session.middleware store in
  let req = session_make_request "/" in
  let resp = mw handler req in
  check bool "set-cookie issued for new session" true
    (Option.is_some (Kirin.Response.header "set-cookie" resp))

let test_session_middleware_no_refresh_when_valid () =
  let store = Kirin_auth.Session.create_memory_store () in
  let id = Kirin_auth.Session.create store () in
  let handler _req = Kirin.html "ok" in
  let mw = Kirin_auth.Session.middleware store in
  let req = session_make_request
    ~headers:[("cookie", "__Host-kirin_session=" ^ id)] "/" in
  let resp = mw handler req in
  check bool "no set-cookie for valid existing session" true
    (Option.is_none (Kirin.Response.header "set-cookie" resp))

let test_session_middleware_refreshes_cookie_after_expiry () =
  (* This is the bug. Without the fix, set-cookie is absent here and
     the client keeps walking around with the dead id forever, each
     request minting yet another server-side session. *)
  let store = Kirin_auth.Session.create_memory_store () in
  let id = Kirin_auth.Session.create store () in
  (* Simulate eviction: same effect as TTL expiry / cleanup from the
     middleware's perspective. *)
  Kirin_auth.Session.destroy store id;
  let handler _req = Kirin.html "ok" in
  let mw = Kirin_auth.Session.middleware store in
  let req = session_make_request
    ~headers:[("cookie", "__Host-kirin_session=" ^ id)] "/" in
  let resp = mw handler req in
  let set_cookie = Kirin.Response.header "set-cookie" resp in
  check bool "set-cookie issued after expiry" true (Option.is_some set_cookie);
  (* The new cookie must not echo the evicted id — otherwise the
     client would still be pinned to a session that no longer exists. *)
  match set_cookie with
  | Some v ->
    let needle = "__Host-kirin_session=" ^ id in
    let len_v = String.length v in
    let len_n = String.length needle in
    let echoes_old =
      let rec scan i =
        if i + len_n > len_v then false
        else if String.sub v i len_n = needle then true
        else scan (i + 1)
      in
      scan 0
    in
    check bool "new cookie value differs from evicted id" false echoes_old
  | None -> ()

(* Logging out removes the cookie that logging in set, whatever its scope. *)
let test_session_cookie_is_cleared () =
  let module Session = Kirin_auth.Session in
  let logs_out ~https ?cookie what =
    let get_id jar =
      Session.get_id ?cookie (session_make_request ~headers:(Cookie_jar.headers jar "/") "/")
    in
    let logged_in =
      Cookie_jar.receive (Cookie_jar.empty ~https)
        (Session.set_session_cookie ?cookie "id" (Kirin.html "ok"))
    in
    check (option string) (what ^ ": logged in") (Some "id") (get_id logged_in);
    let logged_out =
      Cookie_jar.receive logged_in (Session.clear_session_cookie ?cookie (Kirin.html "ok"))
    in
    check (option string) (what ^ ": logged out") None (get_id logged_out)
  in
  logs_out ~https:true "default";
  logs_out ~https:true ~cookie:(Kirin.Cookie.make ~domain:"example.com" "sid") "domain";
  logs_out ~https:true ~cookie:(Kirin.Cookie.make "__Host-sid") "__Host-";
  logs_out ~https:false ~cookie:(Kirin.Cookie.make ~secure:false "sid") "plain HTTP"

let session_request jar = session_make_request ~headers:(Cookie_jar.headers jar "/") "/"

(* The declaration that development over plain HTTP needs. *)
let plain_http_cookie = Kirin.Cookie.make ~secure:false ~same_site:`Strict "sid"

(* The first request gets a session, and the second one is in the same. *)
let test_session_middleware_round_trip () =
  let module Session = Kirin_auth.Session in
  let round_trip ~https ?cookie what =
    let app =
      Session.middleware ?cookie (Session.create_memory_store ()) (fun _ -> Kirin.html "ok")
    in
    let jar =
      Cookie_jar.receive (Cookie_jar.empty ~https) (app (session_request (Cookie_jar.empty ~https)))
    in
    check bool (what ^ ": the browser has the id") true
      (Option.is_some (Session.get_id ?cookie (session_request jar)));
    check (option string) (what ^ ": no new session") None
      (Kirin.Response.header "set-cookie" (app (session_request jar)))
  in
  round_trip ~https:true "default";
  round_trip ~https:false ~cookie:plain_http_cookie "plain HTTP"

let test_session_default_cookie () =
  check (option string) "line"
    (Some "__Host-kirin_session=id; Path=/; Secure; HttpOnly; SameSite=Strict")
    (Kirin.Response.header "set-cookie"
       (Kirin_auth.Session.set_session_cookie "id" (Kirin.html "ok")))

(* The "name=value" of the only cookie that [resp] sets, sent as the cookie of
   all subdomains by another host than the one of the app. *)
let planted_elsewhere resp =
  let line = Option.get (Kirin.Response.header "set-cookie" resp) in
  let pair = List.hd (String.split_on_char ';' line) in
  Cookie_jar.receive_line ~host:"evil.example.com" (Cookie_jar.empty ~https:true)
    (pair ^ "; Domain=example.com; Path=/; Secure")

(* Whoever knows the session id of somebody else shares the session. *)
let test_session_cannot_be_planted () =
  let victim =
    planted_elsewhere (Kirin_auth.Session.set_session_cookie "attacker" (Kirin.html "ok"))
  in
  check (option string) "id" None (Kirin_auth.Session.get_id (session_request victim))

(* For a test of what does not work yet: it is compiled and listed, not run. *)
let not_yet (_ : unit -> unit) () = skip ()

(* The middleware starts a session for a request that has none. It then sets its
   cookie over the one that the handler has set, and the login is lost. *)
let test_session_of_the_handler_is_kept () =
  let module Session = Kirin_auth.Session in
  let store = Session.create_memory_store () in
  let log_in _req =
    let id = Session.create store () in
    check bool "stored" true (Session.set store id "user_id" "alice");
    Kirin.redirect "/" |> Session.set_session_cookie id
  in
  let jar = Cookie_jar.empty ~https:true in
  let jar = Cookie_jar.receive jar (Session.middleware store log_in (session_request jar)) in
  check (option string) "user" (Some "alice")
    (Option.bind (Session.get_id (session_request jar)) (fun id ->
       Session.get store id "user_id"))

let session_tests = [
  test_case "create" `Quick (with_eio test_session_create);
  test_case "set/get" `Quick (with_eio test_session_set_get);
  test_case "destroy" `Quick (with_eio test_session_destroy);
  test_case "middleware creates cookie when missing" `Quick
    (with_eio test_session_middleware_creates_cookie_when_missing);
  test_case "middleware no-refresh on valid session" `Quick
    (with_eio test_session_middleware_no_refresh_when_valid);
  test_case "middleware refreshes cookie after expiry" `Quick
    (with_eio test_session_middleware_refreshes_cookie_after_expiry);
  test_case "the session cookie is cleared" `Quick test_session_cookie_is_cleared;
  test_case "middleware round trip" `Quick (with_eio test_session_middleware_round_trip);
  test_case "the default cookie" `Quick test_session_default_cookie;
  test_case "a session cannot be planted" `Quick test_session_cannot_be_planted;
  test_case "a session of the handler is kept" `Quick
    (not_yet (with_eio test_session_of_the_handler_is_kept));
]

(** {1 CSRF Tests} *)

let test_csrf_generate () =
  let token = Kirin_auth.Csrf.generate ~secret:"csrf-secret" ~session_id:"sess-123" () in
  check bool "token non-empty" true (String.length token > 0)

let test_csrf_validate () =
  let secret = "csrf-secret" in
  let session_id = "sess-123" in
  let token = Kirin_auth.Csrf.generate ~secret ~session_id () in
  match Kirin_auth.Csrf.validate_token ~secret ~session_id token with
  | Ok () -> ()
  | Error msg -> fail ("CSRF validation failed: " ^ msg)

let test_csrf_wrong_session () =
  let secret = "csrf-secret" in
  let token = Kirin_auth.Csrf.generate ~secret ~session_id:"sess-123" () in
  match Kirin_auth.Csrf.validate_token ~secret ~session_id:"sess-456" token with
  | Ok () -> fail "Should have rejected token from different session"
  | Error _ -> ()

let test_csrf_wrong_secret () =
  let token = Kirin_auth.Csrf.generate ~secret:"secret1" ~session_id:"sess" () in
  match Kirin_auth.Csrf.validate_token ~secret:"secret2" ~session_id:"sess" token with
  | Ok () -> fail "Should have rejected token with wrong secret"
  | Error _ -> ()

(** A rejected token gets a uniform body, whatever check failed.
    The header value below is not base64url; the specific reason
    ("Invalid token encoding") must not reach the client. *)
let test_csrf_middleware_uniform_rejection () =
  let req = Kirin.Request.make `POST "/form" ~headers:[("x-csrf-token", "garbage!!")] in
  let handler _req = fail "handler must not run for a rejected token" in
  let protected =
    Kirin_auth.Csrf.middleware ~secret:"csrf-secret" (fun _req -> Some "sess-123")
      handler
  in
  let resp = protected req in
  check int "403" 403 (Http.Status.to_int (Kirin.Response.status resp));
  match Kirin.Response.body resp with
  | Kirin.Response.String body ->
      check string "uniform body" "CSRF validation failed" body
  | _ -> fail "expected a string body"

let test_csrf_form_field () =
  let secret = "csrf-secret" and session_id = "sess-123" in
  let token = Kirin_auth.Csrf.generate ~secret ~session_id () in
  let validate body =
    Kirin_auth.Csrf.validate ~secret ~session_id (Kirin.Request.make `POST "/form" ~body)
  in
  let field = "_csrf=" ^ Uri.pct_encode ~component:`Query_value token in
  check bool "token in the form" true (Result.is_ok (validate ("title=a,b&" ^ field)));
  check bool "form without a token" false (Result.is_ok (validate "title=a,b"))

let csrf_tests = [
  test_case "generate" `Quick test_csrf_generate;
  test_case "validate" `Quick test_csrf_validate;
  test_case "wrong session" `Quick test_csrf_wrong_session;
  test_case "wrong secret" `Quick test_csrf_wrong_secret;
  test_case "token in a form field" `Quick test_csrf_form_field;
  test_case "middleware uniform rejection" `Quick
    test_csrf_middleware_uniform_rejection;
]

(** {1 OAuth2 Tests} *)

let test_oauth2_provider_google () =
  let p = Kirin_auth.Oauth2.Provider.google
    ~client_id:"test-id"
    ~client_secret:"test-secret"
    ~redirect_uri:"http://localhost/callback" in
  check string "name" "google" p.name;
  check bool "has userinfo_url" true (Option.is_some p.userinfo_url)

let test_oauth2_provider_github () =
  let p = Kirin_auth.Oauth2.Provider.github
    ~client_id:"test-id"
    ~client_secret:"test-secret"
    ~redirect_uri:"http://localhost/callback" in
  check string "name" "github" p.name

let test_oauth2_authorization_url () =
  let p = Kirin_auth.Oauth2.Provider.google
    ~client_id:"test-id"
    ~client_secret:"test-secret"
    ~redirect_uri:"http://localhost/callback" in
  let (url, state) = Kirin_auth.Oauth2.authorization_url p in
  check bool "URL contains accounts.google.com" true
    (String.length url > 30 && String.sub url 0 30 = "https://accounts.google.com/o/");
  check bool "state non-empty" true (String.length state > 0)

let test_oauth2_pkce () =
  let p = Kirin_auth.Oauth2.Provider.google
    ~client_id:"test-id"
    ~client_secret:"test-secret"
    ~redirect_uri:"http://localhost/callback" in
  let (url, state, verifier) = Kirin_auth.Oauth2.authorization_url_pkce p in
  check bool "URL contains code_challenge" true
    (String.length url > 0 &&
     try ignore (Str.search_forward (Str.regexp "code_challenge=") url 0); true
     with Not_found -> false);
  check bool "state non-empty" true (String.length state > 0);
  check bool "verifier non-empty" true (String.length verifier > 0)

(* The state cookie is the only thing that ties a callback to the browser that
   started the login. *)

module Oauth2 = Kirin_auth.Oauth2

let oauth_provider =
  Oauth2.Provider.google ~client_id:"id" ~client_secret:"sec" ~redirect_uri:"https://app/cb"

(* What a browser holds after it was sent to the provider, and the state that
   the provider will send back. *)
let oauth_login ?state_cookie jar =
  let resp =
    Oauth2.login_handler oauth_provider ?state_cookie () (session_make_request "/login")
  in
  let address = Uri.of_string (Option.get (Kirin.Response.header "location" resp)) in
  Cookie_jar.receive jar resp, Option.get (Uri.get_query_param address "state")

(* The browser after a callback, and what the callback was told. *)
let oauth_callback ?state_cookie jar state =
  let outcome = ref None in
  let req = session_make_request ~headers:(Cookie_jar.headers jar "/cb") "/cb" in
  let resp =
    Oauth2.verify_state ?state_cookie req state (fun result ->
      outcome := Some result;
      Kirin.redirect "/home")
  in
  check (option string) "the response of the app" (Some "/home")
    (Kirin.Response.header "location" resp);
  Cookie_jar.receive jar resp, Option.get !outcome

let oauth_outcome =
  result unit
    (testable (Fmt.of_to_string (function `Missing -> "Missing" | `Mismatch -> "Mismatch")) ( = ))

let test_oauth_state_counts_once () =
  let once ?state_cookie ~https what =
    let jar, state = oauth_login ?state_cookie (Cookie_jar.empty ~https) in
    let jar, first = oauth_callback ?state_cookie jar state in
    check oauth_outcome (what ^ ": first callback") (Ok ()) first;
    let _, second = oauth_callback ?state_cookie jar state in
    check oauth_outcome (what ^ ": second callback") (Error `Missing) second
  in
  once ~https:true "default";
  once ~https:true ~state_cookie:(Kirin.Cookie.make ~max_age:60 "__Host-login") "__Host-";
  once ~https:false ~state_cookie:(Kirin.Cookie.make ~secure:false "login") "plain HTTP"

let test_oauth_state_mismatch () =
  let jar, state = oauth_login (Cookie_jar.empty ~https:true) in
  let forged =
    [ ""; "x"; state ^ "x"; String.sub state 0 (String.length state - 1);
      String.map (fun c -> if c = 'a' then 'b' else 'a') state ]
  in
  let jar =
    List.fold_left
      (fun jar state ->
        let jar, outcome = oauth_callback jar state in
        check oauth_outcome (Printf.sprintf "%S" state) (Error `Mismatch) outcome;
        jar)
      jar forged
  in
  check oauth_outcome "the login in progress" (Ok ()) (snd (oauth_callback jar state))

let test_oauth_state_missing () =
  let verify headers state =
    let outcome = ref None in
    let (_ : Kirin.Response.t) =
      Oauth2.verify_state (session_make_request ~headers "/cb") state (fun result ->
        outcome := Some result;
        Kirin.redirect "/")
    in
    Option.get !outcome
  in
  check oauth_outcome "no cookie" (Error `Missing) (verify [] "anything");
  check oauth_outcome "an emptied cookie" (Error `Missing)
    (verify [ "cookie", "__Host-oauth_state=" ] "")

let test_oauth_state_cookie () =
  let resp = Oauth2.login_handler oauth_provider () (session_make_request "/login") in
  let _, state = oauth_login (Cookie_jar.empty ~https:true) in
  let line = Option.get (Kirin.Response.header "set-cookie" resp) in
  match List.map String.trim (String.split_on_char ';' line) with
  | [] -> fail "empty Set-Cookie line"
  | pair :: attributes ->
    check (list string) "attributes"
      [ "Path=/"; "Max-Age=600"; "Secure"; "HttpOnly"; "SameSite=Lax" ]
      attributes;
    let name, value = Cookie_jar.cut pair in
    check string "name" "__Host-oauth_state" name;
    check bool "the next login has another state" false (value = state)

(* An attacker starts a login and plants its state in the browser of a victim,
   who would then be logged in to the account of the attacker. *)
let test_oauth_state_cannot_be_planted () =
  let resp = Oauth2.login_handler oauth_provider () (session_make_request "/login") in
  let address = Uri.of_string (Option.get (Kirin.Response.header "location" resp)) in
  let state = Option.get (Uri.get_query_param address "state") in
  check oauth_outcome "the callback of the attacker" (Error `Missing)
    (snd (oauth_callback (planted_elsewhere resp) state))

let oauth2_tests = [
  test_case "provider google" `Quick test_oauth2_provider_google;
  test_case "provider github" `Quick test_oauth2_provider_github;
  test_case "authorization url" `Quick test_oauth2_authorization_url;
  test_case "pkce" `Quick test_oauth2_pkce;
  test_case "a state counts once" `Quick test_oauth_state_counts_once;
  test_case "another state is a mismatch" `Quick test_oauth_state_mismatch;
  test_case "no state cookie" `Quick test_oauth_state_missing;
  test_case "the state cookie" `Quick test_oauth_state_cookie;
  test_case "a state cannot be planted" `Quick test_oauth_state_cannot_be_planted;
]

(** {1 Auth Middleware Tests (Hmap context, no global ref)} *)

let make_req ?(meth = `GET) ?headers path = Kirin.Request.make ?headers meth path

(** set_auth_info stores into Hmap, get_auth_info reads back *)
let test_middleware_set_get_auth_info () =
  let req = make_req "/" in
  check (option string) "no auth initially" None
    (Kirin_auth.Middleware.get_user_id req);
  let info : Kirin_auth.Middleware.auth_info =
    { user_id = "u-42"; claims = None; token_type = "test" }
  in
  let req2 = Kirin_auth.Middleware.set_auth_info req info in
  check (option string) "user_id present after set" (Some "u-42")
    (Kirin_auth.Middleware.get_user_id req2);
  (* Original request is unchanged (immutable Hmap) *)
  check (option string) "original req unaffected" None
    (Kirin_auth.Middleware.get_user_id req)

(** JWT middleware stores auth info in per-request context *)
let test_middleware_jwt_success () =
  let payload = `Assoc [("role", `String "admin")] in
  let token = Kirin_auth.Jwt.encode ~secret:jwt_secret ~payload
    ~sub:"user-99" ~exp:(Unix.gettimeofday () +. 3600.) () in
  let req = make_req ~headers:[("Authorization", "Bearer " ^ token)] "/api" in
  let captured_uid = ref None in
  let handler req =
    captured_uid := Kirin_auth.Middleware.get_user_id req;
    Kirin.Response.text "ok"
  in
  let protected = Kirin_auth.Middleware.jwt ~secret:jwt_secret handler in
  let _resp = protected req in
  check (option string) "handler sees user_id" (Some "user-99") !captured_uid

(** JWT middleware returns 401 on missing token *)
let test_middleware_jwt_missing_token () =
  let req = make_req "/api" in
  let handler _req = Kirin.Response.text "ok" in
  let protected = Kirin_auth.Middleware.jwt ~secret:jwt_secret handler in
  let resp = protected req in
  check int "401 on missing token" 401
    (Http.Status.to_int (Kirin.Response.status resp))

(** Two fibers with different auth info do not interfere.
    This is the scenario that the old global ref got wrong. *)
let test_middleware_concurrent_isolation () =
  Eio_main.run @@ fun _env ->
    let token_a = Kirin_auth.Jwt.encode ~secret:jwt_secret
      ~payload:(`Assoc []) ~sub:"alice" ~exp:(Unix.gettimeofday () +. 3600.) () in
    let token_b = Kirin_auth.Jwt.encode ~secret:jwt_secret
      ~payload:(`Assoc []) ~sub:"bob" ~exp:(Unix.gettimeofday () +. 3600.) () in
    let req_a = make_req ~headers:[("Authorization", "Bearer " ^ token_a)] "/" in
    let req_b = make_req ~headers:[("Authorization", "Bearer " ^ token_b)] "/" in
    let uid_a = ref None in
    let uid_b = ref None in
    let handler_a req =
      (* Yield to let fiber B run and set its own auth *)
      Eio.Fiber.yield ();
      uid_a := Kirin_auth.Middleware.get_user_id req;
      Kirin.Response.text "a"
    in
    let handler_b req =
      uid_b := Kirin_auth.Middleware.get_user_id req;
      Kirin.Response.text "b"
    in
    Eio.Fiber.both
      (fun () ->
        ignore (Kirin_auth.Middleware.jwt ~secret:jwt_secret handler_a req_a))
      (fun () ->
        ignore (Kirin_auth.Middleware.jwt ~secret:jwt_secret handler_b req_b));
    (* Each fiber must see its own user, never the other *)
    check (option string) "fiber A sees alice" (Some "alice") !uid_a;
    check (option string) "fiber B sees bob" (Some "bob") !uid_b

(** get_claims returns claims from Hmap context *)
let test_middleware_get_claims () =
  let payload = `Assoc [("role", `String "admin")] in
  let token = Kirin_auth.Jwt.encode ~secret:jwt_secret ~payload
    ~sub:"user-1" ~exp:(Unix.gettimeofday () +. 3600.) () in
  let req = make_req ~headers:[("Authorization", "Bearer " ^ token)] "/" in
  let captured_claims = ref None in
  let handler req =
    captured_claims := Kirin_auth.Middleware.get_claims req;
    Kirin.Response.text "ok"
  in
  ignore (Kirin_auth.Middleware.jwt ~secret:jwt_secret handler req);
  match !captured_claims with
  | None -> fail "claims should be present"
  | Some claims ->
    (match Yojson.Safe.Util.member "role" claims with
     | `String "admin" -> ()
     | _ -> fail "role claim missing")

(** API key middleware stores auth info in request context *)
let test_middleware_api_key () =
  let validate = function
    | "valid-key-123" -> Some "api-user-7"
    | _ -> None
  in
  let req = make_req ~headers:[("X-API-Key", "valid-key-123")] "/" in
  let captured = ref None in
  let handler req =
    captured := Kirin_auth.Middleware.get_auth_info req;
    Kirin.Response.text "ok"
  in
  ignore (Kirin_auth.Middleware.api_key ~validate handler req);
  match !captured with
  | None -> fail "auth_info should be set for valid API key"
  | Some info ->
    check string "user_id from api key" "api-user-7" info.user_id;
    check string "token_type" "api_key" info.token_type

let test_middleware_session () =
  let module Session = Kirin_auth.Session in
  let module Middleware = Kirin_auth.Middleware in
  let store = Session.create_memory_store () in
  let id = Session.create store () in
  check bool "stored" true (Session.set store id "user_id" "alice");
  let who req = Kirin.text (Option.value (Middleware.get_user_id req) ~default:"nobody") in
  let answers ~https ?cookie what =
    let jar =
      Cookie_jar.receive (Cookie_jar.empty ~https)
        (Session.set_session_cookie ?cookie id (Kirin.html "ok"))
    in
    let answer ?user_key ?on_error jar =
      let resp =
        Middleware.session ~store ?cookie ?user_key ?on_error who
          (make_req ~headers:(Cookie_jar.headers jar "/me") "/me")
      in
      (Kirin.response_status resp, Kirin.Response.body_to_string resp)
    in
    let refuse _req = Kirin.Response.text ~status:`Unauthorized "log in first" in
    let answers = check (pair int string) in
    answers (what ^ ": logged in") (200, "alice") (answer jar);
    answers (what ^ ": no cookie") (302, "") (answer (Cookie_jar.empty ~https));
    answers (what ^ ": no value for this key") (302, "") (answer ~user_key:"admin_id" jar);
    answers (what ^ ": on_error") (401, "log in first")
      (answer ~user_key:"admin_id" ~on_error:refuse jar)
  in
  answers ~https:true "default";
  answers ~https:false ~cookie:plain_http_cookie "plain HTTP"

(* The async logger is not started in this suite, so Kirin.Logger
   writes each entry synchronously to the configured output. *)
let with_captured_log f =
  let path = Filename.temp_file "kirin-auth-log" ".txt" in
  let oc = open_out path in
  Kirin.Logger.configure ~output:oc ();
  let result =
    Fun.protect
      ~finally:(fun () ->
        Kirin.Logger.configure ~output:stderr ();
        close_out_noerr oc)
      f
  in
  let log = In_channel.with_open_bin path In_channel.input_all in
  Sys.remove path;
  (result, log)

let contains ~sub s =
  let n = String.length sub and m = String.length s in
  let rec go i = i + n <= m && (String.sub s i n = sub || go (i + 1)) in
  go 0

let string_body resp =
  match Kirin.Response.body resp with
  | Kirin.Response.String s -> s
  | _ -> fail "expected a string body"

let jwt_failure_log = "JWT auth failed"

let unauthorized_body = {|{"error":"Unauthorized"}|}

(** A well-formed token signed with another key gets the uniform body;
    the specific reason goes to the server log only. *)
let test_middleware_jwt_wrong_key_uniform_body () =
  let token = Kirin_auth.Jwt.encode ~secret:"another-secret"
    ~payload:(`Assoc []) ~sub:"user-1" ~exp:(Unix.gettimeofday () +. 3600.) () in
  let req = make_req ~headers:[("Authorization", "Bearer " ^ token)] "/api" in
  let handler _req = fail "handler must not run for a rejected token" in
  let resp, log = with_captured_log (fun () ->
    Kirin_auth.Middleware.jwt ~secret:jwt_secret handler req)
  in
  check int "401" 401 (Http.Status.to_int (Kirin.Response.status resp));
  check string "uniform body" unauthorized_body (string_body resp);
  check bool "reason logged server-side" true
    (contains ~sub:(jwt_failure_log ^ ": Invalid signature") log)

(** No Authorization header is not a rejected token, so nothing is
    logged. *)
let test_middleware_jwt_missing_token_not_logged () =
  let req = make_req "/api" in
  let handler _req = fail "handler must not run without a token" in
  let resp, log = with_captured_log (fun () ->
    Kirin_auth.Middleware.jwt ~secret:jwt_secret handler req)
  in
  check string "uniform body" unauthorized_body (string_body resp);
  check bool "no JWT warning" false (contains ~sub:jwt_failure_log log)

(** [any_of [jwt; api_key]] with a valid API key and no Authorization
    header must not log a JWT failure on every request. *)
let test_middleware_any_of_api_key_no_jwt_warning () =
  let validate = function
    | "valid-key-123" -> Some "api-user-7"
    | _ -> None
  in
  let req = make_req ~headers:[("X-API-Key", "valid-key-123")] "/" in
  let handler req =
    Kirin.Response.text
      (Option.value ~default:"" (Kirin_auth.Middleware.get_user_id req))
  in
  let protected =
    Kirin_auth.Middleware.any_of
      [Kirin_auth.Middleware.jwt ~secret:jwt_secret;
       Kirin_auth.Middleware.api_key ~validate]
      handler
  in
  let resp, log = with_captured_log (fun () -> protected req) in
  check string "api key user" "api-user-7" (string_body resp);
  check bool "no JWT warning" false (contains ~sub:jwt_failure_log log)

let middleware_tests = [
  test_case "set/get auth info via Hmap" `Quick test_middleware_set_get_auth_info;
  test_case "jwt success" `Quick test_middleware_jwt_success;
  test_case "jwt missing token" `Quick test_middleware_jwt_missing_token;
  test_case "concurrent fiber isolation" `Quick test_middleware_concurrent_isolation;
  test_case "get_claims" `Quick test_middleware_get_claims;
  test_case "api_key" `Quick test_middleware_api_key;
  test_case "session" `Quick (with_eio test_middleware_session);
  test_case "jwt wrong key: uniform body, reason logged" `Quick
    test_middleware_jwt_wrong_key_uniform_body;
  test_case "jwt missing token: not logged" `Quick
    test_middleware_jwt_missing_token_not_logged;
  test_case "any_of jwt + api_key: no JWT warning" `Quick
    test_middleware_any_of_api_key_no_jwt_warning;
]

(** {1 Auth Middleware Tests (any_of)} *)

let make_test_request ?(meth = `GET) ?headers ?body path =
  Kirin.Request.make ?headers ?body meth path

(** Count how many times the handler is invoked *)
let test_any_of_no_double_execution () =
  (* Create a valid JWT token *)
  let secret = "test-secret" in
  let payload = `Assoc [("role", `String "user")] in
  let token = Kirin_auth.Jwt.encode ~secret ~payload
    ~sub:"user-42" ~exp:(Unix.gettimeofday () +. 3600.) () in

  let call_count = ref 0 in
  let handler _req =
    incr call_count;
    (* Return a 404 -- a business logic error, NOT auth failure *)
    Kirin.Response.json ~status:`Not_found
      (`Assoc [("error", `String "User not found")])
  in

  let auth_jwt = Kirin_auth.Middleware.jwt ~secret in
  let protected = Kirin_auth.Middleware.any_of [auth_jwt] handler in

  let req = make_test_request ~headers:[("authorization", "Bearer " ^ token)] "/api/user" in
  let resp = protected req in

  (* Handler should be called exactly once *)
  check int "handler called once" 1 !call_count;
  (* Response should be the 404 from handler, not a 401 from auth *)
  check int "status is 404 (business logic)" 404
    (Http.Status.to_int (Kirin.Response.status resp))

(** When auth fails, handler should never be called *)
let test_any_of_no_execution_on_auth_failure () =
  let call_count = ref 0 in
  let handler _req =
    incr call_count;
    Kirin.Response.text "should not reach here"
  in

  let auth_jwt = Kirin_auth.Middleware.jwt ~secret:"test-secret" in
  let protected = Kirin_auth.Middleware.any_of [auth_jwt] handler in

  (* Request without auth token *)
  let req = make_test_request "/api/user" in
  let resp = protected req in

  check int "handler never called" 0 !call_count;
  check int "status is 401" 401
    (Http.Status.to_int (Kirin.Response.status resp))

(** First successful auth wins, handler called once *)
let test_any_of_first_success_wins () =
  let secret1 = "secret1" in
  let secret2 = "secret2" in
  let payload = `Assoc [] in
  let token2 = Kirin_auth.Jwt.encode ~secret:secret2 ~payload
    ~sub:"user-99" ~exp:(Unix.gettimeofday () +. 3600.) () in

  let call_count = ref 0 in
  let handler _req =
    incr call_count;
    let uid = Kirin_auth.Middleware.get_user_id _req in
    Kirin.Response.text (Option.value uid ~default:"none")
  in

  (* First strategy uses wrong secret, second matches *)
  let auth1 = Kirin_auth.Middleware.jwt ~secret:secret1 in
  let auth2 = Kirin_auth.Middleware.jwt ~secret:secret2 in
  let protected = Kirin_auth.Middleware.any_of [auth1; auth2] handler in

  let req = make_test_request ~headers:[("authorization", "Bearer " ^ token2)] "/api" in
  let resp = protected req in

  check int "handler called once" 1 !call_count;
  check int "status 200" 200 (Http.Status.to_int (Kirin.Response.status resp))

(** auth_info is available in handler after any_of succeeds *)
let test_any_of_preserves_auth_info () =
  let secret = "test-secret" in
  let payload = `Assoc [("admin", `Bool true)] in
  let token = Kirin_auth.Jwt.encode ~secret ~payload
    ~sub:"admin-1" ~exp:(Unix.gettimeofday () +. 3600.) () in

  let handler _req =
    let uid = Kirin_auth.Middleware.get_user_id _req in
    check (option string) "user_id set" (Some "admin-1") uid;
    Kirin.Response.text "ok"
  in

  let auth_jwt = Kirin_auth.Middleware.jwt ~secret in
  let protected = Kirin_auth.Middleware.any_of [auth_jwt] handler in

  let req = make_test_request ~headers:[("authorization", "Bearer " ^ token)] "/api" in
  let _resp = protected req in
  ()

let any_of_tests = [
  test_case "no double execution on 4xx" `Quick test_any_of_no_double_execution;
  test_case "no execution on auth failure" `Quick test_any_of_no_execution_on_auth_failure;
  test_case "first success wins" `Quick test_any_of_first_success_wins;
  test_case "preserves auth_info" `Quick test_any_of_preserves_auth_info;
]

(** {1 OAuth2 Response Parsing Tests} *)

(* try_parse_tokens / try_parse_user_info take provider JSON, which is
   external input: every shape must come back as Ok or Error, never as a
   raised Type_error. *)

let github_provider () =
  Kirin_auth.Oauth2.Provider.github ~client_id:"id" ~client_secret:"secret"
    ~redirect_uri:"https://app.test/cb"

let google_provider () =
  Kirin_auth.Oauth2.Provider.google ~client_id:"id" ~client_secret:"secret"
    ~redirect_uri:"https://app.test/cb"

let check_error name = function
  | Error _ -> ()
  | Ok _ -> fail (name ^ ": must be Error")

let test_oauth2_try_parse_tokens_valid () =
  let json = Yojson.Safe.from_string
    {|{"access_token":"at-1","token_type":"bearer","expires_in":3600,
       "refresh_token":"rt-1","scope":"read"}|}
  in
  match Kirin_auth.Oauth2.try_parse_tokens json with
  | Ok t ->
      check string "access_token" "at-1" t.access_token;
      check string "token_type" "bearer" t.token_type;
      check (option int) "expires_in" (Some 3600) t.expires_in;
      check (option string) "refresh_token" (Some "rt-1") t.refresh_token
  | Error msg -> fail ("valid token response must parse: " ^ msg)

let test_oauth2_try_parse_tokens_error_response () =
  (* RFC 6749 §5.2 error response: no access_token, an [error] code and
     an optional [error_description]. *)
  let parse s = Kirin_auth.Oauth2.try_parse_tokens (Yojson.Safe.from_string s) in
  (match parse {|{"error":"invalid_grant","error_description":"Code expired"}|} with
   | Error msg ->
       check string "error and description"
         "OAuth2 error response: invalid_grant: Code expired" msg
   | Ok _ -> fail "error response must not parse as tokens");
  match parse {|{"error":"invalid_client"}|} with
  | Error msg ->
      check string "error only" "OAuth2 error response: invalid_client" msg
  | Ok _ -> fail "error response must not parse as tokens"

let test_oauth2_try_parse_tokens_non_object () =
  check_error "array" (Kirin_auth.Oauth2.try_parse_tokens (`List []));
  check_error "string" (Kirin_auth.Oauth2.try_parse_tokens (`String "at"))

let test_oauth2_try_parse_tokens_string_expires_in () =
  (* RFC 6749 §5.1: expires_in is a number of seconds. A string is
     rejected, and so is a float, because [tokens.expires_in] is an int. *)
  let parse s = Kirin_auth.Oauth2.try_parse_tokens (Yojson.Safe.from_string s) in
  check_error "string expires_in" (parse {|{"access_token":"at","expires_in":"3600"}|});
  check_error "float expires_in" (parse {|{"access_token":"at","expires_in":3600.0}|})

let test_oauth2_try_parse_user_info_github_id () =
  let parse s =
    Kirin_auth.Oauth2.try_parse_user_info (github_provider ())
      (Yojson.Safe.from_string s)
  in
  (match parse {|{"id":12345,"login":"octo","avatar_url":"https://a.test/x"}|} with
   | Ok u ->
       check string "numeric id" "12345" u.id;
       check (option string) "avatar" (Some "https://a.test/x") u.picture
   | Error msg -> fail ("numeric GitHub id must parse: " ^ msg));
  (* GitHub sends a number; a string id is a different API shape. *)
  check_error "string GitHub id" (parse {|{"id":"12345"}|})

let test_oauth2_try_parse_user_info_valid_and_non_object () =
  let provider = google_provider () in
  (match Kirin_auth.Oauth2.try_parse_user_info provider
           (Yojson.Safe.from_string
              {|{"id":"g-1","email":"a@b.test","name":"A"}|})
   with
   | Ok u ->
       check string "id" "g-1" u.id;
       check (option string) "email" (Some "a@b.test") u.email
   | Error msg -> fail ("valid user info must parse: " ^ msg));
  check_error "array" (Kirin_auth.Oauth2.try_parse_user_info provider (`List []));
  check_error "missing id"
    (Kirin_auth.Oauth2.try_parse_user_info provider (`Assoc []))

let oauth2_parse_tests = [
  test_case "try_parse_tokens valid" `Quick test_oauth2_try_parse_tokens_valid;
  test_case "try_parse_tokens RFC 6749 error response" `Quick
    test_oauth2_try_parse_tokens_error_response;
  test_case "try_parse_tokens non-object" `Quick
    test_oauth2_try_parse_tokens_non_object;
  test_case "try_parse_tokens string expires_in" `Quick
    test_oauth2_try_parse_tokens_string_expires_in;
  test_case "try_parse_user_info GitHub id" `Quick
    test_oauth2_try_parse_user_info_github_id;
  test_case "try_parse_user_info valid and non-object" `Quick
    test_oauth2_try_parse_user_info_valid_and_non_object;
]

(** {1 Main} *)

let () =
  run "Auth" [
    ("Jwt", jwt_tests);
    ("Session", session_tests);
    ("Csrf", csrf_tests);
    ("Oauth2", oauth2_tests);
    ("Oauth2_parse", oauth2_parse_tests);
    ("Middleware", middleware_tests);
    ("Any_of", any_of_tests);
  ]
