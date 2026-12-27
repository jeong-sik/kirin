(** Logging in with an account at another site. The provider is a function here, and
    {!Cookie_jar} is the browser. *)

open Alcotest
open Auth_support
module Oauth2 = Kirin_oauth.Oauth2
module Jwt = Kirin_oauth.Jwt
module Response = Kirin.Response

let now = 1_800_000_000
let redirect_uri = "https://app.example.com/login/done"
let client = { Oauth2.id = "client-1"; secret = "s3cret"; redirect_uri }
let google = Oauth2.google client
let new_browser = Cookie_jar.empty ~https:true
let base64url = Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet

let fields text =
  match Kirin.Urlencoded.parse text with
  | Ok fields -> fields
  | Error error -> fail (Kirin.Urlencoded.error_message error)

let field name fields =
  match List.assoc_opt name fields with
  | Some value -> value
  | None -> failf "there is no %s" name

(* {1 The browser goes to the provider} *)

type started = {
  resp : Response.t;
  jar : Cookie_jar.t;
  address : string;  (* of the provider, without the query *)
  asked : (string * string) list;  (* the query *)
}

let read_start resp =
  let location = Option.get (Response.header "location" resp) in
  let i = String.index location '?' in
  {
    resp;
    jar = Cookie_jar.receive new_browser resp;
    address = String.sub location 0 i;
    asked = fields (String.sub location (i + 1) (String.length location - i - 1));
  }

let start ?return_to ?scopes ?parameters provider =
  read_start (Oauth2.start ?return_to ?scopes ?parameters provider)

(* {1 The provider answers} *)

let json ?(status = 200) value _request = Ok (status, Yojson.Safe.to_string value)

(* The functions of [answers] by their address, and what they were asked. *)
let provider_with answers =
  let requests = ref [] in
  let http (request : Oauth2.request) =
    requests := request :: !requests;
    match List.assoc_opt request.url answers with
    | Some answer -> answer request
    | None -> Error ("nobody is at " ^ request.url)
  in
  http, fun () -> List.rev !requests

let id_token claims =
  String.concat "."
    [ base64url {|{"alg":"RS256"}|}; base64url (Yojson.Safe.to_string (`Assoc claims)); "c2ln" ]

let google_token_url = "https://oauth2.googleapis.com/token"

(* What Google says about a user, with [changes] in front of it. *)
let google_claims ?(without = []) ?(changes = []) started =
  let claims =
    [
      "iss", `String "https://accounts.google.com";
      "aud", `String client.id;
      "sub", `String "1234";
      "exp", `Int (now + 3600);
      "iat", `Int now;
      "nonce", `String (field "nonce" started.asked);
      "email", `String "ann@example.com";
      "email_verified", `Bool true;
      "name", `String "Ann";
      "picture", `String "https://example.com/ann.png";
    ]
  in
  let is_kept (name, _) = not (List.mem name without || List.mem_assoc name changes) in
  changes @ List.filter is_kept claims

let bearer_tokens more =
  `Assoc (("access_token", `String "at-1") :: ("token_type", `String "Bearer") :: more)

let google_with ?without ?changes started =
  provider_with
    [ google_token_url,
      json (bearer_tokens [ "id_token", `String (id_token (google_claims ?without ?changes started)) ]) ]

(* {1 The browser comes back} *)

type finished = {
  result : (Oauth2.login, Oauth2.error) result;
  answer : Response.t;
  jar_afterwards : Cookie_jar.t;
}

let come_back ?(provider = google) ?(clock = Some (at (float_of_int now))) ~http jar query =
  let result = ref None in
  let target = "/login/done?" ^ Kirin.Urlencoded.encode query in
  let req = Kirin.Request.make `GET target ~headers:(Cookie_jar.headers jar "/login/done") in
  let answer =
    Oauth2.finish ?clock ~http provider req (fun outcome ->
      result := Some outcome;
      Kirin.text "done")
  in
  { result = Option.get !result; answer; jar_afterwards = Cookie_jar.receive jar answer }

let callback started = [ "code", "code-1"; "state", field "state" started.asked ]

let finish ?provider ~http started = (come_back ?provider ~http started.jar (callback started)).result

let expect_login = function
  | Ok login -> login
  | Error error -> fail (Oauth2.error_message error)

let error = testable (fun ppf error -> Fmt.string ppf (Oauth2.error_message error)) ( = )

let check_error what wanted = function
  | Ok _ -> failf "%s: somebody has logged in" what
  | Error actual -> check error what wanted actual

let check_bad_answer what = function
  | Error (Oauth2.Bad_answer _) -> ()
  | Error error -> failf "%s: %s" what (Oauth2.error_message error)
  | Ok _ -> failf "%s: somebody has logged in" what

(* {1 Starting} *)

let test_start () =
  let { address; asked; resp; jar } = start google in
  check string "address" "https://accounts.google.com/o/oauth2/v2/auth" address;
  let secrets = [ "state"; "nonce"; "code_challenge" ] in
  check (list (pair string string)) "the fixed parameters"
    [
      "client_id", "client-1"; "code_challenge_method", "S256"; "redirect_uri", redirect_uri;
      "response_type", "code"; "scope", "openid email profile";
    ]
    (List.sort compare (List.filter (fun (name, _) -> not (List.mem name secrets)) asked));
  check bool "no cache keeps it" true (List.mem "no-store" (names "cache-control" resp));
  (match header_lines "set-cookie" resp with
   | [ line ] -> (
     match List.map String.trim (String.split_on_char ';' line) with
     | cookie :: attributes ->
       check (list string) "attributes"
         [ "Path=/"; "Max-Age=600"; "Secure"; "HttpOnly"; "SameSite=Lax" ] attributes;
       check bool "name" true (String.starts_with ~prefix:"__Host-oauth-google=" cookie)
     | [] -> fail "no cookie")
   | lines -> failf "%d cookies" (List.length lines));
  (* Whoever sees the address of the provider knows nothing of the cookie. *)
  let cookie = snd (List.hd (Cookie_jar.headers jar "/")) in
  let values = List.map (fun name -> field name asked) secrets in
  List.iter
    (fun value ->
      check int "256 bits" 43 (String.length value);
      check bool "not in the cookie" false (contains cookie value))
    values;
  check int "all different" 3 (List.length (List.sort_uniq compare values));
  let again = (start google).asked in
  check bool "new ones each time" false (field "state" again = field "state" asked)

let test_encoding () =
  let provider =
    Oauth2.openid ~name:"own" ~issuer:"https://id.example"
      ~authorize_url:"https://id.example/authorize?tenant=a%26b" ~token_url:"https://id.example/token"
      { client with id = "a&b=c d+%"; redirect_uri = "https://app.example.com/done?via=id&x=1" }
  in
  let { asked; _ } = start provider ~parameters:[ "login_hint", "ann+1@example.com" ] in
  check string "the parameter of the address" "a&b" (field "tenant" asked);
  check string "client id" "a&b=c d+%" (field "client_id" asked);
  check string "redirect_uri" "https://app.example.com/done?via=id&x=1" (field "redirect_uri" asked);
  check string "own parameter" "ann+1@example.com" (field "login_hint" asked)

let test_parameters () =
  let { asked; _ } = start google ~scopes:[ "calendar" ] ~parameters:[ "access_type", "offline" ] in
  check string "scopes" "openid email profile calendar" (field "scope" asked);
  check string "parameter" "offline" (field "access_type" asked);
  let refused parameters =
    match Oauth2.start google ~parameters with
    | exception Invalid_argument _ -> ()
    | (_ : Response.t) -> fail "a parameter is there twice"
  in
  refused [ "state", "mine" ];
  refused [ "prompt", "login"; "prompt", "consent" ]

(* A provider may refuse a login that asks for something it does not know. *)
let test_scopes () =
  let openid ?scopes () =
    Oauth2.openid ~name:"own" ~issuer:"https://id.example" ~authorize_url:"https://id.example/authorize"
      ~token_url:"https://id.example/token" ?scopes client
  in
  let scope provider = field "scope" (start provider).asked in
  check string "unless given" "openid email profile" (scope (openid ()));
  check string "these and no others" "openid account_email"
    (scope (openid ~scopes:[ "openid"; "account_email" ] ()));
  match openid ~scopes:[ "email" ] () with
  | exception Invalid_argument _ -> ()
  | (_ : Oauth2.provider) -> fail "a login without an id_token"

let test_presets () =
  let check_preset what provider (address, scope) =
    let started = start provider in
    check (pair string string) what (address, scope) (started.address, field "scope" started.asked)
  in
  check_preset "Microsoft" (Oauth2.microsoft ~tenant:"common" client)
    ("https://login.microsoftonline.com/common/oauth2/v2.0/authorize", "openid email profile");
  check_preset "GitHub" (Oauth2.github client)
    ("https://github.com/login/oauth/authorize", "read:user user:email");
  check_preset "Discord" (Oauth2.discord client)
    ("https://discord.com/api/oauth2/authorize", "identify email")

(* {1 Finishing} *)

let test_google () =
  let started = start google ~return_to:"/account?tab=1" in
  let http, requests = google_with started in
  let { result; answer; jar_afterwards } = come_back ~http started.jar (callback started) in
  let { Oauth2.identity; tokens; return_to } = expect_login result in
  check string "issuer" "https://accounts.google.com" identity.issuer;
  check string "subject" "1234" identity.subject;
  check bool "email" true (identity.email = Some { address = "ann@example.com"; verified = true });
  check (option string) "name" (Some "Ann") identity.name;
  check (option string) "picture" (Some "https://example.com/ann.png") identity.picture;
  check bool "all claims" true
    (Yojson.Safe.equal identity.claims (`Assoc (google_claims started)));
  check string "access token" "at-1" tokens.access_token;
  check (option string) "refresh token" None tokens.refresh_token;
  check (option string) "return_to" (Some "/account?tab=1") return_to;
  check string "the answer of the handler" "done" (Response.body_to_string answer);
  check bool "no cache keeps it" true (List.mem "no-store" (names "cache-control" answer));
  check int "the cookie is gone" 0 (List.length (Cookie_jar.headers jar_afterwards "/"));
  match requests () with
  | [ { Oauth2.meth = `POST; url; headers; body } ] ->
    check string "address" google_token_url url;
    check (option string) "content type" (Some "application/x-www-form-urlencoded")
      (List.assoc_opt "content-type" headers);
    let sent = fields body in
    let verifier = field "code_verifier" sent in
    check string "the verifier fits the challenge" (field "code_challenge" started.asked)
      (base64url Digestif.SHA256.(to_raw_string (digest_string verifier)));
    (* The code comes back in an address, which somebody may see. The verifier does not. *)
    check bool "no address has the verifier" false
      (List.exists (fun (_, value) -> String.equal value verifier) started.asked);
    check (list (pair string string)) "the rest"
      [
        "client_id", "client-1"; "client_secret", "s3cret"; "code", "code-1";
        "grant_type", "authorization_code"; "redirect_uri", redirect_uri;
      ]
      (List.sort compare (List.remove_assoc "code_verifier" sent))
  | requests -> failf "%d requests" (List.length requests)

(* The database does not know the user, for example. The provider does not take the code
   again, so the login has ended. *)
let test_exception () =
  let started = start google in
  let http, _ = google_with started in
  let handler req =
    Oauth2.finish ~clock:(at (float_of_int now)) ~http google req (fun _ -> failwith "no database")
  in
  let target = "/login/done?" ^ Kirin.Urlencoded.encode (callback started) in
  let resp = ref (Kirin.text "") in
  let log =
    logged (fun () ->
      resp :=
        Kirin.Server.answer handler
          (Kirin.Request.make `GET target ~headers:(Cookie_jar.headers started.jar "/")))
  in
  check int "the answer" 500 (Response.status_code !resp);
  check bool "the log says why" true (contains log "no database");
  check bool "no cache keeps it" true (List.mem "no-store" (names "cache-control" !resp));
  let jar = Cookie_jar.receive started.jar !resp in
  check int "the cookie is gone" 0 (List.length (Cookie_jar.headers jar "/"))

(* One login, one use. *)
let test_twice () =
  let started = start google in
  let http, _ = google_with started in
  let { result; jar_afterwards; _ } = come_back ~http started.jar (callback started) in
  ignore (expect_login result);
  let again = come_back ~http jar_afterwards (callback started) in
  check_error "the same address again" Oauth2.Not_started again.result

let test_callback () =
  let started = start google and other = start google in
  let state = field "state" started.asked in
  let check_callback what ?provider ?(jar = started.jar) ~keeps_cookie query wanted =
    let http, requests = google_with started in
    let { result; jar_afterwards; _ } = come_back ?provider ~http jar query in
    wanted what result;
    check int (what ^ ": the provider was not asked") 0 (List.length (requests ()));
    check bool (what ^ ": the cookie") keeps_cookie (jar_afterwards = jar)
  in
  let is wanted what = check_error what wanted in
  let good = callback started in
  (* An answer that is not for this browser does not end the login that it has started. *)
  let not_started = is Oauth2.Not_started in
  check_callback "no cookie" ~jar:new_browser ~keeps_cookie:true good not_started;
  check_callback "the login of somebody else" ~keeps_cookie:true (callback other) not_started;
  check_callback "no state" ~keeps_cookie:true [ "code", "code-1" ] not_started;
  check_callback "an empty state" ~keeps_cookie:true [ "code", "code-1"; "state", "" ] not_started;
  check_callback "the login at another provider" ~provider:(Oauth2.github client) ~keeps_cookie:true good
    not_started;
  check_callback "cancelled" ~keeps_cookie:false [ "error", "access_denied"; "state", state ]
    (is Oauth2.Denied);
  check_callback "another error" ~keeps_cookie:false
    [ "error", "server_error"; "error_description", "Try later"; "state", state ]
    (is (Oauth2.Refused { code = "server_error"; description = Some "Try later" }));
  check_callback "an error for somebody else" ~keeps_cookie:true
    [ "error", "access_denied"; "state", "x" ] not_started;
  check_callback "no code" ~keeps_cookie:false [ "state", state ] check_bad_answer;
  (* RFC 9207 *)
  check_callback "another provider answers" ~keeps_cookie:false
    (("iss", "https://evil.example") :: good) check_bad_answer;
  let http, _ = google_with started in
  let named = come_back ~http started.jar (("iss", "https://accounts.google.com") :: good) in
  check string "the provider names itself" "1234" (expect_login named.result).identity.subject

let test_id_token () =
  let finish_with ?without ?changes () =
    let started = start google in
    let http, _ = google_with ?without ?changes started in
    finish ~http started
  in
  let two_applications = `List [ `String "client-1"; `String "client-2" ] in
  List.iter
    (fun (what, changes, wanted) ->
      check_error what (Oauth2.Bad_id_token wanted) (finish_with ~changes ()))
    [
      "another issuer", [ "iss", `String "https://evil.example" ], Jwt.Wrong_issuer;
      "for another application", [ "aud", `String "client-2" ], Jwt.Wrong_audience;
      "for others as well", [ "aud", two_applications ], Jwt.Wrong_audience;
      "issued to another application", [ "azp", `String "client-2" ], Jwt.Wrong_audience;
      "issued to nobody", [ "azp", `Null ], Jwt.Wrong_audience;
      "too old", [ "exp", `Int (now - 60) ], Jwt.Expired;
      "a claim twice", [ "sub", `String "1"; "sub", `String "2" ], Jwt.Repeated "sub";
    ];
  ignore (expect_login (finish_with ~changes:[ "aud", `List [ `String "client-1" ] ] ()));
  ignore (expect_login (finish_with ~changes:[ "azp", `String "client-1" ] ()));
  check_error "no expiry" (Oauth2.Bad_id_token Jwt.No_expiry) (finish_with ~without:[ "exp" ] ());
  check_bad_answer "of another login" (finish_with ~changes:[ "nonce", `String "x" ] ());
  check_bad_answer "without nonce" (finish_with ~without:[ "nonce" ] ());
  check_bad_answer "without a user" (finish_with ~without:[ "sub" ] ());
  let started = start google in
  let with_answer more =
    let http, _ = provider_with [ google_token_url, json (bearer_tokens more) ] in
    finish ~http started
  in
  check_bad_answer "no id_token" (with_answer []);
  check_error "no token at all" (Oauth2.Bad_id_token Jwt.Malformed) (with_answer [ "id_token", `String "x" ])

(* The document of Google has two forms. One user is one user, whichever comes. *)
(* Without a clock of its own. The token of Google is good for an hour, and a minute more. *)
let test_clock_of_the_server () =
  let started = start google in
  let http, _ = google_with started in
  let finish_at seconds =
    in_server (at (float_of_int seconds)) (fun () ->
      (come_back ~clock:None ~http started.jar (callback started)).result)
  in
  let (_ : Oauth2.login) = expect_login (finish_at (now + 3659)) in
  check_error "too late" (Oauth2.Bad_id_token Jwt.Expired) (finish_at (now + 3660))

let test_google_issuer () =
  let started = start google in
  let http, _ = google_with started ~changes:[ "iss", `String "accounts.google.com" ] in
  let { Oauth2.identity; _ } = expect_login (finish ~http started) in
  check string "without the scheme" "https://accounts.google.com" identity.issuer

(* An address that nobody has checked can be that of somebody else. *)
let test_verified () =
  let verified ?without ?changes () =
    let started = start google in
    let http, _ = google_with ?without ?changes started in
    Option.map (fun email -> email.Oauth2.verified) (expect_login (finish ~http started)).identity.email
  in
  let check_verified = check (option bool) in
  check_verified "yes" (Some true) (verified ());
  check_verified "no" (Some false) (verified ~changes:[ "email_verified", `Bool false ] ());
  check_verified "not said" (Some false) (verified ~without:[ "email_verified" ] ());
  check_verified "yes, in a text" (Some true)
    (verified ~changes:[ "email_verified", `String "true" ] ());
  check_verified "no, in a text" (Some false)
    (verified ~changes:[ "email_verified", `String "false" ] ());
  check_verified "a number" (Some false) (verified ~changes:[ "email_verified", `Int 1 ] ());
  check_verified "no address" None (verified ~without:[ "email" ] ())

(* {1 Other providers} *)

(* A login of the user "7" at a provider whose id_token has [token] as well. If there is
   [info], the provider has a userinfo endpoint, which answers with it. *)
let finish_openid ?trusted_audiences ?(changes = []) ~token ?info () =
  let token_url = "https://id.example/token" and userinfo_url = "https://id.example/me" in
  let provider =
    Oauth2.openid ~name:"own" ~issuer:"https://id.example" ~authorize_url:"https://id.example/authorize"
      ~token_url
      ?userinfo_url:(Option.map (fun _ -> userinfo_url) info)
      ?trusted_audiences { client with id = "a:b c"; secret = "p&s=é" }
  in
  let started = start provider in
  let claims =
    [
      "iss", `String "https://id.example"; "aud", `String "a:b c"; "sub", `String "7";
      "exp", `Int (now + 60); "nonce", `String (field "nonce" started.asked);
    ]
    |> List.filter (fun (name, _) -> not (List.mem_assoc name changes))
  in
  let http, requests =
    provider_with
      ((token_url, json (bearer_tokens [ "id_token", `String (id_token (changes @ claims @ token)) ]))
       :: List.map (fun info -> userinfo_url, json (`Assoc info)) (Option.to_list info))
  in
  let result = finish ~provider ~http started in
  result, requests ()

let test_openid () =
  let finish_with info = finish_openid ~token:[ "name", `String "of the token" ] ~info () in
  let info = [ "sub", `String "7"; "email", `String "ann@example.com"; "name", `String "of the page" ] in
  let result, requests = finish_with info in
  let { Oauth2.identity; _ } = expect_login result in
  check bool "email" true (identity.email = Some { address = "ann@example.com"; verified = false });
  check (option string) "the token counts more" (Some "of the token") identity.name;
  (match requests with
   | [ to_token; to_userinfo ] ->
     (* RFC 6749 section 2.3.1: "a:b c" and "p&s=é", form-encoded. *)
     check (option string) "the secret in the header"
       (Some ("Basic " ^ Base64.encode_string "a%3Ab+c:p%26s%3D%C3%A9"))
       (List.assoc_opt "authorization" to_token.headers);
     check bool "and not in the body" false (List.mem_assoc "client_secret" (fields to_token.body));
     check bool "GET" true (to_userinfo.meth = `GET);
     check (option string) "the access token" (Some "Bearer at-1")
       (List.assoc_opt "authorization" to_userinfo.headers)
   | requests -> failf "%d requests" (List.length requests));
  check_bad_answer "another user" (fst (finish_with [ "sub", `String "8" ]));
  check_bad_answer "no user" (fst (finish_with [ "email", `String "ann@example.com" ]))

(* Without a userinfo endpoint, only the token says who it is. *)
let test_token_alone () =
  let token =
    [ "name", `String "Ann"; "email", `String "ann@example.com"; "email_verified", `Bool true ]
  in
  let result, requests = finish_openid ~token () in
  let { Oauth2.identity; _ } = expect_login result in
  check string "the user" "7" identity.subject;
  check (option string) "the name" (Some "Ann") identity.name;
  check bool "the address" true
    (identity.email = Some { address = "ann@example.com"; verified = true });
  check int "requests" 1 (List.length requests)

(* An address can be in the id_token, in the answer of the userinfo endpoint, or in both, and
   so can [email_verified]. It is about the address next to it, and about no other one. *)
let test_two_sources () =
  let ann = "email", `String "ann@example.com" and bob = "email", `String "bob@example.com" in
  let verified = "email_verified", `Bool true and unverified = "email_verified", `Bool false in
  let email_of (token, info) =
    let login = expect_login (fst (finish_openid ~token ~info:(("sub", `String "7") :: info) ())) in
    match login.Oauth2.identity.email with
    | Some { address; verified } -> address ^ if verified then ", verified" else ""
    | None -> "none"
  in
  let cases =
    [
      "none", ([], []);
      "ann@example.com, verified", ([ ann; verified ], []);
      "bob@example.com, verified", ([], [ bob; verified ]);
      "ann@example.com, verified", ([ ann; verified ], [ bob; unverified ]);
      "ann@example.com", ([ ann ], [ bob; verified ]);
      "ann@example.com", ([ ann ], [ verified ]);
      "bob@example.com", ([ verified ], [ bob ]);
      "bob@example.com", ([ verified ], [ bob; unverified ]);
      (* As Kakao does it. *)
      "ann@example.com, verified", ([ ann ], [ ann; verified ]);
    ]
  in
  check (list string) "the addresses" (List.map fst cases)
    (List.map (fun (_, sources) -> email_of sources) cases)

let test_microsoft () =
  let provider = Oauth2.microsoft ~tenant:"common" client in
  let finish_with issuer =
    let started = start provider in
    let claims =
      google_claims started ~changes:[ "iss", `String issuer; "tid", `String "dir-1" ]
    in
    let http, _ =
      provider_with
        [ "https://login.microsoftonline.com/common/oauth2/v2.0/token",
          json (bearer_tokens [ "id_token", `String (id_token claims) ]) ]
    in
    finish ~provider ~http started
  in
  let { Oauth2.identity; _ } =
    expect_login (finish_with "https://login.microsoftonline.com/dir-1/v2.0")
  in
  check string "the directory of the user" "https://login.microsoftonline.com/dir-1/v2.0" identity.issuer;
  (* The token says that it is verified, but any directory can say that. *)
  check bool "email" true (identity.email = Some { address = "ann@example.com"; verified = false });
  check_error "another directory" (Oauth2.Bad_id_token Jwt.Wrong_issuer)
    (finish_with "https://login.microsoftonline.com/dir-2/v2.0")

let github_token_url = "https://github.com/login/oauth/access_token"

(* ZITADEL names all clients of a project in the token, and the project. *)
let test_audiences () =
  let finish_with ?trusted_audiences audiences =
    let changes = [ "aud", `List (List.map (fun audience -> `String audience) audiences) ] in
    fst (finish_openid ?trusted_audiences ~changes ~token:[] ~info:[ "sub", `String "7" ] ())
  in
  let trusted_audiences = [ "project-1"; "client-2" ] in
  let check_refused what = check_error what (Oauth2.Bad_id_token Jwt.Wrong_audience) in
  ignore (expect_login (finish_with ~trusted_audiences [ "client-2"; "a:b c"; "project-1" ]));
  ignore (expect_login (finish_with ~trusted_audiences [ "a:b c" ]));
  check_refused "nobody else is trusted" (finish_with [ "a:b c"; "project-1" ]);
  check_refused "one that is not named" (finish_with ~trusted_audiences [ "a:b c"; "project-2" ]);
  check_refused "only for others" (finish_with ~trusted_audiences [ "project-1"; "client-2" ]);
  check_refused "for nobody" (finish_with ~trusted_audiences [])

(* Only Google has a second form. *)
let test_issuer () =
  check_error "without the scheme" (Oauth2.Bad_id_token Jwt.Wrong_issuer)
    (fst (finish_openid ~changes:[ "iss", `String "id.example" ] ~token:[] ~info:[] ()))

(* What comes of a login when GitHub answers the question for addresses with [emails]. *)
let finish_github ?(name = `Null) emails =
  let provider = Oauth2.github client in
  let started = start provider in
  let user =
    `Assoc [ "id", `Int 583231; "login", `String "octocat"; "name", name; "avatar_url", `Null;
             "email", `String "public@example.com" ]
  in
  let http, requests =
    provider_with
      [
        github_token_url, json (bearer_tokens [ "scope", `String "read:user" ]);
        "https://api.github.com/user", json user;
        "https://api.github.com/user/emails?per_page=100", emails;
      ]
  in
  let result = finish ~provider ~http started in
  result, requests ()

let test_github () =
  let finish_with ?name emails =
    let result, requests = finish_github ?name (json (`List emails)) in
    expect_login result, requests
  in
  let email address ~primary ~verified =
    `Assoc [ "email", `String address; "primary", `Bool primary; "verified", `Bool verified;
             "visibility", `Null ]
  in
  let login, requests =
    finish_with
      [ email "old@example.com" ~primary:false ~verified:true;
        email "ann@example.com" ~primary:true ~verified:false ]
  in
  let { Oauth2.identity; tokens; _ } = login in
  check string "subject" "583231" identity.subject;
  check (option string) "name" (Some "octocat") identity.name;
  check bool "the primary address" true
    (identity.email = Some { address = "ann@example.com"; verified = false });
  check (option string) "what was allowed" (Some "read:user") tokens.scope;
  List.iter
    (fun ({ headers; _ } : Oauth2.request) ->
      check (option string) "it wants JSON" (Some "application/json") (List.assoc_opt "accept" headers))
    requests;
  List.iter
    (fun ({ headers; _ } : Oauth2.request) ->
      check bool "GitHub wants to know which program asks" true (List.mem_assoc "user-agent" headers))
    (List.tl requests);
  let { Oauth2.identity; _ }, _ = finish_with ~name:(`String "Ann") [] in
  check (option string) "a name" (Some "Ann") identity.name;
  check bool "no address" true (identity.email = None)

(* A GitHub App without the permission, or a user who has not agreed to it. *)
let test_github_without_addresses () =
  let refusal = `Assoc [ "message", `String "Resource not accessible by integration" ] in
  let finish_with status = fst (finish_github (json ~status refusal)) in
  List.iter
    (fun status ->
      let { Oauth2.identity; _ } = expect_login (finish_with status) in
      check string (Printf.sprintf "%d: the user" status) "583231" identity.subject;
      check bool (Printf.sprintf "%d: no address" status) true (identity.email = None))
    [ 403; 404 ];
  check_bad_answer "not signed in" (finish_with 401);
  check_bad_answer "GitHub is down" (finish_with 500);
  check_bad_answer "no list" (finish_with 200)

let test_discord () =
  let provider = Oauth2.discord client in
  let started = start provider in
  let user =
    `Assoc
      [ "id", `String "80351110224678912"; "username", `String "nelly"; "global_name", `Null;
        "avatar", `String "8342729096ea3675442027381ff50dfe"; "verified", `Bool true;
        "email", `String "nelly@example.com" ]
  in
  let http, _ =
    provider_with
      [ "https://discord.com/api/oauth2/token", json (bearer_tokens [ "expires_in", `Int 604800 ]);
        "https://discord.com/api/users/@me", json user ]
  in
  let { Oauth2.identity; tokens; _ } = expect_login (finish ~provider ~http started) in
  check string "subject" "80351110224678912" identity.subject;
  check (option string) "name" (Some "nelly") identity.name;
  check bool "email" true (identity.email = Some { address = "nelly@example.com"; verified = true });
  check (option string) "picture"
    (Some "https://cdn.discordapp.com/avatars/80351110224678912/8342729096ea3675442027381ff50dfe.png")
    identity.picture;
  check (option int) "expires_in" (Some 604800) tokens.expires_in

(* The provider of the documentation. *)
let own_user =
  Kirin.Schema.(
    obj
      (let+ subject = field "id" (string ())
       and+ address = field "mail" (string ()) in
       fun claims ->
         { Oauth2.issuer = "https://own.example"; subject; name = None; picture = None; claims;
           email = Some { address; verified = false } }))

let own =
  Oauth2.custom ~name:"own" ~authorize_url:"https://own.example/authorize"
    ~token_url:"https://own.example/token" ~scopes:[] ~user_url:"https://own.example/me"
    (fun json -> Kirin.Schema.decode own_user json |> Result.map (fun identity -> identity json))
    client

let test_custom () =
  let started = start own in
  check bool "no scope" false (List.mem_assoc "scope" started.asked);
  let finish_with user =
    let http, _ =
      provider_with
        [ "https://own.example/token",
          json (bearer_tokens [ "expires_in", `String "3600"; "refresh_token", `Null ]);
          "https://own.example/me", json user ]
    in
    finish ~provider:own ~http started
  in
  let { Oauth2.identity; tokens; _ } =
    expect_login (finish_with (`Assoc [ "id", `String "7"; "mail", `String "ann@example.com" ]))
  in
  check string "subject" "7" identity.subject;
  check (option int) "a number in a text" (Some 3600) tokens.expires_in;
  check_bad_answer "no user" (finish_with (`Assoc []))

(* {1 What can go wrong} *)

let test_answers () =
  let started = start google in
  let finish_with answer =
    let http, _ = provider_with [ google_token_url, answer ] in
    finish ~http started
  in
  let refusal =
    `Assoc [ "error", `String "invalid_grant"; "error_description", `String "Bad Request" ]
  in
  let refused = Oauth2.Refused { code = "invalid_grant"; description = Some "Bad Request" } in
  check_error "nobody answers" (Oauth2.Unreachable "timeout") (finish_with (fun _ -> Error "timeout"));
  check_error "refused" refused (finish_with (json ~status:400 refusal));
  check_error "refused with 200, as GitHub does" refused (finish_with (json refusal));
  check_error "refused without a reason" (Oauth2.Refused { code = "invalid_client"; description = None })
    (finish_with (json ~status:401 (`Assoc [ "error", `String "invalid_client"; "error_description", `Null ])));
  List.iter
    (fun (what, answer) -> check_bad_answer what (finish_with answer))
    [
      "a page", (fun _ -> Ok (200, "<html>"));
      "a page with an error", (fun _ -> Ok (502, "<html>Bad Gateway"));
      "an error of another form", json ~status:500 (`Assoc [ "message", `String "oops" ]);
      "tokens with a status of an error", json ~status:500 (bearer_tokens []);
      "no token", json (`Assoc [ "token_type", `String "Bearer" ]);
      "an empty token", json (`Assoc [ "access_token", `String ""; "token_type", `String "Bearer" ]);
      "another type of token", json (`Assoc [ "access_token", `String "a"; "token_type", `String "mac" ]);
      "no type", json (`Assoc [ "access_token", `String "a" ]);
    ]

(* What goes to a log contains no token. *)
let test_messages () =
  let started = start google in
  let http, _ =
    provider_with
      [ google_token_url,
        json (`Assoc [ "access_token", `String "secret-token"; "token_type", `String "mac" ]) ]
  in
  match finish ~http started with
  | Ok _ -> fail "a token of an unknown type"
  | Error error ->
    let message = Oauth2.error_message error in
    check bool "which address" true (contains message google_token_url);
    check bool "which field" true (contains message "token_type");
    check bool "no token" false (contains message "secret-token")

(* The text of a refusal comes from the address that the browser has opened. *)
let test_one_line () =
  let refused = Oauth2.Refused { code = "a\r\nb"; description = Some "\"가\"\nd" } in
  check string "no line break" "the provider refused: a  b: \"가\" d"
    (Oauth2.error_message refused);
  check_messages
    (List.map Oauth2.error_message
       Oauth2.
         [ Denied; Not_started; refused; Unreachable "a\nb"; Bad_answer "b\na";
           Bad_id_token (Jwt.Repeated "a\nb") ])

(* {1 The page after the login} *)

let test_return_to () =
  let check_page what wanted return_to =
    let started = start google ?return_to in
    let http, _ = google_with started in
    let login = expect_login (finish ~http started) in
    check (option string) what wanted login.return_to
  in
  check_page "none" None None;
  check_page "a page" (Some "/a?b=1;c=%20&d=/e") (Some "/a?b=1;c=%20&d=/e");
  check_page "in Korean" (Some "/가") (Some "/가");
  check_page "another site" None (Some "https://evil.example/");
  check_page "another site, without a scheme" None (Some "//evil.example/");
  check_page "with a backslash" None (Some "/\\evil.example");
  check_page "with a tab" None (Some "/\t/evil.example");
  let long = "/" ^ String.make 2047 'a' in
  check_page "a long one" (Some long) (Some long);
  check_page "too long" None (Some (long ^ "a"));
  (* A cookie takes three bytes for each byte of these. *)
  let syllables = "/" ^ String.concat "" (List.init 600 (fun _ -> "가")) in
  check_page "600 syllables" (Some syllables) (Some syllables)

(* The page was in the browser meanwhile. *)
let test_changed_page () =
  let started = start google ~return_to:"/a" in
  let http, _ = google_with started in
  let return_to page =
    let change (cookie : Cookie_jar.stored) =
      { cookie with value = List.hd (String.split_on_char '.' cookie.value) ^ "." ^ page }
    in
    let jar = { started.jar with Cookie_jar.stored = List.map change started.jar.stored } in
    (expect_login (come_back ~http jar (callback started)).result).return_to
  in
  check (option string) "a page of this site" (Some "/b") (return_to (base64url "/b"));
  check (option string) "another site" None (return_to (base64url "https://evil.example/"));
  check (option string) "not in base64url" None (return_to "/b")

(* Without HTTPS a browser drops a cookie that is [Secure]. *)
let test_development () =
  let provider = Oauth2.google { client with redirect_uri = "http://localhost:8000/done" } in
  let resp = Oauth2.start provider in
  let jar = Cookie_jar.receive (Cookie_jar.empty ~https:false) resp in
  check bool "the browser has it" true
    (match Cookie_jar.headers jar "/" with
     | [ (_, cookie) ] -> String.starts_with ~prefix:"oauth-google=" cookie
     | _ -> false)

(* {1 Refreshing} *)

let test_refresh () =
  let refresh answer =
    let http, requests = provider_with [ google_token_url, answer ] in
    let result = Oauth2.refresh ~http google "rt-1" in
    result, requests ()
  in
  let refresh_token result =
    match result with
    | Ok { Oauth2.refresh_token; _ } -> refresh_token
    | Error error -> fail (Oauth2.error_message error)
  in
  let result, requests = refresh (json (bearer_tokens [ "refresh_token", `String "rt-2" ])) in
  check (option string) "a new one" (Some "rt-2") (refresh_token result);
  (match requests with
   | [ { Oauth2.body; _ } ] ->
     check (list (pair string string)) "the request"
       [
         "client_id", "client-1"; "client_secret", "s3cret"; "grant_type", "refresh_token";
         "refresh_token", "rt-1";
       ]
       (List.sort compare (fields body))
   | requests -> failf "%d requests" (List.length requests));
  let result, _ = refresh (json (bearer_tokens [])) in
  check (option string) "the old one is still valid" (Some "rt-1") (refresh_token result);
  let result, _ = refresh (json ~status:400 (`Assoc [ "error", `String "invalid_grant" ])) in
  match result with
  | Error (Oauth2.Refused { code = "invalid_grant"; description = None }) -> ()
  | Error error -> fail (Oauth2.error_message error)
  | Ok _ -> fail "new tokens for one that has ended"

(* {1 With a session} *)

module Session = Kirin_auth.Session

type user = { user_id : string }

(* The routes are those of the documentation. *)
let test_routes () =
  let clock = at (float_of_int now) in
  let logins =
    Session.create ~clock
      ~store:(Kirin_auth.Session_store.memory ())
      ~idle:600 ~lifetime:3600
      ~to_json:(fun { user_id } -> `Assoc [ "user_id", `String user_id ])
      Kirin.Schema.(
        obj
          (let+ user_id = field "user_id" (string ()) in
           { user_id }))
      "login"
  in
  let find_or_add_user identity = identity.Oauth2.issuer ^ " " ^ identity.subject in
  let log_in req = Oauth2.start ?return_to:(Kirin.query "next" req) google in
  let logged_in ~http req =
    Oauth2.finish ~clock ~http google req (function
      | Ok { identity; return_to; tokens = _ } ->
        Kirin.redirect (Option.value return_to ~default:"/")
        |> Session.start logins req { user_id = find_or_add_user identity }
      | Error (Denied | Not_started) -> Kirin.redirect "/login"
      | Error error ->
        Kirin.Logger.error "Login with Google: %s" (Oauth2.error_message error);
        Kirin.problem `Bad_gateway ~detail:"Google does not answer. Please try again later.")
  in
  let site ~http =
    Kirin.router
      [
        Kirin.get "/login/google" log_in;
        Kirin.get "/login/done" (logged_in ~http);
        Kirin.get "/account"
          (Kirin_auth.Auth.require (Session.check logins) (fun { user_id } _req -> Kirin.text user_id));
      ]
  in
  let get ?(http = fun _ -> Error "timeout") jar target =
    let resp = site ~http (Kirin.Request.make `GET target ~headers:(Cookie_jar.headers jar target)) in
    resp, Cookie_jar.receive jar resp
  in
  let begin_login () = read_start (fst (get new_browser "/login/google?next=/account")) in
  let started = begin_login () in
  let callback started = "/login/done?" ^ Kirin.Urlencoded.encode (callback started) in
  let http, _ = google_with started in
  let resp, jar = get ~http started.jar (callback started) in
  check (option string) "back to the page" (Some "/account") (Response.header "location" resp);
  check (list string) "the cookies" [ "__Host-session" ]
    (List.map (fun (cookie : Cookie_jar.stored) -> cookie.name) jar.stored);
  check string "logged in" "https://accounts.google.com 1234"
    (Response.body_to_string (fst (get jar "/account")));
  let resp, _ = get jar (callback started) in
  check (option string) "the same address again" (Some "/login") (Response.header "location" resp);
  let started = begin_login () in
  let log =
    logged (fun () ->
      let resp, jar = get started.jar (callback started) in
      check int "Google is down" 502 (Response.status_code resp);
      check int "nobody has logged in" 401 (Response.status_code (fst (get jar "/account"))))
  in
  check bool "the log says why" true (contains log "timeout")

let () =
  run "Kirin_oauth.Oauth2"
    [
      ( "start",
        [
          test_case "Google" `Quick test_start;
          test_case "encoding" `Quick test_encoding;
          test_case "parameters" `Quick test_parameters;
          test_case "scopes" `Quick test_scopes;
          test_case "the other providers" `Quick test_presets;
        ] );
      ( "finish",
        [
          test_case "Google" `Quick test_google;
          test_case "an exception" `Quick test_exception;
          test_case "twice" `Quick test_twice;
          test_case "callback" `Quick test_callback;
          test_case "id_token" `Quick test_id_token;
          test_case "the clock of the server" `Quick test_clock_of_the_server;
          test_case "the issuer of Google" `Quick test_google_issuer;
          test_case "verified addresses" `Quick test_verified;
        ] );
      ( "providers",
        [
          test_case "OpenID Connect" `Quick test_openid;
          test_case "the token alone" `Quick test_token_alone;
          test_case "an address from two sources" `Quick test_two_sources;
          test_case "other audiences" `Quick test_audiences;
          test_case "the issuer" `Quick test_issuer;
          test_case "Microsoft" `Quick test_microsoft;
          test_case "GitHub" `Quick test_github;
          test_case "GitHub without addresses" `Quick test_github_without_addresses;
          test_case "Discord" `Quick test_discord;
          test_case "custom" `Quick test_custom;
        ] );
      ( "answers",
        [ test_case "wrong" `Quick test_answers;
          test_case "messages" `Quick test_messages;
          test_case "one line" `Quick test_one_line ] );
      ( "after it",
        [
          test_case "return_to" `Quick test_return_to;
          test_case "a changed page" `Quick test_changed_page;
          test_case "development" `Quick test_development;
          test_case "refresh" `Quick test_refresh;
        ] );
      "with a session", [ test_case "the routes" `Quick test_routes ];
    ]
