(* Which requests a server for MCP answers, from whom, and in which revision. *)

module Schema = Kirin.Schema
open Mcp_client

let greet =
  Mcp.tool "greet" ~description:"Says hello" Schema.(field "name" (string ())) (fun _ name ->
    Ok [ Mcp.text ("Hello " ^ name) ])

let readme =
  Mcp.resource ~name:"readme" ~mime:"text/markdown" "docs://readme" (fun _ -> Some (Mcp.document "# Kirin"))

let review = Mcp.prompt "review" (Schema.return ()) (fun _ () -> [])

(* -- messages --------------------------------------------------------------- *)

let ids () =
  let handler = on [ greet ] in
  List.iter
    (fun id ->
      let answer = body (ask handler ~id "tools/list" []) in
      Alcotest.check M.json "it comes back as it was" id (at "id" answer))
    [ `Int 0; `Int (-5); `String ""; `String "넷"; `Intlit "123456789012345678901234567890" ];
  let check name ?id ~code body =
    check_error name ?id ~status:400 ~code (send handler ~headers:(M.headers "tools/list" []) ~body)
  in
  let with_id id = Printf.sprintf {|{"jsonrpc":"2.0","id":%s,"method":"tools/list","params":{}}|} id in
  List.iter (fun id -> check ("the id " ^ id) ~code:(-32600) (with_id id)) [ "null"; "1.5"; "true"; "[1]"; "{}" ];
  check "no message" ~code:(-32700) "";
  check "no JSON" ~code:(-32700) {|{"jsonrpc":"2.0","id":1,|};
  check "a number" ~code:(-32600) "1";
  check "many messages" ~code:(-32600) ("[" ^ with_id "1" ^ "]");
  check "no method" ~code:(-32600) {|{"jsonrpc":"2.0","id":1}|};
  check "nothing" ~code:(-32600) "{}";
  check "an answer" ~code:(-32600) {|{"jsonrpc":"2.0","id":1,"result":{}}|};
  check "another method" ~id:(`Int 1) ~code:(-32600) {|{"jsonrpc":"2.0","id":1,"method":7}|};
  check "another version" ~id:(`Int 1) ~code:(-32600) {|{"jsonrpc":"1.0","id":1,"method":"tools/list"}|};
  check "no version" ~id:(`Int 1) ~code:(-32600) {|{"id":1,"method":"tools/list"}|};
  check "parameters in a list" ~id:(`Int 1) ~code:(-32600)
    {|{"jsonrpc":"2.0","id":1,"method":"tools/list","params":[1]}|}

(* Whatever is wrong with a request, the tool has not run. *)
let before_a_call () =
  let runs = ref 0 in
  let tool =
    Mcp.tool "run" ~description:"" (Schema.return ()) (fun _ () ->
      incr runs;
      Ok [])
  in
  let handler = on [ tool ] in
  let meth = "tools/call" in
  let params = M.call "run" [] in
  let good = M.headers meth params in
  let body ?(meta = M.meta ()) () = M.message ~id:(`Int 1) meth (params @ [ meta ]) in
  let without name = List.filter (fun (other, _) -> other <> name) good in
  let replaced name value = (name, value) :: without name in
  let check name ?id ~status ~code ?(headers = good) ?(body = body ()) () =
    check_error name ?id ~status ~code (send handler ~headers ~body)
  in
  let id = `Int 1 in
  check "a page of another site" ~status:403 ~code:(-32600)
    ~headers:(("Origin", "https://evil.example") :: good) ();
  List.iter
    (fun media_type ->
      check media_type ~status:415 ~code:(-32600) ~headers:(replaced "Content-Type" media_type) ())
    [ "text/plain"; "application/x-www-form-urlencoded"; "application/jsonp"; "" ];
  check "no media type" ~status:415 ~code:(-32600) ~headers:(without "Content-Type") ();
  let mismatch name headers = check name ~id ~status:400 ~code:(-32020) ~headers () in
  mismatch "no version in the headers" (without "MCP-Protocol-Version");
  mismatch "another version there" (replaced "MCP-Protocol-Version" "2025-11-25");
  mismatch "no method in the headers" (without "Mcp-Method");
  mismatch "another method there" (replaced "Mcp-Method" "tools/list");
  mismatch "in other letters" (replaced "Mcp-Method" "Tools/Call");
  mismatch "two methods there" (("Mcp-Method", meth) :: good);
  mismatch "no name in the headers" (without "Mcp-Name");
  mismatch "another name there" (replaced "Mcp-Name" "walk");
  mismatch "another name in Base64" (replaced "Mcp-Name" "=?base64?d2Fsaw==?=");
  mismatch "no Base64" (replaced "Mcp-Name" "=?base64?run?=");
  let meta members = ("_meta", `Assoc members) in
  let version = (M.key "protocolVersion", `String M.modern) in
  let invalid name members = check name ~id ~status:400 ~code:(-32602) ~body:(body ~meta:(meta members) ()) () in
  invalid "nothing in _meta" [];
  invalid "no capabilities" [ version ];
  invalid "other capabilities" [ version; (M.key "clientCapabilities", `List []) ];
  invalid "a number as the version" [ (M.key "protocolVersion", `Int 1) ];
  check "no _meta" ~id ~status:400 ~code:(-32602) ~body:(M.message ~id meth params) ();
  Alcotest.(check int) "the tool has not run" 0 !runs;
  let good_ones =
    [ ("as it should be", good);
      ("with a charset", replaced "Content-Type" "application/json; charset=utf-8");
      ("in other letters", replaced "Content-Type" "Application/JSON");
      ("with space around it", replaced "Mcp-Name" "  run ");
      ("in Base64", replaced "Mcp-Name" "=?base64?cnVu?=") ]
  in
  List.iter
    (fun (name, headers) ->
      Alcotest.(check int) name 200 (Response.status_code (send handler ~headers ~body:(body ()))))
    good_ones;
  Alcotest.(check int) "now it has" (List.length good_ones) !runs

let other_versions () =
  let handler = on [ greet ] in
  let check version =
    let response =
      send handler
        ~headers:(M.headers ~version "tools/list" [])
        ~body:(M.message ~id:(`Int 1) "tools/list" [ M.meta ~version () ])
    in
    check_error version ~id:(`Int 1) ~status:400 ~code:(-32022) response;
    Alcotest.check M.json version
      (`Assoc [ ("supported", `List [ `String "2026-07-28" ]); ("requested", `String version) ])
      (at "error.data" (body response))
  in
  List.iter check [ "2027-01-01"; "2025-11-25"; "" ]

let unknown_methods () =
  let handler = on [ greet; readme; review ] in
  List.iter
    (fun meth -> check_error meth ~id:(`Int 1) ~status:404 ~code:(-32601) (ask handler meth []))
    [ "initialize"; "ping"; "logging/setLevel"; "resources/subscribe"; "subscriptions/listen"; "tasks/get";
      "tools"; "" ];
  let notification headers = send handler ~headers ~body:(M.message "notifications/something" [ M.meta () ]) in
  let check name response =
    Alcotest.(check (pair int string)) name (202, "")
      (Response.status_code response, Response.body_to_string response)
  in
  check "a notification has no answer" (notification (M.headers "notifications/something" []));
  check "whatever its headers are" (notification [ M.content_type ])

(* -- the older revisions ---------------------------------------------------- *)

(* A call that can be cancelled needs an event loop. *)
let in_a_loop fn () = Eio_mock.Backend.run fn

let start ?version ?(headers = []) handler =
  send handler ~headers:(M.content_type :: headers) ~body:(M.initialize ?version ())

let session_of response =
  match Response.header "mcp-session-id" response with
  | Some session -> session
  | None -> Alcotest.failf "no session: %s" (Response.body_to_string response)

let ask_in ?(headers = []) ?(id = `Int 1) session handler meth params =
  send handler ~headers:(M.session_headers session @ headers) ~body:(M.message ~id meth params)

let handshake () =
  let server = Mcp.server ~name:"shop" ~version:"3" ~instructions:"Be nice" [ greet ] in
  let handler = Kirin.router (Mcp.routes server ~access:Mcp.anyone) in
  let response = start handler in
  check_json "what a client gets to know"
    {|{ "protocolVersion": "2025-11-25", "capabilities": { "tools": {} },
        "serverInfo": { "name": "shop", "version": "3" }, "instructions": "Be nice" }|}
    (result "initialize" response);
  let version_for version = at "protocolVersion" (result version (start ~version handler)) in
  List.iter
    (fun (wanted, expected) -> Alcotest.check M.json wanted (`String expected) (version_for wanted))
    [ ("2025-11-25", "2025-11-25"); ("2025-06-18", "2025-06-18"); ("2025-03-26", "2025-11-25");
      ("2024-11-05", "2025-11-25"); ("2026-07-28", "2025-11-25"); ("", "2025-11-25") ];
  let without_a_version =
    send handler ~headers:[ M.content_type ] ~body:(M.message ~id:(`Int 0) "initialize" [])
  in
  check_error "no version" ~id:(`Int 0) ~status:200 ~code:(-32602) without_a_version;
  Alcotest.(check (option string)) "and no session" None (Response.header "mcp-session-id" without_a_version)

let in_a_session () =
  let handler = on [ greet; readme; review ] in
  let session = session_of (start handler) in
  let ask = ask_in session handler in
  let accepted =
    send handler ~headers:(M.session_headers session) ~body:(M.message "notifications/initialized" [])
  in
  Alcotest.(check (pair int string)) "the client is ready" (202, "")
    (Response.status_code accepted, Response.body_to_string accepted);
  check_json "ping" "{}" (result "ping" (ask "ping" []));
  (match result "tools/list" (ask "tools/list" []) with
   | `Assoc members -> Alcotest.(check (list string)) "nothing of 2026" [ "tools" ] (List.map fst members)
   | _ -> Alcotest.fail "no list");
  check_json "a call"
    {|{ "content": [ { "type": "text", "text": "Hello Ada" } ] }|}
    (result "a call" (ask "tools/call" (M.call "greet" [ ("name", `String "Ada") ])));
  check_json "a resource"
    {|{ "contents": [ { "uri": "docs://readme", "mimeType": "text/markdown", "text": "# Kirin" } ] }|}
    (result "a resource" (ask "resources/read" [ ("uri", `String "docs://readme") ]));
  check_error "no such resource" ~id:(`Int 1) ~status:200 ~code:(-32002)
    (ask "resources/read" [ ("uri", `String "docs://nothing") ]);
  List.iter
    (fun meth -> check_error meth ~id:(`Int 1) ~status:200 ~code:(-32601) (ask meth []))
    [ "server/discover"; "logging/setLevel"; "tasks/get"; "" ]

let sessions () =
  let handler = on [ greet ] in
  let one = session_of (start handler) in
  let other = session_of (start handler) in
  Alcotest.(check bool) "each client has its own" true (one <> other);
  let ping ?headers session = ask_in ?headers session handler "ping" [] in
  let is_there session = Response.status_code (ping session) = 200 in
  let delete ?(headers = []) () = Response.status_code (send handler ~meth:`DELETE ~headers) in
  let header session = [ ("Mcp-Session-Id", session) ] in
  Alcotest.(check int) "which one?" 400 (delete ());
  Alcotest.(check int) "nobody's" 404 (delete ~headers:(header "nothing") ());
  Alcotest.(check int) "the client ends it" 204 (delete ~headers:(header one) ());
  Alcotest.(check int) "it is gone" 404 (delete ~headers:(header one) ());
  check_error "for requests too" ~id:(`Int 1) ~status:404 ~code:(-32600) (ping one);
  Alcotest.(check bool) "the other one is there" true (is_there other);
  Alcotest.(check bool) "and the client can begin anew" true (is_there (session_of (start handler)));
  let ping_with headers =
    send handler ~headers:(M.content_type :: headers) ~body:(M.message ~id:(`Int 1) "ping" [])
  in
  Alcotest.(check int) "the session is enough" 200 (Response.status_code (ping_with (header other)));
  check_error "without one" ~id:(`Int 1) ~status:400 ~code:(-32600) (ping_with []);
  check_error "another version" ~id:(`Int 1) ~status:400 ~code:(-32600)
    (ping_with (("MCP-Protocol-Version", "2024-11-05") :: header other))

(* The table has an end, and those who use their session do not notice. *)
let many_sessions () =
  let handler = on [ greet ] in
  let is_there session = Response.status_code (ask_in session handler "ping" []) = 200 in
  let first = session_of (start handler) in
  let second = session_of (start handler) in
  for _ = 3 to 10_000 do ignore (start handler : Response.t) done;
  Alcotest.(check bool) "ten thousand" true (is_there first);
  ignore (start handler : Response.t);
  Alcotest.(check bool) "the one that was used" true (is_there first);
  Alcotest.(check bool) "the one that was not" false (is_there second)

(* -- who may call ----------------------------------------------------------- *)

type user = { name : string }

let by_token req =
  match Request.header "authorization" req with
  | Some "Bearer ada" -> Ok { name = "ada" }
  | Some "Bearer bob" -> Ok { name = "bob" }
  | Some "Bearer eve" -> Error (Mcp.Insufficient_scope [ "read"; "write" ])
  | Some _ | None -> Error Mcp.Unauthenticated

let who = Mcp.tool "who" ~description:"" (Schema.return ()) (fun call () -> Ok [ Mcp.text (Mcp.principal call).name ])

let secrets =
  Mcp.resource ~name:"secrets" "a://secrets" (fun call ->
    if (Mcp.principal call).name = "ada" then Some (Mcp.document "a secret") else None)

let with_users ?oauth () =
  Kirin.router (Mcp.routes (server [ who; secrets ]) ~access:(Mcp.access ?oauth ~id:(fun user -> user.name) by_token))

let authorization = function None -> [] | Some name -> [ ("Authorization", "Bearer " ^ name) ]

let callers () =
  let handler = with_users () in
  let ask who meth params = ask handler ~headers:(authorization who) meth params in
  let name_of who = at "result.content.0.text" (body (ask who "tools/call" (M.call "who" []))) in
  check_json "ada" {|"ada"|} (name_of (Some "ada"));
  check_json "bob" {|"bob"|} (name_of (Some "bob"));
  let secrets who = ask who "resources/read" [ ("uri", `String "a://secrets") ] in
  check_json "for ada" {|"a secret"|} (at "result.contents.0.text" (body (secrets (Some "ada"))));
  check_error "bob does not get to know of it" ~id:(`Int 1) ~status:200 ~code:(-32602) (secrets (Some "bob"));
  let check name who ~status expected =
    let response = ask who "tools/list" [] in
    check_error name ~status ~code:(-32600) response;
    Alcotest.(check (option string)) name (Some expected) (Response.header "www-authenticate" response)
  in
  check "nobody" None ~status:401 "Bearer";
  check "a wrong token" (Some "x") ~status:401 {|Bearer error="invalid_token"|};
  check "too few scopes" (Some "eve") ~status:403 {|Bearer error="insufficient_scope", scope="read write"|};
  (* Nobody gets to know what else is wrong before that. *)
  check_error "first of all" ~status:401 ~code:(-32600) (send handler ~body:"no JSON")

let whose_sessions () =
  let handler = with_users () in
  let headers who = authorization (Some who) in
  let session = session_of (start handler ~headers:(headers "ada")) in
  let ping who = Response.status_code (ask_in session handler ~headers:(headers who) "ping" []) in
  let delete who =
    Response.status_code
      (send handler ~meth:`DELETE ~headers:(("Mcp-Session-Id", session) :: headers who))
  in
  Alcotest.(check int) "ada has started it" 200 (ping "ada");
  Alcotest.(check int) "bob does not get it" 404 (ping "bob");
  Alcotest.(check int) "nor can he end it" 404 (delete "bob");
  Alcotest.(check int) "it is still there" 200 (ping "ada");
  Alcotest.(check int) "without a name" 401
    (Response.status_code (send handler ~meth:`DELETE ~headers:[ ("Mcp-Session-Id", session) ]));
  Alcotest.(check int) "ada ends it" 204 (delete "ada")

let where_tokens_come_from () =
  let oauth resource : Mcp.oauth =
    { resource; authorization_servers = [ "https://login.example.com" ]; scopes = [ "read" ] }
  in
  let check resource path =
    let handler = with_users ~oauth:(oauth resource) () in
    let metadata = send handler ~meth:`GET ~path in
    Alcotest.(check int) path 200 (Response.status_code metadata);
    Alcotest.check M.json path
      (`Assoc
        [ ("resource", `String resource);
          ("authorization_servers", `List [ `String "https://login.example.com" ]);
          ("bearer_methods_supported", `List [ `String "header" ]);
          ("scopes_supported", `List [ `String "read" ]) ])
      (body metadata);
    let challenge who =
      Response.header "www-authenticate" (ask handler ~headers:(authorization who) "tools/list" [])
    in
    let there = Printf.sprintf {|resource_metadata="https://example.com%s"|} path in
    Alcotest.(check (option string)) "nobody" (Some ({|Bearer scope="read", |} ^ there)) (challenge None);
    Alcotest.(check (option string)) "too few scopes"
      (Some ({|Bearer error="insufficient_scope", scope="read write", |} ^ there))
      (challenge (Some "eve"))
  in
  check "https://example.com/mcp" "/.well-known/oauth-protected-resource/mcp";
  check "https://example.com" "/.well-known/oauth-protected-resource";
  check "https://example.com/" "/.well-known/oauth-protected-resource";
  let good = oauth "https://example.com/mcp" in
  List.iter
    (fun (name, oauth) -> refuses name (fun () -> with_users ~oauth ()))
    [ ("no scheme", { good with resource = "example.com/mcp" });
      ("another scheme", { good with resource = "ftp://example.com/mcp" });
      ("a fragment", { good with resource = "https://example.com/mcp#a" });
      ("no server", { good with authorization_servers = [] });
      ("two scopes in one", { good with scopes = [ "read write" ] });
      ("a quote", { good with scopes = [ {|a"b|} ] }); ("no scope", { good with scopes = [ "" ] }) ];
  Alcotest.(check int) "without oauth" 404
    (Response.status_code
       (send (with_users ()) ~meth:`GET ~path:"/.well-known/oauth-protected-resource/mcp"))

(* -- web pages -------------------------------------------------------------- *)

let cors response name = Response.header ("access-control-" ^ name) response

let origins () =
  let handler ?origins () = Kirin.router (Mcp.routes ?origins (server [ greet ]) ~access:Mcp.anyone) in
  let check ?origins allowed refused =
    let ask origin = ask (handler ?origins ()) ~headers:[ ("Origin", origin) ] "tools/list" [] in
    List.iter
      (fun origin ->
        let response = ask origin in
        Alcotest.(check int) origin 200 (Response.status_code response);
        Alcotest.(check (option string)) origin (Some origin) (cors response "allow-origin");
        Alcotest.(check (option string)) "what the page can read" (Some "mcp-session-id, www-authenticate")
          (cors response "expose-headers");
        Alcotest.(check (option string)) "without the cookies of the browser" None
          (cors response "allow-credentials");
        Alcotest.(check (option string)) "for caches" (Some "Origin") (Response.header "vary" response))
      allowed;
    List.iter
      (fun origin ->
        let response = ask origin in
        check_error origin ~status:403 ~code:(-32600) response;
        Alcotest.(check (option string)) origin None (cors response "allow-origin");
        Alcotest.(check (option string)) "for caches" (Some "Origin") (Response.header "vary" response))
      refused
  in
  let elsewhere = [ "https://evil.example"; "null"; ""; "localhost"; "http://localhost/page" ] in
  check
    [ "http://localhost"; "http://localhost:3000"; "https://127.0.0.1:8443"; "http://[::1]:3000";
      "http://LocalHost:3000" ]
    ([ "http://localhost.evil.example"; "http://127.0.0.1.evil.example"; "https://evil.example:80" ] @ elsewhere);
  check ~origins:(`Only [ "https://app.example.com"; "null" ])
    [ "https://app.example.com"; "https://APP.example.com"; "null" ]
    [ "http://app.example.com"; "https://app.example.com:8443"; "http://localhost:3000"; "https://evil.example" ];
  check ~origins:`Any [ "https://evil.example"; "null" ] [];
  let program = ask (handler ()) "tools/list" [] in
  Alcotest.(check int) "a program" 200 (Response.status_code program);
  Alcotest.(check (option string)) "needs no permission" None (cors program "allow-origin");
  List.iter
    (fun origin -> refuses origin (fun () -> handler ~origins:(`Only [ origin ]) ()))
    [ "example.com"; "https://example.com/"; "https://example.com/page"; "*"; "" ]

let what_a_browser_asks_first () =
  let handler = on [ greet ] in
  let preflight origin =
    send handler ~meth:`OPTIONS
      ~headers:
        [ ("Origin", origin); ("Access-Control-Request-Method", "POST");
          ("Access-Control-Request-Headers", "content-type,mcp-method") ]
  in
  let response = preflight "http://localhost:3000" in
  Alcotest.(check int) "it may ask" 204 (Response.status_code response);
  List.iter
    (fun (name, expected) -> Alcotest.(check (option string)) name (Some expected) (cors response name))
    [ ("allow-origin", "http://localhost:3000"); ("allow-methods", "POST, DELETE");
      ("allow-headers", "content-type,mcp-method"); ("max-age", "3600") ];
  Alcotest.(check int) "a page of another site" 403 (Response.status_code (preflight "https://evil.example"))

let other_requests () =
  let handler = Kirin.router (Mcp.routes ~path:"/ai" (server [ greet ]) ~access:Mcp.anyone) in
  let get = send handler ~meth:`GET ~path:"/ai" in
  Alcotest.(check int) "the server says nothing by itself" 405 (Response.status_code get);
  Alcotest.(check (option string)) "what it does" (Some "POST, DELETE") (Response.header "allow" get);
  Alcotest.(check int) "nothing elsewhere" 404 (Response.status_code (ask handler "tools/list" []));
  Alcotest.(check int) "its own path" 200
    (Response.status_code
       (send handler ~path:"/ai" ~headers:(M.headers "tools/list" [])
          ~body:(M.message ~id:(`Int 1) "tools/list" [ M.meta () ])))

(* -------------------------------------------------------------------------- *)

let () =
  let case name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "mcp requests"
    [ ( "messages",
        [ case "ids and errors" ids; case "checks before a call" before_a_call;
          case "other versions" other_versions; case "unknown methods" unknown_methods ] );
      ( "older revisions",
        [ case "handshake" (in_a_loop handshake); case "in a session" (in_a_loop in_a_session);
          case "sessions" (in_a_loop sessions); case "many sessions" (in_a_loop many_sessions) ] );
      ( "callers",
        [ case "who is calling" callers; case "whose session" (in_a_loop whose_sessions);
          case "where tokens come from" where_tokens_come_from ] );
      ( "web pages",
        [ case "origins" origins; case "preflight" what_a_browser_asks_first;
          case "other requests" other_requests ] ) ]
