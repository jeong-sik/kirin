(* Which requests a server for MCP answers, from whom, and in which revision. *)

module Schema = Kirin.Schema
open Mcp_client

let greet =
  Mcp.tool "greet" ~description:"Says hello" Schema.(field "name" (string ())) (fun _ name ->
    Ok [ Mcp.text ("Hello " ^ name) ])

let readme =
  Mcp.resource ~name:"readme" ~mime:"text/markdown" "docs://readme" (fun _ -> Some (Mcp.document "# Kirin"))

let review = Mcp.prompt "review" (Schema.return ()) (fun _ () -> Ok [])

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

(* Whatever the server has to know is in the request. *)
let nothing_is_kept () =
  let handler = on [ greet ] in
  let one = session_of (start handler) in
  Alcotest.(check bool) "each client has its own session" true (one <> session_of (start handler));
  let version = ("MCP-Protocol-Version", M.legacy) in
  let session name = ("Mcp-Session-Id", name) in
  let ping headers =
    send handler ~headers:(M.content_type :: headers) ~body:(M.message ~id:(`Int 1) "ping" [])
  in
  List.iter
    (fun (name, headers) -> check_json name "{}" (result name (ping headers)))
    [ ("in its session", [ version; session one ]);
      ("in one that another process has started", [ version; session "elsewhere" ]);
      ("in none", [ version ]); ("in the other revision", [ ("MCP-Protocol-Version", "2025-06-18") ]) ];
  check_error "no revision" ~id:(`Int 1) ~status:400 ~code:(-32020) (ping [ session one ]);
  check_error "another revision" ~id:(`Int 1) ~status:400 ~code:(-32600)
    (ping [ ("MCP-Protocol-Version", "2024-11-05"); session one ]);
  let notify headers =
    Response.status_code
      (send handler ~headers:(M.content_type :: headers) ~body:(M.message "notifications/initialized" []))
  in
  Alcotest.(check (list int)) "messages without an answer" [ 202; 202; 400 ]
    (List.map notify [ [ version; session one ]; [ version ]; [ session one ] ]);
  let deleted = send handler ~meth:`DELETE ~headers:[ version; session one ] in
  Alcotest.(check int) "there is nothing to end" 405 (Response.status_code deleted);
  check_json "so the client can go on" "{}" (result "after it" (ping [ version; session one ]))

(* Nobody ends a session. So what a call left behind would be there for good. *)
let after_many_calls () =
  let handler = on [ greet ] in
  let call id =
    ignore (ask_in "one" handler ~id:(`Int id) "tools/call" (M.call "greet" [ ("name", `String "Ada") ]) : Response.t)
  in
  let words () = Gc.full_major (); (Gc.stat ()).live_words in
  let many = 2000 in
  call 0;
  let before = words () in
  for id = 1 to many do call id done;
  let left = words () - before in
  (* Without another call, nobody would need the handler while the words are counted,
     and what it keeps would be gone together with it. *)
  call 0;
  Alcotest.(check bool) (Printf.sprintf "%d words are left of %d calls" left many) true (left < many)

(* -- who may call ----------------------------------------------------------- *)

type user = { name : string }

let by_token req =
  match Request.header "authorization" req with
  | Some "Bearer ada" -> Ok { name = "ada" }
  | Some "Bearer bob" -> Ok { name = "bob" }
  | Some "Bearer eve" -> Error (Mcp.Insufficient_scope [ "read"; "write" ])
  | Some "Bearer sam" -> Error (Mcp.Insufficient_scope [ "read write"; "admin" ])
  | Some "Bearer joe" -> Error (Mcp.Insufficient_scope [ {|"read"|} ])
  | Some _ | None -> Error Mcp.Unauthenticated

let who = Mcp.tool "who" ~description:"" (Schema.return ()) (fun call () -> Ok [ Mcp.text (Mcp.principal call).name ])

let secrets =
  Mcp.resource ~name:"secrets" "a://secrets" (fun call ->
    if (Mcp.principal call).name = "ada" then Some (Mcp.document "a secret") else None)

let users ?oauth () = Mcp.access ?oauth ~id:(fun user -> user.name) by_token
let serve ?on_finished server = Kirin.router (Mcp.routes server ?on_finished ~access:(users ()))
let with_users ?oauth () = Kirin.router (Mcp.routes (server [ who; secrets ]) ~access:(users ?oauth ()))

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
  check "written in one text" (Some "sam") ~status:403
    {|Bearer error="insufficient_scope", scope="read write admin"|};
  refuses "a scope that nobody could read" (fun () -> ask (Some "joe") "tools/list" []);
  (* Nobody gets to know what else is wrong before that. *)
  check_error "first of all" ~status:401 ~code:(-32600) (send handler ~body:"no JSON")

let oauth resource : Mcp.oauth =
  { resource; authorization_servers = [ "https://login.example.com" ]; scopes = [ "read" ] }

let where_tokens_come_from () =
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
  check "https://example.com/caf%C3%A9/mcp" "/.well-known/oauth-protected-resource/caf%C3%A9/mcp";
  check "https://example.com" "/.well-known/oauth-protected-resource";
  check "https://example.com/" "/.well-known/oauth-protected-resource";
  let good = oauth "https://example.com/mcp" in
  let refused what of_text =
    List.iter (fun text -> refuses (what ^ " " ^ text) (fun () -> with_users ~oauth:(of_text text) ()))
  in
  refused "the resource"
    (fun resource -> { good with resource })
    [ "example.com/mcp"; "ftp://example.com/mcp"; "https://example.com/mcp#a"; "https:///mcp"; "https://"; "/mcp";
      "https://ada@example.com/mcp"; "" ];
  refused "the authorization server"
    (fun url -> { good with authorization_servers = [ "https://login.example.com/a"; url ] })
    [ "login.example.com"; "ftp://login.example.com"; "https://login.example.com#a"; "https://login.example.com?a=b";
      "https:///login"; "https://"; "" ];
  refuses "no authorization server" (fun () -> with_users ~oauth:{ good with authorization_servers = [] } ());
  refused "the scope" (fun scope -> { good with scopes = [ scope ] }) [ {|a"b|}; {|a\b|}; "a\nb"; "넷" ];
  let scopes scopes =
    let handler = with_users ~oauth:{ good with scopes } () in
    let metadata = send handler ~meth:`GET ~path:"/.well-known/oauth-protected-resource/mcp" in
    let asked = Response.header "www-authenticate" (ask handler "tools/list" []) in
    (at "scopes_supported" (body metadata), Option.map (String.split_on_char ',') asked)
  in
  let there = {|resource_metadata="https://example.com/.well-known/oauth-protected-resource/mcp"|} in
  Alcotest.(check (pair M.json (option (list string)))) "several in one text"
    (`List [ `String "a"; `String "b"; `String "c:d" ], Some [ {|Bearer scope="a b c:d"|}; " " ^ there ])
    (scopes [ "a b"; "c:d" ]);
  Alcotest.(check (pair M.json (option (list string)))) "none" (`Null, Some [ "Bearer " ^ there ]) (scopes [ "" ]);
  Alcotest.(check int) "without oauth" 404
    (Response.status_code
       (send (with_users ()) ~meth:`GET ~path:"/.well-known/oauth-protected-resource/mcp"))

(* What a client does that has no token yet. *)
let the_way_to_log_in () =
  let around = ref 0 in
  let counted handler req = incr around; handler req in
  let origin = "https://example.com" and path = "/tools/mcp" in
  let routes = Mcp.routes (server [ who ]) ~path ~access:(users ~oauth:(oauth (origin ^ path)) ()) in
  let handler = Kirin.router (Kirin.through [ counted ] routes) in
  let refused =
    send handler ~path ~headers:(M.headers "tools/list" [])
      ~body:(M.message ~id:(`Int 1) "tools/list" [ M.meta () ])
  in
  Alcotest.(check int) "without a token" 401 (Response.status_code refused);
  let address =
    match String.split_on_char '"' (Option.value (Response.header "www-authenticate" refused) ~default:"") with
    | [ "Bearer scope="; "read"; ", resource_metadata="; address; "" ] when String.starts_with ~prefix:origin address ->
      let start = String.length origin in
      String.sub address start (String.length address - start)
    | parts -> Alcotest.failf "it says %s" (String.concat "\"" parts)
  in
  let metadata = send handler ~meth:`GET ~path:address in
  Alcotest.(check int) "at the address in it" 200 (Response.status_code metadata);
  Alcotest.check M.json "there is this server" (`String (origin ^ path)) (at "resource" (body metadata));
  Alcotest.(check int) "with the middleware around both" 2 !around

(* -- which server ----------------------------------------------------------- *)

let refund =
  Mcp.tool "refund" ~description:"" (Schema.return ()) (fun call () ->
    Ok [ Mcp.text ("for " ^ (Mcp.principal call).name) ])

let names_in list result =
  match at list result with
  | `List entries -> List.map (fun entry -> Yojson.Safe.to_string (at "name" entry)) entries
  | _ -> []

(* What somebody can see and what they can call is the same. *)
let a_server_for_each_caller () =
  let for_ada = server [ who; refund; secrets ] and for_others = server [ who ] in
  let chosen = ref 0 in
  let choose user = incr chosen; if user.name = "ada" then for_ada else for_others in
  (* One choice may lead to another. *)
  let handler = serve (Mcp.server_for (fun _ -> Mcp.server_for choose)) in
  let ask who meth params = ask handler ~headers:(authorization (Some who)) meth params in
  let tools who = names_in "tools" (result who (ask who "tools/list" [])) in
  Alcotest.(check (list string)) "ada sees both" [ {|"who"|}; {|"refund"|} ] (tools "ada");
  Alcotest.(check (list string)) "bob sees one" [ {|"who"|} ] (tools "bob");
  Alcotest.(check int) "it chooses once for a request" 2 !chosen;
  let refund who = ask who "tools/call" (M.call "refund" []) in
  check_json "ada can call it" {|"for ada"|} (at "result.content.0.text" (body (refund "ada")));
  check_error "bob cannot" ~id:(`Int 1) ~status:200 ~code:(-32602) (refund "bob");
  check_json "nor does bob learn more" {|"Unknown tool: refund"|} (at "error.message" (body (refund "bob")));
  check_json "a resource for ada" {|"a secret"|}
    (at "result.contents.0.text" (body (ask "ada" "resources/read" [ ("uri", `String "a://secrets") ])));
  check_error "bob's server has none" ~id:(`Int 1) ~status:404 ~code:(-32601)
    (ask "bob" "resources/read" [ ("uri", `String "a://secrets") ]);
  let capabilities who = at "capabilities" (result who (ask who "server/discover" [])) in
  check_json "what ada's server can do" {|{ "tools": {}, "resources": {} }|} (capabilities "ada");
  check_json "what bob's can" {|{ "tools": {} }|} (capabilities "bob");
  let capabilities who = at "capabilities" (result who (start handler ~headers:(authorization (Some who)))) in
  check_json "ada's, with a handshake" {|{ "tools": {}, "resources": {} }|} (capabilities "ada");
  check_json "bob's, with a handshake" {|{ "tools": {} }|} (capabilities "bob")

let tools_that_come_and_go () =
  let server_with tools = Mcp.server ~name:"plugins" ~version:"1" tools in
  let bye_tool = Mcp.tool "bye" ~description:"" (Schema.return ()) (fun _ () -> Ok [ Mcp.text "Bye" ]) in
  let current = Atomic.make (server_with [ greet ]) in
  let handler = Kirin.router (Mcp.routes (Mcp.server_for (fun () -> Atomic.get current)) ~access:Mcp.anyone) in
  let tools () = names_in "tools" (result "the list" (ask handler "tools/list" [])) in
  let bye () = ask handler "tools/call" (M.call "bye" []) in
  Alcotest.(check (list string)) "before" [ {|"greet"|} ] (tools ());
  check_error "it is not there yet" ~id:(`Int 1) ~status:200 ~code:(-32602) (bye ());
  Atomic.set current (server_with [ greet; bye_tool ]);
  Alcotest.(check (list string)) "after" [ {|"greet"|}; {|"bye"|} ] (tools ());
  check_json "now it is" {|"Bye"|} (at "result.content.0.text" (body (bye ())))

let nobody_can_choose () =
  let handler = serve (Mcp.server_for (fun _ -> failwith "a secret")) in
  let headers = authorization (Some "ada") in
  let log =
    log_of (fun () ->
      let check name ?id response =
        check_error name ?id ~status:200 ~code:(-32603) response;
        check_json name {|"Internal error"|} (at "error.message" (body response))
      in
      check "a list" ~id:(`Int 1) (ask handler ~headers "tools/list" []);
      check "a call" ~id:(`Int 1) (ask handler ~headers "tools/call" (M.call "who" []));
      let first = start handler ~headers in
      check "a handshake" ~id:(`Int 0) first;
      Alcotest.(check (option string)) "without a session" None (Response.header "mcp-session-id" first))
  in
  check_log "the log" {|MCP: choosing a server failed: Failure("a secret")|} log

(* -- what has become of a call ---------------------------------------------- *)

let in_words (call : user Mcp.finished) =
  let kind = match call.kind with `Tool -> "tool" | `Resource -> "resource" | `Prompt -> "prompt" in
  let outcome =
    match call.outcome with
    | Answered -> "answered"
    | Failed why -> "failed: " ^ why
    | Refused why -> "refused: " ^ why
    | Raised (exn, _) -> "raised: " ^ Printexc.to_string exn
    | Cancelled -> "cancelled"
  in
  Printf.sprintf "%s: %s %S, %s: %s" call.principal.name kind call.asked
    (Option.value call.name ~default:"not there") outcome

let pay =
  Mcp.tool "pay" ~description:""
    Schema.(field "how" (enum [ ("well", `Well); ("badly", `Badly); ("never", `Never) ]))
    (fun _ how ->
      match how with
      | `Well -> Ok [ Mcp.text "Thank you" ]
      | `Badly -> Error "The card was refused"
      | `Never -> failwith "a secret")

let order =
  Mcp.template ~name:"order" "shop://orders/{id}" Schema.(field "id" (int ())) (fun _ id ->
    if id = 7 then Some (Mcp.document "") else None)

let advise =
  Mcp.prompt "advise" Schema.(field "about" (string ())) (fun _ about ->
    if about = "" then Error "About what?" else Ok [])

let what_has_become_of_a_call () =
  let heard = ref [] in
  let on_finished call = heard := in_words call :: !heard in
  let check name expected request =
    heard := [];
    ignore (request () : Response.t);
    Alcotest.(check (list string)) name expected !heard
  in
  let headers = authorization (Some "ada") in
  let to_server features meth params () = ask (serve ~on_finished (server features)) ~headers meth params in
  let ask = to_server [ pay; order; advise ] in
  let pay_how how = M.call "pay" [ ("how", `String how) ] in
  let read uri = [ ("uri", `String uri) ] in
  let advise about = M.call "advise" [ ("about", `String about) ] in
  check "an answer" [ {|ada: tool "pay", pay: answered|} ] (ask "tools/call" (pay_how "well"));
  check "an error" [ {|ada: tool "pay", pay: failed: The card was refused|} ] (ask "tools/call" (pay_how "badly"));
  check "arguments that do not fit" [ {|ada: tool "pay", pay: refused: Invalid arguments:|} ^ "\nhow is required" ]
    (ask "tools/call" (M.call "pay" []));
  check "arguments that are none" [ {|ada: tool "pay", pay: refused: arguments has to be an object|} ]
    (ask "tools/call" [ ("name", `String "pay"); ("arguments", `Int 1) ]);
  check "an unknown tool" [ {|ada: tool "bye", not there: refused: Unknown tool: bye|} ]
    (ask "tools/call" (M.call "bye" []));
  check "no tool at all" [ {|ada: tool "", not there: refused: name has to be a string|} ] (ask "tools/call" []);
  check "a server without tools" [ {|ada: tool "pay", not there: refused: Unknown method: tools/call|} ]
    (to_server [ order ] "tools/call" (pay_how "well"));
  check "a resource" [ {|ada: resource "shop://orders/7", shop://orders/{id}: answered|} ]
    (ask "resources/read" (read "shop://orders/7"));
  check "a resource that is not there" [ {|ada: resource "shop://orders/8", shop://orders/{id}: refused: Resource not found|} ]
    (ask "resources/read" (read "shop://orders/8"));
  check "an address of nothing" [ {|ada: resource "a://b", not there: refused: Resource not found|} ]
    (ask "resources/read" (read "a://b"));
  check "a prompt" [ {|ada: prompt "advise", advise: answered|} ] (ask "prompts/get" (advise "taxes"));
  check "the error of a prompt" [ {|ada: prompt "advise", advise: refused: About what?|} ]
    (ask "prompts/get" (advise ""));
  check "an unknown prompt" [ {|ada: prompt "x", not there: refused: Unknown prompt: x|} ]
    (ask "prompts/get" (M.call "x" []));
  let message = M.message ~id:(`Int 1) "tools/call" (pay_how "well" @ [ M.meta () ]) in
  let send ?(body = message) headers () = send (serve ~on_finished (server [ pay ])) ~headers ~body in
  check "headers that say something else"
    [ {|ada: tool "pay", not there: refused: The header mcp-name does not say the same as the body|} ]
    (send (M.headers "tools/call" (M.call "bye" []) @ headers));
  let good = M.headers "tools/call" (pay_how "well") in
  check "somebody whom nobody knows" [] (send good);
  check "somebody who may not call" [] (send (good @ authorization (Some "eve")));
  check "a form" [] (send (("Content-Type", "text/plain") :: List.remove_assoc "Content-Type" (good @ headers)));
  check "a page of another site" [] (send (("Origin", "https://evil.example") :: (good @ headers)));
  check "no message" [] (send (good @ headers) ~body:"{}");
  check "the same request without a mistake" [ {|ada: tool "pay", pay: answered|} ] (send (good @ headers));
  List.iter
    (fun meth -> check meth [] (ask meth []))
    [ "server/discover"; "tools/list"; "resources/list"; "prompts/list"; "completion/complete"; "tasks/get" ];
  let log =
    log_of (fun () ->
      check "an exception" [ {|ada: tool "pay", pay: raised: Failure("a secret")|} ] (ask "tools/call" (pay_how "never"));
      check "no server" [ {|ada: tool "pay", not there: raised: Failure("a secret")|} ] (fun () ->
        Mcp_client.ask (serve ~on_finished (Mcp.server_for (fun _ -> failwith "a secret"))) ~headers "tools/call"
          (pay_how "well")))
  in
  check_log "and in the log" {|the tool pay failed: Failure("a secret")|} log

let in_the_older_revisions () =
  let heard = ref [] in
  let handler = serve (server [ pay ]) ~on_finished:(fun call -> heard := in_words call :: !heard) in
  let headers = authorization (Some "ada") in
  let session = session_of (start handler ~headers) in
  let call how = ask_in session handler ~headers "tools/call" (M.call "pay" [ ("how", `String how) ]) in
  check_json "an answer" {|"Thank you"|} (at "content.0.text" (result "well" (call "well")));
  check_failed "an error" "The card was refused" (result "badly" (call "badly"));
  Alcotest.(check (list string)) "one of each"
    [ {|ada: tool "pay", pay: answered|}; {|ada: tool "pay", pay: failed: The card was refused|} ]
    (List.rev !heard);
  (* This function of the application is only asked in the older revisions. *)
  heard := [];
  let access = Mcp.access ~id:(fun _ -> failwith "a secret") by_token in
  let handler =
    Kirin.router (Mcp.routes (server [ pay ]) ~access ~on_finished:(fun call -> heard := in_words call :: !heard))
  in
  let log =
    log_of (fun () ->
      check_error "nobody can say who it is" ~id:(`Int 1) ~status:200 ~code:(-32603)
        (ask_in session handler ~headers "tools/call" (M.call "pay" [ ("how", `String "well") ])))
  in
  Alcotest.(check (list string)) "an exception" [ {|ada: tool "pay", not there: raised: Failure("a secret")|} ] !heard;
  check_log "the log" {|MCP: the id of the caller failed: Failure("a secret")|} log

let who_listens_changes_nothing () =
  let handler = serve (server [ pay ]) ~on_finished:(fun _ -> failwith "the disk is full") in
  let log =
    log_of (fun () ->
      let response =
        ask handler ~headers:(authorization (Some "ada")) "tools/call" (M.call "pay" [ ("how", `String "well") ])
      in
      check_json "the answer is there" {|"Thank you"|} (at "result.content.0.text" (body response)))
  in
  check_log "the log" {|MCP: on_finished failed: Failure("the disk is full")|} log

let how_long_a_call_took () =
  let nap = Mcp.tool "nap" ~description:"" (Schema.return ()) (fun _ () -> Kirin.Time_compat.sleep 0.03; Ok []) in
  let took = ref [] in
  let on_finished (call : unit Mcp.finished) = took := call.seconds :: !took in
  let handler = Kirin.router (Mcp.routes (server [ nap ]) ~on_finished ~access:Mcp.anyone) in
  Eio_main.run (fun _ -> ignore (ask handler "tools/call" (M.call "nap" []) : Response.t));
  match !took with
  | [ seconds ] ->
    Alcotest.(check bool) (Printf.sprintf "it took %f seconds" seconds) true (seconds >= 0.03 && seconds < 30.)
  | took -> Alcotest.failf "%d calls" (List.length took)

(* -- web pages -------------------------------------------------------------- *)

let cors response name = Response.header ("access-control-" ^ name) response
let for_pages ?origins () = Kirin.router (Mcp.routes ?origins (server [ greet ]) ~access:Mcp.anyone)
let from origin = [ ("Origin", origin) ]

let which_pages () =
  let check ?origins allowed refused =
    let ask origin = ask (for_pages ?origins ()) ~headers:(from origin) "tools/list" [] in
    let for_caches response =
      Alcotest.(check (option string)) "for caches" (Some "Origin") (Response.header "vary" response)
    in
    List.iter
      (fun origin ->
        let response = ask origin in
        Alcotest.(check int) origin 200 (Response.status_code response);
        Alcotest.(check (option string)) origin (Some origin) (cors response "allow-origin");
        Alcotest.(check (option string)) "without the cookies of the browser" None
          (cors response "allow-credentials");
        for_caches response)
      allowed;
    List.iter
      (fun origin ->
        let response = ask origin in
        check_error origin ~status:403 ~code:(-32600) response;
        Alcotest.(check (option string)) origin None (cors response "allow-origin");
        for_caches response)
      refused
  in
  let elsewhere = [ "https://evil.example"; "null"; ""; "localhost"; "http://localhost/page" ] in
  let log =
    log_of (fun () ->
      check
        [ "http://localhost"; "http://localhost:3000"; "https://127.0.0.1:8443"; "http://[::1]:3000";
          "http://LocalHost:3000" ]
        ([ "http://localhost.evil.example"; "http://127.0.0.1.evil.example"; "https://evil.example:80" ]
         @ elsewhere))
  in
  check_log "the log" "MCP: refused a web page" log;
  check_log "names it" "http://localhost.evil.example" log;
  check ~origins:(`Only [ "https://app.example.com"; "https://B.example.com:443" ])
    [ "https://app.example.com"; "https://APP.example.com"; "https://b.example.com" ]
    ([ "http://app.example.com"; "https://app.example.com:8443"; "http://localhost:3000" ] @ elsewhere);
  (* The name of that page leads to this server now. So for the browser it is one of
     its own pages. *)
  let rebound = from "http://evil.example:8000" @ [ ("Host", "evil.example:8000") ] in
  check_error "DNS rebinding" ~status:403 ~code:(-32600)
    (ask (for_pages ()) ~headers:rebound "tools/list" []);
  List.iter
    (fun origin ->
      let response = ask (for_pages ~origins:`Any ()) ~headers:(from origin) "tools/list" [] in
      Alcotest.(check int) "every page" 200 (Response.status_code response);
      Alcotest.(check (option string)) "every page" (Some "*") (cors response "allow-origin"))
    [ "https://evil.example"; "null" ];
  let program = ask (for_pages ()) "tools/list" [] in
  Alcotest.(check int) "a program" 200 (Response.status_code program);
  Alcotest.(check (option string)) "needs no permission" None (cors program "allow-origin");
  List.iter
    (fun origin -> refuses origin (fun () -> for_pages ~origins:(`Only [ origin ]) ()))
    [ "example.com"; "https://example.com/"; "https://example.com/page"; "https://*.example.com"; "*"; "null"; "" ]

(* The routes of a server that asks who is calling, and does not always find out. *)
let for_a_page ~page =
  let principal req =
    match Request.header "authorization" req with
    | Some "Bearer down" -> failwith "the database is down"
    | Some "Bearer later" ->
      Error (Mcp.Answer (Kirin.problem `Service_unavailable |> Response.with_header "retry-after" "30"))
    | Some _ | None -> by_token req
  in
  let access = Mcp.access ~oauth:(oauth "https://example.com/mcp") ~id:(fun user -> user.name) principal in
  Kirin.router (Mcp.routes (server [ who ]) ~origins:(`Only [ page ]) ~access)

let metadata_path = "/.well-known/oauth-protected-resource/mcp"

(* Whatever becomes of a request: without the headers for it, the page would only learn
   that something has gone wrong. *)
let what_a_page_can_read () =
  let page = "https://app.example.com" in
  let app = Kirin.Server.answer (for_a_page ~page) in
  let ask ?(meth = `POST) ?(path = "/mcp") ?(token = "ada") ?(what = "tools/list") origin =
    send app ~meth ~path
      ~headers:(from origin @ authorization (Some token) @ M.headers what [])
      ~body:(M.message ~id:(`Int 1) what [ M.meta () ])
  in
  let check name status ask =
    let response = ask page in
    Alcotest.(check int) name status (Response.status_code response);
    Alcotest.(check (option string)) (name ^ ": for the page") (Some page) (cors response "allow-origin");
    Alcotest.(check (option string)) (name ^ ": with these fields")
      (Some "mcp-session-id, retry-after, www-authenticate") (cors response "expose-headers");
    Alcotest.(check int) (name ^ ": for another page") 403 (Response.status_code (ask "https://evil.example"))
  in
  check "an answer" 200 (fun origin -> ask origin);
  check "an unknown method" 404 (fun origin -> ask origin ~what:"tools/nothing");
  check "a wrong token" 401 (fun origin -> ask origin ~token:"x");
  check "another answer" 503 (fun origin -> ask origin ~token:"later");
  check "a stream of the server" 405 (fun origin -> ask origin ~meth:`GET);
  check "the end of a session" 405 (fun origin -> ask origin ~meth:`DELETE);
  check "where to log in" 200 (fun origin -> ask origin ~meth:`GET ~path:metadata_path);
  let log =
    log_of (fun () -> check "nobody can tell who it is" 500 (fun origin -> ask origin ~token:"down"))
  in
  check_log "the log" "the database is down" log

(* The requests of the protocol have header fields that no form can send. So a browser
   asks before each of them. A client that ends its session understands a 405, and not
   the network error that it would get without the permission to send a DELETE. *)
let what_a_browser_asks_first () =
  let page = "https://app.example.com" in
  let handler = for_a_page ~page in
  let fields = "authorization,mcp-protocol-version" in
  let check name ?(path = "/mcp") meth =
    let ask origin =
      send handler ~meth:`OPTIONS ~path
        ~headers:
          (from origin
           @ [ ("Access-Control-Request-Method", meth); ("Access-Control-Request-Headers", fields) ])
    in
    let response = ask page in
    Alcotest.(check int) name 204 (Response.status_code response);
    List.iter
      (fun (field, expected) ->
        Alcotest.(check (option string)) (name ^ ": " ^ field) (Some expected) (cors response field))
      [ ("allow-origin", page); ("allow-methods", meth); ("allow-headers", fields) ];
    Alcotest.(check int) (name ^ ": another page") 403 (Response.status_code (ask "https://evil.example"))
  in
  check "a call" "POST";
  check "a stream of the server" "GET";
  check "the end of a session" "DELETE";
  check "where to log in" "GET" ~path:metadata_path

(* Around the whole application, [Kirin.cors] says what pages can read, and not which of
   them may call. *)
let with_cors_around () =
  let page = "https://app.example.com" in
  let ask origins =
    ask (Kirin.cors (`Only [ page ]) (for_pages ~origins ())) ~headers:(from page) "tools/list" []
  in
  (* A browser refuses a response that says it twice. *)
  let check_permission response =
    Alcotest.(check (list string)) "once" [ page ]
      (Http.Header.get_multi (Response.headers response) "access-control-allow-origin")
  in
  let refused = ask `Loopback in
  check_error "not one of the origins" ~status:403 ~code:(-32600) refused;
  check_permission refused;
  let answered = ask (`Only [ page ]) in
  Alcotest.(check int) "one of them" 200 (Response.status_code answered);
  check_permission answered

(* -- other requests -------------------------------------------------------- *)

let other_requests () =
  let routes = Mcp.routes ~path:"/ai" (server [ greet ]) ~access:Mcp.anyone in
  let check name handler =
    List.iter
      (fun meth ->
        let response = send handler ~meth ~path:"/ai" in
        Alcotest.(check int) name 405 (Response.status_code response);
        Alcotest.(check (option string)) (name ^ ": what there is") (Some "OPTIONS, POST")
          (Response.header "allow" response))
      [ `GET; `DELETE ];
    Alcotest.(check int) (name ^ ": a call") 200
      (Response.status_code
         (send handler ~path:"/ai" ~headers:(M.headers "tools/list" [])
            ~body:(M.message ~id:(`Int 1) "tools/list" [ M.meta () ])))
  in
  let handler = Kirin.router routes in
  check "the server says nothing by itself" handler;
  Alcotest.(check int) "nothing elsewhere" 404 (Response.status_code (ask handler "tools/list" []));
  (* The scripts of a web application often choose what a page shows, and the server has
     the same page for all paths. A client would take it for the stream of the server. *)
  let handler = Kirin.router (Kirin.get "/*" (fun _ -> Kirin.html "a page") :: routes) in
  check "with a page for all other paths" handler;
  Alcotest.(check int) "which is there" 200 (Response.status_code (send handler ~meth:`GET ~path:"/shop"))

(* -------------------------------------------------------------------------- *)

let () =
  let case name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "mcp requests"
    [ ( "messages",
        [ case "ids and errors" ids; case "checks before a call" before_a_call;
          case "other versions" other_versions; case "unknown methods" unknown_methods ] );
      ( "older revisions",
        [ case "handshake" (in_a_loop handshake); case "in a session" (in_a_loop in_a_session);
          case "nothing is kept" (in_a_loop nothing_is_kept);
          case "after many calls" (in_a_loop after_many_calls) ] );
      ( "callers",
        [ case "who is calling" callers; case "where tokens come from" where_tokens_come_from;
          case "the way to log in" the_way_to_log_in ] );
      ( "which server",
        [ case "for each caller" (in_a_loop a_server_for_each_caller);
          case "tools that come and go" tools_that_come_and_go;
          case "none" (in_a_loop nobody_can_choose) ] );
      ( "what has become of a call",
        [ case "all there is" what_has_become_of_a_call;
          case "in the older revisions" (in_a_loop in_the_older_revisions);
          case "a listener that fails" who_listens_changes_nothing; case "seconds" how_long_a_call_took ] );
      ( "web pages",
        [ case "which of them" which_pages; case "what they can read" what_a_page_can_read;
          case "what a browser asks first" what_a_browser_asks_first;
          case "with cors around everything" with_cors_around ] );
      ("other requests", [ case "no such method, no such path" other_requests ]) ]
