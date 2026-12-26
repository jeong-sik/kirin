(* What a server for MCP has: tools, resources and prompts, and what clients get
   to know about them. *)

module Schema = Kirin.Schema
open Mcp_client

(* -- tools ------------------------------------------------------------------ *)

let greet =
  Mcp.tool "greet" ~title:"Greeting" ~description:"Says hello" ~read_only:true ~destructive:false
    ~idempotent:true ~open_world:false
    Schema.(
      let+ name = field "name" (string ~min_length:1 ()) ~description:"Who it is for"
      and+ times = field ~default:1 "times" (int ~minimum:1 ()) in
      (name, times))
    (fun _ (name, times) ->
      if name = "nobody" then Error "Nobody is there"
      else Ok (List.init times (fun _ -> Mcp.text ("Hello " ^ name))))

let sum =
  Mcp.structured_tool "sum" ~description:"Adds numbers" ~output:Schema.(field "sum" (int ()))
    Schema.(field "numbers" (list (int ())))
    (fun _ numbers -> Ok (`Assoc [ ("sum", `Int (List.fold_left ( + ) 0 numbers)) ]))

let list_of_tools () =
  let plain = Mcp.tool "a.b-c_D9" ~description:"" (Schema.return ()) (fun _ () -> Ok []) in
  let result = result "tools/list" (ask (on [ greet; plain; sum ]) "tools/list" []) in
  check_json "in the order of the declaration, with all that is known"
    {|[ { "name": "greet", "title": "Greeting", "description": "Says hello",
          "inputSchema": {
            "type": "object",
            "properties": {
              "name": { "type": "string", "minLength": 1, "description": "Who it is for" },
              "times": { "type": "integer", "minimum": 1 } },
            "required": [ "name" ],
            "additionalProperties": false },
          "annotations": { "readOnlyHint": true, "destructiveHint": false,
                           "idempotentHint": true, "openWorldHint": false } },
        { "name": "a.b-c_D9", "description": "",
          "inputSchema": { "type": "object", "properties": {}, "additionalProperties": false } },
        { "name": "sum", "description": "Adds numbers",
          "inputSchema": {
            "type": "object",
            "properties": { "numbers": { "type": "array", "items": { "type": "integer" } } },
            "required": [ "numbers" ],
            "additionalProperties": false },
          "outputSchema": {
            "type": "object", "properties": { "sum": { "type": "integer" } }, "required": [ "sum" ],
            "additionalProperties": false } } ]|}
    (at "tools" result)

let calls () =
  let handler = on [ greet ] in
  check_json "everything in the result"
    {|{ "resultType": "complete",
        "content": [ { "type": "text", "text": "Hello Ada" }, { "type": "text", "text": "Hello Ada" } ],
        "_meta": { "io.modelcontextprotocol/serverInfo": { "name": "test", "version": "1.2.3" } } }|}
    (call handler "greet" [ ("name", `String "Ada"); ("times", `Int 2) ]);
  check_failed "an error of the tool" "Nobody is there" (call handler "greet" [ ("name", `String "nobody") ]);
  let check name why arguments =
    check_failed name ("Invalid arguments:\n" ^ why) (call handler "greet" arguments)
  in
  check "nothing" "name is required" [];
  check "two mistakes" "name must be at least 1 characters\ntimes must be a whole number"
    [ ("name", `String ""); ("times", `String "2") ];
  check "a name that nobody knows" "age is not a known field" [ ("name", `String "Ada"); ("age", `Int 36) ];
  let check name params =
    check_error name ~id:(`Int 1) ~status:200 ~code:(-32602) (ask handler "tools/call" params)
  in
  check "an unknown tool" (M.call "bye" []);
  check "no name" [];
  check "a list of arguments" [ ("name", `String "greet"); ("arguments", `List []) ];
  check_failed "no arguments" "Invalid arguments:\nname is required"
    (result "no arguments" (ask handler "tools/call" [ ("name", `String "greet") ]))

let structured_results () =
  let pair result =
    Mcp.structured_tool "pair" ~description:"" (Schema.return ())
      ~output:
        Schema.(
          let+ a = field "a" (int ()) and+ b = optional_field "b" (string ()) and+ c = optional_field "c" json in
          (a, b, c))
      (fun _ () -> result)
  in
  let call json = call (on [ pair json ]) "pair" [] in
  let good = call (Ok (`Assoc [ ("a", `Int 1); ("b", `String "x") ])) in
  check_json "for programs" {|{ "a": 1, "b": "x" }|} (at "structuredContent" good);
  check_json "and as text" {|[ { "type": "text", "text": "{\"a\":1,\"b\":\"x\"}" } ]|} (at "content" good);
  check_failed "an error" "no pair" (call (Error "no pair"));
  let log =
    log_of (fun () ->
      List.iter
        (fun (name, json) ->
          check_failed name "The tool failed because of an internal error." (call (Ok json)))
        [ ("another shape", `Assoc [ ("a", `String "1") ]);
          ("a member that nobody has declared", `Assoc [ ("a", `Int 1); ("password", `String "x") ]);
          ("a number that JSON does not have", `Assoc [ ("a", `Int 1); ("c", `Float nan) ]);
          ("a text that is not UTF-8", `Assoc [ ("a", `Int 1); ("c", `String "\xff") ]) ])
  in
  check_log "the log says what is wrong with it" "a must be a whole number" log;
  check_log "and what is too much" "password is not a known field" log

(* A schema that the application has from somewhere else. *)
let json_schemas () =
  let schema =
    Yojson.Safe.from_string
      {|{ "$schema": "https://json-schema.org/draft/2020-12/schema", "type": "object",
          "properties": { "city": { "type": "string" }, "near": { "$ref": "#/$defs/place" } },
          "$defs": { "place": { "type": [ "number", "null" ] } }, "required": [ "city" ] }|}
  in
  let echo =
    Mcp.json_tool "echo" ~title:"Echo" ~description:"Says it again" ~read_only:true schema (fun _ arguments ->
      match arguments with
      | `Assoc [ ("city", `Null) ] -> Error "city has to be a text"
      | _ -> Ok [ Mcp.text (Yojson.Safe.to_string arguments) ])
  in
  let handler = on [ echo ] in
  Alcotest.check M.json "clients get it as it is"
    (`Assoc
      [ ("name", `String "echo"); ("title", `String "Echo"); ("description", `String "Says it again");
        ("inputSchema", schema); ("annotations", `Assoc [ ("readOnlyHint", `Bool true) ]) ])
    (at "tools.0" (result "the list" (ask handler "tools/list" [])));
  let text = at "content.0.text" in
  check_json "the arguments as they came" {|"{\"city\":7,\"b\":[1.5,null]}"|}
    (text (call handler "echo" [ ("city", `Int 7); ("b", `List [ `Float 1.5; `Null ]) ]));
  check_json "no arguments" {|"{}"|}
    (text (result "none" (ask handler "tools/call" [ ("name", `String "echo") ])));
  check_failed "the tool finds a mistake" "city has to be a text" (call handler "echo" [ ("city", `Null) ]);
  let declare schema : unit Mcp.feature = Mcp.json_tool "a" ~description:"" schema (fun _ _ -> Ok []) in
  List.iter
    (fun (name, schema) -> refuses name (fun () -> declare (Yojson.Safe.from_string schema)))
    [ ("anything", "true"); ("a list", "[]"); ("no type", "{}"); ("a text", {|{ "type": "string" }|});
      ("also null", {|{ "type": [ "object", "null" ] }|});
      ( "an argument in a header",
        {|{ "type": "object", "properties": { "a": { "allOf": [ { "x-mcp-header": "Region" } ] } } }|} ) ];
  let with_title title = `Assoc [ ("type", `String "object"); ("title", title) ] in
  refuses "a text that is not UTF-8" (fun () -> declare (with_title (`String "\xff")));
  refuses "a number that JSON does not have" (fun () -> declare (with_title (`Float nan)))

(* The client gets to know nothing about the inside of the application. *)
let failures () =
  let fail _ = failwith "a secret" in
  (* To read an argument runs a function of the application, too. *)
  let argument = Schema.(field "a" (map fail (string ()))) in
  let handler =
    on
      [ Mcp.tool "tool" ~description:"" (Schema.return ()) (fun call () -> fail call);
        Mcp.tool "reading" ~description:"" argument (fun _ () -> Ok []);
        Mcp.resource ~name:"resource" "a://b" fail;
        Mcp.template ~name:"template" "c://{d}" Schema.(field "d" (string ())) (fun call _ -> fail call);
        Mcp.template ~name:"reading" "e://{a}" argument (fun _ () -> None);
        Mcp.prompt "prompt" (Schema.return ()) (fun call () -> fail call);
        Mcp.prompt "reading" argument (fun _ () -> Ok []) ]
  in
  let log =
    log_of (fun () ->
      let failed = "The tool failed because of an internal error." in
      check_failed "a tool" failed (call handler "tool" []);
      check_failed "its argument" failed (call handler "reading" [ ("a", `String "") ]);
      let check name meth params =
        let response = ask handler meth params in
        check_error name ~id:(`Int 1) ~status:200 ~code:(-32603) response;
        check_json name {|"Internal error"|} (at "error.message" (body response))
      in
      check "a resource" "resources/read" [ ("uri", `String "a://b") ];
      check "a template" "resources/read" [ ("uri", `String "c://d") ];
      check "its variable" "resources/read" [ ("uri", `String "e://f") ];
      check "a prompt" "prompts/get" [ ("name", `String "prompt") ];
      check "an argument of one" "prompts/get" (M.call "reading" [ ("a", `String "") ]))
  in
  List.iter
    (fun what -> check_log "the log" (Printf.sprintf "MCP: %s failed: Failure(\"a secret\")" what) log)
    [ "the tool tool"; "the tool reading"; "the resource a://b"; "the resource c://{d}"; "the resource e://{a}";
      "the prompt prompt"; "the prompt reading" ]

let contents () =
  let all =
    Mcp.
      [ text "넷"; image ~mime:"image/png" "\xfb\xff"; audio ~mime:"audio/wav" "RIFF";
        embed ~uri:"a://b" (document ~mime:"text/plain" "c"); embed ~uri:"a://b" (binary "\x00");
        link ~name:"n" "a://b"; link ~title:"t" ~description:"d" ~mime:"m/m" ~name:"n" "a://b" ]
  in
  let tool = Mcp.tool "all" ~description:"" (Schema.return ()) (fun _ () -> Ok all) in
  check_json "every kind"
    {|[ { "type": "text", "text": "넷" },
        { "type": "image", "data": "+/8=", "mimeType": "image/png" },
        { "type": "audio", "data": "UklGRg==", "mimeType": "audio/wav" },
        { "type": "resource", "resource": { "uri": "a://b", "mimeType": "text/plain", "text": "c" } },
        { "type": "resource", "resource": { "uri": "a://b", "blob": "AA==" } },
        { "type": "resource_link", "uri": "a://b", "name": "n" },
        { "type": "resource_link", "uri": "a://b", "name": "n", "title": "t", "description": "d",
          "mimeType": "m/m" } ]|}
    (at "content" (call (on [ tool ]) "all" []));
  let broken = "\xff" in
  List.iter
    (fun (name, make) -> refuses name (fun () : Mcp.content -> make ()))
    [ ("a text", fun () -> Mcp.text broken); ("the type of a picture", fun () -> Mcp.image ~mime:broken "");
      ("a document", fun () -> Mcp.embed ~uri:"a://b" (Mcp.document broken));
      ("the type of a document", fun () -> Mcp.embed ~uri:"a://b" (Mcp.document ~mime:broken ""));
      ("the address of a document", fun () -> Mcp.embed ~uri:broken (Mcp.document ""));
      ("the name of a link", fun () -> Mcp.link ~name:broken "a://b");
      ("the title of a link", fun () -> Mcp.link ~name:"n" ~title:broken "a://b") ];
  let tool =
    Mcp.tool "report" ~description:"" (Schema.return ()) (fun call () ->
      refuses "a message about the progress" (fun () -> Mcp.progress call ~message:broken 1.);
      Ok [ Mcp.text "done" ])
  in
  check_json "the tool goes on" {|"done"|} (at "content.0.text" (call (on [ tool ]) "report" []))

(* Without a connection the work is done before anybody looks at its reports. So
   the client is as slow as it can be, and gets only the last one. *)
let progress () =
  let tool =
    Mcp.tool "work" ~description:"" (Schema.return ()) (fun call () ->
      Mcp.progress call 1. ~total:3.;
      Mcp.progress call 2. ~total:3. ~message:"nearly";
      Ok [ Mcp.text "done" ])
  in
  let handler = on [ tool ] in
  let response = ask handler ~token:(`String "abc") "tools/call" (M.call "work" []) in
  Alcotest.(check (option string)) "an event stream" (Some "text/event-stream")
    (Response.header "content-type" response);
  (match M.events (Response.body_to_string response) with
   | [ report; answer ] ->
     check_json "the last report"
       {|{ "jsonrpc": "2.0", "method": "notifications/progress",
           "params": { "progressToken": "abc", "progress": 2.0, "total": 3.0, "message": "nearly" } }|}
       report;
     check_json "the answer comes last" {|"done"|} (at "result.content.0.text" answer);
     check_json "with its id" "1" (at "id" answer)
   | events -> Alcotest.failf "%d events" (List.length events));
  let response = ask handler "tools/call" (M.call "work" []) in
  check_json "nobody has asked for reports" {|"done"|} (at "result.content.0.text" (body response));
  let reports values =
    let tool =
      Mcp.tool "work" ~description:"" (Schema.return ()) (fun call () ->
        List.iter (Mcp.progress call) values;
        Ok [])
    in
    let response = ask (on [ tool ]) ~token:(`Int 7) "tools/call" (M.call "work" []) in
    let value event = match at "params.progress" event with `Float value -> Some value | _ -> None in
    match Response.header "content-type" response with
    | Some "text/event-stream" -> List.filter_map value (M.events (Response.body_to_string response))
    | _ -> []
  in
  Alcotest.(check (list (list (float 0.)))) "only numbers are sent" [ [ -5. ]; []; []; []; [ 2. ] ]
    (List.map reports [ [ -5. ]; [ nan ]; [ infinity ]; [ neg_infinity ]; [ 1.; nan; 2.; infinity ] ]);
  Alcotest.(check (list (list (float 0.)))) "a lower one does not take the place of a higher one"
    [ [ 10. ]; [ 7. ] ]
    (List.map reports [ [ 10.; 5. ]; [ 3.; 7.; 7.; 6. ] ]);
  let tool =
    Mcp.tool "work" ~description:"" (Schema.return ()) (fun call () ->
      Mcp.progress call 1. ~total:nan;
      Ok [])
  in
  let response = ask (on [ tool ]) ~token:(`Int 7) "tools/call" (M.call "work" []) in
  check_json "an end that is no number is left out" {|{ "progressToken": 7, "progress": 1.0 }|}
    (at "params" (List.hd (M.events (Response.body_to_string response))))

(* -- resources -------------------------------------------------------------- *)

let readme =
  Mcp.resource ~name:"readme" ~title:"Read me" ~description:"What it is" ~mime:"text/markdown" "docs://readme"
    (fun _ -> Some (Mcp.document "# Kirin"))

let order =
  Mcp.template ~name:"order" ~mime:"application/json" "shop://orders/{id}"
    Schema.(field "id" (int ()))
    (fun _ id -> if id = 7 then Some (Mcp.document "{}") else None)

let read handler uri = ask handler "resources/read" [ ("uri", `String uri) ]

let resources () =
  let logo = Mcp.resource ~name:"logo" ~mime:"image/*" "docs://logo" (fun _ -> Some (Mcp.binary ~mime:"image/png" "\x00")) in
  let handler = on [ order; readme; logo ] in
  let result name meth params = result name (ask handler meth params) in
  check_json "the list"
    {|[ { "uri": "docs://readme", "name": "readme", "title": "Read me", "description": "What it is",
          "mimeType": "text/markdown" },
        { "uri": "docs://logo", "name": "logo", "mimeType": "image/*" } ]|}
    (at "resources" (result "resources/list" "resources/list" []));
  check_json "the templates"
    {|[ { "uriTemplate": "shop://orders/{id}", "name": "order", "mimeType": "application/json" } ]|}
    (at "resourceTemplates" (result "templates" "resources/templates/list" []));
  let check name uri expected =
    check_json name expected (at "contents" (result name "resources/read" [ ("uri", `String uri) ]))
  in
  check "a text" "docs://readme"
    {|[ { "uri": "docs://readme", "mimeType": "text/markdown", "text": "# Kirin" } ]|};
  check "bytes that say what they are" "docs://logo"
    {|[ { "uri": "docs://logo", "mimeType": "image/png", "blob": "AA==" } ]|};
  check "one of a template" "shop://orders/7"
    {|[ { "uri": "shop://orders/7", "mimeType": "application/json", "text": "{}" } ]|};
  (* The last one has nothing at all to do with the application. The first one
     may be there, for somebody else. *)
  List.iter
    (fun uri ->
      let response = read handler uri in
      check_error uri ~id:(`Int 1) ~status:200 ~code:(-32602) response;
      Alcotest.check M.json (uri ^ ": the same for all")
        (`Assoc
          [ ("code", `Int (-32602)); ("message", `String "Resource not found");
            ("data", `Assoc [ ("uri", `String uri) ]) ])
        (at "error" (body response)))
    [ "shop://orders/8"; "shop://orders/x"; "docs://readme/"; "nothing" ];
  check_error "no address" ~id:(`Int 1) ~status:200 ~code:(-32602) (ask handler "resources/read" [])

(* What the variables of a template are for an address. *)
let templates () =
  let two address =
    Mcp.template ~name:"two" address
      Schema.(
        let+ a = field "a" (string ()) and+ b = field "b" (string ()) in
        (a, b))
      (fun _ (a, b) -> Some (Mcp.document (a ^ "|" ^ b)))
  in
  let one address =
    Mcp.template ~name:"one" address Schema.(field "a" (string ())) (fun _ a -> Some (Mcp.document a))
  in
  let check template uri expected =
    let found =
      match at "result.contents.0.text" (body (read (on [ template ]) uri)) with
      | `String text -> Some text
      | _ -> None
    in
    Alcotest.(check (option string)) uri expected found
  in
  check (one "x://{a}") "x://1" (Some "1");
  check (one "x://{a}") "x://" None;
  check (one "x://{a}") "x://1/2" None;
  check (one "x://{a}") "x://1%2F%EB%84%B7" (Some "1/넷");
  check (one "x://{a}") "y://1" None;
  check (one "x://{a}/end") "x://1/end" (Some "1");
  check (one "x://{a}/end") "x:///end" None;
  check (one "x://{a}/end") "x://1/end/end" None;
  check (one "x://{a}/end") "x://1" None;
  check (one "x://{+a}") "x://1/../2" (Some "1/../2");
  check (one "x://{+a}") "x://" None;
  check (two "x://{a}/{b}") "x://1/2" (Some "1|2");
  check (two "x://{a}/{b}") "x://1/2/3" None;
  check (two "x://{a}/{+b}") "x://1/2/3" (Some "1|2/3");
  check (two "x://{a}.{b}") "x://1.2.3" (Some "1|2.3");
  check (two "x://{a}.{b}") "x://.1.2" (Some ".1|2");
  check (two "x://{b}-{a}") "x://1-2" (Some "2|1");
  (* The one that is declared first, and a fixed address before all. *)
  let fixed = Mcp.resource ~name:"fixed" "x://1" (fun _ -> Some (Mcp.document "fixed")) in
  let text = at "result.contents.0.text" (body (read (on [ one "x://{a}"; one "x://{+a}"; fixed ]) "x://1")) in
  check_json "a fixed address" {|"fixed"|} text;
  List.iter
    (fun address -> refuses address (fun () -> one address))
    [ "x://a"; "x://{a"; "x://a}"; "x://{a}}"; "x://{{a}"; "x://{}"; "x://{+a}/b"; "x://{a*}"; "x://{?a}";
      "x://{b}"; "x://{a}/{b}"; "x://{a}/{a}"; "x://{a} b"; "{a}"; "/{a}"; "" ];
  List.iter
    (fun address -> refuses address (fun () -> two address))
    [ "x://{a}{b}"; "x://{+a}/{b}"; "x://{+a}{b}" ];
  List.iter
    (fun address -> refuses address (fun () -> Mcp.resource ~name:"r" address (fun _ -> None)))
    [ "readme"; "/readme"; "://readme"; "1://readme"; "a b://c"; "docs://read me"; "docs://\n"; "docs://넷";
      "" ]

(* -- prompts ---------------------------------------------------------------- *)

let review =
  Mcp.prompt "review" ~title:"Review" ~description:"Looks at a text"
    Schema.(
      let+ text = field "text" (string ()) ~description:"What to look at"
      and+ tone = field ~default:"kind" "tone" (enum [ ("kind", "kind"); ("strict", "strict") ])
      and+ lines = optional_field "lines" (int ()) in
      (text, tone, lines))
    (fun _ (text, tone, lines) ->
      let lines = Option.fold lines ~none:"" ~some:(Printf.sprintf " in %d lines") in
      if text = "" then Error "There is nothing to look at: 넷"
      else
        Ok [ Mcp.user (Mcp.text (Printf.sprintf "Be %s%s: %s" tone lines text)); Mcp.assistant (Mcp.text "Yes") ])

let prompts () =
  let broken = Mcp.prompt "broken" (Schema.return ()) (fun _ () -> Error "\xff") in
  let handler = on [ review; Mcp.prompt "plain" (Schema.return ()) (fun _ () -> Ok []); broken ] in
  check_json "the list"
    {|[ { "name": "review", "title": "Review", "description": "Looks at a text",
          "arguments": [ { "name": "text", "description": "What to look at", "required": true },
                         { "name": "tone", "required": false }, { "name": "lines", "required": false } ] },
        { "name": "plain" }, { "name": "broken" } ]|}
    (at "prompts" (result "prompts/list" (ask handler "prompts/list" [])));
  let get arguments = ask handler "prompts/get" (M.call "review" arguments) in
  let result = result "prompts/get" (get [ ("text", `String "abc"); ("lines", `String "3") ]) in
  check_json "the messages"
    {|[ { "role": "user", "content": { "type": "text", "text": "Be kind in 3 lines: abc" } },
        { "role": "assistant", "content": { "type": "text", "text": "Yes" } } ]|}
    (at "messages" result);
  check_json "what it is for" {|"Looks at a text"|} (at "description" result);
  let check name message response =
    check_error name ~id:(`Int 1) ~status:200 ~code:(-32602) response;
    Alcotest.check M.json name (`String message) (at "error.message" (body response))
  in
  check "an argument is missing" "Invalid arguments: text is required" (get []);
  check "arguments that do not fit" "Invalid arguments: tone must be one of: kind, strict\nlines must be a whole number"
    (get [ ("text", `String "abc"); ("tone", `String "loud"); ("lines", `String "x") ]);
  check "arguments are texts" "the argument lines has to be a string" (get [ ("text", `String "abc"); ("lines", `Int 3) ]);
  check "what the prompt finds wrong" "There is nothing to look at: 넷" (get [ ("text", `String "") ]);
  check "an unknown prompt" "Unknown prompt: nothing" (ask handler "prompts/get" (M.call "nothing" []));
  let log =
    log_of (fun () ->
      check_error "an error that nobody could read" ~id:(`Int 1) ~status:200 ~code:(-32603)
        (ask handler "prompts/get" (M.call "broken" [])))
  in
  check_log "the log" "the prompt broken failed" log

let completion () =
  let numbers = List.init 150 (fun i -> (Printf.sprintf "n%03d" i, i)) in
  let many = Mcp.prompt "many" Schema.(field "n" (enum numbers)) (fun _ _ -> Ok []) in
  let sizes = Schema.(nullable (enum [ ("small", 1); ("large", 2) ])) in
  let maybe = Mcp.prompt "maybe" (Schema.optional_field "size" sizes) (fun _ _ -> Ok []) in
  let colour =
    Mcp.template ~name:"colour" "c://{colour}"
      Schema.(field "colour" (enum [ ("red", ()); ("rose", ()); ("blue", ()) ]))
      (fun _ () -> None)
  in
  let handler = on [ review; many; maybe; colour ] in
  let ask kind (name, value) =
    ask handler "completion/complete"
      [ ("ref", `Assoc kind); ("argument", `Assoc [ ("name", `String name); ("value", `String value) ]) ]
  in
  let prompt name = [ ("type", `String "ref/prompt"); ("name", `String name) ] in
  let template uri = [ ("type", `String "ref/resource"); ("uri", `String uri) ] in
  let check name kind argument expected =
    check_json name expected (at "completion" (result name (ask kind argument)))
  in
  check "all" (prompt "review") ("tone", "") {|{ "values": [ "kind", "strict" ], "total": 2, "hasMore": false }|};
  check "one" (prompt "review") ("tone", "s") {|{ "values": [ "strict" ], "total": 1, "hasMore": false }|};
  check "none" (prompt "review") ("tone", "x") {|{ "values": [], "total": 0, "hasMore": false }|};
  check "any text" (prompt "review") ("text", "s") {|{ "values": [], "total": 0, "hasMore": false }|};
  check "one that may be null" (prompt "maybe") ("size", "s") {|{ "values": [ "small" ], "total": 1, "hasMore": false }|};
  check "a variable" (template "c://{colour}") ("colour", "r")
    {|{ "values": [ "red", "rose" ], "total": 2, "hasMore": false }|};
  let hundred = result "a hundred" (ask (prompt "many") ("n", "n0")) in
  check_json "exactly a hundred" "100" (at "completion.total" hundred);
  check_json "that is all of them" "false" (at "completion.hasMore" hundred);
  let result = result "many" (ask (prompt "many") ("n", "n")) in
  Alcotest.(check int) "a hundred at once" 100
    (match at "completion.values" result with `List values -> List.length values | _ -> 0);
  check_json "of how many" "150" (at "completion.total" result);
  check_json "there are more" "true" (at "completion.hasMore" result);
  List.iter
    (fun (name, kind, argument) ->
      check_error name ~id:(`Int 1) ~status:200 ~code:(-32602) (ask kind argument))
    [ ("an unknown prompt", prompt "nothing", ("tone", ""));
      ("an unknown argument", prompt "review", ("nothing", ""));
      ("an unknown template", template "c://red", ("colour", ""));
      ("an unknown kind", [ ("type", `String "ref/tool"); ("name", `String "review") ], ("tone", "")) ]

(* -- the server ------------------------------------------------------------- *)

let discovery () =
  let server =
    Mcp.server ~name:"shop" ~version:"3" ~title:"The shop" ~instructions:"Be nice" [ greet; order ]
  in
  let result = result "discover" (ask (Kirin.router (Mcp.routes server ~access:Mcp.anyone)) "server/discover" []) in
  check_json "all of it"
    {|{ "resultType": "complete", "supportedVersions": [ "2026-07-28" ],
        "capabilities": { "tools": {}, "resources": {}, "completions": {} },
        "instructions": "Be nice", "ttlMs": 60000, "cacheScope": "private",
        "_meta": { "io.modelcontextprotocol/serverInfo":
                     { "name": "shop", "version": "3", "title": "The shop" } } }|}
    result

(* A server says what it has, and knows no method for what it has not. *)
let capabilities () =
  let methods =
    [ ("tools/list", []); ("tools/call", M.call "greet" []); ("resources/list", []);
      ("resources/templates/list", []); ("resources/read", [ ("uri", `String "docs://readme") ]);
      ("prompts/list", []); ("prompts/get", M.call "review" [ ("text", `String "") ]);
      ("completion/complete", []) ]
  in
  let check name features capabilities known =
    let handler = on features in
    check_json name capabilities (at "capabilities" (result name (ask handler "server/discover" [])));
    let is_known (meth, params) =
      let response = ask handler meth params in
      match Response.status_code response with
      | 200 -> true
      | _ -> check_error meth ~id:(`Int 1) ~status:404 ~code:(-32601) response; false
    in
    Alcotest.(check (list string)) name known (List.filter is_known methods |> List.map fst)
  in
  let of_resources = [ "resources/list"; "resources/templates/list"; "resources/read" ] in
  check "nothing" [] "{}" [];
  check "a tool" [ greet ] {|{ "tools": {} }|} [ "tools/list"; "tools/call" ];
  check "a resource" [ readme ] {|{ "resources": {} }|} of_resources;
  check "a template" [ order ] {|{ "resources": {}, "completions": {} }|}
    (of_resources @ [ "completion/complete" ]);
  check "a prompt" [ review ] {|{ "prompts": {}, "completions": {} }|}
    [ "prompts/list"; "prompts/get"; "completion/complete" ]

(* Clients may keep these results for a while. Nobody else may see them. *)
let how_long_results_last () =
  let handler = on [ greet; readme; order; review ] in
  let check meth params seconds =
    let result = result meth (ask handler meth params) in
    Alcotest.check M.json meth (`Int (seconds * 1000)) (at "ttlMs" result);
    check_json meth {|"private"|} (at "cacheScope" result)
  in
  List.iter
    (fun meth -> check meth [] 60)
    [ "server/discover"; "tools/list"; "resources/list"; "resources/templates/list"; "prompts/list" ];
  check "resources/read" [ ("uri", `String "docs://readme") ] 0

let one_page () =
  let handler = on [ greet; readme; review ] in
  List.iter
    (fun meth ->
      check_error meth ~id:(`Int 1) ~status:200 ~code:(-32602) (ask handler meth [ ("cursor", `String "2") ]))
    [ "tools/list"; "resources/list"; "resources/templates/list"; "prompts/list" ]

let declarations () =
  let tool name = Mcp.tool name ~description:"" (Schema.return ()) (fun _ () -> Ok []) in
  let resource uri = Mcp.resource ~name:"r" uri (fun _ -> None) in
  let prompt name = Mcp.prompt name (Schema.return ()) (fun _ () -> Ok []) in
  let template uri = Mcp.template ~name:"t" uri Schema.(field "a" (string ())) (fun _ _ -> None) in
  List.iter
    (fun name -> refuses name (fun () -> tool name))
    [ ""; "with space"; "a/b"; "넷"; String.make 129 'a' ];
  ignore (server [ tool (String.make 128 'a') ] : unit Mcp.t);
  List.iter
    (fun (name, features) -> refuses name (fun () : unit Mcp.t -> server features))
    [ ("two tools", [ tool "a"; tool "b"; tool "a" ]); ("two prompts", [ prompt "a"; prompt "a" ]);
      ("two resources", [ resource "a://b"; resource "a://b" ]);
      ("two templates", [ template "a://{a}"; template "a://{a}" ]) ];
  ignore (server [ tool "a"; prompt "a"; resource "a://a"; resource "a://b" ] : unit Mcp.t);
  let broken = "\xff" in
  let nothing = Schema.return () in
  List.iter
    (fun (name, declare) -> refuses name (fun () : unit Mcp.t -> server [ declare () ]))
    [ ("a description", fun () -> Mcp.tool "a" ~description:broken nothing (fun _ () -> Ok []));
      ( "what a field is for",
        fun () -> Mcp.tool "a" ~description:"" Schema.(field "a" (int ()) ~description:broken) (fun _ _ -> Ok []) );
      ( "a field of a result",
        fun () ->
          Mcp.structured_tool "a" ~description:"" ~output:Schema.(field broken (int ())) nothing (fun _ () ->
            Error "") );
      ("the name of a resource", fun () -> Mcp.resource ~name:broken "a://b" (fun _ -> None));
      ( "a value of a variable",
        fun () -> Mcp.template ~name:"a" "a://{a}" Schema.(field "a" (enum [ (broken, ()) ])) (fun _ () -> None) );
      ("the title of a prompt", fun () -> Mcp.prompt "a" ~title:broken nothing (fun _ () -> Ok []));
      ("an argument", fun () -> Mcp.prompt "a" Schema.(field broken (string ())) (fun _ _ -> Ok [])) ];
  let server ?instructions name : unit Mcp.t = Mcp.server ?instructions ~name ~version:"1" [] in
  refuses "the name of a server" (fun () -> server broken);
  refuses "its instructions" (fun () -> server "a" ~instructions:broken)

(* -- the documentation ------------------------------------------------------ *)

(* The examples of kirin_mcp.mli and of docs/API.md, and as much of an application
   as they need. *)

module Weather = struct
  let find city ~days = if city = "Seoul" then Some (List.init days (fun _ -> "sun")) else None
  let to_string = String.concat ", "
end

let forecast =
  Mcp.tool "forecast" ~description:"The weather of the next days in a city" ~read_only:true
    Kirin.Schema.(
      let+ city = field "city" (string ()) ~description:"in English, such as Seoul"
      and+ days = field ~default:3 "days" (int ~minimum:1 ~maximum:7 ()) in
      (city, days))
    (fun _ (city, days) ->
      match Weather.find city ~days with
      | Some weather -> Ok [ Mcp.text (Weather.to_string weather) ]
      | None -> Error ("There is no weather for " ^ city))

module Users = struct
  type t = { name : string }

  let id user = user.name
  let is_staff user = user.name = "ada"
  let of_token = function
    | "a-token" -> Some { name = "ada" }
    | "b-token" -> Some { name = "bob" }
    | _ -> None
end

module Orders = struct
  let find user id = if Users.id user = "ada" && id = 7 then Some {|{"id":7}|} else None
end

let order_document text = Mcp.document text

module Files = struct
  let of_folder user folder = List.init 3 (Printf.sprintf "%s/%s/%d.txt" (Users.id user) folder)
  let import _ = ()
  let name = Filename.basename
end

let import =
  Mcp.tool "import" ~description:"Imports the files of a folder"
    Kirin.Schema.(field "folder" (string ()))
    (fun call folder ->
      let files = Files.of_folder (Mcp.principal call) folder in
      let total = float_of_int (List.length files) in
      List.iteri
        (fun i file ->
          Files.import file;
          Mcp.progress call ~total ~message:(Files.name file) (float_of_int (i + 1)))
        files;
      Ok [ Mcp.text "Everything is there." ])

let order_of_a_user =
  Mcp.template ~name:"order" "shop://orders/{id}" ~mime:"application/json"
    Kirin.Schema.(field "id" (int ()))
    (fun call id -> Option.map order_document (Orders.find (Mcp.principal call) id))

let oauth =
  { Mcp.resource = "https://shop.example.com/mcp";
    authorization_servers = [ "https://login.example.com" ];
    scopes = [ "orders:read" ] }

let by_token =
  Kirin_auth.Auth.bearer (fun token ->
    Option.to_result (Users.of_token token) ~none:Kirin_auth.Auth.Unknown)

let denied : Kirin_auth.Auth.refusal -> Mcp.denial = function
  | Unknown -> Unauthenticated
  | Forbidden -> Answer (Kirin.problem `Forbidden)
  | Answer response -> Answer response

let access =
  Mcp.access ~oauth ~id:Users.id (fun req ->
    Kirin_auth.Auth.run by_token req |> Result.map_error denied)

let search = Mcp.tool "search" ~description:"" (Kirin.Schema.return ()) (fun _ () -> Ok [])
let refund = Mcp.tool "refund" ~description:"" (Kirin.Schema.return ()) (fun _ () -> Ok [])

let shop =
  let for_everybody = Mcp.server ~name:"shop" ~version:"1.0.0" [ search ] in
  let for_staff = Mcp.server ~name:"shop" ~version:"1.0.0" [ search; refund ] in
  Mcp.server_for (fun user -> if Users.is_staff user then for_staff else for_everybody)

module Baskets = struct
  let all : (string, Users.t * string list) Hashtbl.t = Hashtbl.create 1

  let create ~owner =
    let basket = "the basket of " ^ Users.id owner in
    Hashtbl.replace all basket (owner, []);
    basket

  let add basket ~owner item =
    match Hashtbl.find_opt all basket with
    | Some (its_owner, items) when its_owner = owner -> Hashtbl.replace all basket (owner, item :: items); true
    | Some _ | None -> false
end

let create_basket =
  Mcp.tool "create_basket" ~description:"Begins an empty basket"
    Kirin.Schema.(return ())
    (fun call () -> Ok [ Mcp.text (Baskets.create ~owner:(Mcp.principal call)) ])

let add_item =
  Mcp.tool "add_item" ~description:"Puts something into a basket"
    Kirin.Schema.(
      let+ basket = field "basket" (string ()) ~description:"The answer of create_basket"
      and+ item = field "item" (string ()) in
      (basket, item))
    (fun call (basket, item) ->
      if Baskets.add basket ~owner:(Mcp.principal call) item then Ok [ Mcp.text "It is in the basket." ]
      else Error "There is no such basket. Begin one with create_basket.")

module Plugins = struct
  let there = ref [ create_basket ]
  let tools () = !there
end

let server_with tools = Mcp.server ~name:"plugins" ~version:"1.0.0" tools
let current = Atomic.make (server_with (Plugins.tools ()))
let plugins = Mcp.server_for (fun _ -> Atomic.get current)
let reload () = Atomic.set current (server_with (Plugins.tools ()))

let log (call : Users.t Mcp.finished) =
  let outcome =
    match call.outcome with
    | Answered -> "answered"
    | Failed _ -> "failed"
    | Refused _ -> "refused"
    | Raised _ -> "raised"
    | Cancelled -> "cancelled"
  in
  Kirin.Logger.info "MCP: a call"
    ~ctx:
      [ ("user", `String (Users.id call.principal));
        ("name", `String (Option.value call.name ~default:"unknown"));
        ("outcome", `String outcome); ("seconds", `Float call.seconds) ]

(* What lasts longer than a call, new tools, and a line in the log for each call. *)
let between_two_calls () =
  let handler = Kirin.router (Mcp.routes plugins ~access ~on_finished:log) in
  let call token name arguments =
    result name (ask handler ~headers:[ ("Authorization", "Bearer " ^ token) ] "tools/call" (M.call name arguments))
  in
  let written =
    log_of (fun () ->
      let basket = at "content.0.text" (call "a-token" "create_basket" []) in
      let add token = call token "add_item" [ ("basket", basket); ("item", `String "an apple") ] in
      Plugins.there := [ create_basket; add_item ];
      reload ();
      check_json "a new tool knows the basket" {|"It is in the basket."|} (at "content.0.text" (add "a-token"));
      check_failed "it is not bob's" "There is no such basket. Begin one with create_basket." (add "b-token"))
  in
  List.iter
    (fun wanted -> check_log "a line for each" wanted written)
    [ {|{"user":"ada","name":"create_basket","outcome":"answered",|};
      {|{"user":"ada","name":"add_item","outcome":"answered",|};
      {|{"user":"bob","name":"add_item","outcome":"failed",|} ]

let documentation () =
  let server = Mcp.server ~name:"weather" ~version:"1.0.0" [ forecast ] in
  let handler = Kirin.router (Mcp.routes server ~access:Mcp.anyone) in
  let text arguments = at "content.0.text" (call handler "forecast" arguments) in
  check_json "a tool" {|"sun, sun, sun"|} (text [ ("city", `String "Seoul") ]);
  check_json "another city" {|"There is no weather for Atlantis"|} (text [ ("city", `String "Atlantis") ]);
  let orders = Mcp.server ~name:"shop" ~version:"1.0.0" [ order_of_a_user; import ] in
  let handler = Kirin.router (Mcp.routes orders ~access) in
  let headers = [ ("Authorization", "Bearer a-token") ] in
  let read headers = ask handler ~headers "resources/read" [ ("uri", `String "shop://orders/7") ] in
  check_json "an order" {|"{\"id\":7}"|} (at "result.contents.0.text" (body (read headers)));
  Alcotest.(check int) "for nobody else" 401 (Response.status_code (read []));
  let response = ask handler ~headers ~token:(`Int 1) "tools/call" (M.call "import" [ ("folder", `String "a") ]) in
  (match M.events (Response.body_to_string response) with
   | [ last_report; answer ] ->
     check_json "progress" {|"2.txt"|} (at "params.message" last_report);
     check_json "the end" {|"Everything is there."|} (at "result.content.0.text" answer)
   | events -> Alcotest.failf "%d events" (List.length events));
  let metadata = send handler ~meth:`GET ~path:"/.well-known/oauth-protected-resource/mcp" in
  check_json "where to log in" {|["https://login.example.com"]|} (at "authorization_servers" (body metadata));
  let handler = Kirin.router (Mcp.routes shop ~access) in
  let tools token =
    let list = result token (ask handler ~headers:[ ("Authorization", "Bearer " ^ token) ] "tools/list" []) in
    List.map (fun path -> at path list) [ "tools.0.name"; "tools.1.name" ]
  in
  Alcotest.(check (list M.json)) "for staff" [ `String "search"; `String "refund" ] (tools "a-token");
  Alcotest.(check (list M.json)) "for everybody" [ `String "search"; `Null ] (tools "b-token")

(* What a check can say instead of a user. *)
let who_may_not_call () =
  let ask_when refusal =
    let check = Kirin_auth.Auth.and_then (fun _ -> Error refusal) by_token in
    let access =
      Mcp.access ~oauth ~id:Users.id (fun req -> Kirin_auth.Auth.run check req |> Result.map_error denied)
    in
    let headers = [ ("Authorization", "Bearer a-token") ] in
    ask (Kirin.router (Mcp.routes shop ~access)) ~headers "tools/list" []
  in
  let unknown = ask_when Unknown in
  check_error "nobody knows who it is" ~status:401 ~code:(-32600) unknown;
  Alcotest.(check (option string)) "where to log in"
    (Some
       ({|Bearer error="invalid_token", scope="orders:read", |}
        ^ {|resource_metadata="https://shop.example.com/.well-known/oauth-protected-resource/mcp"|}))
    (Response.header "www-authenticate" unknown);
  let check_as_it_is name expected refusal =
    let response = ask_when refusal in
    Alcotest.(check int) name (Response.status_code expected) (Response.status_code response);
    Alcotest.(check string) name (Response.body_to_string expected) (Response.body_to_string response);
    List.iter
      (fun field ->
        Alcotest.(check (option string)) (name ^ ": " ^ field) (Response.header field expected)
          (Response.header field response))
      [ "retry-after"; "www-authenticate" ]
  in
  (* Without a word about scopes, or the client would only ask for another token. *)
  check_as_it_is "not this user" (Kirin.problem `Forbidden) Forbidden;
  let down = Kirin.problem `Service_unavailable |> Response.with_header "retry-after" "30" in
  check_as_it_is "the database is down" down (Answer down)

(* -------------------------------------------------------------------------- *)

let () =
  let case name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "mcp"
    [ ( "tools",
        [ case "a list" list_of_tools; case "calls" calls; case "structured results" structured_results;
          case "JSON schemas" json_schemas; case "exceptions" failures; case "contents" contents;
          case "progress" progress ] );
      ("resources", [ case "lists and contents" resources; case "templates" templates ]);
      ("prompts", [ case "lists and messages" prompts; case "completion" completion ]);
      ( "server",
        [ case "discovery" discovery; case "capabilities" capabilities;
          case "how long results last" how_long_results_last; case "one page" one_page;
          case "declarations" declarations ] );
      ( "documentation",
        [ case "examples" documentation; case "who may not call" who_may_not_call;
          case "between two calls" between_two_calls ] ) ]
