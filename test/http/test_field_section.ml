module Field_section = Kirin_http.Field_section

let print { Field_section.meth; path; headers } =
  let field (name, value) = Fmt.str " %s=%S" name value in
  Fmt.str "%s %a%s" meth
    Fmt.(option ~none:(any "-") string)
    path
    (String.concat "" (List.map field (Http.Header.to_list headers)))

let get = [ ":method", "GET"; ":scheme", "https"; ":path", "/a?b"; ":authority", "example.com" ]

let check name fields expected =
  Alcotest.(check (result string string)) name expected
    (Result.map print (Field_section.request fields))

let requests () =
  check "a request" (get @ [ "accept", "*/*" ])
    (Ok {|GET /a?b host="example.com" accept="*/*"|});
  check "in another order"
    [ ":path", "/"; ":authority", "a"; ":method", "POST"; ":scheme", "http" ]
    (Ok {|POST / host="a"|});
  check "without an authority"
    [ ":method", "GET"; ":scheme", "https"; ":path", "/"; "host", "a" ]
    (Ok {|GET / host="a"|});
  check "without any host" [ ":method", "GET"; ":scheme", "https"; ":path", "/" ] (Ok "GET /");
  check "Host is the same" (get @ [ "accept", "*/*"; "host", "Example.COM" ])
    (Ok {|GET /a?b host="example.com" accept="*/*"|});
  check "the whole server"
    [ ":method", "OPTIONS"; ":scheme", "https"; ":path", "*"; ":authority", "a" ]
    (Ok {|OPTIONS * host="a"|});
  check "CONNECT" [ ":method", "CONNECT"; ":authority", "a:443" ] (Ok {|CONNECT - host="a:443"|});
  check "a client that takes trailers" (get @ [ "te", "trailers" ])
    (Ok {|GET /a?b host="example.com" te="trailers"|});
  check "values" (get @ [ "x", ""; "x", "\xea\xb0\x80 b"; "x", "a:b" ])
    (Ok "GET /a?b host=\"example.com\" x=\"\" x=\"\\234\\176\\128 b\" x=\"a:b\"")

(* RFC 9113 §8.2.3 *)
let cookies () =
  let check name cookies expected =
    let fields = get @ List.concat_map (fun cookie -> [ "cookie", cookie; "x", "y" ]) cookies in
    match Field_section.request fields with
    | Error reason -> Alcotest.fail reason
    | Ok { headers; _ } ->
      Alcotest.(check (list string)) name expected (Http.Header.get_multi headers "cookie");
      Alcotest.(check int) "the others" (List.length cookies)
        (List.length (Http.Header.get_multi headers "x"))
  in
  check "none" [] [];
  check "one" [ "a=b; c=d" ] [ "a=b; c=d" ];
  check "three" [ "a=b"; "c=d; e=f"; "g=h" ] [ "a=b; c=d; e=f; g=h" ]

let without name = List.remove_assoc name get
let replace name value = (name, value) :: without name

let malformed () =
  let check name fields reason = check name fields (Error reason) in
  check "nothing" [] "a request without :method";
  check "no method" (without ":method") "a request without :method";
  check "no scheme" (without ":scheme") "a request without :scheme";
  check "no path" (without ":path") "a request without :path";
  check "an empty path" (replace ":path" "") ":path is empty";
  check "no method at all" (replace ":method" "") {|"" is not a method|};
  check "two words" (replace ":method" "GET /") {|"GET /" is not a method|};
  check "CONNECT with a path" (replace ":method" "CONNECT") "CONNECT with a scheme or a path";
  check "a method twice" ((":method", "GET") :: get) ":method comes twice";
  check "a path twice" (get @ [ ":path", "/b" ]) ":path comes twice";
  check "an authority twice" ((":authority", "example.com") :: get) ":authority comes twice";
  check "a field of a response" (get @ [ ":status", "200" ]) "a request has no :status";
  check "one that needs a setting"
    (get @ [ ":protocol", "websocket" ])
    "a request has no :protocol";
  check "too late" (("accept", "*/*") :: get)
    {|":method" is not the name of a field, or not here|};
  check "another host" (get @ [ "host", "example.org" ]) "Host is not the same as the authority";
  check "one of two hosts" (get @ [ "host", "example.com"; "host", "example.org" ])
    "Host is not the same as the authority";
  check "capital letters" (get @ [ "Accept", "*/*" ]) "Accept has capital letters";
  check "no name" (get @ [ "", "a" ]) {|"" is not the name of a field, or not here|};
  check "a blank in a name"
    (get @ [ "a b", "c" ])
    {|"a b" is not the name of a field, or not here|};
  check "a line break" (get @ [ "a", "b\r\nc: d" ]) "a has a character that no value may have";
  check "NUL" (get @ [ "a", "b\000" ]) "a has a character that no value may have";
  check "a line break in the path" (replace ":path" "/\n")
    ":path has a character that no value may have";
  check "a blank at the beginning" (get @ [ "a", " b" ])
    "the value of a begins or ends with a blank";
  check "a tab at the end" (get @ [ "a", "b\t" ]) "the value of a begins or ends with a blank";
  check "a blank behind the path" (replace ":path" "/ ")
    "the value of :path begins or ends with a blank";
  check "another te" (get @ [ "te", "gzip" ]) {|te is "gzip"|};
  List.iter
    (fun name -> check name (get @ [ name, "close" ]) ("HTTP/2 has no " ^ name))
    [ "connection"; "keep-alive"; "proxy-connection"; "transfer-encoding"; "upgrade" ]

let trailers () =
  let check name fields expected =
    Alcotest.(check (result unit string)) name expected (Field_section.trailers fields)
  in
  check "none" [] (Ok ());
  check "some" [ "a", "b"; "grpc-status", "0" ] (Ok ());
  check "a path" [ "a", "b"; ":path", "/" ]
    (Error {|":path" is not the name of a field, or not here|});
  check "capital letters" [ "A", "b" ] (Error "A has capital letters")

let responses () =
  Alcotest.(check (list (pair string string)))
    "fields"
    [ ":status", "204"; "set-cookie", "a=b"; "set-cookie", "c=d"; "x-a", "b  c" ]
    (Field_section.response `No_content
       [
         "Set-Cookie", "a=b"; "Connection", "close"; "Set-Cookie", "c=d"; "Keep-Alive", "timeout=5";
         "Transfer-Encoding", "chunked"; "Upgrade", "websocket"; "X-A", " b  c\t";
         "Proxy-Connection", "close";
       ])

let tests =
  [
    Alcotest.test_case "requests" `Quick requests;
    Alcotest.test_case "cookies" `Quick cookies;
    Alcotest.test_case "malformed requests" `Quick malformed;
    Alcotest.test_case "trailers" `Quick trailers;
    Alcotest.test_case "responses" `Quick responses;
  ]
