module Head = Kirin_http.Head
module Target = Kirin_http.Target

let error = Alcotest.testable Head.pp_error ( = )

(* A head as plain values. *)
type plain = {
  meth : string;
  path : string;  (* "*" for the whole server *)
  authority : string option;
  version : Head.version;
  headers : (string * string) list;
}

let plain (h : Head.t) =
  {
    meth = Http.Method.to_string h.meth;
    path =
      (match h.target with
       | Whole_server -> "*"
       | Resource { path; query = None; _ } -> path
       | Resource { path; query = Some q; _ } -> path ^ "?" ^ q);
    authority = h.authority;
    version = h.version;
    headers = Http.Header.to_list h.headers;
  }

let version_to_string : Head.version -> string = function
  | `HTTP_1_0 -> "HTTP/1.0"
  | `HTTP_1_1 -> "HTTP/1.1"
  | `HTTP_2 -> "HTTP/2"

let pp_plain ppf p =
  Fmt.pf ppf "%s %S %a %s %a" p.meth p.path
    Fmt.(option ~none:(any "-") Dump.string) p.authority (version_to_string p.version)
    Fmt.Dump.(list (pair string string)) p.headers

let head = Alcotest.testable pp_plain ( = )

let read_next r = Result.map snd (Head.read r)
let read ?(cuts = []) s = read_next (Wire.reader (Wire.split cuts s))
let read_plain ?cuts s = Result.map plain (read ?cuts s)

let check s expected =
  Alcotest.(check (result head error)) (Printf.sprintf "%S" s) expected (read_plain s)

let refuses s e = check s (Error e)
let lines l = String.concat "\r\n" l ^ "\r\n\r\n"

let example =
  { meth = "GET"; path = "/a?b"; authority = Some "example.com"; version = `HTTP_1_1;
    headers = [ ("Host", "example.com"); ("Accept", "*/*") ] }

let example_wire = lines [ "GET /a?b HTTP/1.1"; "Host: example.com"; "Accept: */*" ]

let well_formed () =
  check example_wire (Ok example);
  check (lines [ "GET /a?b HTTP/1.1"; "Host:example.com"; "Accept: \t*/* \t" ]) (Ok example);
  check
    (lines [ "OPTIONS * HTTP/1.1"; "Host: a" ])
    (Ok { meth = "OPTIONS"; path = "*"; authority = Some "a"; version = `HTTP_1_1; headers = [ ("Host", "a") ] });
  check
    (lines [ "PROPFIND / HTTP/1.1"; "Host: a"; "X: "; "x: \xea\xb0\x80"; "X-A:b:c" ])
    (Ok { meth = "PROPFIND"; path = "/"; authority = Some "a"; version = `HTTP_1_1;
          headers = [ ("Host", "a"); ("X", ""); ("x", "\xea\xb0\x80"); ("X-A", "b:c") ] })

(* The head ends in the same place however it arrives, and what follows stays
   in the connection. *)
let pieces () =
  let body = "body\r\n\r\n" in
  let wire = example_wire ^ body in
  let read_and_rest pieces =
    let r = Wire.reader pieces in
    let h = read_next r in
    Result.map plain h, Wire.rest r
  in
  for cut = 1 to String.length wire - 1 do
    let h, rest = read_and_rest (Wire.split [ cut ] wire) in
    Alcotest.(check (result head error)) (Printf.sprintf "cut at %d" cut) (Ok example) h;
    Alcotest.(check string) "the body stays" body rest
  done;
  let h, rest = read_and_rest (List.map (String.make 1) (List.of_seq (String.to_seq wire))) in
  Alcotest.(check (result head error)) "byte by byte" (Ok example) h;
  Alcotest.(check string) "the body stays" body rest

let one_after_another () =
  let r = Wire.reader [ example_wire ^ "\r\n" ^ example_wire ] in
  let next () = Result.map plain (read_next r) in
  Alcotest.(check (result head error)) "first" (Ok example) (next ());
  Alcotest.(check (result head error)) "second, after an empty line" (Ok example) (next ());
  Alcotest.check_raises "then the connection ends" End_of_file (fun () -> ignore (next ()))

let ends_early () =
  for length = 0 to String.length example_wire - 1 do
    match read (String.sub example_wire 0 length) with
    | exception End_of_file -> ()
    | Ok _ | Error _ -> Alcotest.failf "an answer after %d bytes" length
  done

let line_ends () =
  refuses "GET / HTTP/1.1\nHost: a\n\n" Bad_line_end;
  refuses "GET / HTTP/1.1\r\nHost: a\n\r\n" Bad_line_end;
  refuses "GET / HTTP/1.1\r\nHost: a\r\n\n" Bad_line_end;
  refuses "\nGET / HTTP/1.1\r\nHost: a\r\n\r\n" Bad_line_end;
  (* One empty line may come first, not two. *)
  check ("\r\n" ^ example_wire) (Ok example);
  refuses ("\r\n\r\n" ^ example_wire) Bad_request_line;
  refuses "GET / HTTP/1.1\r\nHost: a\rb\r\n\r\n" Bad_field;
  refuses "GET / HTTP/1.1\r\nHost: a\r\r\n\r\n" Bad_field

let request_lines () =
  let line l e = refuses (lines [ l; "Host: a" ]) e in
  List.iter
    (fun l -> line l Bad_request_line)
    [ "GET"; "GET /"; "GET  / HTTP/1.1"; "GET /  HTTP/1.1"; " GET / HTTP/1.1"; "GET / HTTP/1.1 ";
      "GET\t/ HTTP/1.1"; "GET / HTTP/1.10"; "GET / http/1.1"; "GET / HTTP/11"; "GET / HTTP/1,1";
      "G(T / HTTP/1.1"; "GET: / HTTP/1.1"; "\xea\xb0\x80 / HTTP/1.1"; "GET /a b HTTP/1.1"; "GET / HTTP/a.1" ];
  line "GET a HTTP/1.1" (Bad_target Unknown_form);
  line "GET * HTTP/1.1" (Bad_target Unknown_form);
  line "GET /a/../b HTTP/1.1" (Bad_target Dot_segment);
  line "CONNECT a:443 HTTP/1.1" Unsupported_method;
  line "GET / HTTP/2.0" Unsupported_version;
  line "GET / HTTP/0.9" Unsupported_version;
  line "PRI * HTTP/2.0" Unsupported_version;
  match read_plain (lines [ "GET / HTTP/1.7"; "Host: a" ]) with
  | Ok { version = `HTTP_1_1; _ } -> ()
  | Ok _ | Error _ -> Alcotest.fail "a later 1.x is read as 1.1"

let fields () =
  let field f = refuses (lines [ "GET / HTTP/1.1"; "Host: a"; f ]) Bad_field in
  List.iter field
    [ "a"; ": a"; "a : b"; " a: b"; "\ta: b"; "a b: c"; "a\x00: b"; "a: b\x00"; "a: \x01"; "a: b\x7f";
      "a: b\x0b"; "\xea: b"; "a\t: b"; "a(: b"; "\"a\": b" ];
  (* A value continued on the next line. *)
  refuses "GET / HTTP/1.1\r\nHost: a\r\nX: a\r\n b\r\n\r\n" Bad_field

(* RFC 9110 §7.8. A handler cannot take such a request for an upgrade. *)
let upgrades_in_http_1_0 () =
  let read version =
    read_plain
      (lines [ "GET / HTTP/" ^ version; "Host: a"; "Upgrade: x"; "uPGRADE: y"; "Connection: upgrade" ])
    |> Result.map (fun h -> List.map fst h.headers)
  in
  let check name version expected =
    Alcotest.(check (result (list string) error)) name (Ok expected) (read version)
  in
  check "asked for in HTTP/1.1" "1.1" [ "Host"; "Upgrade"; "uPGRADE"; "Connection" ];
  check "ignored in HTTP/1.0" "1.0" [ "Host"; "Connection" ]

let hosts () =
  let read l = Result.map (fun h -> h.authority) (read_plain (lines l)) in
  let check name expected l =
    Alcotest.(check (result (option string) error)) name expected (read l)
  in
  check "missing" (Error Head.Bad_host) [ "GET / HTTP/1.1" ];
  check "two" (Error Head.Bad_host) [ "GET / HTTP/1.1"; "Host: a"; "Host: a" ];
  check "two, in different case" (Error Head.Bad_host) [ "GET / HTTP/1.1"; "Host: a"; "hOST: b" ];
  check "malformed" (Error Head.Bad_host) [ "GET / HTTP/1.1"; "Host: a/b" ];
  check "a list" (Error Head.Bad_host) [ "GET / HTTP/1.1"; "Host: a, b" ];
  check "empty" (Ok None) [ "GET / HTTP/1.1"; "Host:" ];
  check "none in HTTP/1.0" (Ok None) [ "GET / HTTP/1.0" ];
  check "two in HTTP/1.0" (Error Head.Bad_host) [ "GET / HTTP/1.0"; "Host: a"; "Host: a" ];
  check "missing next to an absolute target" (Error Head.Bad_host) [ "GET http://a/ HTTP/1.1" ];
  Alcotest.(check (result head error))
    "an absolute target replaces it"
    (Ok { meth = "GET"; path = "/x"; authority = Some "b:1"; version = `HTTP_1_1;
          headers = [ ("A", "1"); ("host", "b:1"); ("B", "2") ] })
    (read_plain (lines [ "GET http://b:1/x HTTP/1.1"; "A: 1"; "Host: a"; "B: 2" ]))

let limits () =
  let many n = List.init n (fun i -> Printf.sprintf "a%d: b" i) in
  let with_fields n = lines ("GET / HTTP/1.1" :: "Host: a" :: many (n - 1)) in
  Alcotest.(check bool) "as many fields as allowed" true (Result.is_ok (read (with_fields Head.max_fields)));
  refuses (with_fields (Head.max_fields + 1)) Too_many_fields;
  let fill n = String.make n 'a' in
  refuses ("GET /" ^ fill Wire.max_size ^ " HTTP/1.1\r\n") Target_too_long;
  refuses ("GET / HTTP/1.1\r\nHost: " ^ fill Wire.max_size) Fields_too_long;
  (* Exactly as long as the buffer. *)
  let frame = String.length (lines [ "GET / HTTP/1.1"; "Host: a"; "B: " ]) in
  let head_of size = lines [ "GET / HTTP/1.1"; "Host: a"; "B: " ^ fill (size - frame) ] in
  Alcotest.(check bool) "fits" true (Result.is_ok (read (head_of Wire.max_size)));
  refuses (head_of (Wire.max_size + 1)) Fields_too_long

let asks_for name question answers =
  Alcotest.test_case name `Quick (fun () ->
    List.iter
      (fun (l, expected) ->
        match Head.read (Wire.reader [ lines l ]) with
        | Ok (version, h) ->
          Alcotest.(check bool) (String.concat " | " l) expected (question version h)
        | Error e -> Alcotest.failf "%a" Head.pp_error e)
      answers)

let connection_kept =
  asks_for "whether the connection is kept" (fun version (h : Head.t) ->
    Kirin_http.Head_text.keeps_connection version h.headers)
    [
      ([ "GET / HTTP/1.1"; "Host: a" ], true);
      ([ "GET / HTTP/1.1"; "Host: a"; "Connection: close" ], false);
      ([ "GET / HTTP/1.1"; "Host: a"; "Connection: Close" ], false);
      ([ "GET / HTTP/1.1"; "Host: a"; "Connection: keep-alive, close" ], false);
      ([ "GET / HTTP/1.1"; "Host: a"; "Connection: a"; "Connection: close" ], false);
      ([ "GET / HTTP/1.1"; "Host: a"; "Connection: closed" ], true);
      ([ "GET / HTTP/1.0" ], false);
      ([ "GET / HTTP/1.0"; "Connection: Keep-Alive" ], true);
      ([ "GET / HTTP/1.0"; "Connection: keep-alive, close" ], false);
    ]

let continue_expected =
  asks_for "whether the client waits for 100 Continue" (fun _ h -> Head.expects_continue h)
    [
      ([ "POST / HTTP/1.1"; "Host: a"; "Expect: 100-Continue" ], true);
      ([ "POST / HTTP/1.1"; "Host: a" ], false);
      ([ "POST / HTTP/1.1"; "Host: a"; "Expect: 200-ok" ], false);
      ([ "POST / HTTP/1.0"; "Expect: 100-continue" ], false);
    ]

(* HTTP/2 *)
let made_of_fields () =
  let check name fields expected =
    Alcotest.(check (result head error)) name expected
      (Result.map plain (Head.of_fields fields))
  in
  let request ?(meth = "GET") path =
    [ ":method", meth; ":scheme", "https"; ":path", path; ":authority", "example.com" ]
  in
  let host = "host", "example.com" in
  check "a request" (request "/a?b" @ [ "accept", "*/*" ])
    (Ok { example with version = `HTTP_2; headers = [ host; "accept", "*/*" ] });
  check "for the whole server" (request ~meth:"OPTIONS" "*")
    (Ok { example with meth = "OPTIONS"; path = "*"; version = `HTTP_2; headers = [ host ] });
  let with_authority authority =
    [ ":method", "GET"; ":scheme", "https"; ":path", "/" ] @ authority
  in
  check "no host" (with_authority []) (Error Bad_host);
  check "a host that is none" (with_authority [ ":authority", "a/b" ]) (Error Bad_host);
  check "a host with a user" (with_authority [ ":authority", "me@a" ]) (Error Bad_host);
  check "Host alone" (with_authority [ "host", "a" ])
    (Ok
       {
         meth = "GET"; path = "/"; authority = Some "a"; version = `HTTP_2;
         headers = [ "host", "a" ];
       });
  check "a path without a slash" (request "a") (Error (Bad_target Unknown_form));
  check "a path with a host" (request "http://example.com/a") (Error (Bad_target Unknown_form));
  check "a path that climbs" (request "/../a") (Error (Bad_target Dot_segment));
  check "CONNECT" [ ":method", "CONNECT"; ":authority", "a:1" ] (Error Unsupported_method);
  check "malformed" (request "/" @ [ "Accept", "*/*" ])
    (Error (Malformed "Accept has capital letters"));
  let many n = List.init n (fun i -> Fmt.str "x-%d" i, "1") in
  let is_ok fields = Result.is_ok (Head.of_fields (request "/" @ fields)) in
  Alcotest.(check bool) "as many fields as there may be" true (is_ok (many (Head.max_fields - 1)));
  check "one more" (request "/" @ many Head.max_fields) (Error Too_many_fields);
  Alcotest.(check bool) "cookies are one field" true
    (is_ok (List.init 200 (fun i -> "cookie", Fmt.str "a%d=1" i)))

let error_statuses () =
  List.iter
    (fun (e, expected) ->
      Alcotest.(check int) (Fmt.str "%a" Head.pp_error e) expected
        (Http.Status.to_int (Head.error_status e)))
    [
      (Head.Bad_line_end, 400); (Bad_request_line, 400); (Bad_target Dot_segment, 400);
      (Bad_field, 400); (Bad_host, 400); (Too_many_fields, 431); (Target_too_long, 414);
      (Fields_too_long, 431); (Unsupported_method, 501); (Unsupported_version, 505);
      (Malformed "why", 400);
    ]

(* The grammar of RFC 9112 §3 and §5 a second time, as regular expressions,
   for heads without an absolute target. *)
module Grammar = struct
  let token = "[]!#$%&'*+.^_`|~0-9A-Za-z-]+"
  let token = Str.global_replace (Str.regexp_string "[]!") "[!" token

  let request_line = Str.regexp ("^\\(" ^ token ^ "\\) \\([^ ]+\\) HTTP/\\([0-9]\\)\\.\\([0-9]\\)$")
  let field = Str.regexp ("^\\(" ^ token ^ "\\):\\(.*\\)$")

  let is_control c = (c < ' ' && c <> '\t') || c = '\x7f'
  let blanks = Str.regexp "^[ \t]+\\|[ \t]+$"

  let whole re s = Str.string_match re s 0 && Str.match_end () = String.length s

  (* The fields and the request line, or [None]. *)
  let read s =
    match String.length s >= 4 && String.sub s (String.length s - 4) 4 = "\r\n\r\n" with
    | false -> None
    | true -> (
        let lines = Str.split_delim (Str.regexp_string "\r\n") (String.sub s 0 (String.length s - 4)) in
        let is_line l = not (String.contains l '\r' || String.contains l '\n') in
        match lines with
        | first :: fields when List.for_all is_line lines && whole request_line first ->
          let group n = Str.matched_group n first in
          let meth = group 1 and target = group 2 and major = group 3 and minor = group 4 in
          let field l =
            if whole field l then
              let name = Str.matched_group 1 l and value = Str.matched_group 2 l in
              if String.exists is_control value then None
              else Some (name, Str.global_replace blanks "" value)
            else None
          in
          let fields = List.map field fields in
          if List.for_all Option.is_some fields then
            Some (meth, target, major, minor, List.filter_map Fun.id fields)
          else None
        | _ -> None)
end

let gen_head =
  QCheck2.Gen.(
    let one_of = Wire.one_of and mostly = Wire.mostly in
    let meth = mostly 8 (one_of [ "GET"; "POST"; "x-y" ]) ~unusual:(one_of [ ""; "G T"; "GET\t"; "G:" ]) in
    let target =
      mostly 8 (one_of [ "/"; "/a"; "/a?b=c" ]) ~unusual:(one_of [ ""; "a"; "/a b"; "/\x01"; "/#" ])
    in
    let version =
      mostly 12 (one_of [ "HTTP/1.1"; "HTTP/1.0" ])
        ~unusual:(one_of [ "HTTP/2.0"; "HTTP/1.9"; "http/1.1"; "HTTP/1"; "" ])
    in
    let sep = mostly 20 (pure " ") ~unusual:(one_of [ "  "; "\t"; "" ]) in
    let eol = mostly 40 (pure "\r\n") ~unusual:(one_of [ "\n"; "\r"; "\r\r\n"; "\r\n\r\n"; "" ]) in
    let name =
      mostly 12 (one_of [ "A"; "x-b"; "Accept"; "1" ])
        ~unusual:(one_of [ "a b"; ""; " a"; "a "; "\xff"; "a\x00" ])
    in
    let value =
      mostly 12 (one_of [ "b"; " b "; "\tb"; ""; "b, c"; "b:c"; "\xff" ])
        ~unusual:(one_of [ "\x00"; "\x7f"; "b\x0bc"; "\r" ])
    in
    let field = map3 (fun n v e -> n ^ ":" ^ v ^ e) name value eol in
    let host = mostly 12 (map (fun e -> "Host: a" ^ e) eol) ~unusual:(pure "") in
    let* m = meth and* s1 = sep and* t = target and* s2 = sep and* v = version and* e = eol in
    let* h = host and* fs = list_size (int_range 0 5) field and* last = eol in
    pure (m ^ s1 ^ t ^ s2 ^ v ^ e ^ h ^ String.concat "" fs ^ last))

(* What the reader makes of [s], next to what the grammar says about the bytes
   it took. *)
let agrees_with_the_grammar =
  QCheck2.Test.make ~name:"the reader and the grammar agree" ~count:10_000
    ~print:(fun (s, _) -> Printf.sprintf "%S" s)
    QCheck2.Gen.(pair gen_head (list_size (int_range 0 4) (int_range 0 80)))
    (fun (s, cuts) ->
      let r = Wire.reader (Wire.split cuts s) in
      match read_next r with
      | exception End_of_file ->
        (* No complete head: no empty line before a bare line feed. *)
        true
      | result -> (
          let taken = String.length s - String.length (Wire.rest r) in
          match result with
          | Ok h -> (
              let skipped = if String.starts_with ~prefix:"\r\n" s then 2 else 0 in
              let h = plain h in
              match Grammar.read (String.sub s skipped (taken - skipped)) with
              | None -> QCheck2.Test.fail_report "accepted against the grammar"
              | Some (meth, target, major, minor, fields) ->
                meth = h.meth && target = h.path && major = "1"
                && (minor = "0") = (h.version = `HTTP_1_0)
                && fields = h.headers)
          | Error (Head.Bad_target _ | Bad_host | Unsupported_version | Too_many_fields
                  | Unsupported_method | Target_too_long | Fields_too_long) -> true
          | Error (Malformed _) -> QCheck2.Test.fail_report "an error of HTTP/2"
          | Error (Bad_line_end | Bad_request_line | Bad_field) -> (
              (* Then the grammar refuses the head up to its first empty line. *)
              let skipped = if String.starts_with ~prefix:"\r\n" s then 2 else 0 in
              let s = String.sub s skipped (String.length s - skipped) in
              match Str.search_forward (Str.regexp_string "\r\n\r\n") s 0 with
              | exception Not_found -> true
              | at -> (
                  match Grammar.read (String.sub s 0 (at + 4)) with
                  | None -> true
                  | Some _ -> QCheck2.Test.fail_report "refused against the grammar"))))

let tests =
  [
    Alcotest.test_case "well-formed heads" `Quick well_formed;
    Alcotest.test_case "a head in pieces" `Quick pieces;
    Alcotest.test_case "one head after another" `Quick one_after_another;
    Alcotest.test_case "a connection that ends inside a head" `Quick ends_early;
    Alcotest.test_case "line ends" `Quick line_ends;
    Alcotest.test_case "request lines" `Quick request_lines;
    Alcotest.test_case "malformed fields" `Quick fields;
    Alcotest.test_case "upgrades in HTTP/1.0" `Quick upgrades_in_http_1_0;
    Alcotest.test_case "Host" `Quick hosts;
    Alcotest.test_case "limits" `Quick limits;
    connection_kept;
    continue_expected;
    Alcotest.test_case "made of fields" `Quick made_of_fields;
    Alcotest.test_case "statuses of the errors" `Quick error_statuses;
    QCheck_alcotest.to_alcotest agrees_with_the_grammar;
  ]
