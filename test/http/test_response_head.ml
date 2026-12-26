module Head = Kirin_http.Response_head

let error = Alcotest.testable Head.pp_error ( = )

(* The version, the status and the fields. *)
let plain (head : Head.t) =
  let version = match head.version with `HTTP_1_0 -> "1.0" | `HTTP_1_1 -> "1.1" in
  version, Http.Status.to_int head.status, Http.Header.to_list head.headers

let head = Alcotest.(triple string int (list (pair string string)))
let read ?(cuts = []) text = Head.read (Wire.reader (Wire.split cuts text))
let read_plain text = Result.map plain (read text)

let check text expected =
  Alcotest.(check (result head error)) (Printf.sprintf "%S" text) expected (read_plain text)

let refuses text error = check text (Error error)
let lines l = String.concat "\r\n" l ^ "\r\n\r\n"
let example = "1.1", 200, [ ("Date", "x"); ("Server", "a b") ]
let example_wire = lines [ "HTTP/1.1 200 OK"; "Date: x"; "Server: \ta b " ]

let well_formed () =
  check example_wire (Ok example);
  check (lines [ "HTTP/1.0 404 Not Found" ]) (Ok ("1.0", 404, []));
  check (lines [ "HTTP/1.1 204 " ]) (Ok ("1.1", 204, []));
  (* RFC 9112 §4 has the space without a reason too, but some servers leave it out. *)
  check (lines [ "HTTP/1.1 204" ]) (Ok ("1.1", 204, []));
  check (lines [ "HTTP/1.1 200 \xea\xb0\x80\t!" ]) (Ok ("1.1", 200, []));
  check (lines [ "HTTP/1.1 599 a" ]) (Ok ("1.1", 599, []));
  check (lines [ "HTTP/1.9 200 OK" ]) (Ok ("1.1", 200, []))

let pieces () =
  let body = "body\r\n\r\n" in
  let wire = example_wire ^ body in
  for cut = 1 to String.length wire - 1 do
    let r = Wire.reader (Wire.split [ cut ] wire) in
    Alcotest.(check (result head error)) (Printf.sprintf "cut at %d" cut) (Ok example)
      (Result.map plain (Head.read r));
    Alcotest.(check string) "the body stays" body (Wire.rest r)
  done

let ends_early () =
  for length = 0 to String.length example_wire - 1 do
    match read (String.sub example_wire 0 length) with
    | exception End_of_file -> ()
    | Ok _ | Error _ -> Alcotest.failf "a head after %d bytes" length
  done

let malformed () =
  refuses "HTTP/1.1 200 OK\nA: b\n\n" Bad_line_end;
  refuses "HTTP/1.1 200 OK\r\nA: b\n\r\n" Bad_line_end;
  List.iter
    (fun line -> refuses (lines [ line ]) Bad_status_line)
    [
      "HTTP/1.1"; "HTTP/1.1 "; "HTTP/1.1  200 OK"; "HTTP/1.1 20 OK"; "HTTP/1.1 2000 OK";
      "HTTP/1.1 099 OK"; "HTTP/1.1 +20 OK"; "HTTP/1.1 0x2 OK"; "HTTP/1.1 200OK"; "HTTP/1.1\t200 OK";
      "HTTP/1.1 OK 200"; " HTTP/1.1 200 OK"; "http/1.1 200 OK"; "HTTP/2 200"; "ICY 200 OK";
      "HTTP/1.1 200 a\x00b"; "HTTP/1.1 200 a\rb"; "GET / HTTP/1.1";
    ];
  refuses (lines [ "HTTP/2.0 200 OK" ]) Unsupported_version;
  refuses (lines [ "HTTP/0.9 200 OK" ]) Unsupported_version;
  List.iter
    (fun field -> refuses (lines [ "HTTP/1.1 200 OK"; "A: b"; field ]) Bad_field)
    [ "a"; "a : b"; " continued"; "\tcontinued"; ": b"; "a: b\x00"; "a: b\rc" ]

let limits () =
  let with_fields n = lines ("HTTP/1.1 200 OK" :: List.init n (Printf.sprintf "a%d: b")) in
  let allowed = Kirin_http.Head_text.max_fields in
  Alcotest.(check bool) "as many fields as allowed" true (Result.is_ok (read (with_fields allowed)));
  refuses (with_fields (allowed + 1)) Too_many_fields;
  let fill = String.make Wire.max_size 'a' in
  refuses ("HTTP/1.1 200 " ^ fill) Too_long;
  refuses ("HTTP/1.1 200 OK\r\nA: " ^ fill) Too_long

(* {1 The end of the body} *)

let ending =
  Alcotest.testable
    (fun ppf -> function
      | Head.No_body -> Fmt.string ppf "No_body"
      | Framed (Length n) -> Fmt.pf ppf "Length %d" n
      | Framed Chunked -> Fmt.string ppf "Chunked"
      | With_connection -> Fmt.string ppf "With_connection")
    ( = )

let framing_error = Alcotest.testable Kirin_http.Framing.pp_error ( = )

let of_lines l =
  match read (lines l) with
  | Ok head -> head
  | Error e -> Alcotest.failf "%a" Head.pp_error e

let endings () =
  let check ?(meth = `GET) l expected =
    Alcotest.(check (result ending framing_error))
      (String.concat " | " (Http.Method.to_string meth :: l))
      expected
      (Head.ending ~meth (of_lines l))
  in
  let sized = "Content-Length: 5" and chunked = "Transfer-Encoding: chunked" in
  check [ "HTTP/1.1 200 OK"; sized ] (Ok (Framed (Length 5)));
  check ~meth:`POST [ "HTTP/1.1 500 No"; sized ] (Ok (Framed (Length 5)));
  check [ "HTTP/1.1 200 OK"; "Content-Length: 0" ] (Ok (Framed (Length 0)));
  check [ "HTTP/1.1 200 OK"; chunked ] (Ok (Framed Chunked));
  check [ "HTTP/1.1 200 OK" ] (Ok With_connection);
  check [ "HTTP/1.0 200 OK" ] (Ok With_connection);
  (* What the fields say about a body that is not there is not looked at. *)
  List.iter
    (fun fields ->
      check ~meth:`HEAD ("HTTP/1.1 200 OK" :: fields) (Ok No_body);
      List.iter
        (fun line -> check (line :: fields) (Ok No_body))
        [ "HTTP/1.1 103 Early Hints"; "HTTP/1.1 204 No Content"; "HTTP/1.1 304 Not Modified" ])
    [ []; [ sized ]; [ chunked ]; [ sized; chunked ] ];
  check [ "HTTP/1.1 200 OK"; sized; sized ] (Error Bad_length);
  check [ "HTTP/1.1 200 OK"; "Content-Length: 5, 5" ] (Error Bad_length);
  check [ "HTTP/1.1 200 OK"; sized; chunked ] (Error Bad_coding);
  check [ "HTTP/1.1 200 OK"; "Transfer-Encoding: gzip" ] (Error Bad_coding);
  check [ "HTTP/1.1 200 OK"; "Transfer-Encoding: gzip, chunked" ] (Error Unsupported_coding);
  check [ "HTTP/1.0 200 OK"; chunked ] (Error Bad_coding)

let connection_kept () =
  let check l expected =
    Alcotest.(check bool) (String.concat " | " l) expected (Head.keeps_connection (of_lines l))
  in
  check [ "HTTP/1.1 200 OK" ] true;
  check [ "HTTP/1.1 200 OK"; "Connection: close" ] false;
  check [ "HTTP/1.1 200 OK"; "Connection: Keep-Alive, Close" ] false;
  check [ "HTTP/1.0 200 OK" ] false;
  check [ "HTTP/1.0 200 OK"; "Connection: keep-alive" ] true

let tests =
  [
    Alcotest.test_case "well-formed" `Quick well_formed;
    Alcotest.test_case "in pieces" `Quick pieces;
    Alcotest.test_case "ends early" `Quick ends_early;
    Alcotest.test_case "malformed" `Quick malformed;
    Alcotest.test_case "limits" `Quick limits;
    Alcotest.test_case "where the body ends" `Quick endings;
    Alcotest.test_case "whether the connection is kept" `Quick connection_kept;
  ]
