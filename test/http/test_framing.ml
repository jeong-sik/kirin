module Framing = Kirin_http.Framing
module Head = Kirin_http.Head

let framing =
  Alcotest.testable
    (fun ppf -> function
      | Framing.Length n -> Fmt.pf ppf "Length %d" n
      | Chunked -> Fmt.string ppf "Chunked")
    ( = )

let error = Alcotest.testable Framing.pp_error ( = )

let of_fields ?(meth = "POST") ?(version = "HTTP/1.1") fields =
  let wire = String.concat "\r\n" ((meth ^ " / " ^ version) :: "Host: a" :: fields) ^ "\r\n\r\n" in
  match Head.read (Wire.reader [ wire ]) with
  | Ok (version, head) -> Framing.of_request version head.headers
  | Error e -> Alcotest.failf "%a" Head.pp_error e

let check ?meth ?version fields expected =
  Alcotest.(check (result framing error))
    (String.concat " | " (Option.to_list meth @ Option.to_list version @ fields))
    expected
    (of_fields ?meth ?version fields)

let no_body () =
  List.iter
    (fun meth -> check ~meth [] (Ok (Length 0)))
    [ "GET"; "HEAD"; "POST"; "PUT"; "PATCH"; "DELETE"; "OPTIONS"; "QUERY" ]

let lengths () =
  check [ "Content-Length: 5" ] (Ok (Length 5));
  check ~meth:"GET" [ "Content-Length: 5" ] (Ok (Length 5));
  check ~version:"HTTP/1.0" [ "Content-Length: 5" ] (Ok (Length 5));
  check [ "Content-Length: 0" ] (Ok (Length 0));
  check [ "Content-Length: 0005" ] (Ok (Length 5));
  check [ Printf.sprintf "Content-Length: %d" max_int ] (Ok (Length max_int));
  check [ "Content-Length: 99999999999999999999" ] (Error Length_too_large);
  List.iter
    (fun v -> check [ "Content-Length: " ^ v ] (Error Bad_length))
    [ ""; "-1"; "+5"; "5 5"; "5, 5"; "5,"; "0x5"; "0b1"; "0o7"; "0u5"; "5_0"; "5.0"; "five"; "\xd9\xa5" ];
  check [ "Content-Length: 5"; "Content-Length: 5" ] (Error Bad_length);
  check [ "Content-Length: 5"; "content-length: 6" ] (Error Bad_length)

let codings () =
  check [ "Transfer-Encoding: chunked" ] (Ok Chunked);
  check ~meth:"GET" [ "Transfer-Encoding: Chunked" ] (Ok Chunked);
  check [ "Transfer-Encoding: gzip, chunked" ] (Error Unsupported_coding);
  check [ "Transfer-Encoding: gzip"; "Transfer-Encoding: chunked" ] (Error Unsupported_coding);
  List.iter
    (fun v -> check [ "Transfer-Encoding: " ^ v ] (Error Bad_coding))
    [ ""; "gzip"; "identity"; "chunked, gzip"; "chunked, chunked"; "xchunked"; "chunked;a=b"; "\"chunked\"" ];
  check [ "Transfer-Encoding: chunked"; "Content-Length: 5" ] (Error Bad_coding);
  check [ "Content-Length: 5"; "Transfer-Encoding: chunked" ] (Error Bad_coding);
  check [ "Content-Length: 0"; "Transfer-Encoding: identity" ] (Error Bad_coding);
  check ~version:"HTTP/1.0" [ "Transfer-Encoding: chunked" ] (Error Bad_coding)

(* For HTTP/2 *)
let length_alone () =
  let check name headers expected =
    Alcotest.(check (result (option int) error))
      name expected
      (Framing.length (Http.Header.of_list headers))
  in
  check "none" [] (Ok None);
  check "one" [ "content-length", "5" ] (Ok (Some 5));
  check "not a number" [ "content-length", "five" ] (Error Bad_length);
  check "too large" [ "content-length", String.make 20 '9' ] (Error Length_too_large);
  check "two" [ "content-length", "5"; "content-length", "5" ] (Error Bad_length)

let error_statuses () =
  List.iter
    (fun (e, expected) ->
      Alcotest.(check int) (Fmt.str "%a" Framing.pp_error e) expected
        (Http.Status.to_int (Framing.error_status e)))
    [ (Framing.Bad_length, 400); (Length_too_large, 413); (Bad_coding, 400); (Unsupported_coding, 501) ]

let tests =
  [
    Alcotest.test_case "no body announced" `Quick no_body;
    Alcotest.test_case "Content-Length" `Quick lengths;
    Alcotest.test_case "Transfer-Encoding" `Quick codings;
    Alcotest.test_case "Content-Length alone" `Quick length_alone;
    Alcotest.test_case "statuses of the errors" `Quick error_statuses;
  ]
