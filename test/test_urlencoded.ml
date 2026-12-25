(** [Kirin.Urlencoded], and what reads forms and query strings with it. *)

open Alcotest

let error : Kirin.Urlencoded.error testable =
  testable (fun ppf e -> Fmt.string ppf (Kirin.Urlencoded.error_message e)) ( = )

let fields = result (list (pair string string)) error

let request ?(target = "/") body =
  let peer = `Tcp (Eio.Net.Ipaddr.V4.loopback, 0) in
  let raw = Http.Request.make ~meth:`POST target in
  Kirin.Request.make ~peer ~raw ~body_source:(Eio.Buf_read.of_string body)

let test_fields () =
  List.iter
    (fun (text, expected) -> check fields text (Ok expected) (Kirin.Urlencoded.parse text))
    [ ("", []);
      ("&&&", []);
      ("a=1&b=2", [ ("a", "1"); ("b", "2") ]);
      ("tag=x&other=1&tag=y", [ ("tag", "x"); ("other", "1"); ("tag", "y") ]);
      ("a&b=&=c&=", [ ("a", ""); ("b", ""); ("", "c"); ("", "") ]);
      ("a=b=c", [ ("a", "b=c") ]);
      ("text=hello, world", [ ("text", "hello, world") ]);
      ("a+b=c+d", [ ("a b", "c d") ]);
      ("a=%2B%26%3D%25", [ ("a", "+&=%") ]);
      ("a=%EA%B0%80&%ea%b0%80=가", [ ("a", "가"); ("가", "가") ]);
      ("a=100%&b=%zz&c=%4", [ ("a", "100%"); ("b", "%zz"); ("c", "%4") ]);
      ("a=%FF&b=%EA%B0&c=\xC0", [ ("a", "\u{FFFD}"); ("b", "\u{FFFD}"); ("c", "\u{FFFD}") ])
    ]

let repeat n field = String.concat "&" (List.init n (fun _ -> field))

let test_field_limit () =
  let refused max_fields = Error (Kirin.Urlencoded.Too_many_fields { max_fields }) in
  let count text = Result.map List.length (Kirin.Urlencoded.parse text) in
  check (result int error) "1000 fields pass" (Ok 1000) (count (repeat 1000 "a=1"));
  check (result int error) "1001 fields fail" (refused 1000) (count (repeat 1001 "a=1"));
  check (result int error) "empty fields do not count" (Ok 1000)
    (count (String.make 5000 '&' ^ repeat 1000 "a"));
  check fields "own limit" (refused 1) (Kirin.Urlencoded.parse ~max_fields:1 "a&b")

let test_request () =
  check fields "form body" (Ok [ ("text", "hello, world"); ("text", "bye") ])
    (Kirin.Request.form_body (request "text=hello, world&text=bye"));
  check fields "query string" (Ok [ ("tag", "a,b"); ("tag", "c d") ])
    (Kirin.Request.query_fields (request ~target:"/search?tag=a,b&tag=c+d" ""));
  check fields "no query string" (Ok []) (Kirin.Request.query_fields (request ~target:"/search" ""))

let () =
  run "Urlencoded"
    [ ( "parse",
        [ test_case "fields" `Quick test_fields;
          test_case "field limit" `Quick test_field_limit ] );
      ("Request", [ test_case "form_body and query_fields" `Quick test_request ]) ]
