(** [Kirin.Urlencoded], and what reads forms and query strings with it. *)

open Alcotest

let error : Kirin.Urlencoded.error testable =
  testable (fun ppf e -> Fmt.string ppf (Kirin.Urlencoded.error_message e)) ( = )

let fields = result (list (pair string string)) error

let request ?(target = "/") body = Kirin.Request.make `POST target ~body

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

let test_fields_on_demand () =
  let text = repeat 100_000 "a=1" in
  let before = Gc.allocated_bytes () in
  let first = Option.map fst (Seq.uncons (Kirin.Urlencoded.fields text)) in
  let bytes = Gc.allocated_bytes () -. before in
  check (option (pair string string)) "the first field" (Some ("a", "1")) first;
  if bytes > 10_000. then failf "%.0f bytes to read the first field" bytes

(* A browser sends the same for a form with these fields. *)
let test_encode () =
  let check_text what expected pairs =
    check string what expected (Kirin.Urlencoded.encode pairs)
  in
  check_text "nothing" "" [];
  check_text "names and values" "a=1&b=&a=2" [ ("a", "1"); ("b", ""); ("a", "2") ];
  check_text "what stays" "azAZ09*-._=" [ ("azAZ09*-._", "") ];
  check_text "what does not" "a+b=%26%3D%2B%25%0D%0A%7E%27" [ ("a b", "&=+%\r\n~'") ];
  check_text "UTF-8" "%EA%B0%80=%F0%9F%8F%80" [ ("가", "\u{1F3C0}") ];
  let ascii =
    List.init 128 (fun code ->
      let text = String.make 1 (Char.chr code) in
      (text, text))
  in
  check fields "read again" (Ok ascii) (Kirin.Urlencoded.parse (Kirin.Urlencoded.encode ascii))

let test_request () =
  check fields "form body" (Ok [ ("text", "hello, world"); ("text", "bye") ])
    (Kirin.Request.form_body (request "text=hello, world&text=bye"));
  check fields "query string" (Ok [ ("tag", "a,b"); ("tag", "c d") ])
    (Kirin.Request.query_fields (request ~target:"/search?tag=a,b&tag=c+d" ""));
  check fields "no query string" (Ok []) (Kirin.Request.query_fields (request ~target:"/search" ""))

(* One request has one reading of its query string, whichever function asks. *)
let test_query () =
  let same target expected =
    let request = request ~target "" in
    let of_a = List.filter_map (fun (name, value) -> if name = "a" then Some value else None) in
    check (list string) (target ^ ", every value") expected (Kirin.Request.query_all "a" request);
    check (option string) (target ^ ", the first value") (List.nth_opt expected 0) (Kirin.Request.query "a" request);
    check (result (list string) error) (target ^ ", as query_fields") (Ok expected)
      (Result.map of_a (Kirin.Request.query_fields request))
  in
  List.iter
    (fun (target, expected) -> same target expected)
    [ ("/?a=1&b=3&a=2", [ "1"; "2" ]);
      ("/?a=x,y", [ "x,y" ]);
      ("/?a=x%2Cy&a=z", [ "x,y"; "z" ]);
      ("/?a", [ "" ]);
      ("/?a=", [ "" ]);
      ("/?b=1", []);
      ("/?A=1", []);
      ("/?", []);
      ("/", []);
      ("/?ab=1&%61=2", [ "2" ]);
      ("/?a=1;b=2", [ "1;b=2" ]);
      ("/?a=c+d%2B", [ "c d+" ]);
      ("/?a=100%&a=%zz", [ "100%"; "%zz" ]);
      ("/?a=%FF", [ "\u{FFFD}" ]) ]

(* A name behind the limit of [query_fields] must not look as if it were missing. *)
let test_query_beyond_the_limit () =
  let request = request ~target:("/?" ^ repeat 1000 "a=1" ^ "&last=2") "" in
  check fields "all fields" (Error (Too_many_fields { max_fields = 1000 })) (Kirin.Request.query_fields request);
  check (option string) "the last one" (Some "2") (Kirin.Request.query "last" request);
  check int "every value" 1000 (List.length (Kirin.Request.query_all "a" request))

let () =
  run "Urlencoded"
    [ ( "parse",
        [ test_case "fields" `Quick test_fields;
          test_case "field limit" `Quick test_field_limit;
          test_case "no more fields than are asked for" `Quick test_fields_on_demand ] );
      ("encode", [ test_case "encode" `Quick test_encode ]);
      ( "Request",
        [ test_case "form_body and query_fields" `Quick test_request;
          test_case "query and query_all" `Quick test_query;
          test_case "query and query_all beyond the limit" `Quick test_query_beyond_the_limit ] ) ]
