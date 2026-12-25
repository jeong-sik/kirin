(** Cookie module tests *)

open Alcotest
module Cookie = Kirin.Cookie
module Response = Kirin.Response

let ok = Response.text "ok"

let set_cookie_lines resp = Http.Header.get_multi (Response.headers resp) "set-cookie"

let only_line resp =
  match set_cookie_lines resp with
  | [ line ] -> line
  | lines -> failf "expected one Set-Cookie line, got %d" (List.length lines)

(* The "name=value" of a Set-Cookie line, which is what a browser sends back,
   and its attributes. *)
let split line =
  match List.map String.trim (String.split_on_char ';' line) with
  | pair :: attributes -> pair, attributes
  | [] -> fail "empty Set-Cookie line"

let pair_of resp = fst (split (only_line resp))
let attributes_of resp = snd (split (only_line resp))

(* A request with one Cookie header per element. *)
let request cookies =
  Test_helpers.make_test_request ~headers:(List.map (fun c -> "cookie", c) cookies) "/"

let any_string = QCheck.make ~print:(Printf.sprintf "%S") QCheck.Gen.string

(* -- declaring ------------------------------------------------------ *)

let test_default_attributes () =
  check (list string) "attributes"
    [ "Path=/"; "Secure"; "HttpOnly"; "SameSite=Lax" ]
    (attributes_of (Cookie.set (Cookie.make "sid") "1" ok))

let test_all_attributes () =
  let cookie =
    Cookie.make ~domain:"example.com" ~path:"/app" ~max_age:3600 ~http_only:false
      ~same_site:`None "sid"
  in
  check (list string) "all of them"
    [ "Domain=example.com"; "Path=/app"; "Max-Age=3600"; "Secure"; "SameSite=None" ]
    (attributes_of (Cookie.set cookie "1" ok));
  let cookie = Cookie.make ~secure:false ~same_site:`Strict "sid" in
  check (list string) "plain HTTP" [ "Path=/"; "HttpOnly"; "SameSite=Strict" ]
    (attributes_of (Cookie.set cookie "1" ok))

let refused what declare =
  match declare () with
  | exception Invalid_argument _ -> ()
  | (_ : Cookie.t) -> failf "%s was accepted" what

let test_refused_names () =
  List.iter
    (fun name -> refused (Printf.sprintf "the name %S" name) (fun () -> Cookie.make name))
    [ ""; "a b"; "a;b"; "a=b"; "a,b"; "a\"b"; "a\rb"; "a\nb"; "a\000b"; "a\tb"; "\xc3\xa9";
      "pref;Domain=.example.com;x" ];
  let name = "aZ09!#$%&'*+-.^_`|~" in
  check string "every token character" (name ^ "=1")
    (pair_of (Cookie.set (Cookie.make name) "1" ok))

let test_refused_attributes () =
  List.iter
    (fun domain ->
      refused (Printf.sprintf "the domain %S" domain) (fun () -> Cookie.make ~domain "a"))
    [ ""; "example.com; Path=/x"; "example.com\r\nX: 1"; "ex\xc3\xa4mple.com"; "example.com:8080";
      "https://example.com"; "example.com " ];
  List.iter
    (fun path -> refused (Printf.sprintf "the path %S" path) (fun () -> Cookie.make ~path "a"))
    [ ""; "app"; "/;Domain=.example.com"; "/a\r\nX: 1"; "/a\x7f"; "/\xc3\xa9" ];
  List.iter
    (fun max_age ->
      refused (Printf.sprintf "max_age %d" max_age) (fun () -> Cookie.make ~max_age "a"))
    [ 0; -1 ];
  refused "SameSite=None without Secure" (fun () ->
    Cookie.make ~secure:false ~same_site:`None "a")

(* Browsers refuse these whatever the case of the prefix. *)
let test_refused_prefixes () =
  List.iter
    (fun prefix ->
      refused (prefix ^ " without Secure") (fun () ->
        Cookie.make ~secure:false (prefix ^ "sid")))
    [ "__Secure-"; "__secure-"; "__Host-"; "__HOST-" ];
  refused "__Host- with a domain" (fun () -> Cookie.make ~domain:"example.com" "__Host-sid");
  refused "__Host- with a path" (fun () -> Cookie.make ~path:"/app" "__Host-sid");
  let (_ : Cookie.t) = Cookie.make "__Host-sid" in
  let (_ : Cookie.t) = Cookie.make ~domain:"example.com" ~path:"/app" "__Secure-sid" in
  ()

let declaration_tests =
  [
    test_case "default attributes" `Quick test_default_attributes;
    test_case "all attributes" `Quick test_all_attributes;
    test_case "refused names" `Quick test_refused_names;
    test_case "refused attributes" `Quick test_refused_attributes;
    test_case "refused prefixes" `Quick test_refused_prefixes;
  ]

(* -- values --------------------------------------------------------- *)

let value_cookie = Cookie.make "v"

let test_value_round_trip =
  QCheck.Test.make ~count:1000 ~name:"any value comes back unchanged" any_string (fun value ->
    Cookie.get value_cookie (request [ pair_of (Cookie.set value_cookie value ok) ])
    = Some value)

(* RFC 6265 section 4.1.1:
   cookie-octet = %x21 / %x23-2B / %x2D-3A / %x3C-5B / %x5D-7E *)
let is_cookie_octet c =
  let c = Char.code c in
  c = 0x21
  || (c >= 0x23 && c <= 0x2B)
  || (c >= 0x2D && c <= 0x3A)
  || (c >= 0x3C && c <= 0x5B)
  || (c >= 0x5D && c <= 0x7E)

let test_value_is_cookie_octets =
  QCheck.Test.make ~count:1000 ~name:"a value adds nothing but cookie-octets" any_string
    (fun value ->
      let resp = Cookie.set value_cookie value ok in
      let pair = pair_of resp in
      String.starts_with ~prefix:"v=" pair
      && String.for_all is_cookie_octet (String.sub pair 2 (String.length pair - 2))
      && attributes_of resp = attributes_of (Cookie.set value_cookie "" ok))

(* Characters that are allowed stay readable. *)
let test_value_on_the_wire () =
  let sent value = pair_of (Cookie.set value_cookie value ok) in
  check string "plain" "v=/x?u=1&w=[2]" (sent "/x?u=1&w=[2]");
  check string "escaped" "v=100%25%20%22a%22%3Bb%2C%5C%0D%0A%ED%95%9C"
    (sent "100% \"a\";b,\\\r\n\xed\x95\x9c")

let test_malformed_escapes () =
  List.iter
    (fun (sent, value) ->
      check (option string) sent (Some value) (Cookie.get value_cookie (request [ "v=" ^ sent ])))
    [ "100%", "100%"; "%4", "%4"; "%zz", "%zz"; "%4g%41", "%4gA"; "%%41", "%A"; "%e9", "\xe9" ]

let value_tests =
  [
    QCheck_alcotest.to_alcotest test_value_round_trip;
    QCheck_alcotest.to_alcotest test_value_is_cookie_octets;
    test_case "characters on the wire" `Quick test_value_on_the_wire;
    test_case "malformed escapes stay" `Quick test_malformed_escapes;
  ]

(* -- reading -------------------------------------------------------- *)

let pairs = list (pair string string)

let test_get () =
  let req = request [ "session=abc123; lang=en" ] in
  check (option string) "session" (Some "abc123") (Cookie.get (Cookie.make "session") req);
  check (option string) "lang" (Some "en") (Cookie.get (Cookie.make "lang") req);
  check (option string) "names are case-sensitive" None (Cookie.get (Cookie.make "Lang") req);
  check (option string) "no cookie header" None (Cookie.get (Cookie.make "lang") (request []))

let test_get_all () =
  check pairs "spaces, an empty value, a pair without =" [ "a", "1"; "b", ""; "c", "3=3" ]
    (Cookie.get_all (request [ "  a = 1 ;b=; nameless; c=3=3" ]));
  check pairs "empty header" [] (Cookie.get_all (request [ "" ]))

(* An HTTP/2 client may split the Cookie header (RFC 9113 section 8.2.3), and
   RFC 6265bis section 4.2.1 asks servers to take the pieces. *)
let test_several_cookie_headers () =
  check pairs "all of them" [ "a", "1"; "b", "2"; "c", "3" ]
    (Cookie.get_all (request [ "a=1"; "b=2; c=3" ]))

let test_first_of_two_wins () =
  let wide = Cookie.make "tab" and narrow = Cookie.make ~path:"/app" "tab" in
  let jar =
    ok |> Cookie.set wide "wide" |> Cookie.set narrow "narrow"
    |> Cookie_jar.receive (Cookie_jar.empty ~https:true)
  in
  let get path =
    Cookie.get wide (Test_helpers.make_test_request ~headers:(Cookie_jar.headers jar path) path)
  in
  check (option string) "below /app" (Some "narrow") (get "/app/page");
  check (option string) "elsewhere" (Some "wide") (get "/other")

let read_tests =
  [
    test_case "get" `Quick test_get;
    test_case "get_all" `Quick test_get_all;
    test_case "several Cookie headers" `Quick test_several_cookie_headers;
    test_case "the first of two with one name wins" `Quick test_first_of_two_wins;
  ]

(* -- setting and deleting ------------------------------------------- *)

let test_last_set_wins () =
  let theme = Cookie.make "theme" and other = Cookie.make "them" in
  let resp =
    ok |> Cookie.set theme "light" |> Cookie.set other "1" |> Cookie.set theme "dark"
  in
  check (list string) "one line per cookie" [ "them=1"; "theme=dark" ]
    (List.map (fun line -> fst (split line)) (set_cookie_lines resp));
  let resp = Cookie.delete theme resp in
  check (list string) "delete after set" [ "them=1"; "theme=" ]
    (List.map (fun line -> fst (split line)) (set_cookie_lines resp))

(* A browser keeps these apart, so moving a cookie takes both lines. *)
let test_other_scope_is_kept () =
  let old = Cookie.make ~path:"/app" "sid"
  and shared = Cookie.make ~domain:"example.com" "sid"
  and new_ = Cookie.make "sid" in
  let resp = ok |> Cookie.delete old |> Cookie.set shared "1" |> Cookie.set new_ "2" in
  check int "lines" 3 (List.length (set_cookie_lines resp))

let test_other_headers_are_kept () =
  let resp =
    ok
    |> Response.with_header "set-cookie" "sid=1"
    |> Response.with_header "x-a" "1"
    |> Cookie.set (Cookie.make "sid") "2"
  in
  check int "a line without attributes is another cookie" 2
    (List.length (set_cookie_lines resp));
  check (option string) "x-a" (Some "1") (Response.header "x-a" resp)

let declarations =
  [
    "plain", Cookie.make "sid";
    "domain", Cookie.make ~domain:"example.com" "sid";
    "path", Cookie.make ~path:"/app" ~max_age:60 "sid";
    "__Host-", Cookie.make "__Host-sid";
    "__Secure-", Cookie.make ~domain:"example.com" "__Secure-sid";
    "cross-site", Cookie.make ~same_site:`None ~http_only:false "sid";
  ]

let test_deleted_is_gone () =
  let sent jar = Cookie_jar.headers jar "/app" <> [] in
  let set_then_delete ~https (what, cookie) =
    let jar = Cookie_jar.receive (Cookie_jar.empty ~https) (Cookie.set cookie "1" ok) in
    check bool (what ^ ": stored") true (sent jar);
    check bool (what ^ ": gone") false (sent (Cookie_jar.receive jar (Cookie.delete cookie ok)))
  in
  List.iter (set_then_delete ~https:true) declarations;
  set_then_delete ~https:false ("plain HTTP", Cookie.make ~secure:false "sid")

let test_delete_repeats_the_attributes () =
  let lifetime a =
    String.starts_with ~prefix:"Max-Age=" a || String.starts_with ~prefix:"Expires=" a
  in
  List.iter
    (fun (what, cookie) ->
      let deleted = attributes_of (Cookie.delete cookie ok) in
      let set = attributes_of (Cookie.set cookie "1" ok) in
      check (list string) (what ^ ": lifetime")
        [ "Max-Age=0"; "Expires=Thu, 01 Jan 1970 00:00:00 GMT" ]
        (List.filter lifetime deleted);
      check (list string) (what ^ ": the rest")
        (List.filter (fun a -> not (lifetime a)) set)
        (List.filter (fun a -> not (lifetime a)) deleted))
    declarations

let write_tests =
  [
    test_case "the last set or delete wins" `Quick test_last_set_wins;
    test_case "another path or domain is another cookie" `Quick test_other_scope_is_kept;
    test_case "other headers are kept" `Quick test_other_headers_are_kept;
    test_case "a deleted cookie is gone" `Quick test_deleted_is_gone;
    test_case "delete repeats the attributes of set" `Quick test_delete_repeats_the_attributes;
  ]

let () =
  Alcotest.run "Cookie"
    [
      "declare", declaration_tests;
      "values", value_tests;
      "read", read_tests;
      "write", write_tests;
    ]
