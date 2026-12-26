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
  let label length = String.make length 'a' in
  let long_name last = String.concat "." [ label 63; label 63; label 63; label last ] in
  List.iter
    (fun domain ->
      refused (Printf.sprintf "the domain %S" domain) (fun () -> Cookie.make ~domain "a"))
    [ ""; "."; ".."; "a..b"; ".example.com"; "example.com."; "-"; "-a.com"; "a-.com"; "a_b.com";
      "example.com; Path=/x"; "example.com\r\nX: 1"; "ex\xc3\xa4mple.com"; "example.com:8080";
      "https://example.com"; "example.com "; label 64 ^ ".com"; long_name 62 ];
  List.iter
    (fun domain ->
      let line = only_line (Cookie.set (Cookie.make ~domain "a") "1" ok) in
      check string domain ("a=1; Domain=" ^ domain ^ "; Path=/; Secure; HttpOnly; SameSite=Lax") line)
    [ "localhost"; "Example.COM"; "xn--9n2bp8q.example"; "a.b-1.example.com"; label 63 ^ ".com";
      long_name 61 ];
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
    [ "__Secure-"; "__secure-"; "__Host-"; "__HOST-"; "__Http-"; "__Host-Http-" ];
  List.iter
    (fun prefix ->
      refused (prefix ^ " without HttpOnly") (fun () ->
        Cookie.make ~http_only:false (prefix ^ "sid")))
    [ "__Http-"; "__http-"; "__Host-Http-" ];
  refused "__Host- with a domain" (fun () -> Cookie.make ~domain:"example.com" "__Host-sid");
  refused "__Host- with a path" (fun () -> Cookie.make ~path:"/app" "__Host-sid");
  refused "__Host-Http- with a domain" (fun () ->
    Cookie.make ~domain:"example.com" "__Host-Http-sid")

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
  let get cookies = Cookie.get (Cookie.make "tab") (request cookies) in
  check (option string) "one header" (Some "1") (get [ "tab=1; tab=2" ]);
  check (option string) "two headers" (Some "1") (get [ "tab=1"; "tab=2" ])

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

(* The declaration of a cookie changes, and browsers hold the one of before. *)
let test_cookie_moves () =
  let move what ~before ~after =
    let receive = Cookie_jar.receive in
    let browser =
      receive (Cookie_jar.empty ~https:true) (Cookie.set before "light" ok)
    in
    let get jar =
      let headers = Cookie_jar.headers jar "/app" in
      Cookie.get after (Test_helpers.make_test_request ~headers "/app")
    in
    let moved = receive browser (ok |> Cookie.delete before |> Cookie.set after "dark") in
    check (option string) (what ^ ": set") (Some "dark") (get moved);
    check (option string) (what ^ ": only the new one deleted") (Some "light")
      (get (receive browser (Cookie.delete after ok)));
    let both_deleted = ok |> Cookie.delete before |> Cookie.delete after in
    check (option string) (what ^ ": deleted") None (get (receive browser both_deleted));
    check (option string) (what ^ ": set, then deleted") None (get (receive moved both_deleted))
  in
  let here = Cookie.make "theme"
  and shared = Cookie.make ~domain:"example.com" "theme"
  and below = Cookie.make ~path:"/app" "theme" in
  move "to the subdomains" ~before:here ~after:shared;
  move "from the subdomains" ~before:shared ~after:here;
  move "to a path" ~before:here ~after:below;
  move "from a path" ~before:below ~after:here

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

(* Lines that other code wrote. A browser reads the attributes in any order and
   case, and takes the last one of two. *)
let test_other_code_sets_the_cookie () =
  let here = Cookie.make "sid" and shared = Cookie.make ~domain:"example.com" "sid" in
  let kept cookie line =
    ok |> Response.with_header "set-cookie" line |> Cookie.set cookie "2" |> set_cookie_lines
    |> List.mem line
  in
  List.iter
    (fun (line, by_here, by_shared) ->
      check bool (line ^ ", set for this host") by_here (kept here line);
      check bool (line ^ ", set for the domain") by_shared (kept shared line))
    [ "sid=1; Path=/; Domain=example.com", true, false;
      "sid=1; Path=/", false, true;
      "sid=1; HttpOnly; path=/", false, true;
      "sid=1; domain=example.com; Secure; path=/", true, false;
      "sid=1; Path=/; Domain=example.org", true, true;
      "sid=1; Path=/; Path=/app", true, true;
      "sid=1; Path=/app", true, true;
      "side=1; Path=/", true, true ]

let declarations () =
  [
    "plain", Cookie.make "sid";
    "domain", Cookie.make ~domain:"example.com" "sid";
    "path", Cookie.make ~path:"/app" ~max_age:60 "sid";
    "__Host-", Cookie.make "__Host-sid";
    "__Secure-", Cookie.make ~domain:"example.com" "__Secure-sid";
    "__Host-Http-", Cookie.make "__Host-Http-sid";
    "__Http-", Cookie.make ~domain:"example.com" ~path:"/app" "__Http-sid";
    "cross-site", Cookie.make ~same_site:`None ~http_only:false "sid";
  ]

let test_deleted_is_gone () =
  let sent jar = Cookie_jar.headers jar "/app" <> [] in
  let set_then_delete ~https (what, cookie) =
    let jar = Cookie_jar.receive (Cookie_jar.empty ~https) (Cookie.set cookie "1" ok) in
    check bool (what ^ ": stored") true (sent jar);
    check bool (what ^ ": gone") false (sent (Cookie_jar.receive jar (Cookie.delete cookie ok)))
  in
  List.iter (set_then_delete ~https:true) (declarations ());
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
    (declarations ())

let write_tests =
  [
    test_case "the last set or delete wins" `Quick test_last_set_wins;
    test_case "a cookie moves to another domain or path" `Quick test_cookie_moves;
    test_case "other headers are kept" `Quick test_other_headers_are_kept;
    test_case "lines of other code" `Quick test_other_code_sets_the_cookie;
    test_case "a deleted cookie is gone" `Quick test_deleted_is_gone;
    test_case "delete repeats the attributes of set" `Quick test_delete_repeats_the_attributes;
  ]

(* -- signed cookies -------------------------------------------------- *)

module Signed = Cookie.Signed

let secret = String.make 32 'k'
let key = Signed.key secret

(* 60 seconds, so that a cookie set at 1000 expires at 1060. *)
let valid_for = 60
let login = Signed.make ~key ~valid_for "login"

let at time =
  let clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time clock time;
  clock

let answer = result string (testable (Fmt.of_to_string (function
  | `Missing -> "Missing"
  | `Invalid -> "Invalid"
  | `Expired -> "Expired")) ( = ))

let set_at time cookie value = pair_of (Signed.set ~clock:(at time) cookie value ok)
let get_at time cookie cookies = Signed.get ~clock:(at time) cookie (request cookies)

(* The signature in a signed cookie, whose other parts have to be the ones
   given here. *)
let signature_of pair ~set_at ~valid_for ~value =
  match String.split_on_char '.' (snd (Cookie_jar.cut pair)) with
  | [ a; b; signature; c ] when (a, b, c) = (set_at, valid_for, value) -> signature
  | _ -> failf "unexpected signed cookie %S" pair

let test_signed_round_trip =
  QCheck.Test.make ~count:500 ~name:"any signed value comes back unchanged" any_string
    (fun value ->
      let resp = Signed.set ~clock:(at 1000.) login value ok in
      Signed.get ~clock:(at 1000.) login (request [ pair_of resp ]) = Ok value)

(* The signature was computed with Python's hmac module. *)
let test_signed_format () =
  let login = Signed.make ~key ~valid_for:3600 "login" in
  check string "text" "login=1700000000.3600.VcNdPvPO0vU4wgH8jCGWp3efx4sqNlvTgjBSXO9pT3c.user-42"
    (set_at 1_700_000_000. login "user-42")

(* The options are those of [Cookie.make], with the same defaults. *)
let test_signed_attributes () =
  let sent cookie = attributes_of (Signed.set ~clock:(at 1000.) cookie "1" ok) in
  check (list string) "without options" [ "Path=/"; "Secure"; "HttpOnly"; "SameSite=Lax" ]
    (sent login);
  check (list string) "all of them"
    [ "Domain=example.com"; "Path=/app"; "Max-Age=3600"; "Secure"; "SameSite=None" ]
    (sent
       (Signed.make ~domain:"example.com" ~path:"/app" ~max_age:3600 ~http_only:false
          ~same_site:`None ~key ~valid_for "login"));
  check (list string) "plain HTTP" [ "Path=/"; "HttpOnly"; "SameSite=Strict" ]
    (sent (Signed.make ~secure:false ~same_site:`Strict ~key ~valid_for "login"))

let test_signed_refused () =
  let refused what declare =
    match declare () with
    | exception Invalid_argument _ -> ()
    | (_ : Signed.t) -> failf "%s was accepted" what
  in
  List.iter
    (fun valid_for ->
      refused (Printf.sprintf "valid_for %d" valid_for) (fun () ->
        Signed.make ~key ~valid_for "login"))
    [ 0; -1 ];
  refused "a name with a space" (fun () -> Signed.make ~key ~valid_for "log in")

let test_signed_missing () =
  check answer "no cookie" (Error `Missing) (get_at 1000. login [ "other=1" ])

let test_signed_for_one_name () =
  let nickname = Signed.make ~key ~valid_for "nickname" in
  let _, text = Cookie_jar.cut (set_at 1000. nickname "1") in
  check answer "as nickname" (Ok "1") (get_at 1000. nickname [ "nickname=" ^ text ]);
  check answer "as login" (Error `Invalid) (get_at 1000. login [ "login=" ^ text ])

(* The same bytes, cut into fields at another place. *)
let test_signed_field_boundaries () =
  let login1 = Signed.make ~key ~valid_for "login1" in
  let signature = signature_of (set_at 11000. login "v") ~set_at:"11000" ~valid_for:"60" ~value:"v" in
  check answer "name and time" (Error `Invalid)
    (get_at 1000. login1 [ Printf.sprintf "login1=1000.60.%s.v" signature ]);
  let signature = signature_of (set_at 1000. login "5x") ~set_at:"1000" ~valid_for:"60" ~value:"5x" in
  check answer "the two times" (Error `Invalid)
    (get_at 100. login [ Printf.sprintf "login=100.060.%s.5x" signature ]);
  check answer "time and value" (Error `Invalid)
    (get_at 1000. login [ Printf.sprintf "login=1000.605.%s.x" signature ])

(* A client that wants to stay logged in writes other times into its cookie. *)
let test_signed_times_cannot_be_changed () =
  let signature = signature_of (set_at 1000. login "1") ~set_at:"1000" ~valid_for:"60" ~value:"1" in
  let get text = get_at 1030. login [ "login=" ^ text ] in
  check answer "unchanged" (Ok "1") (get (Printf.sprintf "1000.60.%s.1" signature));
  check answer "set later" (Error `Invalid) (get (Printf.sprintf "1030.60.%s.1" signature));
  check answer "valid longer" (Error `Invalid) (get (Printf.sprintf "1000.90.%s.1" signature))

let test_signed_any_change =
  let sent = set_at 1000. login "user-42" in
  let first = String.length "login=" in
  QCheck.Test.make ~count:2000 ~name:"no changed byte is accepted"
    (QCheck.make ~print:QCheck.Print.(pair int char)
       QCheck.Gen.(pair (int_range first (String.length sent - 1)) char))
    (fun (i, c) ->
      QCheck.assume (c <> sent.[i] && c <> ';');
      let changed = String.mapi (fun j old -> if i = j then c else old) sent in
      get_at 1000. login [ changed ] = Error `Invalid)

let test_signed_garbage () =
  List.iter
    (fun text -> check answer (Printf.sprintf "%S" text) (Error `Invalid)
        (get_at 0. login [ "login=" ^ text ]))
    [ ""; "x"; "."; "..."; "0"; "0.60"; "0.60.x"; "0.60..x"; "0.60.y.x"; "x.60.y.z"; "0.x.y.z";
      "42.2jmj7l5rSw0yVb/vlWAYkK/YBwk=" ]

let test_signed_expiry () =
  let sent = set_at 1000.9 login "1" in
  check answer "at once" (Ok "1") (get_at 1000.9 login [ sent ]);
  check answer "just before the end" (Ok "1") (get_at 1060.8 login [ sent ]);
  check answer "a second after the end" (Error `Expired) (get_at 1061.9 login [ sent ]);
  check answer "much later" (Error `Expired) (get_at 1e9 login [ sent ]);
  let sent = set_at 1000. login "1" in
  check answer "on time" (Error `Expired) (get_at 1060. login [ sent ])

(* The server that set the cookie had a clock that was ahead of this one. *)
let test_signed_clock_ahead () =
  let year_2027 = 1_800_000_000. in
  check answer "five minutes" (Ok "1")
    (get_at year_2027 login [ set_at (year_2027 +. 300.) login "1" ]);
  check answer "more" (Error `Expired)
    (get_at year_2027 login [ set_at (year_2027 +. 301.) login "1" ]);
  let year_2100 = 4_102_444_800. in
  check answer "decades" (Error `Expired) (get_at year_2027 login [ set_at year_2100 login "1" ])

let test_signed_longest_time () =
  let login = Signed.make ~key ~valid_for:max_int "login" in
  let sent = set_at 1_800_000_000. login "1" in
  check answer "at once" (Ok "1") (get_at 1_800_000_000. login [ sent ]);
  check answer "in a thousand years" (Ok "1") (get_at 33_000_000_000. login [ sent ])

(* A new release changes [valid_for] while browsers hold cookies of the old
   one. The shorter time counts, and what is refused once stays refused. *)
let test_signed_valid_for_changes () =
  let hour = 3600 and month = 30 * 24 * 3600 in
  let valid_for seconds = Signed.make ~key ~valid_for:seconds "login" in
  let after seconds ~set ~read =
    get_at (1000. +. float_of_int seconds) (valid_for read) [ set_at 1000. (valid_for set) "1" ]
  in
  check answer "shorter now, within the hour" (Ok "1") (after (hour - 1) ~set:month ~read:hour);
  check answer "shorter now, after an hour" (Error `Expired) (after hour ~set:month ~read:hour);
  check answer "shorter now, at the end of the month" (Error `Expired)
    (after (month - 1) ~set:month ~read:hour);
  check answer "longer now, within the hour" (Ok "1") (after (hour - 1) ~set:hour ~read:month);
  check answer "longer now, after an hour" (Error `Expired) (after hour ~set:hour ~read:month)

let test_signed_default_clock () =
  let clock = at 1000. in
  Kirin.Time_compat.set_clock (clock :> float Eio.Time.clock_ty Eio.Resource.t);
  Fun.protect ~finally:Kirin.Time_compat.clear_clock (fun () ->
    let sent = pair_of (Signed.set login "1" ok) in
    let get () = Signed.get login (request [ sent ]) in
    Eio_mock.Clock.set_time clock 1059.;
    check answer "before" (Ok "1") (get ());
    Eio_mock.Clock.set_time clock 1060.;
    check answer "after" (Error `Expired) (get ()))

(* The three releases of the documentation. Servers of a release and of the next
   one run side by side for a while, and a browser may meet either of them. *)
let test_signed_key_change () =
  let old = String.make 32 'o' and new_ = String.make 40 'n' in
  let with_key key = Signed.make ~key ~valid_for "login" in
  let before = with_key (Signed.key old)
  and first = with_key (Signed.key ~previous:[ new_ ] old)
  and second = with_key (Signed.key ~previous:[ secret; old ] new_)
  and third = with_key (Signed.key new_) in
  let read_by reader setter = get_at 1000. reader [ set_at 1000. setter "1" ] in
  List.iter
    (fun (what, earlier, later) ->
      check answer (what ^ ": set by the earlier release") (Ok "1") (read_by later earlier);
      check answer (what ^ ": set by the later release") (Ok "1") (read_by earlier later))
    [ "before and 1", before, first; "1 and 2", first, second; "2 and 3", second, third ];
  check answer "the old key is dropped" (Error `Invalid) (read_by third before)

let test_signed_key_length () =
  let refused what make_key =
    match make_key () with
    | exception Invalid_argument message ->
      check bool "the message keeps the key secret" false
        (Test_helpers.string_contains message "kkk")
    | (_ : Signed.key) -> failf "%s was accepted" what
  in
  let short = String.make 31 'k' in
  refused "a short key" (fun () -> Signed.key short);
  refused "a short previous key" (fun () -> Signed.key ~previous:[ secret; short ] secret)

(* One name twice. Every pair comes in both orders. *)
let test_signed_last_set_wins () =
  let expired = set_at 0. login "expired" and ahead = set_at 9999. login "ahead"
  and older = set_at 1000. login "older" and newer = set_at 1010. login "newer" in
  let planted = "login=planted" in
  let both what expected a b =
    check answer what expected (get_at 1020. login [ a ^ "; " ^ b ]);
    check answer (what ^ ", the other way round") expected (get_at 1020. login [ b ^ "; " ^ a ])
  in
  both "two valid ones" (Ok "newer") older newer;
  both "one without a signature" (Ok "older") older planted;
  both "an expired one" (Ok "older") older expired;
  both "one from a clock that was ahead" (Ok "older") older ahead;
  both "none valid" (Error `Expired) planted expired;
  check answer "none signed" (Error `Invalid) (get_at 1020. login [ planted ])

(* Release 2 declares the login for the subdomains as well. The browser keeps
   the cookie of release 1 beside the new one, and sends the older one first. *)
let test_signed_cookie_moves () =
  let release_1 = Signed.make ~key ~valid_for "login"
  and release_2 = Signed.make ~key ~valid_for ~domain:"example.com" "login" in
  let read time jar =
    Signed.get ~clock:(at time) release_2
      (Test_helpers.make_test_request ~headers:(Cookie_jar.headers jar "/") "/")
  in
  let alice =
    Cookie_jar.receive (Cookie_jar.empty ~https:true) (Signed.set ~clock:(at 1000.) release_1 "alice" ok)
  in
  check answer "alice stays logged in" (Ok "alice") (read 1010. alice);
  let bob time = Cookie_jar.receive alice (Signed.set ~clock:(at time) release_2 "bob" ok) in
  check answer "bob logs in within the same second" (Ok "bob") (read 1000. (bob 1000.));
  let bob = bob 1010. in
  check answer "bob logs in later" (Ok "bob") (read 1010. bob);
  let logged_out = ok |> Signed.delete release_1 |> Signed.delete release_2 in
  check answer "a logout that deletes both" (Error `Missing)
    (read 1020. (Cookie_jar.receive bob logged_out))

let test_signed_delete () =
  let login = Signed.make ~key ~valid_for ~domain:"example.com" "login" in
  let jar =
    Cookie_jar.receive (Cookie_jar.empty ~https:true) (Signed.set ~clock:(at 1000.) login "1" ok)
  in
  check int "stored" 1 (List.length (Cookie_jar.headers jar "/"));
  let jar = Cookie_jar.receive jar (Signed.delete login ok) in
  check int "gone" 0 (List.length (Cookie_jar.headers jar "/"))

let signed_tests =
  [
    QCheck_alcotest.to_alcotest test_signed_round_trip;
    test_case "format" `Quick test_signed_format;
    test_case "attributes" `Quick test_signed_attributes;
    test_case "refused declarations" `Quick test_signed_refused;
    test_case "missing" `Quick test_signed_missing;
    test_case "valid under its own name only" `Quick test_signed_for_one_name;
    test_case "fields cannot be cut elsewhere" `Quick test_signed_field_boundaries;
    test_case "the times cannot be changed" `Quick test_signed_times_cannot_be_changed;
    QCheck_alcotest.to_alcotest test_signed_any_change;
    test_case "garbage" `Quick test_signed_garbage;
    test_case "expires" `Quick test_signed_expiry;
    test_case "set by a clock that was ahead" `Quick test_signed_clock_ahead;
    test_case "the longest time" `Quick test_signed_longest_time;
    test_case "valid_for changes" `Quick test_signed_valid_for_changes;
    test_case "default clock" `Quick test_signed_default_clock;
    test_case "a key can be replaced" `Quick test_signed_key_change;
    test_case "a short key is refused" `Quick test_signed_key_length;
    test_case "the one that was set last wins" `Quick test_signed_last_set_wins;
    test_case "the domain changes" `Quick test_signed_cookie_moves;
    test_case "a deleted one is gone" `Quick test_signed_delete;
  ]

let () =
  Alcotest.run "Cookie"
    [
      "declare", declaration_tests;
      "values", value_tests;
      "read", read_tests;
      "write", write_tests;
      "signed", signed_tests;
    ]
