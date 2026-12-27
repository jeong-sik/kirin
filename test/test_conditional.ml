(** Conditional requests and ranges: for handlers that know their version, and
    for responses that are ready. *)

open Alcotest
module Conditional = Kirin.Conditional
module Etag = Kirin.Etag
module Response = Kirin.Response

let request ?(meth = `GET) headers = Kirin.Request.make ~headers meth "/"
let header name response = Response.header name response
let status = Response.status_code

(* The date in RFC 9110, 5.6.7, as text and in seconds. *)
let date = "Sun, 06 Nov 1994 08:49:37 GMT"
let time = 784_111_777.

(* A weak tag with a text of our choice, as a client sends it. *)
let weak text = Option.get (Etag.parse (Printf.sprintf {|W/"%s"|} text))
let a_second_before = "Sun, 06 Nov 1994 08:49:36 GMT"
let a_second_later = "Sun, 06 Nov 1994 08:49:38 GMT"

(* -- Preconditions ------------------------------------------------------------ *)

(* The status of the answer about something with the tag ["v1"] that was changed
   at [time], and whether the handler ran. *)
let about ?(etag = Some (Etag.strong "v1")) ?(last_modified = Some time) ?meth headers =
  let ran = ref false in
  let response =
    Conditional.respond ?etag ?last_modified (request ?meth headers) (fun () ->
      ran := true;
      Kirin.text "body")
  in
  status response, !ran

let answers = pair int bool
let is what expected answer = check answers what expected answer
let sent = 200, true
let not_modified = 304, false
let failed = 412, false

let test_if_none_match () =
  let asks what expected value = is what expected (about [ "If-None-Match", value ]) in
  asks "the same tag" not_modified {|"v1"|};
  asks "the same tag, weak" not_modified {|W/"v1"|};
  asks "one of several" not_modified {|"v0", W/"v1"|};
  asks "any version" not_modified "*";
  asks "another tag" sent {|"v0"|};
  asks "no tag at all" sent "v1";
  is "on two lines" not_modified
    (about [ "If-None-Match", {|"v0"|}; "If-None-Match", {|"v1"|} ]);
  is "HEAD" not_modified (about ~meth:`HEAD [ "If-None-Match", {|"v1"|} ]);
  is "a weak version" not_modified
    (about ~etag:(Some (weak "v1")) [ "If-None-Match", {|W/"v1"|} ])

let test_if_modified_since () =
  let asks what expected value = is what expected (about [ "If-Modified-Since", value ]) in
  asks "the same time" not_modified date;
  asks "later" not_modified a_second_later;
  asks "before" sent a_second_before;
  asks "with the names of the days" not_modified "Sunday, 06-Nov-94 08:49:37 GMT";
  asks "as C writes it" not_modified "Sun Nov  6 08:49:37 1994";
  asks "as C writes it, a day before" sent "Sat Nov  5 08:49:37 1994";
  asks "as C writes it, a day of two digits" not_modified "Thu Nov 10 08:49:37 1994";
  asks "not a date" sent "yesterday";
  asks "in another time zone" sent "Sun, 06 Nov 1994 08:49:37 PST";
  asks "a day that was no Monday" sent "Mon, 06 Nov 1994 08:49:37 GMT";
  asks "a day that does not exist" sent "Thu, 31 Feb 2095 08:49:37 GMT";
  asks "an hour that does not exist" sent "Sun, 06 Nov 2095 24:49:37 GMT";
  is "two dates" sent (about [ "If-Modified-Since", date; "If-Modified-Since", date ]);
  is "a part of a second does not count" not_modified
    (about ~last_modified:(Some (time +. 0.9)) [ "If-Modified-Since", date ]);
  is "no time to compare it with" sent
    (about ~last_modified:None [ "If-Modified-Since", date ]);
  is "only for reading" sent (about ~meth:`POST [ "If-Modified-Since", date ])

(* A two-digit year is the one of the last hundred years in which the day of the
   week is right. *)
let test_two_digit_years () =
  let in_2026 = 1_767_225_600. (* Thursday, 1 January *) in
  let asks what expected value =
    is what expected (about ~last_modified:(Some in_2026) [ "If-Modified-Since", value ])
  in
  asks "2026" not_modified "Thursday, 01-Jan-26 00:00:00 GMT";
  asks "1926" sent "Friday, 01-Jan-26 00:00:00 GMT";
  asks "neither" sent "Monday, 01-Jan-26 00:00:00 GMT"

let test_if_match () =
  let asks ?meth what expected value =
    is what expected (about ?meth [ "If-Match", value ])
  in
  asks ~meth:`PUT "the same tag" sent {|"v1"|};
  asks ~meth:`PUT "one of several" sent {|"v0", "v1"|};
  asks ~meth:`PUT "any version" sent "*";
  asks ~meth:`PUT "another tag" failed {|"v0"|};
  (* Two versions with the same weak tag can differ, so a change could get lost. *)
  asks ~meth:`PUT "the same tag, weak" failed {|W/"v1"|};
  asks ~meth:`PUT "no tag at all" failed "v1";
  asks "for reading as well" failed {|"v0"|};
  is "a weak version" failed
    (about ~etag:(Some (weak "v1")) ~meth:`PUT [ "If-Match", {|W/"v1"|} ])

let test_if_unmodified_since () =
  let asks what expected value =
    is what expected (about ~meth:`PATCH [ "If-Unmodified-Since", value ])
  in
  asks "the same time" sent date;
  asks "later" sent a_second_later;
  asks "before" failed a_second_before;
  asks "not a date" sent "yesterday"

(* RFC 9110, 13.2.2. *)
let test_order () =
  is "If-Match comes before If-None-Match" failed
    (about [ "If-Match", {|"v0"|}; "If-None-Match", {|"v1"|} ]);
  is "If-Match replaces If-Unmodified-Since" sent
    (about ~meth:`PUT [ "If-Match", {|"v1"|}; "If-Unmodified-Since", a_second_before ]);
  is "If-None-Match replaces If-Modified-Since" sent
    (about [ "If-None-Match", {|"v0"|}; "If-Modified-Since", date ]);
  is "the tag counts, not the time" not_modified
    (about [ "If-None-Match", {|"v1"|}; "If-Modified-Since", a_second_before ])

let test_changes () =
  let none = about ~etag:None ~last_modified:None in
  is "create what is not there" sent (none ~meth:`PUT [ "If-None-Match", "*" ]);
  is "do not create it twice" failed (about ~meth:`PUT [ "If-None-Match", "*" ]);
  is "not with this version" failed (about ~meth:`PUT [ "If-None-Match", {|"v1"|} ]);
  is "change what is not there" failed (none ~meth:`PUT [ "If-Match", "*" ]);
  is "delete without a condition" sent (about ~meth:`DELETE []);
  is "another method" failed (about ~meth:(`Other "MKCOL") [ "If-Match", {|"v0"|} ]);
  is "there if only the time is known" sent
    (about ~etag:None ~meth:`PUT [ "If-Match", "*" ]);
  (* RFC 9110, 13.2.1. *)
  is "OPTIONS has no conditions" sent (about ~meth:`OPTIONS [ "If-Match", {|"v0"|} ])

(* -- What the answers look like ------------------------------------------------- *)

let fields response =
  List.sort compare
    (List.map
       (fun (name, value) -> String.lowercase_ascii name, value)
       (Http.Header.to_list (Response.headers response)))

let field_list = list (pair string string)

let page headers =
  Conditional.respond ~etag:(Etag.strong "v1") ~last_modified:time
    ~headers:[ "Cache-Control", "public, max-age=60"; "Vary", "Accept-Language" ]
    (request headers)
    (fun () ->
      Kirin.html "<p>"
      |> Kirin.set_header "Cache-Control" "no-store"
      |> Kirin.set_header "ETag" {|"other"|}
      |> Kirin.set_header "X-From" "handler")

let test_fields_of_200 () =
  check field_list "version and policy replace the ones of the handler"
    [
      "cache-control", "public, max-age=60";
      "content-type", "text/html; charset=utf-8";
      "etag", {|"v1"|};
      "last-modified", date;
      "vary", "Accept-Language";
      "x-from", "handler";
    ]
    (fields (page []))

let test_fields_of_304 () =
  let response = page [ "If-None-Match", {|"v1"|} ] in
  check string "no body" "" (Response.body_to_string response);
  check field_list "what a cache takes over"
    [ "cache-control", "public, max-age=60"; "etag", {|"v1"|}; "vary", "Accept-Language" ]
    (fields response);
  let without_tag =
    Conditional.respond ~last_modified:time (request [ "If-Modified-Since", date ]) (fun () ->
      fail "the handler ran")
  in
  check field_list "the time if there is no tag" [ "last-modified", date ] (fields without_tag)

(* What a cache takes over from a 304. *)
let taken_over =
  [
    "Cache-Control", "private, max-age=60"; "Content-Location", "/page";
    "Content-Security-Policy", "default-src 'self'"; "Expires", date; "Vary", "Accept-Language";
    "X-Frame-Options", "DENY";
  ]

(* The log says it only once for each field, so this test is before the next one. *)
let test_without_a_version () =
  let ask field =
    ignore
      (Conditional.respond (request []) (fun () -> Response.make ~headers:[ field ] (`String ""))
        : Response.t)
  in
  check (list string) "nobody can ask for a 304" []
    (Logged.by (fun () -> List.iter ask taken_over))

(* Without a tag nobody can ask for a 304 that lacks something. *)
let test_fields_that_a_304_would_lack () =
  let ask ?(headers = []) (name, value) =
    Conditional.respond ~etag:(Etag.strong "v1") ~last_modified:time ~headers (request [])
      (fun () ->
        Kirin.text "body"
        |> Kirin.with_etag (Etag.strong "v1")
        |> Kirin.set_header name value)
  in
  let version response = header "etag" response, header "last-modified" response in
  let is_sent ((name, value) as field) =
    let without = ask field and with_it = ask ~headers:[ field ] field in
    let versions = pair (option string) (option string) in
    check (pair int (option string)) name (200, Some value) (status without, header name without);
    check versions (name ^ ": no version") (None, None) (version without);
    check versions (name ^ " in ~headers") (Some {|"v1"|}, Some date) (version with_it)
  in
  let log =
    Logged.by (fun () ->
      List.iter is_sent taken_over;
      List.iter is_sent taken_over)
  in
  check int "lines in the log" (List.length taken_over) (List.length log);
  let names (name, _) line = Test_responses.contains line (name ^ ", but ~headers") in
  check bool "one for each" true
    (List.for_all (fun field -> List.exists (names field) log) taken_over)

(* [security_headers] gives a response without a policy its own one. On the 304 it cannot see that
   the page has another one, and the browser would take the wrong one over. *)
let test_policy_of_the_page () =
  let own = "default-src 'self'" in
  let policy response = header "content-security-policy" response in
  let ask ?(headers = []) asked =
    Kirin.security_headers
      (fun req ->
        Conditional.respond ~etag:(Etag.strong "v1") ~headers req (fun () ->
          Kirin.html "page" |> Kirin.set_header "Content-Security-Policy" own))
      (request asked)
  in
  let is what expected response =
    check (pair int (option string)) what expected (status response, policy response)
  in
  let headers = [ "Content-Security-Policy", own ] in
  is "the page" (200, Some own) (ask ~headers []);
  is "the 304" (304, Some own) (ask ~headers [ "If-None-Match", {|"v1"|} ]);
  check (option string) "without ~headers nobody can ask" None (header "etag" (ask []))

(* RFC 9530: a Content-Digest is about the bytes of this one answer, a Repr-Digest about the whole
   content. *)
let test_digests () =
  let page =
    Kirin.text "0123456789"
    |> Kirin.with_etag (Etag.strong "v1")
    |> Kirin.set_header "Content-Digest" "sha-256=:a:"
    |> Kirin.set_header "Repr-Digest" "sha-256=:b:"
  in
  let is what expected headers =
    let response = Kirin.etag (fun _ -> page) (request headers) in
    check
      (triple int (option string) (option string))
      what expected
      (status response, header "content-digest" response, header "repr-digest" response)
  in
  is "all of it" (200, Some "sha-256=:a:", Some "sha-256=:b:") [];
  is "a part" (206, None, Some "sha-256=:b:") [ "Range", "bytes=0-3" ];
  is "nothing new" (304, None, None) [ "If-None-Match", {|"v1"|} ];
  is "outside" (416, None, None) [ "Range", "bytes=10-" ];
  is "another version" (412, None, None) [ "If-Match", {|"v0"|} ]

(* It is not the page, so nobody should keep it as such, or save it as a file. *)
let test_fields_of_412 () =
  let asks_for_another_version = [ "If-Match", {|"v0"|} ] in
  let is what expected response =
    check int what 412 (status response);
    check field_list what (("cache-control", "no-store") :: expected) (fields response)
  in
  is "before the page is made" [] (page asks_for_another_version);
  let ready =
    Kirin.html "<p>"
    |> Kirin.with_etag (Etag.strong "v1")
    |> Kirin.set_header "Cache-Control" "public, max-age=60"
    |> Kirin.add_header "Vary" "Accept-Language"
    |> Kirin.attachment "page.html"
  in
  is "instead of a page that is ready" [ "vary", "Accept-Language" ]
    (Kirin.etag (fun _ -> ready) (request asks_for_another_version))

let test_answer_to_a_change () =
  let response =
    Conditional.respond ~etag:(Etag.strong "v1") (request ~meth:`PUT [ "If-Match", {|"v1"|} ])
      (fun () -> Kirin.text "changed" |> Kirin.with_etag (Etag.strong "v2"))
  in
  check (option string) "has the new version" (Some {|"v2"|}) (header "etag" response)

let test_other_answers_stay () =
  let response =
    Conditional.respond ~etag:(Etag.strong "v1") (request []) (fun () -> Kirin.redirect "/login")
  in
  check field_list "a redirect is not this version" [ "location", "/login" ] (fields response)

let test_refused_headers () =
  match
    Conditional.respond ~headers:[ "X-A", "b\r\nSet-Cookie: c" ] (request []) (fun () ->
      Kirin.text "")
  with
  | (_ : Response.t) -> fail "accepted"
  | exception Invalid_argument _ -> ()

(* -- Ranges ------------------------------------------------------------------------ *)

let content = "0123456789"

let part ?(etag = Etag.strong "v1") ?(content = content) ?meth headers =
  Conditional.respond ~etag
    ~headers:[ "Cache-Control", "no-cache"; "Vary", "Origin" ]
    (request ?meth headers)
    (fun () -> Kirin.text content)

let gives what expected response =
  check
    (triple int (option string) string)
    what expected
    (status response, header "content-range" response, Response.body_to_string response)

let whole = 200, None, content

let test_ranges () =
  let asks range expected = gives range expected (part [ "Range", range ]) in
  let partial range text = 206, Some ("bytes " ^ range ^ "/10"), text in
  asks "bytes=0-3" (partial "0-3" "0123");
  asks "bytes=3-3" (partial "3-3" "3");
  asks "bytes=4-" (partial "4-9" "456789");
  asks "bytes=-3" (partial "7-9" "789");
  asks "bytes=8-100" (partial "8-9" "89");
  asks "bytes=-100" (partial "0-9" content);
  asks "bytes=0-99999999999999999999999" (partial "0-9" content);
  asks "Bytes=0-3" (partial "0-3" "0123");
  asks "bytes= 0-3 ," (partial "0-3" "0123")

(* A slow client holds the answer for long. A copy of the part would be as long as the text. *)
let test_part_of_a_long_text () =
  let long = String.init 1_000_000 (fun i -> Char.chr (i mod 251)) in
  let answer = part ~content:long [ "Range", "bytes=1-" ] in
  (match Response.body answer with
   | Stream { length; write = _ } -> check (option int) "its length is known" (Some 999_999) length
   | String _ | Upgrade _ | Problem _ -> fail "a copy");
  let blocks = Stream_body.blocks_in_turns answer in
  check bool "in slices" true (List.for_all (fun block -> String.length block <= 65536) blocks);
  check bool "all of the part" true
    (String.equal (String.sub long 1 999_999) (String.concat "" blocks))

let test_ranges_outside () =
  let asks range =
    let response = part [ "Range", range ] in
    check int range 416 (status response);
    check (option string) "how long it is" (Some "bytes */10") (header "content-range" response);
    check (option string) "not kept as this version" None (header "etag" response);
    check (option string) "nor as this page" (Some "no-store") (header "cache-control" response);
    check (option string) "for the same clients" (Some "Origin") (header "vary" response)
  in
  asks "bytes=10-";
  asks "bytes=10-20";
  asks "bytes=-0";
  asks "bytes=99999999999999999999999-"

let test_ignored_ranges () =
  let asks range = gives range whole (part [ "Range", range ]) in
  List.iter asks
    [
      "bytes=5-2"; "bytes=a-b"; "bytes=0-b"; "bytes=-"; "bytes=+1-3"; "bytes=0x1-3"; "bytes=1";
      "bytes=1-2-3"; "bytes="; "bytes"; "0-3"; "lines=0-3"; "bytes=0-1,4-5"; "";
    ];
  gives "two lines" whole (part [ "Range", "bytes=0-3"; "Range", "bytes=0-3" ]);
  gives "POST" whole (part ~meth:`POST [ "Range", "bytes=0-3" ]);
  gives "HEAD" whole (part ~meth:`HEAD [ "Range", "bytes=0-3" ]);
  gives "an empty content" (200, None, "") (part ~content:"" [ "Range", "bytes=0-3" ])

let test_if_range () =
  let asks ?etag what expected value =
    gives what expected (part ?etag [ "Range", "bytes=8-"; "If-Range", value ])
  in
  let rest = 206, Some "bytes 8-9/10", "89" in
  asks "the version that the client has a part of" rest {|"v1"|};
  asks "another version" whole {|"v0"|};
  asks "a weak tag" whole {|W/"v1"|};
  asks ~etag:(weak "v1") "a weak version" whole {|W/"v1"|};
  asks "a date" whole date;
  asks "nothing" whole "";
  gives "without a tag here" whole
    (Conditional.respond ~last_modified:time
       (request [ "Range", "bytes=8-"; "If-Range", date ])
       (fun () -> Kirin.text content))

(* RFC 9110, 15.3.7: the headers that the 200 would have had. *)
let test_fields_of_206 () =
  check field_list "as for the whole content"
    [
      "cache-control", "no-cache";
      "content-range", "bytes 0-3/10";
      "content-type", "text/plain; charset=utf-8";
      "etag", {|"v1"|};
      "vary", "Origin";
    ]
    (fields (part [ "Range", "bytes=0-3" ]))

let test_condition_before_range () =
  check int "304" 304 (status (part [ "Range", "bytes=0-3"; "If-None-Match", {|"v1"|} ]))

(* -- Responses that are ready --------------------------------------------------------- *)

let after ?meth ?(headers = []) response =
  Kirin.etag (fun _ -> response) (request ?meth headers)

let test_middleware_tag () =
  let response = after (Kirin.text "hello") in
  let tag = Etag.to_string (Etag.generate "hello") in
  check (option string) "of the body" (Some tag) (header "etag" response);
  let again = after ~headers:[ "If-None-Match", tag ] in
  check int "the same page" 304 (status (again (Kirin.text "hello")));
  check int "another page" 200 (status (again (Kirin.text "hello!")));
  check int "HEAD" 304
    (status (after ~meth:`HEAD ~headers:[ "If-None-Match", tag ] (Kirin.text "hello")))

(* A cache takes these over into its copy, and a middleware around this one sees what the
   handler has set. A 304 has no content, so nothing about it either. With a tag, a time says
   nothing more (RFC 9110, 15.4.5). *)
let test_middleware_fields_of_304 () =
  let kept =
    [
      "cache-control", "max-age=60"; "content-location", "/en";
      "content-security-policy", "default-src 'self'"; "expires", "0"; "set-cookie", "a=1";
      "set-cookie", "b=2"; "vary", "Accept-Language";
    ]
  and left_out =
    [
      "content-encoding", "identity"; "content-language", "en"; "content-length", "5";
      "content-type", "text/html"; "last-modified", date;
    ]
  in
  let tag = Etag.to_string (Etag.generate "hello") in
  let response =
    after ~headers:[ "If-None-Match", tag ]
      (Response.make ~headers:(kept @ left_out) (`String "hello"))
  in
  check int "status" 304 (status response);
  check string "no body" "" (Response.body_to_string response);
  check field_list "fields" (List.sort compare (("etag", tag) :: kept)) (fields response)

let test_middleware_keeps_versions () =
  let page = Kirin.text "hello" |> Kirin.with_etag (weak "7") in
  check (option string) "the tag of the handler" (Some {|W/"7"|}) (header "etag" (after page));
  check int "is what counts" 304 (status (after ~headers:[ "If-None-Match", {|"7"|} ] page));
  let dated = Kirin.stream (fun _ -> ()) |> Kirin.set_header "Last-Modified" date in
  check int "a time is a version too" 304
    (status (after ~headers:[ "If-Modified-Since", date ] dated))

let test_middleware_range () =
  let ask headers = after ~headers (Kirin.text content) in
  gives "a part" (206, Some "bytes 2-3/10", "23") (ask [ "Range", "bytes=2-3" ]);
  let tag = Etag.to_string (Etag.generate content) in
  gives "the rest of the same version" (206, Some "bytes 8-9/10", "89")
    (ask [ "Range", "bytes=8-"; "If-Range", tag ])

let test_middleware_streams () =
  let stream = Kirin.stream (fun send -> send content) in
  check field_list "no version, no change" [] (fields (after stream));
  let named = Kirin.with_etag (Etag.strong "v1") stream in
  check int "a version" 304 (status (after ~headers:[ "If-None-Match", {|"v1"|} ] named));
  gives "no parts" whole (after ~headers:[ "Range", "bytes=0-3" ] named)

let test_middleware_leaves_alone () =
  let untouched what ?meth response =
    let answer = after ?meth ~headers:[ "If-None-Match", "*"; "Range", "bytes=0-0" ] response in
    check int (what ^ ": status") (status response) (status answer);
    check field_list what (fields response) (fields answer)
  in
  untouched "a 404" (Kirin.not_found ());
  untouched "a 201" (Kirin.text ~status:`Created "a");
  untouched "a 206" (Kirin.text ~status:`Partial_content "a");
  untouched "an empty page" (Kirin.text "");
  untouched "an answer to POST" ~meth:`POST (Kirin.text "a")

let () =
  let case name test = test_case name `Quick test in
  run "Conditional requests"
    [
      ( "preconditions",
        [
          case "If-None-Match" test_if_none_match;
          case "If-Modified-Since" test_if_modified_since;
          case "years of two digits" test_two_digit_years;
          case "If-Match" test_if_match;
          case "If-Unmodified-Since" test_if_unmodified_since;
          case "their order" test_order;
          case "changes" test_changes;
        ] );
      ( "answers",
        [
          case "200" test_fields_of_200;
          case "304" test_fields_of_304;
          case "a page without a version" test_without_a_version;
          case "fields that a 304 would lack" test_fields_that_a_304_would_lack;
          case "the policy of a page" test_policy_of_the_page;
          case "digests" test_digests;
          case "412" test_fields_of_412;
          case "to a change" test_answer_to_a_change;
          case "that are not the page" test_other_answers_stay;
          case "headers that cannot be sent" test_refused_headers;
        ] );
      ( "ranges",
        [
          case "one part" test_ranges;
          case "a part of a long text" test_part_of_a_long_text;
          case "outside" test_ranges_outside;
          case "ignored" test_ignored_ranges;
          case "If-Range" test_if_range;
          case "headers of a part" test_fields_of_206;
          case "conditions come first" test_condition_before_range;
        ] );
      ( "middleware",
        [
          case "the tag of a body" test_middleware_tag;
          case "its 304" test_middleware_fields_of_304;
          case "versions of the handler" test_middleware_keeps_versions;
          case "parts" test_middleware_range;
          case "streams" test_middleware_streams;
          case "what stays as it is" test_middleware_leaves_alone;
        ] );
    ]
