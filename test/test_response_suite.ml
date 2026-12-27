(** Response tests - can test without a running server *)

open Alcotest
open Test_helpers

let fields = list (pair string string)

let headers_of resp =
  List.map
    (fun (name, value) -> String.lowercase_ascii name, value)
    (Http.Header.to_list (Kirin.Response.headers resp))

let test_response_html () =
  let resp = Kirin.html "<h1>Hello</h1>" in
  check string "html body" "<h1>Hello</h1>" (response_body_to_string (Kirin.Response.body resp));
  check (option string) "content-type" (Some "text/html; charset=utf-8")
    (Kirin.Response.header "content-type" resp)

let test_response_json () =
  let json = `Assoc [("status", `String "ok"); ("count", `Int 42)] in
  let resp = Kirin.json json in
  check string "json body" {|{"status":"ok","count":42}|} (response_body_to_string (Kirin.Response.body resp));
  (* Whoever reads it as HTML finds no tag. *)
  check string "a text with a tag" {|"\u003cb\u003e \u0026"|}
    (Kirin.Response.body_to_string (Kirin.json (`String "<b> &")));
  check (option string) "content-type" (Some "application/json; charset=utf-8")
    (Kirin.Response.header "content-type" resp)

let test_response_text () =
  let resp = Kirin.text "plain text" in
  check string "text body" "plain text" (response_body_to_string (Kirin.Response.body resp));
  check (option string) "content-type" (Some "text/plain; charset=utf-8")
    (Kirin.Response.header "content-type" resp)

let test_data () =
  let ics = "BEGIN:VCALENDAR\r\n\000\255" in
  let resp = Kirin.data ~content_type:"text/calendar; charset=utf-8" ics in
  let seen resp =
    (Kirin.Response.status_code resp, headers_of resp, Kirin.Response.body_to_string resp)
  in
  check (triple int fields string) "its bytes and its type"
    (200, [ "content-type", "text/calendar; charset=utf-8" ], ics)
    (seen resp);
  check (triple int fields string) "another status"
    (404, [ "content-type", "image/png" ], "png")
    (seen (Kirin.data ~status:`Not_found ~content_type:"image/png" "png"))

let where resp = Kirin.Response.status_code resp, Kirin.Response.header "location" resp
let place = pair int (option string)

let test_redirect () =
  check place "after a form" (303, Some "/new-location") (where (Kirin.redirect "/new-location"));
  List.iter
    (fun (status, code) ->
      check place (string_of_int code) (code, Some "/a") (where (Kirin.redirect ~status "/a"));
      check bool "its number" true (Kirin.Response.redirection_of_int code = Some status))
    [
      `Moved_permanently, 301; `Found, 302; `See_other, 303; `Temporary_redirect, 307;
      `Permanent_redirect, 308;
    ];
  List.iter
    (fun code ->
      check bool (string_of_int code) true (Kirin.Response.redirection_of_int code = None))
    [ 0; 200; 300; 304; 305; 306; 309; 500 ]

(* RFC 3986 has a few characters for an address. The others go as their bytes. *)
let test_redirect_escapes () =
  let sent address = Kirin.Response.header "location" (Kirin.redirect address) in
  List.iter
    (fun (address, wanted) -> check (option string) address (Some wanted) (sent address))
    [
      "/경기", "/%EA%B2%BD%EA%B8%B0";
      "/a b?c=d e", "/a%20b?c=d%20e";
      "/a%20b", "/a%20b";
      "https://a.example:8443/~b/[c]?d=e&f='g'(h)*i+j,k;l!m$n#o", "https://a.example:8443/~b/[c]?d=e&f='g'(h)*i+j,k;l!m$n#o";
      {|/<a>"b"|}, "/%3Ca%3E%22b%22";
      "/a^b`c{d|e}f\\g", "/a%5Eb%60c%7Bd%7Ce%7Df%5Cg";
      "/\255", "/%FF";
      "", "";
    ]

let test_response_not_found () =
  let resp = Kirin.not_found () in
  check int "status" 404 (Kirin.Response.status_code resp)

let test_set_header () =
  let resp =
    Kirin.html "<p>test</p>"
    |> Kirin.add_header "Vary" "Origin"
    |> Kirin.add_header "vary" "Accept-Language"
    |> Kirin.set_header "Content-Type" "application/xhtml+xml"
  in
  check fields "one instead of the one before"
    [ "content-type", "application/xhtml+xml"; "vary", "Origin"; "vary", "Accept-Language" ]
    (headers_of resp);
  check fields "one instead of all before"
    [ "content-type", "application/xhtml+xml"; "vary", "*" ]
    (headers_of (Kirin.set_header "vary" "*" resp))

(* A CR or LF in a header ends the line early, so the rest becomes a header
   of its own; NUL ends it for some parsers. *)
let line_breaking_values = [ ("CR LF", "/x\r\nSet-Cookie: pwn=1"); ("LF", "a\nb"); ("NUL", "a\000b") ]

let expect_invalid_arg what f =
  match f () with
  | exception Invalid_argument _ -> ()
  | (_ : Kirin.Response.t) -> failf "%s: expected Invalid_argument" what

let test_redirect_rejects_line_break () =
  List.iter (fun (what, v) -> expect_invalid_arg what (fun () -> Kirin.redirect v))
    line_breaking_values

let test_headers_reject_line_break () =
  let refuses how change =
    List.iter
      (fun (what, v) ->
        expect_invalid_arg (how ^ ": value " ^ what) (fun () -> Kirin.text "ok" |> change "x-note" v);
        expect_invalid_arg (how ^ ": name " ^ what) (fun () -> Kirin.text "ok" |> change v "x"))
      line_breaking_values
  in
  refuses "set_header" Kirin.set_header;
  refuses "add_header" Kirin.add_header;
  refuses "make" (fun name value _ ->
    Kirin.Response.make ~headers:[ "x-a", "fine"; name, value ] (`String ""));
  List.iter
    (fun (what, content_type) ->
      expect_invalid_arg ("data: " ^ what) (fun () -> Kirin.data ~content_type ""))
    line_breaking_values

let test_make () =
  let resp =
    Kirin.Response.make ~status:`Created
      ~headers:[ "Link", "</a>"; "x-a", "1"; "link", "</b>" ]
      (`String "made")
  in
  check int "status" 201 (Kirin.Response.status_code resp);
  check fields "all of them, in their order" [ "link", "</a>"; "x-a", "1"; "link", "</b>" ]
    (headers_of resp)

(* Whether a browser stays on the site, by https://url.spec.whatwg.org/#url-parsing: it
   reads a backslash as a slash, and drops tabs and line breaks before anything else. *)
let test_is_local () =
  let check_all wanted =
    List.iter (fun target ->
      check bool (Printf.sprintf "%S" target) wanted (Kirin.Response.is_local target))
  in
  check_all true [ "/"; "/a/b"; "/a//b"; "/a?next=//b"; "/a#b"; "/.//a"; "/가"; "/a b" ];
  check_all false
    [
      ""; "a"; "?a"; "#a"; "//a"; "///a"; "/\\a"; "\\\\a"; "\\/a"; "/a\\b";
      "/\t/a"; "/\n/a"; "/\r/a"; "\t//a"; " //a"; "/a\000"; "/a\127";
      "https://a"; "https:a"; "javascript:alert(1)";
    ]

let test_redirect_local () =
  let leads what wanted target =
    check place what wanted (where (Kirin.redirect_local ~default:"/home" target))
  in
  leads "a page" (303, Some "/a?b=c") (Some "/a?b=c");
  leads "nothing" (303, Some "/home") None;
  leads "another site" (303, Some "/home") (Some "//evil.example");
  leads "a line break" (303, Some "/home") (Some "/a\r\nb: c");
  (* As [Kirin.query "next"] gives it: decoded. *)
  leads "a path that is decoded" (303, Some "/%EA%B0%80?b=c%20d") (Some "/가?b=c d");
  check place "a status" (307, Some "/a")
    (where (Kirin.redirect_local ~status:`Temporary_redirect ~default:"/home" (Some "/a")))

let tests = [
  test_case "html response" `Quick test_response_html;
  test_case "json response" `Quick test_response_json;
  test_case "text response" `Quick test_response_text;
  test_case "data" `Quick test_data;
  test_case "make" `Quick test_make;
  test_case "redirect" `Quick test_redirect;
  test_case "redirect escapes" `Quick test_redirect_escapes;
  test_case "not found response" `Quick test_response_not_found;
  test_case "set_header and add_header" `Quick test_set_header;
  test_case "redirect rejects CR, LF, NUL" `Quick test_redirect_rejects_line_break;
  test_case "headers reject CR, LF, NUL" `Quick test_headers_reject_line_break;
  test_case "is_local" `Quick test_is_local;
  test_case "redirect_local" `Quick test_redirect_local;
]
