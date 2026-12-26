(** Response tests - can test without a running server *)

open Alcotest
open Test_helpers

let test_response_html () =
  let resp = Kirin.html "<h1>Hello</h1>" in
  check string "html body" "<h1>Hello</h1>" (response_body_to_string (Kirin.Response.body resp));
  check (option string) "content-type" (Some "text/html; charset=utf-8")
    (Kirin.Response.header "content-type" resp)

let test_response_json () =
  let json = `Assoc [("status", `String "ok"); ("count", `Int 42)] in
  let resp = Kirin.json json in
  check string "json body" {|{"status":"ok","count":42}|} (response_body_to_string (Kirin.Response.body resp));
  check (option string) "content-type" (Some "application/json; charset=utf-8")
    (Kirin.Response.header "content-type" resp)

let test_response_text () =
  let resp = Kirin.text "plain text" in
  check string "text body" "plain text" (response_body_to_string (Kirin.Response.body resp));
  check (option string) "content-type" (Some "text/plain; charset=utf-8")
    (Kirin.Response.header "content-type" resp)

let test_response_redirect () =
  let resp = Kirin.redirect "/new-location" in
  check int "status" 302 (Kirin.Response.status_code resp);
  check (option string) "location" (Some "/new-location")
    (Kirin.Response.header "location" resp)

let test_response_not_found () =
  let resp = Kirin.not_found () in
  check int "status" 404 (Kirin.Response.status_code resp)

let test_response_with_header () =
  let resp = Kirin.html "<p>test</p>"
    |> Kirin.with_header "x-custom" "value" in
  check (option string) "custom header" (Some "value")
    (Kirin.Response.header "x-custom" resp)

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

let test_with_header_rejects_line_break () =
  List.iter
    (fun (what, v) ->
      expect_invalid_arg ("value " ^ what) (fun () -> Kirin.text "ok" |> Kirin.with_header "x-note" v);
      expect_invalid_arg ("name " ^ what) (fun () -> Kirin.text "ok" |> Kirin.with_header v "x"))
    line_breaking_values

let test_with_headers_rejects_line_break () =
  List.iter
    (fun (what, v) ->
      expect_invalid_arg what (fun () ->
        Kirin.text "ok" |> Kirin.Response.with_headers [ ("x-a", "fine"); ("x-note", v) ]))
    line_breaking_values

let test_make_rejects_line_break () =
  List.iter
    (fun (what, v) ->
      expect_invalid_arg what (fun () ->
        Kirin.Response.make ~headers:(Http.Header.of_list [ ("x-note", v) ]) (`String "")))
    line_breaking_values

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
  let check_redirect what wanted resp =
    check (pair int (option string)) what wanted
      (Kirin.Response.status_code resp, Kirin.Response.header "location" resp)
  in
  let redirect target = Kirin.redirect_local ~default:"/home" target in
  check_redirect "a page" (302, Some "/a?b=c") (redirect (Some "/a?b=c"));
  check_redirect "nothing" (302, Some "/home") (redirect None);
  check_redirect "another site" (302, Some "/home") (redirect (Some "//evil.example"));
  check_redirect "a line break" (302, Some "/home") (redirect (Some "/a\r\nb: c"));
  check_redirect "a status" (303, Some "/a")
    (Kirin.redirect_local ~status:`See_other ~default:"/home" (Some "/a"))

let tests = [
  test_case "html response" `Quick test_response_html;
  test_case "json response" `Quick test_response_json;
  test_case "text response" `Quick test_response_text;
  test_case "redirect response" `Quick test_response_redirect;
  test_case "not found response" `Quick test_response_not_found;
  test_case "with header" `Quick test_response_with_header;
  test_case "redirect rejects CR, LF, NUL" `Quick test_redirect_rejects_line_break;
  test_case "with_header rejects CR, LF, NUL" `Quick test_with_header_rejects_line_break;
  test_case "with_headers rejects CR, LF, NUL" `Quick test_with_headers_rejects_line_break;
  test_case "make rejects CR, LF, NUL in headers" `Quick test_make_rejects_line_break;
  test_case "is_local" `Quick test_is_local;
  test_case "redirect_local" `Quick test_redirect_local;
]
