(** Cookie shortcuts of the Kirin facade. The cookie rules are tested in
    test_cookie.ml. *)

open Alcotest
open Test_helpers

let cookie_line resp =
  match Kirin.response_header "set-cookie" resp with
  | Some line -> line
  | None -> Alcotest.fail "no set-cookie header"

(* A request that sends back the cookie [resp] sets. *)
let next_request resp =
  let pair = List.hd (String.split_on_char ';' (cookie_line resp)) in
  make_test_request ~headers:[ "cookie", pair ] "/"

let theme = Kirin.Cookie.make "theme"

let test_set_and_read () =
  let req = next_request (Kirin.html "ok" |> Kirin.set_cookie theme "dark; blue") in
  check (option string) "cookie" (Some "dark; blue") (Kirin.cookie theme req);
  check (list (pair string string)) "cookies" [ "theme", "dark; blue" ] (Kirin.cookies req)

let test_delete () =
  let line = cookie_line (Kirin.html "ok" |> Kirin.delete_cookie theme) in
  check bool "Max-Age=0" true (string_contains line "; Max-Age=0")

let test_signed () =
  Kirin.set_cookie_secret "this-is-a-very-secure-secret-key-at-least-32-chars";
  let req = next_request (Kirin.html "ok" |> Kirin.set_cookie_signed theme "dark; blue") in
  check (option string) "signed" (Some "dark; blue") (Kirin.cookie_signed theme req);
  let forged = make_test_request ~headers:[ "cookie", "theme=dark.c2ln" ] "/" in
  check (option string) "forged" None (Kirin.cookie_signed theme forged)

let tests = [
  test_case "set and read a cookie" `Quick test_set_and_read;
  test_case "delete a cookie" `Quick test_delete;
  test_case "signed cookies" `Quick test_signed;
]
