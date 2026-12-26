(** [Kirin.Signed] and [Kirin.Secret]. The signature itself is shared with signed cookies,
    and {!Test_cookie} covers its times. *)

open Alcotest
open Auth_support
module Signed = Kirin.Signed
module Cookie = Kirin.Cookie

let secret = String.make 32 'k'
let key = Signed.key secret
let reset = Signed.make ~key ~valid_for:3600 "password reset"
let signed_at = 1_800_000_000.
let sign ?(now = signed_at) t value = Signed.sign ~clock:(at now) t value
let verify ?(now = signed_at) t text = Signed.verify ~clock:(at now) t text

let answer =
  result string
    (testable
       (fun ppf error ->
         Fmt.string ppf (match error with `Invalid -> "invalid" | `Expired -> "expired"))
       ( = ))

let test_times () =
  let text = sign reset "7" in
  check answer "at once" (Ok "7") (verify reset text);
  check answer "in time" (Ok "7") (verify ~now:(signed_at +. 3599.) reset text);
  check answer "too late" (Error `Expired) (verify ~now:(signed_at +. 3600.) reset text)

(* Links in mails outlive a release. This text was computed with Python. *)
let test_format () =
  let text = "1800000000.3600.hO6vEM5MeodCGg5yTT2E0IhHBBW9QLFP9Ogth1H44fg.7IKs7Jqp7J6QIDc" in
  check string "sign" text (sign reset "사용자 7");
  check answer "verify" (Ok "사용자 7") (verify reset text)

let every_value =
  QCheck.Test.make ~name:"every value comes back, in a text for a URL" ~count:300
    (QCheck.make ~print:(Printf.sprintf "%S") QCheck.Gen.string)
    (fun value ->
      let text = sign reset value in
      let stays = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' -> true | _ -> false in
      String.for_all stays text && verify reset text = Ok value)

let test_every_letter () =
  let text = sign reset "user 7" in
  String.iteri
    (fun i c ->
      let changed = String.mapi (fun j d -> if i <> j then d else if c = '1' then '2' else '1') text in
      check answer (Printf.sprintf "letter %d" i) (Error `Invalid) (verify reset changed))
    text;
  List.iter
    (fun text -> check answer text (Error `Invalid) (verify reset text))
    [ ""; "."; "..."; "1800000000.3600.."; text ^ "="; text ^ "A" ]

let test_purpose () =
  let other = Signed.make ~key ~valid_for:3600 "unsubscribe" in
  check answer "another purpose" (Error `Invalid) (verify other (sign reset "7"));
  let another_key = Signed.make ~key:(Signed.key (String.make 32 'x')) ~valid_for:3600 "password reset" in
  check answer "another key" (Error `Invalid) (verify another_key (sign reset "7"));
  let after_a_change =
    Signed.make ~key:(Signed.key ~previous:[ secret ] (String.make 32 'x')) ~valid_for:3600
      "password reset"
  in
  check answer "the key of before" (Ok "7") (verify after_a_change (sign reset "7"))

(* One key for both, and one name. *)
let test_cookie_is_no_link () =
  let link = Signed.make ~key ~valid_for:3600 "login"
  and cookie = Cookie.Signed.make ~key ~valid_for:3600 "login" in
  let clock = at signed_at in
  let of_cookie =
    match header_lines "set-cookie" (Cookie.Signed.set ~clock cookie "7" (Kirin.text "")) with
    | [ line ] -> List.hd (String.split_on_char ';' line)
    | lines -> failf "%d cookies" (List.length lines)
  in
  let request value = Kirin.Request.make `GET "/" ~headers:[ "cookie", value ] in
  check bool "the cookie is right" true (Cookie.Signed.get ~clock cookie (request of_cookie) = Ok "7");
  let value = String.sub of_cookie 6 (String.length of_cookie - 6) in
  check answer "a cookie as a link" (Error `Invalid) (verify link value);
  check bool "a link as a cookie" true
    (Cookie.Signed.get ~clock cookie (request ("login=" ^ sign link "7")) = Error `Invalid)

let test_declaration () =
  let refused what declare =
    match declare () with
    | exception Invalid_argument _ -> ()
    | () -> failf "%s was accepted" what
  in
  refused "a short key" (fun () -> ignore (Signed.key (String.make 31 'k')));
  refused "no time" (fun () -> ignore (Signed.make ~key ~valid_for:0 "x"))

let test_secret () =
  List.iter
    (fun (a, b) ->
      check bool (Printf.sprintf "%S and %S" a b) (String.equal a b) (Kirin.Secret.equal a b))
    [ "", ""; "a", "a"; "a", "b"; "a", ""; "ab", "abc"; "abc", "abd"; "\000", "" ]

let () =
  run "Kirin.Signed"
    [
      ( "signed",
        [
          test_case "times" `Quick test_times;
          test_case "format" `Quick test_format;
          QCheck_alcotest.to_alcotest every_value;
          test_case "every letter counts" `Quick test_every_letter;
          test_case "purpose and key" `Quick test_purpose;
          test_case "a cookie is no link" `Quick test_cookie_is_no_link;
          test_case "declaration" `Quick test_declaration;
        ] );
      "secret", [ test_case "equal" `Quick test_secret ];
    ]
