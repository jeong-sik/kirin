(** [Kirin.Url]: the server reads the parts that an address was made from. *)

open Alcotest
module Url = Kirin.Url
module Target = Kirin_http.Target

let test_paths () =
  let check_path what expected path = check string what expected path in
  check_path "nothing" "/" (Url.path []);
  check_path "parts" "/seats/12" (Url.path [ "seats"; "12" ]);
  check_path "a slash at the end" "/seats/" (Url.path [ "seats"; "" ]);
  check_path "an empty part" "/a//b" (Url.path [ "a"; ""; "b" ]);
  check_path "what means something in an address" "/a%2Fb%3Fc%23d%25e%5Cf%26g%2Bh%20i"
    (Url.path [ "a/b?c#d%e\\f&g+h i" ]);
  check_path "what does not" "/azAZ09-._~:@" (Url.path [ "azAZ09-._~:@" ]);
  check_path "another language" "/%EA%B0%80" (Url.path [ "가" ]);
  check_path "a query" "/search?q=a+%26+b&page=2"
    (Url.path ~query:[ ("q", "a & b"); ("page", "2") ] [ "search" ]);
  check_path "no fields" "/search" (Url.path ~query:[] [ "search" ]);
  check_path "a fragment" "/seats#row%201%22" (Url.path ~fragment:"row 1\"" [ "seats" ]);
  check_path "all of it" "/seats?a=1#b" (Url.path ~fragment:"b" ~query:[ ("a", "1") ] [ "seats" ])

(* A browser takes dots out of an address and reads two slashes as the start of a host. *)
let test_parts_that_cannot_be_written () =
  let nowhere = "%EF%BF%BD" in
  List.iter
    (fun (parts, expected) ->
      check string (String.concat "/" (List.map (Printf.sprintf "%S") parts)) expected (Url.path parts))
    [ ([ "" ], "/" ^ nowhere);
      ([ ""; "evil.example" ], "/" ^ nowhere ^ "/evil.example");
      ([ ".." ], "/" ^ nowhere);
      ([ "seats"; "."; "x" ], "/seats/" ^ nowhere ^ "/x");
      ([ "seats"; ".."; "x" ], "/seats/" ^ nowhere ^ "/x");
      ([ "a\000b" ], "/a" ^ nowhere ^ "b");
      ([ "a\xFFb" ], "/a" ^ nowhere ^ "b");
      ([ "..."; "..a"; "%2e%2e" ], "/.../..a/%252e%252e") ]

let test_ascii () =
  let every_sign = "https://user@[::1]:80/a-b_c.d~e/f%20?g=h&i=j+k#l!$'()*,;" in
  List.iter
    (fun (address, expected) -> check string address expected (Url.ascii address))
    [ ("", "");
      (every_sign, every_sign);
      ("/\\evil.example/가 \"<x>\"", "/%5Cevil.example/%EA%B0%80%20%22%3Cx%3E%22");
      ("/^`{|}\n\127\255", "/%5E%60%7B%7C%7D%0A%7F%FF") ]

let one_of values = QCheck2.Gen.(oneof (List.map return values))

let gen_text =
  QCheck2.Gen.(
    map (String.concat "")
      (list_size (int_range 0 4)
         (one_of
            [ "/"; "."; ".."; "?"; "#"; "%"; "%2e"; "%2F"; "\\"; "&"; "="; "+"; " "; ";"; "@"; ":"; "~";
              "a"; "Z"; "가"; "\u{1F3C0}"; "\000"; "\n"; "\xFF"; "evil.example"; "javascript:"; "\"><b>" ])))

let utf_8 text =
  let out = Buffer.create 16 in
  let rec from i =
    if i < String.length text then begin
      let decoded = String.get_utf_8_uchar text i in
      Buffer.add_utf_8_uchar out (Uchar.utf_decode_uchar decoded);
      from (i + Uchar.utf_decode_length decoded)
    end
  in
  from 0;
  Buffer.contents out

(* What the server has to read for each part. *)
let read_part i part =
  if part = "." || part = ".." || (part = "" && i = 0) then "\u{FFFD}"
  else utf_8 (String.concat "\u{FFFD}" (String.split_on_char '\000' part))

let prop_target =
  QCheck2.Test.make ~name:"the server reads the parts and the fields, and nothing else" ~count:20_000
    ~print:QCheck2.Print.(pair (list string) (list (pair string string)))
    QCheck2.Gen.(
      pair (list_size (int_range 0 4) gen_text) (list_size (int_range 0 3) (pair gen_text gen_text)))
    (fun (parts, query) ->
      let address = Url.path ~query parts in
      match Target.parse address with
      | Error error -> QCheck2.Test.fail_reportf "%s: %a" address Target.pp_error error
      | Ok (host, target) ->
        let fields = List.of_seq (Kirin.Urlencoded.fields (Option.value target.query ~default:"")) in
        host = None
        && target.segments = List.mapi read_part parts
        && fields = List.map (fun (name, value) -> (utf_8 name, utf_8 value)) query
        && Kirin.Response.is_local address
        && Url.ascii address = address)

let test_routes () =
  let name = "a/b?c d%" in
  let app = Kirin.router [ Kirin.get "/seats/:id" (fun req -> Kirin.text (Kirin.param "id" req)) ] in
  let response = app (Kirin.Request.make `GET (Url.path [ "seats"; name ])) in
  check string "a route reads the part" name (Kirin.Response.body_to_string response)

(* The answers are those of [new URL(address, "https://site.example/page")] in Node 22. *)
let test_scripts () =
  List.iter
    (fun address ->
      check string (Printf.sprintf "%S" address) "about:blank#blocked" (Url.block_script address))
    [ "javascript:alert(1)"; "JavaScript:alert(1)"; "JAVASCRIPT:alert(1)"; " javascript:alert(1)";
      "\n javascript:alert(1)"; "\001javascript:alert(1)"; "\000javascript:alert(1)";
      "\031 \tjavascript:alert(1)"; "\011javascript:x"; "java\nscript:alert(1)";
      "java\r\nscript:alert(1)"; "javascript\t:alert(1)"; "\tj\ta\tv\ta\ts\tc\tr\ti\tp\tt\t:alert(1)";
      "javascript:"; "javascript://x%0aalert(1)" ];
  List.iter
    (fun address -> check string (Printf.sprintf "%S" address) address (Url.block_script address))
    [ ""; "javascript"; "javascript alert(1)"; "java script:alert(1)"; "javascript :alert(1)";
      "javascripts:x"; "xjavascript:x"; "/javascript:x"; "./javascript:x"; "?javascript:x";
      "#javascript:x"; "https://site.example/?to=javascript:x"; "mailto:a@site.example";
      "data:text/html,x"; "\u{A0}javascript:x"; "\127javascript:x"; "j\000avascript:x";
      "javascript&colon;alert(1)"; "javascript%3aalert(1)"; "java\011script:x"; "java\012script:x";
      "about:blank#blocked" ]

let () =
  run "Url"
    [ ( "path",
        [ test_case "addresses" `Quick test_paths;
          test_case "parts that cannot be written" `Quick test_parts_that_cannot_be_written;
          test_case "routes" `Quick test_routes;
          QCheck_alcotest.to_alcotest prop_target ] );
      ("ascii", [ test_case "whole addresses" `Quick test_ascii ]);
      ("block_script", [ test_case "in every spelling" `Quick test_scripts ]) ]
