module Url = Kirin_client.Url

let error = Alcotest.testable (Fmt.of_to_string Url.error_to_string) ( = )
let check_url = Alcotest.(check (result string error))
let read text = Result.map Url.to_string (Url.of_string text)
let get text = Result.get_ok (Url.of_string text)

let read_and_written () =
  List.iter
    (fun (text, expected) -> check_url text (Ok expected) (read text))
    [
      "http://a.test", "http://a.test/";
      "HTTP://A.Test:80/X", "http://a.test/X";
      "https://a.test:443/", "https://a.test/";
      "https://a.test:80/", "https://a.test:80/";
      "http://a.test:/", "http://a.test/";
      "http://a.test:00080/", "http://a.test/";
      "http://a.test?b", "http://a.test/?b";
      "http://a.test/b?", "http://a.test/b?";
      "http://a.test#b", "http://a.test/";
      "http://a.test/b#c?d", "http://a.test/b";
      "http://a.test/b?c?d/../e:@", "http://a.test/b?c?d/../e:@";
      "http://a.test/b;c=d,e/@f:g/h%2Fi//", "http://a.test/b;c=d,e/@f:g/h%2Fi//";
      "http://a.test/.../.b/c.", "http://a.test/.../.b/c.";
      "http://a.test/\xc3\xa9?\xc3\xa9", "http://a.test/%C3%A9?%C3%A9";
      "http://a.test/?%zz\\", "http://a.test/?%zz\\";
      "http://db_1:81/", "http://db_1:81/";
      "http://xn--caf-dma.test/", "http://xn--caf-dma.test/";
      "http://1.a/", "http://1.a/";
      "http://127.0.0.1:81/", "http://127.0.0.1:81/";
      "https://[2001:DB8:0::1]:444/", "https://[2001:db8::1]:444/";
    ]

let refused () =
  List.iter
    (fun (expected, texts) ->
      List.iter (fun text -> check_url (String.escaped text) (Error expected) (read text)) texts)
    Url.
      [
        Bad_scheme, [ ""; "a.test"; "//a.test/"; "ftp://a.test/"; "http:a"; "https:/a"; "file:///a" ];
        User_info, [ "http://a:b@c.test/"; "http://a@c.test/"; "http://a.test\\@c.test/"; "http://@/" ];
        ( Bad_host,
          [
            "http://"; "http:///a"; "http://:80/"; "http://?a"; "http://."; "http://a..b/";
            "http://caf\xc3\xa9.test/"; "http://a%2eb/"; "http://a.test\\b/"; "http://a,b/";
            (* Some programs read these as addresses, and not all as the same one. *)
            "http://127.1/"; "http://2130706433/"; "http://0x7f000001/"; "http://0x7F.1/";
            "http://0177.0.0.1/"; "http://256.1.1.1/"; "http://1.2.3.4.5/"; "http://a.1/";
            "http://[::1/"; "http://[a]/"; "http://[]/"; "http://[127.0.0.1]/"; "http://[::1%25en0]/";
            "http://[::00001]/"; "http://[::80000000000000001]/"; "http://[::1.2.3.18446744073709551617]/";
            (* No certificate can be for this one. *)
            "https://db_1/";
          ] );
        ( Bad_port,
          [
            "http://a:0/"; "http://a:65536/"; "http://a:+80/"; "http://a:80a/"; "http://a:-1/";
            "http://a:0x50/"; "http://a:99999999999999999999/"; "http://[::1]80/"; "http://[::1]a.test/";
          ] );
        Bad_character { at = 0 }, [ " http://a/"; "\nhttp://a/" ];
        ( Bad_character { at = 9 },
          [
            "http://a/ "; "http://a/\r\nb"; "http://a/\t"; "http://a/\x00"; "http://a/\x7f"; "http://a/\\b";
            "http://a/%"; "http://a/%4"; "http://a/%4?1"; "http://a/%zz"; "http://a/%u1234";
          ] );
        Bad_character { at = 10 }, [ "http://a/? "; "http://a/#\n" ];
        ( Dot_segment,
          [
            "http://a/."; "http://a/.."; "http://a/./b"; "http://a/b/../c"; "http://a/b/.."; "http://a/%2e";
            "http://a/%2E%2e/b"; "http://a/.%2e?b"; "http://a/b/%2e.#c";
          ] );
      ]

let every_byte = String.init 256 Char.chr
let is_unreserved = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '.' | '_' | '~' -> true
  | _ -> false

let encoded () =
  let check name expected text = Alcotest.(check string) name expected text in
  check "one part" "a%20b%2Fc%3F%C3%A9" (Url.encode "a b/c?\xc3\xa9");
  check "nothing" "" (Url.encode "");
  let encoded = Url.encode every_byte in
  Alcotest.(check bool) "only what is safe everywhere" true
    (String.for_all (fun c -> is_unreserved c || c = '%') encoded);
  check "every byte is there" every_byte (Uri.pct_decode encoded);
  check "fields" "q=a%20b&page=2&%26=%3D&a=" (Url.encode_fields [ "q", "a b"; "page", "2"; "&", "="; "a", "" ]);
  check "no fields" "" (Url.encode_fields []);
  (* An identifier from outside stays one segment, or makes no URL. *)
  check_url "a slash in it" (Ok "http://a/users/..%2Fadmin") (read ("http://a/users/" ^ Url.encode "../admin"));
  check_url "dots" (Error Dot_segment) (read ("http://a/users/" ^ Url.encode ".."))

let queries () =
  let check expected text fields =
    Alcotest.(check string) text expected (Url.to_string (Url.add_query fields (get text)))
  in
  check "http://a/?b=c%26" "http://a" [ "b", "c&" ];
  check "http://a/?b=c" "http://a/?" [ "b", "c" ];
  check "http://a/?x&b=c&d=" "http://a/?x" [ "b", "c"; "d", "" ];
  check "http://a/?x" "http://a/?x" []

(* RFC 3986 §5.4. What is behind a "#" is not kept. *)
let resolved () =
  let base = get "http://a/b/c/d;p?q" in
  let check link expected =
    check_url link expected (Result.map Url.to_string (Url.resolve base link))
  in
  List.iter
    (fun (link, expected) -> check link (Ok ("http://" ^ expected)))
    [
      "g", "a/b/c/g"; "./g", "a/b/c/g"; "g/", "a/b/c/g/"; "/g", "a/g"; "//g", "g/";
      "?y", "a/b/c/d;p?y"; "g?y", "a/b/c/g?y"; "#s", "a/b/c/d;p?q"; "g#s", "a/b/c/g";
      "g?y#s", "a/b/c/g?y"; ";x", "a/b/c/;x"; "g;x", "a/b/c/g;x"; "g;x?y#s", "a/b/c/g;x?y";
      "", "a/b/c/d;p?q"; ".", "a/b/c/"; "./", "a/b/c/"; "..", "a/b/"; "../", "a/b/";
      "../g", "a/b/g"; "../..", "a/"; "../../", "a/"; "../../g", "a/g";
      "../../../g", "a/g"; "../../../../g", "a/g"; "/./g", "a/g"; "/../g", "a/g";
      "g.", "a/b/c/g."; ".g", "a/b/c/.g"; "g..", "a/b/c/g.."; "..g", "a/b/c/..g";
      "./../g", "a/b/g"; "./g/.", "a/b/c/g/"; "g/./h", "a/b/c/g/h"; "g/../h", "a/b/c/h";
      "g;x=1/./y", "a/b/c/g;x=1/y"; "g;x=1/../y", "a/b/c/y"; "g?y/./x", "a/b/c/g?y/./x";
      "g?y/../x", "a/b/c/g?y/../x"; "g#s/../x", "a/b/c/g"; "http://G:81/../h?i", "g:81/h?i";
      "g?a:b", "a/b/c/g?a:b"; "./g:h", "a/b/c/g:h";
    ];
  List.iter
    (fun link -> check link (Error Bad_scheme))
    [ "g:h"; "http:g"; "mailto:a@b"; "javascript:alert(1)" ];
  check "%2e%2e/g" (Error Dot_segment);
  Alcotest.(check string) "the scheme stays" "https://b/"
    (Url.to_string (Result.get_ok (Url.resolve (get "https://a/") "//b")))

let origins () =
  let same a b = Url.same_origin (get a) (get b) in
  List.iter
    (fun (a, b, expected) -> Alcotest.(check bool) (a ^ " " ^ b) expected (same a b))
    [
      "http://a/b", "HTTP://A:80/c?d", true;
      "http://[::1]/", "http://[0::1]/", true;
      "http://a/", "https://a/", false;
      "http://a:443/", "https://a/", false;
      "http://a/", "http://a:81/", false;
      "http://a/", "http://b.a/", false;
    ]

let tests =
  [
    Alcotest.test_case "read and written" `Quick read_and_written;
    Alcotest.test_case "refused" `Quick refused;
    Alcotest.test_case "encoded" `Quick encoded;
    Alcotest.test_case "queries" `Quick queries;
    Alcotest.test_case "resolved" `Quick resolved;
    Alcotest.test_case "origins" `Quick origins;
  ]
