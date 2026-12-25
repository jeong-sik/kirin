module Target = Kirin_http.Target

let error = Alcotest.testable Target.pp_error ( = )

let parsed =
  Alcotest.testable
    (fun ppf (authority, (path, segments, query)) ->
      Fmt.pf ppf "%a %S [%a] %a"
        Fmt.(option ~none:(any "-") Dump.string) authority path
        Fmt.(list ~sep:semi Dump.string) segments
        Fmt.(option ~none:(any "-") Dump.string) query)
    ( = )

let parse s =
  Target.parse s
  |> Result.map (fun (authority, (t : Target.t)) -> authority, (t.path, t.segments, t.query))

let check s expected = Alcotest.(check (result parsed error)) (Printf.sprintf "%S" s) expected (parse s)

let accepts s ?authority ?query path segments = check s (Ok (authority, (path, segments, query)))
let refuses s e = check s (Error e)

let paths () =
  accepts "/" "/" [];
  accepts "/a/b" "/a/b" [ "a"; "b" ];
  accepts "/a/" "/a/" [ "a"; "" ];
  accepts "//a" "//a" [ ""; "a" ];
  accepts "//" "//" [ ""; "" ];
  accepts "/a//b" "/a//b" [ "a"; ""; "b" ];
  accepts "/a:b@c;d=e,f" "/a:b@c;d=e,f" [ "a:b@c;d=e,f" ];
  accepts "/..." "/..." [ "..." ];
  accepts "/a..b" "/a..b" [ "a..b" ];
  accepts "/*" "/*" [ "*" ]

let escapes () =
  accepts "/%ED%95%9C" "/%ED%95%9C" [ "\u{D55C}" ];
  accepts "/\u{D55C}" "/\u{D55C}" [ "\u{D55C}" ];
  accepts "/a%2Fb" "/a%2Fb" [ "a/b" ];
  accepts "/a%2fb/c" "/a%2fb/c" [ "a/b"; "c" ];
  accepts "/a%20b+c" "/a%20b+c" [ "a b+c" ];
  (* Decoded once, not twice. *)
  accepts "/%252e%252e" "/%252e%252e" [ "%2e%2e" ];
  List.iter
    (fun s -> refuses s Target.Bad_escape)
    [ "/%"; "/%2"; "/%zz"; "/%2z"; "/a/%"; "/%00"; "/a%00b"; "/%ff"; "/%C0%AF"; "/%ED%A0%80"; "/\xff" ]

let dot_segments () =
  List.iter
    (fun s -> refuses s Target.Dot_segment)
    [ "/."; "/.."; "/../etc/passwd"; "/a/../b"; "/a/./b"; "/a/.."; "/%2e%2e/a"; "/.%2E/a"; "/%2e" ]

let queries () =
  accepts "/a?b=c&d" "/a" [ "a" ] ~query:"b=c&d";
  accepts "/a?" "/a" [ "a" ] ~query:"";
  accepts "/a?b?c" "/a" [ "a" ] ~query:"b?c";
  accepts "/?/../x" "/" [] ~query:"/../x";
  (* What browsers send as it is, and what applications decode themselves. *)
  accepts "/a?b=[1]|\"%zz\\" "/a" [ "a" ] ~query:"b=[1]|\"%zz\\"

let characters () =
  List.iter
    (fun c ->
      refuses (Printf.sprintf "/a%cb" c) (Target.Bad_character c);
      refuses (Printf.sprintf "/a?b%cc" c) (Target.Bad_character c))
    [ ' '; '\t'; '\n'; '\r'; '\000'; '\x7f'; '#' ];
  refuses "/a\\b" (Target.Bad_character '\\')

let absolute () =
  accepts "http://example.com/a?b" "/a" [ "a" ] ~authority:"example.com" ~query:"b";
  accepts "https://example.com:8080/a" "/a" [ "a" ] ~authority:"example.com:8080";
  accepts "HTTP://Example.com/" "/" [] ~authority:"Example.com";
  accepts "http://example.com" "/" [] ~authority:"example.com";
  accepts "http://example.com?a" "/" [] ~authority:"example.com" ~query:"a";
  accepts "http://[::1]:80/a" "/a" [ "a" ] ~authority:"[::1]:80";
  refuses "http://example.com/../a" Target.Dot_segment;
  List.iter
    (fun s -> refuses s Target.Unknown_form)
    [
      ""; "a"; "*"; "example.com:443"; "ftp://example.com/"; "http:/a"; "http:///a"; "http://";
      "http://user@example.com/"; "http://example.com:80a/"; "http://[::1/"; "http://a b/";
      "http://example.com\\@evil.example/"; "?a";
    ]

let authorities () =
  let check expected s = Alcotest.(check bool) (Printf.sprintf "%S" s) expected (Target.is_authority s) in
  List.iter (check true)
    [ "example.com"; "example.com:80"; "example.com:"; "127.0.0.1:3000"; "localhost"; "[::1]";
      "[::1]:8080"; "[::ffff:127.0.0.1]"; "a_b.example"; "xn--3e0b707e" ];
  List.iter (check false)
    [ ""; ":80"; "a b"; "a:b"; "a:80:80"; "user@a"; "a/b"; "a?b"; "a#b"; "[]"; "[::1"; "[::1]a";
      "[::1]:a"; "[g]"; "a\\b"; "a,b c"; "\xea.com" ]

(* Whatever the client sends, the answer is a value, and an accepted target
   keeps what its interface promises. *)
let fuzz =
  let gen =
    QCheck2.Gen.(
      let part =
        oneof
          [ Wire.one_of [ "/"; "//"; "."; ".."; "%2e"; "%2F"; "%"; "%4"; "?"; "#"; "a"; "%00"; "%ED%95%9C";
                     "http://"; "h:1"; "\\"; " "; "\r\n"; "*" ];
            string_size ~gen:char (int_range 0 3) ]
      in
      map (String.concat "") (list_size (int_range 0 12) part))
  in
  QCheck2.Test.make ~name:"accepted targets keep the promises of the interface" ~count:10_000
    ~print:(Printf.sprintf "%S") gen (fun s ->
      match Target.parse s with
      | Error _ -> true
      | Ok (_, t) ->
        String.starts_with ~prefix:"/" t.path
        && List.for_all
             (fun segment ->
               String.is_valid_utf_8 segment
               && (not (String.contains segment '\000'))
               && segment <> "." && segment <> "..")
             t.segments
        && String.for_all (fun c -> c > ' ' && c <> '\x7f' && c <> '#' && c <> '\\' && c <> '?') t.path
        (* The path alone names the same resource. *)
        && Target.parse t.path
           |> Result.map (fun (_, (p : Target.t)) -> p.segments = t.segments)
           |> Result.value ~default:false)

let tests =
  [
    Alcotest.test_case "paths" `Quick paths;
    Alcotest.test_case "escapes" `Quick escapes;
    Alcotest.test_case "dot segments" `Quick dot_segments;
    Alcotest.test_case "queries" `Quick queries;
    Alcotest.test_case "characters that end or split a target" `Quick characters;
    Alcotest.test_case "absolute form" `Quick absolute;
    Alcotest.test_case "authorities" `Quick authorities;
    QCheck_alcotest.to_alcotest fuzz;
  ]
