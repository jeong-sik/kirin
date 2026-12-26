(* Who sent a request, and to which site, when there are proxies in between. *)

module Ip = Kirin.Ip
module Request = Kirin.Request
module Response = Kirin.Response

let refused what fn =
  match fn () with
  | exception Invalid_argument _ -> ()
  | _ -> Alcotest.failf "%s: accepted" what

let ip text =
  match Ip.parse text with
  | Some ip -> ip
  | None -> Alcotest.failf "%S is no address" text

(* -- Addresses -------------------------------------------------------------- *)

let addresses () =
  let check text expected =
    Alcotest.(check (option string)) text expected (Option.map Ip.to_string (Ip.parse text))
  in
  List.iter
    (fun text -> check text (Some text))
    [ "192.0.2.1"; "0.0.0.0"; "255.255.255.255"; "::1"; "::"; "2001:db8::1" ];
  check "2001:DB8:0:0:0:0:0:1" (Some "2001:db8::1");
  check "::ffff:192.0.2.1" (Some "192.0.2.1");
  List.iter
    (fun text -> check text None)
    [ ""; "localhost"; "192.0.2"; "192.0.2.256"; "192.0.2.1.1"; "010.0.0.1"; "3221225985"; "192.0.2.1:80";
      "[::1]"; " 192.0.2.1"; "192.0.2.1/32"; "::1%lo"; "1::2::3"; "192.0.2.1\000"; "::ffff:010.0.0.1";
      "192.0.2.1::"; "1:2:3:4::5:6:7:8"; "0x1::"; "1_0::"; "0000000000000000000000000000000000000000000001::" ]

(* RFC 3986, appendix A: IPv4address and IPv6address. *)
module Grammar = struct
  let times n part = String.concat "" (List.init n (fun _ -> part))
  let either parts = "\\(" ^ String.concat "\\|" parts ^ "\\)"
  let maybe part = "\\(" ^ part ^ "\\)?"
  let dec_octet = either [ "25[0-5]"; "2[0-4][0-9]"; "1[0-9][0-9]"; "[1-9][0-9]"; "[0-9]" ]
  let ipv4 = String.concat "\\." [ dec_octet; dec_octet; dec_octet; dec_octet ]
  let h16 = "[0-9a-fA-F]" ^ times 3 "[0-9a-fA-F]?"
  let group = h16 ^ ":"
  let ls32 = either [ group ^ h16; ipv4 ]
  let up_to n = maybe (times n (maybe group) ^ h16)

  let forms =
    [ ipv4;
      times 6 group ^ ls32;
      "::" ^ times 5 group ^ ls32;
      up_to 0 ^ "::" ^ times 4 group ^ ls32;
      up_to 1 ^ "::" ^ times 3 group ^ ls32;
      up_to 2 ^ "::" ^ times 2 group ^ ls32;
      up_to 3 ^ "::" ^ group ^ ls32;
      up_to 4 ^ "::" ^ ls32;
      up_to 5 ^ "::" ^ h16;
      up_to 6 ^ "::" ]
    |> List.map (fun form -> Str.regexp ("^" ^ form ^ "$"))

  let has text = List.exists (fun form -> Str.string_match form text 0) forms
end

(* An address, as bytes, and one of the ways to write it. *)
let written_address =
  let open QCheck2.Gen in
  let ipv4 bytes = String.concat "." (List.init 4 (fun i -> string_of_int (Char.code bytes.[i]))) in
  let* length = oneof [ pure 4; pure 16 ] in
  let* bytes = string_size ~gen:(oneof [ pure '\000'; pure '\255'; char ]) (pure length) in
  if length = 4 then pure (bytes, ipv4 bytes)
  else
    let group i = String.get_uint16_be bytes (2 * i) in
    let* ends_in_ipv4 = bool in
    let groups = if ends_in_ipv4 then 6 else 8 in
    let* hex =
      flatten_list
        (List.init groups (fun i ->
           let* width = int_range 1 4 and* upper = bool in
           let digits = Printf.sprintf "%0*x" width (group i) in
           pure (if upper then String.uppercase_ascii digits else digits)))
    in
    let parts = hex @ if ends_in_ipv4 then [ ipv4 (String.sub bytes 12 4) ] else [] in
    (* The groups from [first] up to [last], all of them 0, may be left out. *)
    let gaps =
      List.concat_map
        (fun first -> List.init (groups - first) (fun n -> (first, first + n)))
        (List.init groups Fun.id)
      |> List.filter (fun (first, last) ->
        List.for_all (fun i -> group i = 0) (List.init (last - first + 1) (fun n -> first + n)))
    in
    let without (first, last) =
      let side keep = String.concat ":" (List.filteri (fun i _ -> keep i) parts) in
      side (fun i -> i < first) ^ "::" ^ side (fun i -> i > last)
    in
    let* text = oneof_list (String.concat ":" parts :: List.map without gaps) in
    pure (bytes, text)

let every_way_to_write =
  let print (bytes, text) = Printf.sprintf "%S as %S" bytes text in
  QCheck2.Test.make ~name:"however it is written" ~count:3000 ~print written_address
    (fun (bytes, text) ->
      let mapped = "\000\000\000\000\000\000\000\000\000\000\255\255" in
      let bytes =
        if String.starts_with ~prefix:mapped bytes then String.sub bytes 12 4 else bytes
      in
      Grammar.has text && Ip.parse text = Some (Eio.Net.Ipaddr.of_raw bytes))

(* What is left of an address after a few wrong characters. *)
let nothing_else =
  let open QCheck2 in
  let gen =
    let open Gen in
    let change text =
      let* at = int_bound (String.length text) and* kind = int_bound 2 in
      let+ c = map (String.get "00125689aF:::...") (int_bound 15) in
      let before = String.sub text 0 at in
      let after = String.sub text at (String.length text - at) in
      let shorter = if after = "" then "" else String.sub after 1 (String.length after - 1) in
      match kind with
      | 0 -> before ^ shorter
      | 1 -> before ^ String.make 1 c ^ shorter
      | _ -> before ^ String.make 1 c ^ after
    in
    let* changes = int_bound 3 in
    let rec go n text = if n = 0 then pure text else change text >>= go (n - 1) in
    written_address >>= fun (_, text) -> go changes text
  in
  Test.make ~name:"nothing else is one" ~count:5000 ~print:(Printf.sprintf "%S") gen (fun text ->
    Option.is_some (Ip.parse text) = Grammar.has text)

let ranges () =
  let check range address expected =
    Alcotest.(check bool) (address ^ " in " ^ range) expected (Ip.is_in [ Ip.range range ] (ip address))
  in
  check "10.0.0.0/8" "10.0.0.0" true;
  check "10.0.0.0/8" "10.255.255.255" true;
  check "10.0.0.0/8" "11.0.0.0" false;
  check "10.0.0.0/8" "9.255.255.255" false;
  check "192.0.2.128/25" "192.0.2.128" true;
  check "192.0.2.128/25" "192.0.2.127" false;
  check "192.0.2.7" "192.0.2.7" true;
  check "192.0.2.7" "192.0.2.6" false;
  check "192.0.2.7/32" "192.0.2.7" true;
  check "0.0.0.0/0" "203.0.113.9" true;
  check "0.0.0.0/0" "::1" false;
  check "::/0" "2001:db8::1" true;
  check "::/0" "192.0.2.1" false;
  check "fd00::/8" "fd12:3456::1" true;
  check "fd00::/8" "fc00::1" false;
  check "2001:db8::/33" "2001:db8:7fff::1" true;
  check "2001:db8::/33" "2001:db8:8000::1" false;
  Alcotest.(check bool) "no range" false (Ip.is_in [] (ip "192.0.2.1"));
  Alcotest.(check bool) "the second one" true
    (Ip.is_in (List.map Ip.range [ "10.0.0.0/8"; "192.0.2.0/24" ]) (ip "192.0.2.1"));
  List.iter
    (fun text -> refused text (fun () -> Ip.range text))
    [ ""; "/8"; "10.0.0.0/"; "10.0.0.0/33"; "10.0.0.0/-1"; "10.0.0.0/+8"; "10.0.0.0/8/8"; "10.1.2.3/8";
      "10.0.0.0/99999999999999999999"; "::/129"; "example.com"; "10.0.0.0 /8" ]

let networks () =
  let check address bits expected =
    Alcotest.(check string) address expected (Ip.to_string (Ip.network ~bits (ip address)))
  in
  check "2001:db8:1:2:3:4:5:6" 64 "2001:db8:1:2::";
  check "2001:db8:1:2:3:4:5:6" 128 "2001:db8:1:2:3:4:5:6";
  check "2001:db8:1:2:3:4:5:6" 0 "::";
  check "192.0.2.255" 27 "192.0.2.224";
  refused "too many bits" (fun () -> Ip.network ~bits:33 (ip "192.0.2.1"));
  refused "less than none" (fun () -> Ip.network ~bits:(-1) (ip "192.0.2.1"))

(* The first [bits] decide, and no other. *)
let ranges_of_any_size =
  let open QCheck2 in
  let gen =
    Gen.(
      bind (oneof [ pure 4; pure 16 ]) (fun length ->
        triple
          (string_size ~gen:char (pure length))
          (int_range 0 (8 * length))
          (int_range 0 ((8 * length) - 1))))
  in
  let print (bytes, bits, flipped) =
    Printf.sprintf "%s/%d, bit %d" (Ip.to_string (Eio.Net.Ipaddr.of_raw bytes)) bits flipped
  in
  Test.make ~name:"the first bits decide" ~count:1000 ~print gen (fun (bytes, bits, flipped) ->
    let address = Eio.Net.Ipaddr.of_raw bytes in
    let text = Printf.sprintf "%s/%d" (Ip.to_string (Ip.network ~bits address)) bits in
    let flip i byte =
      if i = flipped / 8 then Char.chr (Char.code byte lxor (0x80 lsr (flipped mod 8))) else byte
    in
    let other = Eio.Net.Ipaddr.of_raw (String.mapi flip bytes) in
    let range = Ip.range text in
    Ip.is_in [ range ] address && Ip.is_in [ range ] other = (flipped >= bits))

(* -- Proxies ---------------------------------------------------------------- *)

let tcp address = `Tcp (ip address, 4711)

(* What a handler sees: "203.0.113.7 https example.com". *)
let seen ?client ?scheme ?host ?(ranges = [ "10.0.0.0/8" ]) ?(peer = tcp "10.0.0.1") headers =
  let answer = ref "" in
  let handler req =
    let scheme =
      match Request.scheme req with None -> "-" | Some `Http -> "http" | Some `Https -> "https"
    in
    answer :=
      String.concat " "
        [ Option.fold (Request.client req) ~none:"-" ~some:Ip.to_string; scheme;
          Option.value (Request.host req) ~default:"-" ];
    Kirin.text ""
  in
  let req = Request.make `GET "/" ~peer ~headers:(("Host", "app") :: headers) in
  let (_ : Response.t) = Kirin.behind_proxies ?client ?scheme ?host ranges handler req in
  !answer

let check name expected answer = Alcotest.(check string) name expected answer
let forwarded_for value = ("X-Forwarded-For", value)

let without_proxies () =
  let req = Request.make `GET "/" ~peer:(tcp "::ffff:192.0.2.1") ~headers:[ ("Host", "Example.com:81") ] in
  Alcotest.(check (option string)) "client" (Some "192.0.2.1") (Option.map Ip.to_string (Request.client req));
  Alcotest.(check bool) "nobody has said the scheme" true (Request.scheme req = None);
  Alcotest.(check (option string)) "host" (Some "Example.com:81") (Request.host req);
  let all =
    [ forwarded_for "203.0.113.7"; ("X-Forwarded-Proto", "https"); ("X-Forwarded-Host", "example.com") ]
  in
  check "fields of a stranger" "192.0.2.9 - app"
    (seen ~peer:(tcp "192.0.2.9") ~host:"X-Forwarded-Host" all);
  check "no proxy is known" "10.0.0.1 - app" (seen ~ranges:[] all)

let the_client () =
  let check name ?ranges ?peer expected values =
    check name (expected ^ " - app") (seen ?ranges ?peer (List.map forwarded_for values))
  in
  check "what the proxy has written" "203.0.113.7" [ "203.0.113.7" ];
  check "and not what the client has" "203.0.113.7" [ "6.6.6.6, 10.6.6.6,203.0.113.7" ];
  check "two proxies" "203.0.113.7" [ "6.6.6.6, 203.0.113.7, 10.0.0.2" ];
  check "a CDN that is not known is the client" "192.0.2.5" [ "203.0.113.7, 192.0.2.5" ];
  check "a CDN that is known" ~ranges:[ "10.0.0.0/8"; "192.0.2.0/24" ] "203.0.113.7"
    [ "203.0.113.7, 192.0.2.5" ];
  (* https://docs.cloud.google.com/load-balancing/docs/https#x-forwarded-for_header *)
  check "a load balancer that adds its own address too" "198.51.100.5" [ "203.0.113.7, 198.51.100.5" ];
  check "and that is known" ~ranges:[ "10.0.0.0/8"; "198.51.100.5" ] "203.0.113.7"
    [ "203.0.113.7, 198.51.100.5" ];
  check "several lines are one list" "203.0.113.7" [ "6.6.6.6"; "203.0.113.7" ];
  check "a client inside" "10.0.0.9" [ "10.0.0.9, 10.0.0.2" ];
  check "nothing written" "10.0.0.1" [];
  check "empty places" "10.0.0.1" [ " , ," ];
  check "a proxy that does not say it" "10.0.0.2" [ "203.0.113.7, unknown, 10.0.0.2" ];
  check "with a port" "203.0.113.7" [ "203.0.113.7:4711" ];
  check "IPv6" "2001:db8::7" [ "2001:db8::7" ];
  check "IPv6 with a port" "2001:db8::7" [ "[2001:db8::7]:4711" ];
  check "IPv6 in brackets" "2001:db8::7" [ "[2001:DB8::7]" ];
  check "IPv4 as IPv6" "203.0.113.7" [ "::ffff:203.0.113.7" ];
  check "the proxy as IPv6" ~peer:(`Tcp (Eio.Net.Ipaddr.of_raw "\000\000\000\000\000\000\000\000\000\000\255\255\010\000\000\001", 1))
    "203.0.113.7" [ "203.0.113.7" ];
  check "over a Unix socket" ~peer:(`Unix "/run/app.sock") ~ranges:[] "203.0.113.7"
    [ "6.6.6.6, 203.0.113.7" ];
  check "over a Unix socket, nothing written" ~peer:(`Unix "/run/app.sock") ~ranges:[] "-" []

let other_fields () =
  check "a field with one address" "203.0.113.7 - app"
    (seen ~client:"CF-Connecting-IP" [ forwarded_for "6.6.6.6"; ("cf-connecting-ip", "203.0.113.7") ]);
  let scheme value = seen [ ("X-Forwarded-Proto", value) ] in
  check "https" "10.0.0.1 https app" (scheme "https");
  check "HTTPS" "10.0.0.1 https app" (scheme "HTTPS");
  check "http" "10.0.0.1 http app" (scheme "http");
  check "a WebSocket" "10.0.0.1 https app" (scheme "wss");
  check "a WebSocket without TLS" "10.0.0.1 http app" (scheme "ws");
  check "what the last one has written" "10.0.0.1 https app" (scheme "http, https");
  check "no scheme" "10.0.0.1 - app" (scheme "gopher");
  check "another field" "10.0.0.1 https app"
    (seen ~scheme:"X-Scheme" [ ("X-Forwarded-Proto", "http"); ("X-Scheme", "https") ]);
  let host = ("X-Forwarded-Host", "example.com:8443") in
  check "a host that nobody asks for" "10.0.0.1 - app" (seen [ host ]);
  check "a host" "10.0.0.1 - example.com:8443" (seen ~host:"X-Forwarded-Host" [ host ]);
  check "what is no host" "10.0.0.1 - app"
    (seen ~host:"X-Forwarded-Host" [ ("X-Forwarded-Host", "example.com/path") ])

(* Each proxy has written who asked it, and how. What a client has written itself, with the
   address 6.6.6.6, stands further to the left. *)
let the_scheme_of_the_client () =
  let check name ?(ranges = [ "10.0.0.0/8"; "192.0.2.0/24" ]) expected addresses schemes =
    check name (expected ^ " app")
      (seen ~ranges [ forwarded_for addresses; ("X-Forwarded-Proto", schemes) ])
  in
  check "HTTPS as far as the CDN" "203.0.113.7 https" "203.0.113.7, 192.0.2.5" "https, http";
  check "HTTPS only behind the CDN" "203.0.113.7 http" "203.0.113.7, 192.0.2.5" "http, https";
  check "what the client has written" "203.0.113.7 http" "6.6.6.6, 203.0.113.7, 192.0.2.5"
    "https, http, https";
  check "a CDN that is not known" ~ranges:[ "10.0.0.0/8" ] "192.0.2.5 http" "203.0.113.7, 192.0.2.5"
    "https, http";
  check "passed on as it came" "203.0.113.7 https" "203.0.113.7, 192.0.2.5" "https";
  check "passed on by one of three" "203.0.113.7 https" "203.0.113.7, 192.0.2.5, 10.0.0.2" "https, http"

let refused_settings () =
  refused "no range" (fun () -> Kirin.behind_proxies [ "10.0.0.0/8"; "load-balancer" ]);
  List.iter
    (fun field ->
      let what = Printf.sprintf "a field with the name %S" field in
      refused what (fun () -> Kirin.behind_proxies ~client:field []);
      refused what (fun () -> Kirin.behind_proxies ~scheme:field []);
      refused what (fun () -> Kirin.behind_proxies ~host:field []);
      refused what (fun () -> Kirin.behind_proxies ~id:field []))
    [ ""; "X-Real-IP "; "X-Real-IP:" ]

(* The lines that [fn] writes into the log. *)
let log_of fn =
  let file = Filename.temp_file "kirin" ".log" in
  Fun.protect ~finally:(fun () -> Sys.remove file) @@ fun () ->
  Out_channel.with_open_text file (fun output ->
    Kirin.Logger.configure ~format:`Text ~output ();
    Fun.protect ~finally:(fun () -> Kirin.Logger.configure ~format:`Json ~output:stderr ()) fn);
  In_channel.with_open_text file In_channel.input_all
  |> String.split_on_char '\n'
  |> List.filter (fun line -> line <> "")

(* Otherwise all clients would be one, and nobody would know why. *)
let a_proxy_that_is_not_named () =
  let app () = Kirin.behind_proxies [ "127.0.0.1" ] (fun _ -> Kirin.text "") in
  let ask ?(headers = [ forwarded_for "203.0.113.7" ]) app address =
    ignore (app (Request.make `GET "/" ~peer:(tcp address) ~headers) : Response.t)
  in
  (* For each line, whether it names the address that is missing. *)
  let check name expected fn =
    let names_it line = List.mem "172.17.0.1" (String.split_on_char ' ' line) in
    Alcotest.(check (list bool)) name expected (List.map names_it (log_of fn))
  in
  let one = app () in
  check "a proxy that is named" [] (fun () -> ask one "127.0.0.1");
  check "without the field" [] (fun () -> ask one "172.17.0.1" ~headers:[]);
  check "with the field" [ true ] (fun () -> ask one "172.17.0.1");
  check "nobody needs to read it twice" [] (fun () -> ask one "172.17.0.1"; ask one "192.0.2.9");
  let another = app () in
  check "in several domains" [ true ] (fun () ->
    let ask_often () = for _ = 1 to 1000 do ask another "172.17.0.1" done in
    List.iter Domain.join (List.init 4 (fun _ -> Domain.spawn ask_often)))

(* -- One address for a site ------------------------------------------------- *)

let one_address () =
  let app site from = Kirin.canonical site ~from (fun _ -> Kirin.text "here") in
  let ask app ?scheme ?(meth = `GET) host target =
    let headers = Option.fold host ~none:[] ~some:(fun host -> [ ("Host", host) ]) in
    let response = app (Request.sent_by ?scheme (Request.make meth target ~headers)) in
    match Response.status_code response, Response.header "location" response with
    | 200, None -> "here"
    | 308, Some location ->
      Alcotest.(check (option string)) "no browser keeps it" (Some "no-cache")
        (Response.header "cache-control" response);
      location
    | status, _ -> Alcotest.failf "%d" status
  in
  let site = ask (app "https://example.com" [ "www.example.com"; "example.org:8080" ]) in
  let check name expected answer = Alcotest.(check string) name expected answer in
  check "the site" "here" (site ~scheme:`Https (Some "example.com") "/a");
  check "another host" "https://example.com/a%20b?c=d&e"
    (site ~scheme:`Https (Some "www.example.com") "/a%20b?c=d&e");
  check "in capitals" "https://example.com/" (site (Some "WWW.Example.COM") "/");
  check "with a port" "https://example.com/" (site (Some "example.org:8080") "/");
  check "without its port" "here" (site (Some "example.org") "/");
  check "without HTTPS" "https://example.com/a" (site ~scheme:`Http (Some "example.com") "/a");
  check "a form" "https://example.com/a" (site ~scheme:`Http ~meth:`POST (Some "example.com") "/a");
  check "nobody knows whether with HTTPS" "here" (site (Some "example.com") "/a");
  check "without HTTPS, with its port" "https://example.com/a"
    (site ~scheme:`Http (Some "Example.com:80") "/a");
  check "another host, with its port" "https://example.com/a"
    (site ~scheme:`Http (Some "www.example.com:80") "/a");
  check "the port of something else" "here" (site ~scheme:`Http (Some "example.com:8080") "/a");
  check "two slashes" "https://example.com//evil.example/" (site (Some "www.example.com") "//evil.example/");
  check "a health check" "here" (site ~scheme:`Http (Some "10.0.0.7:8080") "/health");
  check "HTTP/1.0" "here" (site ~scheme:`Http None "/");
  let without_https = ask (app "http://localhost:8000" [ "127.0.0.1:8000" ]) in
  check "a site without HTTPS" "here" (without_https ~scheme:`Http (Some "localhost:8000") "/");
  check "the other name" "http://localhost:8000/" (without_https ~scheme:`Http (Some "127.0.0.1:8000") "/");
  check "with HTTPS all the same" "here" (without_https ~scheme:`Https (Some "localhost:8000") "/");
  let no_site site =
    refused (site ^ " for moved_to") (fun () -> Kirin.moved_to site);
    refused site (fun () -> app site [])
  in
  no_site "example.com";
  no_site "https://example.com/";
  no_site "null";
  let refused site from = refused (String.concat " " (site :: from)) (fun () -> app site from) in
  refused "https://example.com" [ "https://www.example.com" ];
  refused "https://example.com" [ "Example.com" ];
  refused "https://example.com" [ "example.com:443" ]

let () =
  let test_case name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "Proxies"
    [ ( "addresses",
        [ test_case "what is one" addresses;
          QCheck_alcotest.to_alcotest every_way_to_write;
          QCheck_alcotest.to_alcotest nothing_else;
          test_case "ranges" ranges;
          test_case "networks" networks;
          QCheck_alcotest.to_alcotest ranges_of_any_size ] );
      ( "proxies",
        [ test_case "without proxies" without_proxies;
          test_case "the client" the_client;
          test_case "the scheme of the client" the_scheme_of_the_client;
          test_case "other fields" other_fields;
          test_case "refused settings" refused_settings;
          test_case "a proxy that is not named" a_proxy_that_is_not_named ] );
      ("one address", [ test_case "who is sent there" one_address ]) ]
