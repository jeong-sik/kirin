(* Which cookies go with a request that another site has caused:
   draft-ietf-httpbis-rfc6265bis-22, §5.2, §5.6.7 and §5.8.3. *)

module Client = Kirin_client
module T = Kirin_testing

let check = Alcotest.(check string)
let home = "https://example.com"
let other = "https://other.com"

let of_every_kind =
  [
    "strict=1; Secure; SameSite=Strict"; "lax=1; Secure; samesite=LAX"; "plain=1; Secure";
    "odd=1; Secure; SameSite=Sometimes"; "none=1; Secure; SameSite=None";
  ]

let all = "strict=1; lax=1; plain=1; odd=1; none=1"
let without_strict = "lax=1; plain=1; odd=1; none=1"
let only_none = "none=1"

(* The address that leads from the first of these places to the last one. *)
let rec through = function
  | [] -> ""
  | [ last ] -> last
  | place :: others -> place ^ "?" ^ Client.Url.encode_fields [ "go", through others ]

(* What the visitor has sent to the last page. *)
let ask ?(meth = `GET) ?headers ann url =
  (T.ok (Client.request ann meth url ?headers ~redirects:5)).body

(* A visitor who has a cookie of every kind from the server at [home]. *)
let visit ?(home = home) fn =
  T.run @@ fun t ->
  Test_cookies.(serve t hosts);
  Test_cookies.serve t [ "a.co.uk"; "b.co.uk"; "10.1.0.1" ];
  T.serve t "https://example.com:444" Test_cookies.page;
  let ann = T.visitor t in
  let query = List.map (fun cookie -> "set", cookie) of_every_kind in
  ignore (T.ok (Client.get ann home ~query));
  fn ann

(* {1 The first request of a call} *)

let typed () =
  visit @@ fun ann ->
  check "an address that somebody has typed" all (ask ann home);
  check "and any other request" all (ask ann home ~meth:`POST)

let what_the_headers_say () =
  visit @@ fun ann ->
  List.iter
    (fun site ->
      check site all (ask ann home ~meth:`POST ~headers:[ "Sec-Fetch-Site", site ]))
    [ "same-origin"; "same-site"; "none" ];
  let from_another_site ?meth ?(url = home) others =
    ask ann url ?meth ~headers:(("sec-fetch-site", "cross-site") :: others)
  in
  check "a link" without_strict (from_another_site []);
  check "for a page" without_strict
    (from_another_site [ "Sec-Fetch-Mode", "navigate"; "Sec-Fetch-Dest", "document" ]);
  check "a script" only_none (from_another_site [ "Sec-Fetch-Mode", "cors" ]);
  check "a frame" only_none
    (from_another_site [ "Sec-Fetch-Mode", "navigate"; "Sec-Fetch-Dest", "iframe" ]);
  List.iter
    (fun meth ->
      check (Http.Method.to_string meth) only_none (from_another_site [] ~meth))
    [ `POST; `PUT; `PATCH; `DELETE; `Other "PURGE" ];
  check "a form, and then a page" without_strict
    (from_another_site [] ~meth:`POST ~url:(through [ home; "/next" ]))

(* {1 Redirects} *)

let between_two_sites () =
  visit @@ fun ann ->
  check "there and back" without_strict (ask ann (through [ home; other; home ]));
  check "from there" without_strict (ask ann (through [ other; home ]));
  (* It is still the other site that has led here. *)
  check "and to the next page" without_strict (ask ann (through [ other; home; "/next" ]));
  check "or over a host below it" without_strict
    (ask ann (through [ other; "https://www.example.com"; home ]));
  check "the next address that is typed" all (ask ann home)

let inside_of_a_site () =
  (visit @@ fun ann ->
   let from name place expected = check name expected (ask ann (through [ place; home ])) in
   from "the same server" home all;
   from "a host below it" "https://www.example.com" all;
   from "and one below that" "https://a.www.example.com" all;
   from "another port" "https://example.com:444" all;
   from "the same without TLS" "http://example.com" all;
   from "a name that ends in the same way" "https://badexample.com" without_strict);
  let home = "https://a.co.uk" in
  visit ~home @@ fun ann ->
  check "nobody here knows that these are two" all
    (ask ann (through [ "https://b.co.uk"; home ]))

(* An address and a name without a dot are a site of their own. *)
let addresses_and_short_names () =
  let from name home place expected =
    visit ~home @@ fun ann -> check name expected (ask ann (through [ place; home ]))
  in
  from "the same address" "https://10.0.0.1" "http://10.0.0.1" all;
  from "one that ends in the same way" "https://10.0.0.1" "https://10.1.0.1" without_strict;
  from "the same name" "https://localhost" "http://localhost" all;
  from "a name below it" "https://localhost" "https://app.localhost" without_strict;
  from "somebody else" "https://localhost" other without_strict

(* {1 The jar} *)

(* Also a cookie that this visit does not send any more. *)
let kept () =
  T.run @@ fun t ->
  Test_cookies.(serve t hosts);
  let ann = T.visitor t in
  let set_and_go =
    Client.Url.encode_fields [ "set", "id=1; Secure; SameSite=Strict"; "go", "/next" ]
  in
  check "another site has led here" "" (ask ann (through [ other; home ^ "?" ^ set_and_go ]));
  check "somebody has typed the address" "id=1" (ask ann home);
  let cookies = Client.cookies ann (Result.get_ok (Client.Url.of_string home)) in
  Alcotest.(check (list (pair string string))) "and it can be seen" [ "id", "1" ] cookies

let other_responses () =
  T.run @@ fun t ->
  Test_cookies.(serve t hosts);
  let ann = T.visitor t and nobody = T.client t in
  let url = Result.get_ok (Client.Url.of_string home) in
  let headers = Http.Header.of_list [ "Set-Cookie", "a=1"; "Set-Cookie", "b=2; Domain=com" ] in
  Client.keep_cookies ann url headers;
  Client.keep_cookies nobody url headers;
  check "as if the client had got it" "a=1" (ask ann home);
  check "a client without cookies" "" (ask nobody home)

let tests =
  [
    "typed", `Quick, typed;
    "what the headers say", `Quick, what_the_headers_say;
    "redirects between two sites", `Quick, between_two_sites;
    "redirects inside of a site", `Quick, inside_of_a_site;
    "addresses and short names", `Quick, addresses_and_short_names;
    "the jar keeps them", `Quick, kept;
    "responses from elsewhere", `Quick, other_responses;
  ]
