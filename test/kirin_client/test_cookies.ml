(* A visitor with cookies on a network where every page sets what its query says, and
   shows the cookies that it has got. *)

module Client = Kirin_client
module T = Kirin_testing

let page req =
  let add page cookie = Kirin.Response.add_header "Set-Cookie" cookie page in
  let shown = Kirin.text (Option.value (Kirin.header "cookie" req) ~default:"") in
  let shown = List.fold_left add shown (Kirin.Request.query_all "set" req) in
  match Kirin.query "go" req with
  | None -> shown
  | Some place -> Kirin.with_header "Location" place (Kirin.with_status `See_other shown)

let hosts =
  [
    "example.com"; "www.example.com"; "a.www.example.com"; "badexample.com"; "other.com";
    "localhost"; "app.localhost"; "10.0.0.1";
  ]

let serve t =
  List.iter (fun host ->
    T.serve t ("http://" ^ host) page;
    T.serve t ("https://" ^ host) page)

(* [fn t ~set ~sent]: [set url cookies] makes the server at [url] send them, and [sent url]
   is what the visitor sends to it. *)
let visit ?now fn =
  T.run ?now @@ fun t ->
  serve t hosts;
  let ann = T.visitor t in
  let ask url query = (T.ok (Client.get ann url ~query)).body in
  let set url cookies = ignore (ask url (List.map (fun cookie -> "set", cookie) cookies)) in
  fn t ~set ~sent:(fun url -> ask url [])

let check = Alcotest.(check string)

let kept () =
  visit @@ fun _ ~set ~sent ->
  let url = "https://example.com" in
  check "none at first" "" (sent url);
  set url [ "a=1"; "b = two words ;Secure; Anything=else"; "c="; "d=x=y" ];
  check "all, the first one first" "a=1; b=two words; c=; d=x=y" (sent url);
  set url [ "e=5"; "a=6" ];
  check "a new value has the old place" "a=6; b=two words; c=; d=x=y; e=5" (sent url);
  set "https://other.com" [ "=1"; "alone"; "" ];
  check "without a name it is none" "" (sent "https://other.com")

let domains () =
  visit @@ fun _ ~set ~sent ->
  set "https://example.com" [ "own=1"; "same=1; Domain=" ];
  check "the host" "own=1; same=1" (sent "https://example.com");
  check "and nobody below it" "" (sent "https://www.example.com");
  set "https://www.example.com" [ "all=1; Domain=example.com"; "dot=1; domain=.EXAMPLE.com" ];
  List.iter
    (fun (host, expected) -> check host expected (sent ("https://" ^ host)))
    [
      "example.com", "own=1; same=1; all=1; dot=1";
      "www.example.com", "all=1; dot=1";
      "a.www.example.com", "all=1; dot=1";
      "badexample.com", "";
      "other.com", "";
    ]

let domains_of_others () =
  visit @@ fun _ ~set ~sent ->
  let refused url domain =
    set url [ "x=1; Domain=" ^ domain ];
    List.iter (fun host -> check (url ^ " for " ^ domain) "" (sent ("https://" ^ host))) hosts
  in
  refused "https://www.example.com" "other.com";
  refused "https://www.example.com" "a.www.example.com";
  refused "https://www.example.com" "com";
  refused "https://badexample.com" "example.com";
  refused "https://10.0.0.1" "0.0.1";
  refused "https://app.localhost" "localhost"

let own_domain () =
  visit @@ fun _ ~set ~sent ->
  set "http://10.0.0.1" [ "a=1; Domain=10.0.0.1" ];
  check "an address" "a=1" (sent "http://10.0.0.1");
  set "http://localhost" [ "a=1; Domain=localhost" ];
  check "a name without a dot" "a=1" (sent "http://localhost");
  check "is for this host only" "" (sent "http://app.localhost")

let paths () =
  visit @@ fun _ ~set ~sent ->
  let at path = "https://example.com" ^ path in
  set (at "/shop/cart") [ "default=1" ];
  set (at "/shop") [ "top=1"; "deep=1; Path=/shop/cart/"; "odd=1; Path=shop" ];
  List.iter
    (fun (path, expected) -> check path expected (sent (at path)))
    [
      "/", "top=1; odd=1";
      "/shop", "default=1; top=1; odd=1";
      "/shop/", "default=1; top=1; odd=1";
      "/shop/x", "default=1; top=1; odd=1";
      "/shopping", "top=1; odd=1";
      "/shop/cart", "default=1; top=1; odd=1";
      "/shop/cart/1", "deep=1; default=1; top=1; odd=1";
    ];
  set (at "/") [ "top=2; Path=/shop" ];
  check "one name, two paths" "default=1; top=2; top=1; odd=1" (sent (at "/shop"))

let secure () =
  visit @@ fun _ ~set ~sent ->
  set "http://example.com" [ "early=1; Secure" ];
  check "it did not come over TLS" "" (sent "https://example.com");
  set "https://example.com" [ "id=1; Secure; Domain=example.com"; "plain=1" ];
  check "over TLS" "id=1; plain=1" (sent "https://example.com");
  check "and without" "plain=1" (sent "http://example.com");
  set "http://www.example.com" [ "id=2; Domain=example.com"; "id=3" ];
  check "nobody without TLS can change it" "id=1" (sent "https://www.example.com");
  set "http://example.com" [ "id=4; Path=/a" ];
  check "or come before it" "id=1; plain=1" (sent "https://example.com/a");
  set "https://example.com" [ "id=5; Domain=example.com" ];
  check "over TLS it can be changed" "id=5; plain=1" (sent "http://example.com");
  List.iter
    (fun url ->
      set url [ "local=1; Secure" ];
      check url "local=1" (sent url))
    [ "http://localhost"; "http://app.localhost" ];
  set "http://10.0.0.1" [ "local=1; Secure" ];
  check "another machine" "" (sent "https://10.0.0.1")

let promises () =
  visit @@ fun _ ~set ~sent ->
  let url = "https://example.com" in
  set url
    [
      "__Secure-a=1"; "__Host-b=1; Secure"; "__Host-c=1; Path=/";
      "__Host-d=1; Secure; Path=/; Domain=example.com"; "__host-e=1; Secure; Path=/e";
      "f=1; SameSite=None";
    ];
  check "not kept" "" (sent url);
  set url
    [ "__Secure-a=1; Secure"; "__Host-b=1; Secure; Path=/"; "f=1; SameSite=None; Secure";
      "g=1; SameSite=Strict" ];
  check "kept" "__Secure-a=1; __Host-b=1; f=1; g=1" (sent url)

let day = 86_400.

(* Wed, 21 Oct 2026 07:28:00 GMT, less a minute. *)
let before_the_date = 1_792_567_620.

let time () =
  visit ~now:before_the_date @@ fun t ~set ~sent ->
  let url = "https://example.com" in
  set url
    [
      "stays=1"; "seconds=1; Max-Age=90"; "date=1; Expires=Wed, 21 Oct 2026 07:28:00 GMT";
      "dashes=1; Expires=Wed, 21-Oct-2026 07:28:00 GMT";
      "both=1; Expires=Wed, 21 Oct 2026 07:28:00 GMT; Max-Age=90";
      "unclear=1; Max-Age=soon; Expires=later"; "long=1; Max-Age=99999999999999999999999";
    ];
  let check_at seconds expected =
    T.sleep t seconds;
    check (Printf.sprintf "after another %g seconds" seconds) expected (sent url)
  in
  check_at 59. "stays=1; seconds=1; date=1; dashes=1; both=1; unclear=1; long=1";
  check_at 2. "stays=1; seconds=1; both=1; unclear=1; long=1";
  check_at 30. "stays=1; unclear=1; long=1";
  check_at (399. *. day) "stays=1; unclear=1; long=1";
  check_at day "stays=1; unclear=1"

let deleted () =
  let delete how =
    visit @@ fun _ ~set ~sent ->
    let url = "https://example.com" in
    set url [ "a=1"; "b=1" ];
    check "it is there" "a=1; b=1" (sent url);
    set url [ "a=; " ^ how ];
    check how "b=1" (sent url)
  in
  List.iter delete [ "Max-Age=0"; "Max-Age=-1"; "Expires=Thu, 01 Jan 1970 00:00:00 GMT" ]

let named i = Printf.sprintf "c%d=1" i

(* 50 of one domain are the most, and here one more comes. *)
let room () =
  visit @@ fun t ~set ~sent ->
  let url = "https://example.com" in
  set url ("old=1" :: List.init 49 (fun i -> named i ^ "; Max-Age=60"));
  T.sleep t 61.;
  set url [ "new=1" ];
  check "those that are over go first" "old=1; new=1" (sent url);
  let all_but_c0 = "old=1" :: List.init 48 (fun i -> named (i + 1)) in
  let expected = String.concat "; " (all_but_c0 @ [ "new=1" ]) in
  let url = "https://other.com" in
  set url ("old=1" :: List.init 49 named);
  set url [ "c0=; Max-Age=0"; "new=1" ];
  check "so do those that are deleted" expected (sent url);
  let url = "https://localhost" in
  set url ("old=1; Secure" :: List.init 49 named);
  set url [ "new=1" ];
  check "and then those without Secure" expected (sent url)

let limits () =
  T.run @@ fun t ->
  let host = Printf.sprintf "http://host%d.example" in
  let hosts = List.init 61 host and bank = "https://bank.example" in
  List.iter (fun url -> T.serve t url page) (bank :: hosts);
  let ann = T.visitor t in
  let ask url query = (T.ok (Client.get ann url ~query)).body in
  let set url cookies = ignore (ask url (List.map (fun cookie -> "set", cookie) cookies)) in
  let count url =
    match ask url [] with
    | "" -> 0
    | sent -> List.length (String.split_on_char ';' sent)
  in
  set bank [ "old=1; Secure" ];
  let long name = name ^ "=" ^ String.make (4096 - String.length name) 'x' in
  set (host 0) [ long "fits"; long "does_not_fit" ^ "x" ];
  check "the longest one" (long "fits") (ask (host 0) []);
  let fill url = set url (List.init 50 named) in
  fill (host 0);
  let counts = Alcotest.(check (list int)) in
  counts "one, and 50 of one domain" [ 1; 50 ] (List.map count [ bank; host 0 ]);
  List.iter fill (List.tl hosts);
  counts "3000 are left, and the oldest ones have gone" [ 0; 0; 50 ]
    (List.map count [ bank; host 0; host 1 ]);
  set (host 60) [ "one=more" ];
  let last = ask (host 60) [] in
  Alcotest.(check bool) ("the oldest one gives way: " ^ last) true
    (String.starts_with ~prefix:"c1=1; " last && String.ends_with ~suffix:"; one=more" last)

let redirects () =
  T.run @@ fun t ->
  serve t hosts;
  let ann = T.visitor t in
  let ask ?headers url query =
    (T.ok (Client.get ann url ~query ?headers ~redirects:1)).body
  in
  ignore (ask "https://other.com" [ "set", "other=1" ]);
  check "the cookie of a redirect counts" "a=1"
    (ask "https://example.com" [ "set", "a=1"; "go", "/next" ]);
  check "each server gets its own" "other=1"
    (ask "https://example.com" [ "go", "https://other.com/" ]);
  let headers = [ "Cookie", "mine=1" ] in
  check "those of the program instead" "mine=1" (ask "https://example.com" [] ~headers);
  check "also at the same server" "mine=1" (ask "https://example.com" [ "go", "/x" ] ~headers);
  check "but not at another one" "other=1"
    (ask "https://example.com" [ "go", "https://other.com/" ] ~headers)

let visitors () =
  T.run @@ fun t ->
  serve t hosts;
  let url = "https://example.com" in
  let client = T.client t in
  let ann = Client.with_cookies client and bob = Client.with_cookies client in
  let ask client query = T.ok (Client.get client url ~query) in
  let here =
    T.ok
      (Client.with_response ann `GET url
         ~query:[ "set", "a=1" ]
         (fun response -> response.url))
  in
  let check_cookies = Alcotest.(check (list (pair string string))) in
  check_cookies "ann has it" [ "a", "1" ] (Client.cookies ann here);
  check "and sends it" "a=1" (ask ann []).body;
  check "bob has his own" "" (ask bob []).body;
  ignore (ask client [ "set", "b=1" ]);
  check "a client without a jar" "" (ask client []).body;
  check_cookies "has none" [] (Client.cookies client here)

let tests =
  [
    "kept", `Quick, kept;
    "domains", `Quick, domains;
    "domains of others", `Quick, domains_of_others;
    "the own domain", `Quick, own_domain;
    "paths", `Quick, paths;
    "Secure", `Quick, secure;
    "promises", `Quick, promises;
    "time", `Quick, time;
    "deleted", `Quick, deleted;
    "room for new ones", `Quick, room;
    "limits", `Quick, limits;
    "redirects", `Quick, redirects;
    "visitors", `Quick, visitors;
  ]
