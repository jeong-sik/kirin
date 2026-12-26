(* What browsers are told not to do with responses. *)

module Request = Kirin.Request
module Response = Kirin.Response

let names = [ "x-content-type-options"; "content-security-policy"; "strict-transport-security" ]

(* The three fields, in the order of [names]. *)
let sent ?scheme app =
  let response = app (Request.sent_by ?scheme (Request.make `GET "/")) in
  List.concat_map
    (fun name ->
      List.map (fun value -> (name, value)) (Http.Header.get_multi (Response.headers response) name))
    names

let check name expected got =
  Alcotest.(check (list (pair string string))) name expected got

let nosniff = ("x-content-type-options", "nosniff")
let policy text = ("content-security-policy", text)
let own_frames = policy "frame-ancestors 'self'"
let hello _ = Kirin.text "hello"

let without_settings () =
  let add = Kirin.security_headers ?frames:None ?csp:None ?https_for:None in
  check "a response" [ nosniff; own_frames ] (sent (add hello));
  check "an error" [ nosniff; own_frames ] (sent (add (Kirin.router [])));
  check "a handler that raises" [ nosniff; own_frames ]
    (sent (add (Kirin.router [ Kirin.get "/" (fun _ -> failwith "broken") ])))

let frames () =
  let sent frames = sent (Kirin.security_headers ~frames hello) in
  check "nobody" [ nosniff; policy "frame-ancestors 'none'" ] (sent `Nobody);
  check "some" [ nosniff; policy "frame-ancestors https://a.org http://localhost:3000" ]
    (sent (`Only [ "https://a.org"; "http://localhost:3000" ]));
  check "an empty list" [ nosniff; policy "frame-ancestors 'none'" ] (sent (`Only []));
  check "anybody" [ nosniff ] (sent `Anybody)

let a_policy () =
  let csp = "default-src 'self'" in
  check "beside the one for frames" [ nosniff; own_frames; policy csp ]
    (sent (Kirin.security_headers ~csp hello));
  check "alone" [ nosniff; policy csp ] (sent (Kirin.security_headers ~frames:`Anybody ~csp hello))

let https () =
  let app = Kirin.security_headers ~frames:`Anybody ~https_for:86400. hello in
  let only_https = ("strict-transport-security", "max-age=86400") in
  check "over HTTPS" [ nosniff; only_https ] (sent ~scheme:`Https app);
  check "nobody knows" [ nosniff; only_https ] (sent app);
  check "over HTTP" [ nosniff ] (sent ~scheme:`Http app);
  check "no longer" [ nosniff; ("strict-transport-security", "max-age=0") ]
    (sent (Kirin.security_headers ~frames:`Anybody ~https_for:0. hello))

let what_is_there_stays () =
  let own = "frame-ancestors https://partner.org" in
  let app =
    Kirin.security_headers ~csp:"default-src 'self'" ~https_for:86400. (fun _ ->
      Kirin.text "hello"
      |> Response.set_header "Content-Security-Policy" own
      |> Response.set_header "Strict-Transport-Security" "max-age=1; includeSubDomains")
  in
  check "of the handler"
    [ nosniff; policy own; ("strict-transport-security", "max-age=1; includeSubDomains") ]
    (sent app);
  let nested =
    Kirin.security_headers ~frames:`Nobody (Kirin.security_headers ~frames:`Same_origin hello)
  in
  check "of the one inside" [ nosniff; own_frames ] (sent nested)

(* The example of the standard, https://www.w3.org/TR/CSP3/#framework-directive-source-list *)
let a_script () =
  Alcotest.(check string) "its hash" "'sha256-qznLcsROx4GACP2dm0UCKCzCG+HiZ1guq6ZZDob/Tng='"
    (Kirin.Security_headers.script_hash "alert('Hello, world.');")

let settings_that_make_no_sense () =
  let refused what fn =
    match fn () with
    | exception Invalid_argument _ -> ()
    | _ -> Alcotest.failf "%s: accepted" what
  in
  let frames origin () = Kirin.security_headers ~frames:(`Only [ origin ]) hello in
  List.iter (fun origin -> refused origin (frames origin))
    [ "a.org"; "'self'"; "null"; "https://a.org; script-src *"; "https://a.org/" ];
  refused "two lines" (fun () -> Kirin.security_headers ~csp:"default-src 'self';\nimg-src *" hello);
  refused "less than no time" (fun () -> Kirin.security_headers ~https_for:(-1.) hello);
  refused "no number" (fun () -> Kirin.security_headers ~https_for:nan hello);
  refused "for ever" (fun () -> Kirin.security_headers ~https_for:infinity hello)

let () =
  let test_case name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "Security headers"
    [ ( "fields",
        [ test_case "without settings" without_settings;
          test_case "frames" frames;
          test_case "a policy" a_policy;
          test_case "HTTPS" https;
          test_case "what is there stays" what_is_there_stays ] );
      ( "for the programmer",
        [ test_case "the hash of a script" a_script;
          test_case "settings that make no sense" settings_that_make_no_sense ] ) ]
