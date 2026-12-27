(* What browsers are told not to do with responses. *)

module Request = Kirin.Request
module Response = Kirin.Response

let names = [ "x-content-type-options"; "content-security-policy"; "strict-transport-security" ]

(* The three fields, in the order of [names]. *)
let ours headers =
  List.concat_map
    (fun name -> List.map (fun value -> (name, value)) (Http.Header.get_multi headers name))
    names

let sent ?scheme app =
  ours (Response.headers (app (Request.sent_by ?scheme (Request.make `GET "/"))))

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
    (sent (Kirin.Server.answer (add (fun _ -> failwith "broken"))))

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

(* Browsers ignore it beside a [frame-ancestors]: DENY would become SAMEORIGIN. *)
let x_frame_options () =
  let deny _ = Kirin.text "hello" |> Response.set_header "X-Frame-Options" "DENY" in
  let csp = "default-src 'self'" in
  check "alone" [ nosniff ] (sent (Kirin.security_headers deny));
  check "with a policy for the rest" [ nosniff; policy csp ] (sent (Kirin.security_headers ~csp deny))

(* A browser that asks whether its page is still the same takes the fields of the 304 over
   into the page that it has stored (RFC 9111, section 3.2). *)
let a_second_visit () =
  let own = "default-src 'self'; script-src 'self'" in
  let app =
    Kirin.security_headers ~csp:"img-src *"
      (Kirin.etag (fun _ -> Kirin.text "hello" |> Response.set_header "Content-Security-Policy" own))
  in
  let first = app (Request.make `GET "/") in
  let etag = Option.get (Response.header "etag" first) in
  let second = app (Request.make `GET "/" ~headers:[ ("If-None-Match", etag) ]) in
  Alcotest.(check int) "nothing has changed" 304 (Response.status_code second);
  let news = Http.Header.to_list (Response.headers second) in
  let without_old_ones =
    List.fold_left
      (fun stored (name, _) -> Http.Header.remove stored name)
      (Response.headers first) news
  in
  check "the policy of the page" [ nosniff; policy own ]
    (ours (Http.Header.add_list without_old_ones news))

(* The example of the standard, https://www.w3.org/TR/CSP3/#framework-directive-source-list *)
let a_script () =
  let hash = Kirin.Security_headers.script_hash in
  Alcotest.(check string) "its hash" "'sha256-qznLcsROx4GACP2dm0UCKCzCG+HiZ1guq6ZZDob/Tng='"
    (hash "alert('Hello, world.');");
  List.iter
    (fun (written, as_a_browser_has_it) ->
      Alcotest.(check string) (String.escaped written) (hash as_a_browser_has_it) (hash written))
    [ ("a\r\nb", "a\nb"); ("a\rb", "a\nb"); ("\r\n\r\na\r\r\n\n\r", "\n\na\n\n\n\n") ];
  Alcotest.(check bool) "a line break is not nothing" false (hash "a\r\nb" = hash "ab")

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
          test_case "what is there stays" what_is_there_stays;
          test_case "X-Frame-Options" x_frame_options;
          test_case "a second visit" a_second_visit ] );
      ( "for the programmer",
        [ test_case "the hash of a script" a_script;
          test_case "settings that make no sense" settings_that_make_no_sense ] ) ]
