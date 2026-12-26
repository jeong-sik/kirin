(** gzip: which responses get it, what caches learn, and which tags they have. *)

open Alcotest
module Compress = Kirin.Compress
module Etag = Kirin.Etag
module Response = Kirin.Response

let gunzip = Test_responses.gunzip
let header name response = Response.header name response
let status = Response.status_code
let body = Response.body_to_string
let request ?(meth = `GET) headers = Kirin.Request.make ~headers meth "/"
let block = 64 * 1024

(* Text that gzip makes smaller. *)
let lines length =
  let line = Printf.sprintf "line %d\n" in
  String.sub (String.concat "" (List.init ((length / 7) + 1) line)) 0 length

(* Bytes that gzip does not make smaller. *)
let noise length =
  let state = Random.State.make [| 7 |] in
  String.init length (fun _ -> Char.chr (Random.State.int state 256))

let same_text what expected actual = check bool what true (String.equal expected actual)

(* A weak tag with a text of our choice, as a client sends it. *)
let weak text = Option.get (Etag.parse (Printf.sprintf {|W/"%s"|} text))

(* -- The format --------------------------------------------------------------- *)

let test_gzip () =
  let there_and_back content =
    let compressed = Compress.gzip content in
    let what = Printf.sprintf "%d bytes" (String.length content) in
    same_text what content (gunzip compressed);
    same_text (what ^ ", again") compressed (Compress.gzip content)
  in
  there_and_back "";
  there_and_back "a";
  List.iter
    (fun length ->
      there_and_back (lines length);
      there_and_back (noise length))
    [ 1000; block - 1; block; block + 1; 5 * block ];
  check bool "smaller" true (String.length (Compress.gzip (lines block)) < block);
  (* RFC 1952, 2.3.1: zero stands for no time. *)
  check string "without the time of day" "\000\000\000\000" (String.sub (Compress.gzip "a") 4 4)

(* [f ()], when the next blocks of memory of this size that it gets begin with [content]. *)
let in_memory_with content f =
  let used _ =
    let memory = Bigarray.(Array1.create char c_layout) block in
    Bigarray.Array1.fill memory '\000';
    String.iteri (Bigarray.Array1.set memory) content;
    memory
  in
  let all = Array.init 100 used in
  (* Every second one stays in use. A long piece of free memory would go back to the system,
     which hands out zeroes. *)
  let still_in_use = Array.init 50 (fun i -> all.(2 * i)) in
  Gc.full_major ();
  let result = f () in
  ignore (Sys.opaque_identity still_in_use);
  result

(* The encoder also reads what its memory has behind the end of the text. The last rule here is a
   copy of one of the four before it, and [.footer] behind it leads to another one than zeroes
   do. *)
let test_same_bytes () =
  let style =
    "body{margin:0;font:16px/1.5 system-ui}.nav{display:flex;gap:1rem}\
     .menu{display:none}@media(min-width:40rem){.menu{display:block}.burger{display:none}}\
     .tip{display:none}.tip:hover{display:block}#x{display:none}\n.card{padding:1rem;color:#222}\
     .modal{position:fixed;inset:0}.modal[hidden]{display:none}"
  in
  let longer = style ^ String.concat "" (List.init 20 (fun _ -> ".footer{color:#999}")) in
  let gzip () = Compress.gzip style in
  same_text "after zeroes, and after a longer text" (in_memory_with "" gzip)
    (in_memory_with longer gzip)

(* -- What the client takes ------------------------------------------------------ *)

let accepts expected values =
  let headers = List.map (fun value -> "Accept-Encoding", value) values in
  check bool (String.concat " | " values) expected (Compress.accepts (request headers))

let test_accepts () =
  List.iter (accepts true)
    [
      [ "gzip" ]; [ "gzip, deflate, br, zstd" ]; [ "br  ,  GZIP ; q=0.1" ]; [ "X-Gzip" ]; [ "*" ];
      [ "br;q=1, *;q=0.5" ]; [ "gzip;q=0.5, identity;q=0.5" ]; [ "br"; "gzip" ];
    ];
  List.iter (accepts false)
    [
      []; [ "" ]; [ "br" ]; [ "identity" ]; [ "gzip;q=0" ]; [ "gzip;Q=0" ]; [ "gzip;q=0, *" ];
      [ "x-gzip;q=0, br" ]; [ "*;q=0" ]; [ "gzip;q=0.5, identity" ]; [ "gzipped" ];
    ]

(* RFC 9110, 12.4.2. A weight that is none makes the coding unusable, and does not
   hide the next one. *)
let test_weights () =
  List.iter
    (fun weight -> accepts true [ "gzip;q=" ^ weight ])
    [ "1"; "1."; "1.000"; "0.5"; "0.001" ];
  List.iter
    (fun weight -> accepts false [ "gzip;q=" ^ weight ])
    [
      "0."; "0.000"; "2"; "1.5"; "1.001"; "0.0001"; ".5"; ""; "-0"; "+1"; "1_0"; "0x1"; "inf";
      "nan"; "banana"; "1;q=1"; " 1";
    ];
  accepts false [ "gzip;level=9" ];
  accepts false [ "gzip;level=9;q=0" ];
  accepts true [ "gzip;q=inf, x-gzip" ]

(* -- What is compressed ------------------------------------------------------------ *)

let with_gzip = [ "Accept-Encoding", "gzip" ]
let page = lines 5000

let through ?min_size ?types ?pool ?(headers = with_gzip) response =
  Compress.middleware ?min_size ?types ?pool (fun _ -> response) (request headers)

let test_page () =
  let response = through (Kirin.html page |> Kirin.set_header "Content-Length" "5000") in
  check (option string) "coding" (Some "gzip") (header "content-encoding" response);
  check (option string) "for caches" (Some "Accept-Encoding") (header "vary" response);
  check (option string) "type" (Some "text/html; charset=utf-8") (header "content-type" response);
  check (option string) "the length of the other body" None (header "content-length" response);
  same_text "content" page (gunzip (body response))

(* RFC 9530. A client that compares them with the bytes that it got would refuse the page. *)
let test_digests () =
  let digests = [ "Content-Digest", "sha-256=:a:"; "Repr-Digest", "sha-256=:b:" ] in
  let response =
    Response.make ~headers:(("Content-Type", "text/plain") :: digests) (`String page)
  in
  let digests_of answer = List.map (fun (name, _) -> header name answer) digests in
  check (list (option string)) "of other bytes" [ None; None ] (digests_of (through response));
  check (list (option string)) "of these bytes" [ Some "sha-256=:a:"; Some "sha-256=:b:" ]
    (digests_of (through ~headers:[] response))

(* The body as it was, and what the client and caches read about it. *)
let check_untouched what ~vary response answer =
  same_text what (body response) (body answer);
  check (option string) (what ^ ": coding") (header "content-encoding" response)
    (header "content-encoding" answer);
  check (option string) (what ^ ": vary") vary (header "vary" answer)

let left_alone what ?(vary = None) response = check_untouched what ~vary response (through response)
let of_type content_type content = Response.set_header "Content-Type" content_type content

let test_left_alone () =
  let bytes = Response.make (`String page) in
  left_alone "a small page" (Kirin.text (lines 1023));
  left_alone "an image" (of_type "image/png" bytes);
  left_alone "no type" bytes;
  left_alone "another coding" (Kirin.text page |> Kirin.set_header "Content-Encoding" "br");
  left_alone "no-transform"
    (Kirin.text page |> Kirin.set_header "Cache-Control" "public, No-Transform");
  left_alone "a stream"
    (Response.stream ~headers:[ "Content-Type", "text/plain" ] (fun send -> send page));
  left_alone "a problem" (Kirin.problem `Conflict ~detail:page);
  left_alone "204" (Kirin.with_status `No_content (Kirin.text page));
  left_alone "not smaller" ~vary:(Some "Accept-Encoding") (Kirin.text (noise 5000))

(* What [on_problem] makes out of a problem has a text, as any other page. *)
let test_page_of_a_problem () =
  let app =
    Kirin.compress
    @@ Kirin.on_problem (fun _ _ _ -> Kirin.html page)
    @@ fun _ -> Kirin.problem `Conflict
  in
  let response = app (request with_gzip) in
  check (pair int (option string)) "a page" (409, Some "gzip")
    (status response, header "content-encoding" response);
  same_text "content" page (gunzip (body response))

let test_options () =
  let is_compressed response = header "content-encoding" response = Some "gzip" in
  check bool "1024 bytes" true (is_compressed (through (Kirin.text (lines 1024))));
  check bool "another limit" true (is_compressed (through ~min_size:500 (Kirin.text (lines 500))));
  check bool "below it" false (is_compressed (through ~min_size:501 (Kirin.text (lines 500))));
  let gltf = of_type "model/gltf-binary" (Response.make (`String page)) in
  let types =
    Kirin.Media_type.(add ~ext:".glb" ~compresses:true "model/gltf-binary" default)
  in
  check bool "a type that is not in the table" false (is_compressed (through gltf));
  check bool "a type that was added" true (is_compressed (through ~types gltf))

(* -- What caches learn ---------------------------------------------------------------- *)

let test_vary () =
  let vary_lines ?headers response =
    Http.Header.get_multi (Response.headers (through ?headers response)) "vary"
  in
  let page = Kirin.text page in
  let vary value response = Kirin.add_header "Vary" value response in
  check (list string) "one line for all" [ "Origin, Accept-Language, Accept-Encoding" ]
    (vary_lines (page |> vary "Origin" |> vary "Accept-Language"));
  check (list string) "not twice" [ "Origin, accept-encoding" ]
    (vary_lines (vary "Origin, accept-encoding" page));
  check (list string) "for every request" [ "*" ] (vary_lines (vary "*" page));
  check (list string) "a part of the page" [ "Accept-Encoding" ]
    (vary_lines (Kirin.with_status `Partial_content page));
  check (list string) "a small part of the page" [ "Accept-Encoding" ]
    (vary_lines (Kirin.text ~status:`Partial_content "a"));
  check (list string) "a part of an image" []
    (vary_lines (of_type "image/png" (Response.make ~status:`Partial_content (`String "a"))));
  check (list string) "the page is still good" [ "Accept-Encoding" ]
    (vary_lines ~headers:[] (Kirin.empty `Not_modified))

(* A cache takes the Vary of a 304 over. With another one than before it would show the page
   of one language to all. *)
let test_vary_of_304 () =
  let handler req =
    Kirin.Conditional.respond req ~etag:(Etag.weak [ "3"; "ko" ])
      ~headers:[ "Vary", "Accept-Language" ]
      (fun () -> Kirin.text page)
  in
  let ask headers = Kirin.compress handler (request (headers @ with_gzip)) in
  let first = ask [] in
  let again = ask [ "If-None-Match", Option.get (header "etag" first) ] in
  check int "nothing new" 304 (status again);
  check (option string) "of the page" (Some "Accept-Language, Accept-Encoding")
    (header "vary" first);
  check (option string) "the same" (header "vary" first) (header "vary" again)

let test_client_without_gzip () =
  let response = Kirin.text page |> Kirin.with_etag (Etag.strong "v1") in
  let answer = through ~headers:[ "Accept-Encoding", "br" ] response in
  check_untouched "the page" ~vary:(Some "Accept-Encoding") response answer;
  check (option string) "its tag" (Some {|"v1"|}) (header "etag" answer)

(* -- Tags --------------------------------------------------------------------------------- *)

let test_tag () =
  let tag_of response = header "etag" (through response) in
  let page = Kirin.text page in
  check (option string) "another one for other bytes" (Some {|"v1-gzip"|})
    (tag_of (Kirin.with_etag (Etag.strong "v1") page));
  check (option string) "also a weak one" (Some {|W/"v1-gzip"|})
    (tag_of (Kirin.with_etag (weak "v1") page));
  check (option string) "none" None (tag_of page)

(* A client that asks again with the tag that it got gets a 304 with this tag. *)
let test_asking_again () =
  let content = ref page in
  let handler _ = Kirin.text !content in
  let asks_again what app headers =
    let ask headers = app (request headers) in
    let first = ask headers in
    let tag = Option.get (header "etag" first) in
    let again = ask (("If-None-Match", tag) :: headers) in
    check int what 304 (status again);
    check (option string) (what ^ ": tag") (Some tag) (header "etag" again);
    check (option string) (what ^ ": vary") (Some "Accept-Encoding") (header "vary" again);
    content := lines 6000;
    check int (what ^ ", after a change") 200 (status (ask (("If-None-Match", tag) :: headers)));
    content := page;
    tag
  in
  let test_order what app =
    let compressed = asks_again (what ^ ", with gzip") app with_gzip in
    let plain = asks_again (what ^ ", without") app [] in
    check bool (what ^ ": two bodies, two tags") false (String.equal compressed plain);
    (* The copy of this client is of no use to it any more. *)
    let answer = app (request [ "If-None-Match", compressed ]) in
    check int (what ^ ": without gzip now") 200 (status answer);
    same_text what page (body answer)
  in
  test_order "etag inside" (Kirin.compress (Kirin.etag handler));
  test_order "etag outside" (Kirin.etag (fun req -> Kirin.compress handler req))

(* The handler knows one tag, the client another one. *)
let versioned ?(etag = Etag.strong "v1") ?(meth = `GET) headers =
  let ran = ref false in
  let handler req =
    Kirin.Conditional.respond req ~etag (fun () ->
      ran := true;
      Kirin.text page)
  in
  let response = Compress.middleware handler (request ~meth headers) in
  status response, header "etag" response, !ran

let test_handler_with_version () =
  let answer = triple int (option string) bool in
  let asks ?(accept = with_gzip) what expected tags =
    check answer what expected (versioned (("If-None-Match", tags) :: accept))
  in
  asks "the compressed one" (304, Some {|"v1-gzip"|}, false) {|"v1-gzip"|};
  asks "the plain one" (304, Some {|"v1"|}, false) {|"v1"|};
  asks "both" (304, Some {|"v1"|}, false) {|"v1-gzip", "v1"|};
  asks "one of several" (304, Some {|"v1-gzip"|}, false) {|"v0-gzip", "v1-gzip"|};
  asks "an old one" (200, Some {|"v1-gzip"|}, true) {|"v0-gzip"|};
  asks "without gzip now" ~accept:[] (200, Some {|"v1"|}, true) {|"v1-gzip"|}

(* A cache that has the compressed page only may ask for a client that cannot read it. *)
let test_handler_with_weak_version () =
  let answer = triple int (option string) bool in
  let asks ?(accept = with_gzip) what expected tags =
    check answer what expected
      (versioned ~etag:(weak "v1") (("If-None-Match", tags) :: accept))
  in
  asks "the compressed one" (304, Some {|W/"v1-gzip"|}, false) {|W/"v1-gzip"|};
  asks "the plain one" (304, Some {|W/"v1"|}, false) {|W/"v1"|};
  asks "without gzip now" ~accept:[] (200, Some {|W/"v1"|}, true) {|W/"v1-gzip"|}

let test_change_with_compressed_tag () =
  let put ?(accept = with_gzip) tag =
    let code, _, ran = versioned ~meth:`PUT (("If-Match", tag) :: accept) in
    code, ran
  in
  check (pair int bool) "the version that it has read" (200, true) (put {|"v1-gzip"|});
  check (pair int bool) "also when it takes no gzip" (200, true) (put ~accept:[] {|"v1-gzip"|});
  check (pair int bool) "an old one" (412, false) (put {|"v0-gzip"|})

(* -- Parts ------------------------------------------------------------------------------------ *)

let test_parts () =
  let app = Kirin.compress (Kirin.etag (fun _ -> Kirin.text page)) in
  let plain = Etag.to_string (Etag.generate page) in
  let ask headers = app (request (("Range", "bytes=10-19") :: headers)) in
  let part = ask with_gzip in
  check int "a part of the plain page" 206 (status part);
  check (option string) "as it is" None (header "content-encoding" part);
  check string "its bytes" (String.sub page 10 10) (body part);
  check int "the rest of the plain page" 206 (status (ask (("If-Range", plain) :: with_gzip)));
  (* It has the beginning of the compressed page, so bytes of the other one would
     not fit. *)
  let compressed = Option.get (header "etag" (app (request with_gzip))) in
  let answer = ask (("If-Range", compressed) :: with_gzip) in
  check int "not the rest of the compressed page" 200 (status answer);
  same_text "but all of it" page (gunzip (body answer));
  let file = Kirin.text page |> Kirin.set_header "Accept-Ranges" "bytes" in
  check (option string) "no promise of parts" None (header "accept-ranges" (through file))

(* -- Long bodies ---------------------------------------------------------------------------------- *)

(* How often another fiber runs while a body of this length is compressed. *)
let turns_of_others length =
  Eio_mock.Backend.run @@ fun () ->
  let content = lines length in
  let finished = ref false and turns = ref 0 in
  Eio.Fiber.both
    (fun () ->
      let response = through (Kirin.text content) in
      finished := true;
      same_text "content" content (gunzip (body response)))
    (fun () ->
      while not !finished do
        incr turns;
        Eio.Fiber.yield ()
      done);
  !turns

let test_steps () =
  check int "a short body" 0 (turns_of_others block);
  check bool "a long body" true (turns_of_others (5 * block) >= 3);
  let content = lines (5 * block) in
  same_text "without Eio" content (gunzip (body (through (Kirin.text content))))

let test_pool () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let pool = Eio.Executor_pool.create ~sw ~domain_count:1 (Eio.Stdenv.domain_mgr env) in
  let is_free = Atomic.make false and busy, set_busy = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
    Eio.Executor_pool.submit_exn pool ~weight:1.0 (fun () ->
      Eio.Promise.resolve set_busy ();
      while not (Atomic.get is_free) do Domain.cpu_relax () done));
  Eio.Promise.await busy;
  let long = lines (5 * block) in
  let answer =
    Fun.protect ~finally:(fun () -> Atomic.set is_free true) @@ fun () ->
    same_text "a short body does not wait" page (gunzip (body (through ~pool (Kirin.text page))));
    let answer = Eio.Fiber.fork_promise ~sw (fun () -> through ~pool (Kirin.text long)) in
    for _ = 1 to 100 do Eio.Fiber.yield () done;
    check bool "a long one waits for the domain" false (Eio.Promise.is_resolved answer);
    answer
  in
  same_text "content" long (gunzip (body (Eio.Promise.await_exn answer)))

let () =
  let case name test = test_case name `Quick test in
  run "Compression"
    [
      ( "gzip",
        [
          case "there and back" test_gzip;
          case "the same bytes each time" test_same_bytes;
          case "Accept-Encoding" test_accepts;
          case "weights" test_weights;
        ] );
      ( "responses",
        [
          case "a page" test_page;
          case "digests" test_digests;
          case "what stays as it is" test_left_alone;
          case "a page for a problem" test_page_of_a_problem;
          case "size and types" test_options;
          case "Vary" test_vary;
          case "Vary of a 304" test_vary_of_304;
          case "a client without gzip" test_client_without_gzip;
          case "parts" test_parts;
        ] );
      ( "tags",
        [
          case "of a compressed page" test_tag;
          case "asking again" test_asking_again;
          case "a handler that knows the version" test_handler_with_version;
          case "a handler with a weak version" test_handler_with_weak_version;
          case "a change" test_change_with_compressed_tag;
        ] );
      "long bodies", [ case "in steps" test_steps; case "in a pool" test_pool ];
    ]
