(** Compression: which responses get it, in which coding, what caches learn, and which tags
    they have. *)

open Alcotest
module Compress = Kirin.Compress
module Etag = Kirin.Etag
module Response = Kirin.Response

let gzip = Compress.(encode gzip)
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

let refuses what f =
  match f () with
  | () -> failf "%s: accepted" what
  | exception Invalid_argument _ -> ()

(* The codings of an application. What they write says which one it was, and of which text. *)
let in_coding name text = Printf.sprintf "%s: %s" name (Digest.to_hex (Digest.string text))
let coding name = Compress.coding name (in_coding name)
let zstd = coding "zstd"
let br = coding "br"

(* -- The format --------------------------------------------------------------- *)

let test_gzip () =
  let there_and_back content =
    let compressed = gzip content in
    let what = Printf.sprintf "%d bytes" (String.length content) in
    same_text what content (gunzip compressed);
    same_text (what ^ ", again") compressed (gzip content)
  in
  there_and_back "";
  there_and_back "a";
  List.iter
    (fun length ->
      there_and_back (lines length);
      there_and_back (noise length))
    [ 1000; block - 1; block; block + 1; 5 * block ];
  check bool "smaller" true (String.length (gzip (lines block)) < block);
  (* RFC 1952, 2.3.1: zero stands for no time. *)
  check string "without the time of day" "\000\000\000\000" (String.sub (gzip "a") 4 4)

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
  let compress () = gzip style in
  same_text "after zeroes, and after a longer text" (in_memory_with "" compress)
    (in_memory_with longer compress)

(* -- Names ---------------------------------------------------------------------- *)

let test_names () =
  List.iter
    (fun name -> refuses name (fun () -> ignore (coding name : Compress.coding)))
    [ ""; "z std"; "a,b"; "a;q=1"; "\"br\""; "zstd\r\nX-A: b"; "é"; "identity"; "Identity"; "*" ];
  check string "in lower case" "zstd" (Compress.name (coding "ZSTD"));
  check string "RFC 9110, 8.4.1.3" "gzip" (Compress.name (coding "X-Gzip"));
  same_text "the function" (in_coding "br" "a") (Compress.encode br "a")

(* The program does not start, instead of a list that says something else than it does. *)
let test_same_name_twice () =
  let refused codings =
    refuses
      (String.concat ", " (List.map Compress.name codings))
      (fun () ->
        let handler _ = Kirin.text "a" in
        ignore (Compress.middleware ~codings handler : Kirin.Request.t -> Response.t))
  in
  refused [ zstd; coding "ZSTD" ];
  refused [ Compress.gzip; br; coding "x-gzip" ]

(* -- What the client takes ------------------------------------------------------ *)

let accepted codings values =
  let headers = List.map (fun value -> "Accept-Encoding", value) values in
  List.map Compress.name (Compress.accepted (request headers) codings)

let accepts expected values =
  check (list string) (String.concat " | " values)
    (if expected then [ "gzip" ] else [])
    (accepted [ Compress.gzip ] values)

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
      (* The star is about the body as it is too. *)
      [ "gzip;q=0.5, *" ];
    ]

(* RFC 9110, 12.5.3: what the client likes best comes first. When it likes several the same, the
   server may choose. *)
let test_best_one () =
  let are expected values =
    check (list string) (String.concat " | " values) expected
      (accepted [ zstd; br; Compress.gzip ] values)
  in
  are [ "zstd"; "br"; "gzip" ] [ "gzip, deflate, br, zstd" ];
  are [ "zstd"; "br"; "gzip" ] [ "*" ];
  are [ "br"; "gzip" ] [ "gzip, br" ];
  are [ "br"; "gzip" ] [ "gzip"; "BR" ];
  are [ "gzip"; "br"; "zstd" ] [ "zstd;q=0.2, br;q=0.5, gzip" ];
  are [ "br"; "zstd"; "gzip" ] [ "gzip;q=0.5, zstd;q=0.5, br;q=0.501" ];
  are [ "gzip"; "zstd"; "br" ] [ "gzip, *;q=0.5" ];
  are [ "zstd"; "gzip" ] [ "br;q=0, *" ];
  are [ "zstd"; "br" ] [ "gzip;q=0.5, *" ];
  are [ "br" ] [ "gzip;q=0.5, br, identity;q=0.6" ];
  are [ "br"; "gzip" ] [ "gzip;q=0.5, br, identity;q=0" ];
  are [] [ "identity, *;q=0.5" ];
  are [] [ "identity;q=0" ];
  are [] [ "deflate" ];
  are [] []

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
let with_zstd = [ "Accept-Encoding", "zstd" ]
let page = lines 5000

let through ?codings ?min_size ?types ?pool ?(headers = with_gzip) response =
  Compress.middleware ?codings ?min_size ?types ?pool (fun _ -> response) (request headers)

let test_page () =
  let response = through (Kirin.html page |> Kirin.set_header "Content-Length" "5000") in
  check (option string) "coding" (Some "gzip") (header "content-encoding" response);
  check (option string) "for caches" (Some "Accept-Encoding") (header "vary" response);
  check (option string) "type" (Some "text/html; charset=utf-8") (header "content-type" response);
  check (option string) "the length of the other body" None (header "content-length" response);
  same_text "content" page (gunzip (body response))

(* RFC 9530, and the ones from before it. A client that compares them with the bytes that it got
   would refuse the page. *)
let test_digests () =
  let digests =
    [
      "Content-Digest", "sha-256=:a:"; "Repr-Digest", "sha-256=:b:"; "Digest", "sha-256=c";
      "Content-MD5", "d";
    ]
  in
  let response =
    Response.make ~headers:(("Content-Type", "text/plain") :: digests) (`String page)
  in
  let is_there name answer = Option.is_some (header name answer) in
  let there answer = List.filter (fun name -> is_there name answer) (List.map fst digests) in
  check (list string) "of other bytes" [] (there (through response));
  check (list string) "of these bytes" (List.map fst digests) (there (through ~headers:[] response))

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
  left_alone "not smaller" ~vary:(Some "Accept-Encoding") (Kirin.text (noise 5000));
  let as_long = Compress.coding "gzip" Fun.id in
  let page = Kirin.text page in
  check_untouched "as long as before" ~vary:(Some "Accept-Encoding") page
    (through ~codings:[ as_long ] page)

(* -- With codings of an application -------------------------------------------------- *)

(* As in the package zstd 0.4 *)
module Zstd : sig
  val compress : level:int -> ?dict:string -> string -> string
end = struct
  let compress ~level ?dict:_ text = in_coding (string_of_int level) text
end

(* As in API.md, "Other Codings" *)
let test_zstd () =
  let zstd level = Kirin.Compress.coding "zstd" (fun text -> Zstd.compress ~level text) in
  let compress = Kirin.Compress.middleware ~codings:[ zstd 3; Kirin.Compress.gzip ] in
  let answer =
    compress (fun _ -> Kirin.text page) (request [ "Accept-Encoding", "gzip, deflate, br, zstd" ])
  in
  check (option string) "coding" (Some "zstd") (header "content-encoding" answer);
  same_text "the function" (in_coding "3" page) (body answer)

let test_codings_of_an_application () =
  let response = Kirin.text page |> Kirin.with_etag (Etag.strong "v1") in
  let gets accept coding tag =
    let answer =
      through ~codings:[ zstd; br; Compress.gzip ] ~headers:[ "Accept-Encoding", accept ] response
    in
    check (option string) (accept ^ ": coding") coding (header "content-encoding" answer);
    check (option string) (accept ^ ": tag") (Some tag) (header "etag" answer);
    check (option string) (accept ^ ": vary") (Some "Accept-Encoding") (header "vary" answer);
    body answer
  in
  same_text "the first one" (in_coding "zstd" page)
    (gets "gzip, deflate, br, zstd" (Some "zstd") {|"v1-zstd"|});
  same_text "the second one" (in_coding "br" page) (gets "br, gzip" (Some "br") {|"v1-br"|});
  same_text "gzip" page (gunzip (gets "gzip, br;q=0.9" (Some "gzip") {|"v1-gzip"|}));
  same_text "one that is not there" page (gets "deflate" None {|"v1"|});
  (* RFC 9110, 12.4.1: it may be disregarded, and a 406 would not help the client. *)
  same_text "none, but not as it is either" page (gets "identity;q=0" None {|"v1"|})

(* The page is there, so its client gets it. *)
let test_function_that_fails () =
  let failing = Compress.coding "zstd" (fun _ -> failwith "no memory") in
  let page = Kirin.text page |> Kirin.with_etag (Etag.strong "v1") in
  let answer = ref None in
  let log =
    Test_observed.entries_of (fun () ->
      answer := Some (through ~codings:[ failing; Compress.gzip ] ~headers:with_zstd page))
  in
  let answer = Option.get !answer in
  check_untouched "the page" ~vary:(Some "Accept-Encoding") page answer;
  check (option string) "its tag" (Some {|"v1"|}) (header "etag" answer);
  check (list string) "the log"
    [ {|Not compressed with zstd, because that failed: Failure("no memory")|} ]
    (List.map (fun (entry : Kirin.Logger.entry) -> entry.message) log)

(* Nobody waits for the response then, and that is what the server has to see. *)
let test_function_that_fails_when_cancelled () =
  Eio_mock.Backend.run @@ fun () ->
  let outcome =
    Eio.Cancel.sub @@ fun context ->
    let failing =
      Compress.coding "zstd" (fun _ ->
        Eio.Cancel.cancel context Exit;
        failwith "too late")
    in
    match through ~codings:[ failing ] ~headers:with_zstd (Kirin.text page) with
    | (_ : Response.t) -> "a response"
    | exception Failure reason -> reason
  in
  check string "what the server gets" "too late" outcome

(* It must not, because its thread has no event loop. The log says so, and nobody calls it once
   more where there is one. *)
let test_function_that_uses_eio () =
  let calls = Atomic.make 0 in
  let coding =
    Compress.coding "zstd" (fun text ->
      Atomic.incr calls;
      Eio.Fiber.yield ();
      in_coding "zstd" text)
  in
  let page = Kirin.text (lines (block + 1)) in
  let log =
    Test_observed.entries_of (fun () ->
      Eio_main.run @@ fun _ ->
      check_untouched "the page" ~vary:(Some "Accept-Encoding") page
        (through ~codings:[ coding ] ~headers:with_zstd page))
  in
  check (pair int int) "calls, and lines in the log" (1, 1) (Atomic.get calls, List.length log)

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
  check (option string) "none" None (tag_of page);
  check (option string) "not the same one when it is malformed" None
    (tag_of (Kirin.set_header "ETag" "v1" page))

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
let versioned ?codings ?(etag = Etag.strong "v1") ?(meth = `GET) headers =
  let ran = ref false in
  let handler req =
    Kirin.Conditional.respond req ~etag (fun () ->
      ran := true;
      Kirin.text page)
  in
  let response = Compress.middleware ?codings handler (request ~meth headers) in
  status response, header "etag" response, !ran

let test_handler_with_version () =
  let answer = triple int (option string) bool in
  let asks ?(accept = with_gzip) what expected tags =
    check answer what expected (versioned (("If-None-Match", tags) :: accept))
  in
  asks "the compressed one" (304, Some {|"v1-gzip"|}, false) {|"v1-gzip"|};
  asks "the plain one" (304, Some {|"v1"|}, false) {|"v1"|};
  (* RFC 9110, 15.4.5: the tag that the page itself would have. *)
  asks "both" (304, Some {|"v1-gzip"|}, false) {|"v1", "v1-gzip"|};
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

(* What a client has may be from the time before the application had this coding, or from another
   client of the same cache. *)
let test_handler_with_several_codings () =
  let answer = triple int (option string) bool in
  let asks ?(accept = "gzip, br, zstd") what expected tags =
    check answer what expected
      (versioned ~codings:[ zstd; br; Compress.gzip ]
         [ "If-None-Match", tags; "Accept-Encoding", accept ])
  in
  asks "the best one" (304, Some {|"v1-zstd"|}, false) {|"v1-zstd"|};
  asks "another one" (304, Some {|"v1-gzip"|}, false) {|"v1-gzip"|};
  asks "the plain one" (304, Some {|"v1"|}, false) {|"v1"|};
  asks "several" (304, Some {|"v1-br"|}, false) {|"v1", "v1-gzip", "v1-br"|};
  asks "one that it does not take now" ~accept:"gzip" (200, Some {|"v1-gzip"|}, true) {|"v1-zstd"|};
  asks "an old one" (200, Some {|"v1-zstd"|}, true) {|"v0-zstd", "v0"|};
  asks "one of nobody" (200, Some {|"v1-zstd"|}, true) {|"v1-xz"|}

let test_change_with_compressed_tag () =
  let put ?codings ?(accept = with_gzip) tag =
    let code, _, ran = versioned ?codings ~meth:`PUT (("If-Match", tag) :: accept) in
    code, ran
  in
  check (pair int bool) "the version that it has read" (200, true) (put {|"v1-gzip"|});
  check (pair int bool) "also when it takes no gzip" (200, true) (put ~accept:[] {|"v1-gzip"|});
  check (pair int bool) "an old one" (412, false) (put {|"v0-gzip"|});
  check (pair int bool) "of another coding" (200, true)
    (put ~codings:[ Compress.gzip; zstd ] {|"v1-zstd"|});
  check (pair int bool) "of one that is not there" (412, false) (put {|"v1-zstd"|})

(* A handler that reads the field by itself sees the last line of it. *)
let test_tags_in_one_line () =
  let seen = ref [] in
  let handler req =
    seen := List.filter_map (fun name -> Kirin.header name req) [ "if-match"; "if-none-match" ];
    Kirin.text page
  in
  let tags = {|"v2", "v1-gzip"|} in
  let headers = ("If-Match", tags) :: ("If-None-Match", tags) :: with_gzip in
  ignore (Kirin.compress handler (request ~meth:`PUT headers) : Response.t);
  let all = {|"v2", "v1-gzip", "v1"|} in
  check (list string) "what the client has sent, and its own" [ all; all ] !seen

(* -- Parts ------------------------------------------------------------------------------------ *)

let a_part = "Range", "bytes=10-19"

let is_a_part what answer =
  check int what 206 (status answer);
  check (option string) (what ^ ": as it is") None (header "content-encoding" answer);
  check string (what ^ ": its bytes") (String.sub page 10 10) (body answer)

let is_all_of_it what answer =
  check int what 200 (status answer);
  same_text (what ^ ": all of it") page (gunzip (body answer))

let test_parts () =
  let app = Kirin.compress (Kirin.etag (fun _ -> Kirin.text page)) in
  let plain = Etag.to_string (Etag.generate page) in
  let compressed = Option.get (header "etag" (app (request with_gzip))) in
  let ask ?(accept = with_gzip) headers = app (request ((a_part :: headers) @ accept)) in
  is_a_part "no condition" (ask []);
  is_a_part "If-Range, with the plain page" (ask [ "If-Range", plain ]);
  is_a_part "If-Match, with the plain page" (ask [ "If-Match", plain ]);
  (* It has the beginning of the compressed page, so bytes of the other one would
     not fit. *)
  is_all_of_it "If-Range" (ask [ "If-Range", compressed ]);
  is_all_of_it "If-Match" (ask [ "If-Match", compressed ]);
  is_all_of_it "If-Match, with both pages" (ask [ "If-Match", plain ^ ", " ^ compressed ]);
  let is_refused what answer = check int what 412 (status answer) in
  is_refused "an old version" (ask [ "If-Match", {|"old-gzip"|} ]);
  (* The page that it would get now is another one than the one that it has. *)
  is_refused "without gzip now" (ask ~accept:[] [ "If-Match", compressed ]);
  let file = Kirin.text page |> Kirin.set_header "Accept-Ranges" "bytes" in
  check (option string) "no promise of parts" None (header "accept-ranges" (through file))

(* Both forms of the page have the same date. *)
let test_parts_of_a_page_with_a_date () =
  let handler ?etag () req =
    Kirin.Conditional.respond req ?etag ~last_modified:0. (fun () -> Kirin.text page)
  in
  let ask ?etag ?(accept = with_gzip) headers =
    let date = "If-Unmodified-Since", "Thu, 01 Jan 1970 00:00:00 GMT" in
    Kirin.compress (handler ?etag ()) (request ((a_part :: date :: headers) @ accept))
  in
  is_all_of_it "a client that may have the compressed page" (ask []);
  is_a_part "one that cannot have it" (ask ~accept:[] []);
  is_a_part "one that says which one it has"
    (ask ~etag:(Etag.strong "v1") [ "If-Match", {|"v1"|} ])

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

let test_client_that_leaves () =
  Eio_mock.Backend.run @@ fun () ->
  let is_done = ref false in
  Eio.Fiber.first
    (fun () ->
      ignore (through (Kirin.text (lines (5 * block))) : Response.t);
      is_done := true)
    ignore;
  check bool "the other steps are left out" false !is_done

(* A body of [steps] blocks is compressed in a pool, and its client may leave after about ten of
   them. This is how often another fiber runs from then on in the domain of the pool, until that
   is free: it has a turn after each step. *)
let turns_in_a_pool ~steps ~leaves =
  let turns = ref 0 in
  Eio_main.run (fun env ->
    Eio.Switch.run @@ fun sw ->
    let pool = Eio.Executor_pool.create ~sw ~domain_count:1 (Eio.Stdenv.domain_mgr env) in
    let in_pool ~weight f =
      Eio.Fiber.fork ~sw (fun () -> Eio.Executor_pool.submit_exn pool ~weight f)
    in
    let has_begun, set_has_begun = Eio.Promise.create () in
    let has_left, leave = Eio.Promise.create () in
    let is_free = Atomic.make false in
    (* Until somebody releases one of these, nothing happens in the domain of the pool. *)
    let begin_ = Semaphore.Binary.make false and go_on = Semaphore.Binary.make false in
    in_pool ~weight:0. (fun () ->
      Semaphore.Binary.acquire begin_;
      for _ = 1 to 10 do Eio.Fiber.yield () done;
      Eio.Promise.resolve set_has_begun ();
      Semaphore.Binary.acquire go_on;
      while not (Atomic.get is_free) do
        incr turns;
        Eio.Fiber.yield ()
      done);
    let long = Kirin.text (lines (steps * block)) in
    let request =
      Eio.Fiber.fork_promise ~sw (fun () ->
        Eio.Fiber.first
          (fun () -> ignore (through ~pool long : Response.t))
          (fun () -> Eio.Promise.await has_left))
    in
    Semaphore.Binary.release begin_;
    Eio.Promise.await has_begun;
    if leaves then begin
      Eio.Promise.resolve leave ();
      Eio.Promise.await_exn request
    end;
    in_pool ~weight:1. (fun () -> Atomic.set is_free true);
    Semaphore.Binary.release go_on);
  !turns

let test_client_that_leaves_a_pool () =
  let steps = 40 in
  check bool "all steps for a client that waits" true
    (turns_in_a_pool ~steps ~leaves:false > steps / 2);
  check bool "the other steps are left out" true
    (turns_in_a_pool ~steps ~leaves:true < steps / 2)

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

(* [compress] with a coding of an application whose function waits, outside of Eio, until another
   fiber has run. It does not wait for ever. *)
let while_others_go_on compress =
  Eio_main.run @@ fun _ ->
  let from_others, to_function = Unix.pipe ~cloexec:true () in
  let patient text =
    match Unix.select [ from_others ] [] [] 10. with
    | [], _, _ -> "nobody else has run"
    | _ :: _, _, _ -> in_coding "zstd" text
  in
  let result = ref None in
  Eio.Fiber.both
    (fun () -> result := Some (compress (Compress.coding "zstd" patient)))
    (fun () -> ignore (Unix.write_substring to_function "." 0 1 : int));
  Unix.close from_others;
  Unix.close to_function;
  Option.get !result

let test_thread () =
  let long = lines (block + 1) in
  let answer =
    while_others_go_on (fun patient ->
      through ~codings:[ patient ] ~headers:with_zstd (Kirin.text long))
  in
  same_text "a long body" (in_coding "zstd" long) (body answer)

(* A thread costs more than a short body. *)
let test_no_thread () =
  Eio_main.run @@ fun _ ->
  let others = ref 0 in
  Eio.Fiber.both
    (fun () ->
      let answer =
        through ~codings:[ zstd ] ~headers:with_zstd (Kirin.text (lines block))
      in
      check int "at once" 0 !others;
      same_text "content" (in_coding "zstd" (lines block)) (body answer))
    (fun () -> incr others)

let test_pool_and_an_application () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let pool = Eio.Executor_pool.create ~sw ~domain_count:1 (Eio.Stdenv.domain_mgr env) in
  let place = ref None in
  let here = Domain.self () in
  let coding =
    Compress.coding "zstd" (fun text ->
      place := Some (Domain.self ());
      in_coding "zstd" text)
  in
  let is_done_here length =
    let content = lines length in
    let answer = through ~codings:[ coding ] ~pool ~headers:with_zstd (Kirin.text content) in
    same_text "content" (in_coding "zstd" content) (body answer);
    !place = Some here
  in
  check bool "a short body" true (is_done_here block);
  check bool "a long one" false (is_done_here (block + 1))

let test_while_a_disk_hangs () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let pool = Eio.Executor_pool.create ~sw ~domain_count:1 (Eio.Stdenv.domain_mgr env) in
  let long = lines (block + 1) in
  let with_a_function ?pool () =
    body (through ~codings:[ zstd ] ?pool ~headers:with_zstd (Kirin.text long))
  in
  Hanging_disk.while_it_hangs @@ fun _ ->
  same_text "gzip" long (gunzip (body (through (Kirin.text long))));
  same_text "a function" (in_coding "zstd" long) (with_a_function ());
  same_text "a function in a pool" (in_coding "zstd" long) (with_a_function ~pool ())

(* As many of them work at the same time as the machine has cores, and those who want a file do
   not wait for them. *)
let test_slow_functions () =
  Temp_files.with_files [ "a.txt", "42" ] @@ fun dir ->
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let cores = Domain.recommended_domain_count () in
  let lock = Mutex.create () and at_work = ref 0 and most = ref 0 in
  let count change =
    Mutex.protect lock (fun () ->
      at_work := !at_work + change;
      most := max !most !at_work;
      !most)
  in
  (* Nobody gets through this one as long as it is locked. *)
  let gate = Mutex.create () in
  let slow text =
    ignore (count 1 : int);
    Mutex.protect gate ignore;
    ignore (count (-1) : int);
    in_coding "zstd" text
  in
  let long = lines (block + 1) in
  let compress () =
    through ~codings:[ Compress.coding "zstd" slow ] ~headers:with_zstd (Kirin.text long)
  in
  let bodies =
    Mutex.protect gate @@ fun () ->
    let bodies =
      List.init (cores + Hanging_disk.places) (fun _ -> Eio.Fiber.fork_promise ~sw compress)
    in
    check bool "a file waits for none of them" false
      (Hanging_disk.waits_in_line (fun () ->
         Kirin.Fs_compat.load (Filename.concat dir "a.txt")));
    while count 0 < cores do Eio.Fiber.yield () done;
    bodies
  in
  let is_done answer =
    same_text "content" (in_coding "zstd" long) (body (Eio.Promise.await_exn answer))
  in
  List.iter is_done bodies;
  check int "at the same time" cores (count 0)

let () =
  let case name test = test_case name `Quick test in
  run "Compression"
    [
      ( "codings",
        [
          case "gzip, there and back" test_gzip;
          case "gzip, the same bytes each time" test_same_bytes;
          case "names" test_names;
          case "one name twice" test_same_name_twice;
          case "Accept-Encoding" test_accepts;
          case "weights" test_weights;
          case "the best one" test_best_one;
        ] );
      ( "responses",
        [
          case "a page" test_page;
          case "zstd" test_zstd;
          case "codings of an application" test_codings_of_an_application;
          case "a function that fails" test_function_that_fails;
          case "a function that fails when nobody waits"
            test_function_that_fails_when_cancelled;
          case "a function that uses Eio" test_function_that_uses_eio;
          case "digests" test_digests;
          case "what stays as it is" test_left_alone;
          case "a page for a problem" test_page_of_a_problem;
          case "size and types" test_options;
          case "Vary" test_vary;
          case "Vary of a 304" test_vary_of_304;
          case "a client without gzip" test_client_without_gzip;
          case "parts" test_parts;
          case "parts of a page with a date" test_parts_of_a_page_with_a_date;
        ] );
      ( "tags",
        [
          case "of a compressed page" test_tag;
          case "asking again" test_asking_again;
          case "a handler that knows the version" test_handler_with_version;
          case "a handler with a weak version" test_handler_with_weak_version;
          case "a client with another coding" test_handler_with_several_codings;
          case "a change" test_change_with_compressed_tag;
          case "all in one line" test_tags_in_one_line;
        ] );
      ( "long bodies",
        [
          case "in steps" test_steps;
          case "in steps, for a client that leaves" test_client_that_leaves;
          case "in a pool" test_pool;
          case "in a pool, for a client that leaves" test_client_that_leaves_a_pool;
          case "in a thread" test_thread;
          case "a short body needs no thread" test_no_thread;
          case "in a pool, by an application" test_pool_and_an_application;
          case "while a disk hangs" test_while_a_disk_hangs;
          case "in slow functions" test_slow_functions;
        ] );
    ]
