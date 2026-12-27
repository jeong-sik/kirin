(** Static files: their URLs, which ones are shown, and what a client gets. *)

open Alcotest
open Temp_files
module Static = Kirin.Static
module Compress = Kirin.Compress
module Cache_control = Kirin.Cache_control
module Etag = Kirin.Etag
module Response = Kirin.Response

let header name response = Response.header name response
let status = Response.status_code
let body = Response.body_to_string

let fields response =
  List.sort compare
    (List.map
       (fun (name, value) -> String.lowercase_ascii name, value)
       (Http.Header.to_list (Response.headers response)))

let field_list = list (pair string string)
let not_a_file _ = Kirin.text ~status:`Not_found "next"

let ask ?(meth = `GET) ?(headers = []) ?(next = not_a_file) files target =
  Kirin.static files next (Kirin.Request.make ~headers meth target)

let shows what expected response = check (pair int string) what (200, expected) (status response, body response)
let goes_on what response = check (pair int string) what (404, "next") (status response, body response)

let refuses what f =
  match f () with
  | (_ : string) -> failf "%s: accepted" what
  | exception Invalid_argument _ -> ()

(* Files that were listed, and a directory that is looked at each time. *)
let both ?hidden ?(at = "/assets") dir test =
  test "load" (Static.load_exn ?hidden ~at dir);
  test "live" (Static.live ?hidden ~at dir)

(* Of a file that nobody has changed for years. *)
let old_time = 1_000_000_000.

(* [sha256sum] prints 7c98040a... for this. *)
let css = "body{}"

(* -- URLs ------------------------------------------------------------------------ *)

let test_url () =
  with_files
    [
      "app.css", css; "css/site.min.css", css; "LICENSE", css; "한글 이름.png", css; "a'b", css;
      "a\tb.css", css;
    ]
  @@ fun dir ->
  let is ?(at = "/assets") name expected =
    let files = Static.load_exn ~at dir in
    check string name expected (Static.url files name);
    shows "leads to the file" css (ask files expected)
  in
  is "app.css" "/assets/app.7c98040a.css";
  is "css/site.min.css" "/assets/css/site.min.7c98040a.css";
  is "LICENSE" "/assets/LICENSE.7c98040a";
  is "한글 이름.png" "/assets/%ED%95%9C%EA%B8%80%20%EC%9D%B4%EB%A6%84.7c98040a.png";
  is "a'b" "/assets/a%27b.7c98040a";
  is "a\tb.css" "/assets/a%09b.7c98040a.css";
  is ~at:"/assets/" "app.css" "/assets/app.7c98040a.css";
  is ~at:"/" "app.css" "/app.7c98040a.css";
  is ~at:"/a%20b/c" "app.css" "/a%20b/c/app.7c98040a.css"

let test_url_of_nothing () =
  with_files [ "css/app.css", css ] @@ fun dir ->
  both dir @@ fun kind files ->
  List.iter
    (fun name -> refuses (kind ^ ": " ^ name) (fun () -> Static.url files name))
    [ "app.css"; "/css/app.css"; "css"; "css/"; ""; "css/missing.css"; "css/../css/app.css" ]

let test_all_urls () =
  with_files [ "b.css", css; "a b/c.js", css; ".env", "secret" ] @@ fun dir ->
  let urls files = check (list (pair string string)) "sorted by name" files in
  urls
    [ "a b/c.js", "/assets/a%20b/c.7c98040a.js"; "b.css", "/assets/b.7c98040a.css" ]
    (Static.urls (Static.load_exn ~at:"/assets" dir));
  urls [] (Static.urls (Static.live ~at:"/assets" dir))

let test_version () =
  let version files = with_files files (fun dir -> Static.version (Static.load_exn ~at:"/" dir)) in
  let files = [ "a.css", css; "b.css", css ] in
  check string "the same files" (version files) (version files);
  let differs what others =
    check bool what false (String.equal (version files) (version others))
  in
  differs "another content" [ "a.css", css; "b.css", "body{color:red}" ];
  differs "another name" [ "a.css", css; "c.css", css ];
  differs "one more" [ "a.css", css; "b.css", css; "c.css", css ];
  differs "one less" [ "a.css", css ]

let test_at () =
  with_files [] @@ fun dir ->
  List.iter
    (fun at -> refuses at (fun () -> ignore (Static.live ~at dir); at))
    [ ""; "assets"; "//"; "/a//b"; "/a?b"; "/../a"; "http://host/a" ]

(* -- What a client gets -------------------------------------------------------------- *)

let test_with_and_without_hash () =
  with_files [ "app.css", css ] @@ fun dir ->
  let files = Static.load_exn ~at:"/assets" dir in
  let gets policy target =
    let response = ask files target in
    shows target css response;
    check field_list target
      [
        "accept-ranges", "bytes";
        "cache-control", policy;
        "content-type", "text/css; charset=utf-8";
        "etag", Etag.to_string (Etag.generate css);
        "x-content-type-options", "nosniff";
      ]
      (fields response)
  in
  gets "public, max-age=31536000, immutable" "/assets/app.7c98040a.css";
  gets "no-cache" "/assets/app.css"

(* A cache for all people gives a public file to everybody who has its URL, and does not ask the
   server for a year (RFC 9111, 3.5). *)
let test_for_one_user () =
  with_files [ "report.pdf", "secret"; "logo.png", "a" ] @@ fun dir ->
  let cache name =
    if name = "logo.png" then Cache_control.public ~s_maxage:600 60 else Cache_control.no_cache
  in
  let papers = Static.load_exn ~for_one_user:true ~cache ~at:"/members" dir in
  let only_members next req =
    if Kirin.header "authorization" req = Some "Bearer member" then next req
    else Kirin.empty `Unauthorized
  in
  let app =
    Kirin.router
      (Kirin.scope "/members" [ only_members ]
         [ Kirin.get "/*" (Static.middleware papers (fun _ -> Kirin.not_found ())) ])
  in
  let ask ?(headers = [ "Authorization", "Bearer member" ]) target =
    app (Kirin.Request.make ~headers `GET target)
  in
  let is target policy content =
    shows target content (ask target);
    check (option string) target (Some policy) (header "cache-control" (ask target));
    check int (target ^ " for others") 401 (status (ask ~headers:[] target))
  in
  is (Static.url papers "report.pdf") "private, max-age=31536000, immutable" "secret";
  is "/members/report.pdf" "private, no-cache" "secret";
  is "/members/logo.png" "private, max-age=60" "a"

(* What a build tool makes that puts hashes into names itself, and what [Static.load] says about
   it. The page has no hash in its name, so browsers have to ask for it. *)
let test_hashes_of_a_build_tool () =
  with_files [ "index.html", "page"; "assets/app-4f1c.js", "script" ] @@ fun dir ->
  let cache name =
    if String.starts_with ~prefix:"assets/" name then Cache_control.immutable
    else Cache_control.no_cache
  in
  let files = Static.load_exn ~cache ~at:"/" dir in
  let policy target = header "cache-control" (ask files target) in
  check (option string) "the page" (Some "no-cache") (policy "/");
  check (option string) "a script" (Some "public, max-age=31536000, immutable")
    (policy "/assets/app-4f1c.js")

let test_cache_and_types () =
  with_files [ "a.woff2", "a"; "b.glb", "b" ] @@ fun dir ->
  let cache name =
    if Filename.extension name = ".woff2" then Cache_control.public 60 else Cache_control.no_cache
  in
  let types = Kirin.Media_type.(add ~ext:".glb" "model/gltf-binary" default) in
  let test kind files =
    let gets target policy content_type =
      let response = ask files target in
      check (option string) kind (Some policy) (header "cache-control" response);
      check (option string) kind (Some content_type) (header "content-type" response)
    in
    gets "/a.woff2" "public, max-age=60" "font/woff2";
    gets "/b.glb" "no-cache" "model/gltf-binary"
  in
  test "load" (Static.load_exn ~cache ~types ~at:"/" dir);
  test "live" (Static.live ~cache ~types ~at:"/" dir)

let test_conditions_and_parts () =
  with_files [ "app.css", css ] @@ fun dir ->
  both dir @@ fun kind files ->
  let ask headers = ask ~headers files "/assets/app.css" in
  let tag = Option.get (header "etag" (ask [])) in
  let same = ask [ "If-None-Match", tag ] in
  check (pair int string) (kind ^ ": the same") (304, "") (status same, body same);
  check field_list (kind ^ ": what a 304 says")
    [
      "accept-ranges", "bytes"; "cache-control", "no-cache"; "etag", tag;
      "x-content-type-options", "nosniff";
    ]
    (fields same);
  let part = ask [ "Range", "bytes=1-3"; "If-Range", tag ] in
  check (pair int string) (kind ^ ": a part") (206, "ody") (status part, body part);
  check (option string) (kind ^ ": which one") (Some "bytes 1-3/6") (header "content-range" part);
  check int (kind ^ ": outside") 416 (status (ask [ "Range", "bytes=6-" ]))

let test_methods () =
  with_files [ "app.css", css ] @@ fun dir ->
  both dir @@ fun kind files ->
  let ask meth = ask ~meth files "/assets/app.css" in
  check int (kind ^ ": HEAD") 200 (status (ask `HEAD));
  List.iter (fun meth -> goes_on kind (ask meth)) [ `POST; `PUT; `DELETE; `OPTIONS ]

(* -- gzip ------------------------------------------------------------------------------- *)

let script = String.concat "" (List.init 500 (Printf.sprintf "let a%d = 1;\n"))
let with_gzip = [ "Accept-Encoding", "gzip" ]

let test_two_forms () =
  with_files [ "app.js", script ] @@ fun dir ->
  let files = Static.load_exn ~at:"/" dir in
  let ask headers = ask ~headers files "/app.js" in
  let plain = ask [] and compressed = ask with_gzip in
  shows "without gzip" script plain;
  check (option string) "no coding" None (header "content-encoding" plain);
  check (option string) "coding" (Some "gzip") (header "content-encoding" compressed);
  check string "with gzip" script (Test_responses.gunzip (body compressed));
  let what_is name response = Option.get (header name response) in
  check string "type" (what_is "content-type" plain) (what_is "content-type" compressed);
  check string "for caches" "Accept-Encoding" (what_is "vary" plain);
  check string "for caches as well" "Accept-Encoding" (what_is "vary" compressed);
  let plain_tag = what_is "etag" plain and compressed_tag = what_is "etag" compressed in
  check bool "two tags" false (String.equal plain_tag compressed_tag);
  let ask_again tag headers = status (ask (("If-None-Match", tag) :: headers)) in
  check int "the plain one is good" 304 (ask_again plain_tag []);
  check int "the compressed one is good" 304 (ask_again compressed_tag with_gzip);
  check int "but not for a client without gzip" 200 (ask_again compressed_tag []);
  let part = ask (("Range", "bytes=0-9") :: with_gzip) in
  check string "a part of the compressed one" (String.sub (body compressed) 0 10) (body part);
  check (option string) "says so" (Some "gzip") (header "content-encoding" part)

(* Compressed once, and sent to everybody from the same place in memory. *)
let test_shared_bodies () =
  with_files [ "app.js", script ] @@ fun dir ->
  let files = Static.load_exn ~at:"/" dir in
  let same headers =
    match
      Response.body (ask ~headers files "/app.js"), Response.body (ask ~headers files "/app.js")
    with
    | String a, String b -> a == b
    | _, _ -> false
  in
  check bool "plain" true (same []);
  check bool "compressed" true (same with_gzip)

let test_one_form () =
  with_files [ "app.css", css; "logo.png", script ] @@ fun dir ->
  let files = Static.load_exn ~at:"/" dir in
  let plain target =
    let response = ask ~headers:with_gzip files target in
    check (option string) (target ^ ": coding") None (header "content-encoding" response);
    check (option string) (target ^ ": vary") None (header "vary" response)
  in
  plain "/app.css";
  plain "/logo.png"

let test_inside_compress () =
  with_files [ "app.js", script ] @@ fun dir ->
  both ~at:"/" dir @@ fun kind files ->
  let app = Kirin.compress (Kirin.static files not_a_file) in
  let ask headers = app (Kirin.Request.make ~headers `GET "/app.js") in
  let first = ask with_gzip in
  check string (kind ^ ": compressed once") script (Test_responses.gunzip (body first));
  let tag = Option.get (header "etag" first) in
  check int (kind ^ ": still good") 304 (status (ask (("If-None-Match", tag) :: with_gzip)))

(* -- Other codings --------------------------------------------------------------------------- *)

(* One of an application. What it writes says that it was this one, and of which text. *)
let in_zstd text = "zstd: " ^ Digest.to_hex (Digest.string text)
let zstd = Compress.coding "zstd" in_zstd
let from_a_browser = "gzip, deflate, br, zstd"

let ask_for ?(tags = []) files target codings =
  let conditions = List.map (fun tag -> "If-None-Match", tag) tags in
  ask ~headers:(("Accept-Encoding", codings) :: conditions) files target

let coding_of response = header "content-encoding" response

let test_codings_of_an_application () =
  with_files [ "app.js", script; "logo.png", script ] @@ fun dir ->
  let files = Static.load_exn ~codings:[ zstd; Compress.gzip ] ~at:"/" dir in
  let gets codings expected =
    let response = ask_for files "/app.js" codings in
    let is name value = check (option string) (codings ^ ": " ^ name) value (header name response) in
    is "content-encoding" expected;
    is "vary" (Some "Accept-Encoding");
    is "cache-control" (Some "no-cache");
    is "content-type" (Some "text/javascript; charset=utf-8");
    is "etag" (Some (Etag.to_string (Etag.generate (body response))));
    body response
  in
  check string "the first one" (in_zstd script) (gets from_a_browser (Some "zstd"));
  check string "a better one" script (Test_responses.gunzip (gets "zstd;q=0.5, gzip" (Some "gzip")));
  check string "none of them" script (gets "br" None);
  let picture = ask_for files "/logo.png" from_a_browser in
  check (list (option string)) "a picture" [ None; None ] [ coding_of picture; header "vary" picture ]

(* It has the file from a release without the first coding, or it is a cache that asks for several
   clients. *)
let test_client_with_another_form () =
  with_files [ "app.js", script ] @@ fun dir ->
  let files = Static.load_exn ~codings:[ zstd; Compress.gzip ] ~at:"/" dir in
  let tag codings = Option.get (header "etag" (ask_for files "/app.js" codings)) in
  let in_zstd = tag "zstd" and in_gzip = tag "gzip" and plain = tag "" in
  let is what expected ~tags codings =
    let response = ask_for ~tags files "/app.js" codings in
    check (pair int string) what expected (status response, Option.get (header "etag" response))
  in
  is "the best one" (304, in_zstd) ~tags:[ in_zstd ] from_a_browser;
  is "another one" (304, in_gzip) ~tags:[ in_gzip ] from_a_browser;
  is "the plain one" (304, plain) ~tags:[ plain ] from_a_browser;
  is "several" (304, in_zstd) ~tags:[ plain; in_gzip; in_zstd ] from_a_browser;
  is "one that it does not take now" (200, in_gzip) ~tags:[ in_zstd ] "gzip";
  is "an old one" (200, in_zstd) ~tags:[ {|"old"|} ] from_a_browser

let test_codings_at_the_start () =
  with_files [ "app.js", script; "app copy.js", script ] @@ fun dir ->
  let load codings = Static.load_exn ~codings ~at:"/" dir in
  let calls = ref 0 in
  let counting = Compress.coding "zstd" (fun text -> incr calls; in_zstd text) in
  let longer = Compress.coding "br" (fun text -> text ^ ".") in
  let files = load [ longer; counting ] in
  check int "one text, one call" 1 !calls;
  List.iter
    (fun target ->
      check (option string) target (Some "zstd") (coding_of (ask_for files target from_a_browser)))
    [ "/app.js"; "/app%20copy.js" ];
  let files = load [] in
  let response = ask_for files "/app.js" from_a_browser in
  shows "without any" script response;
  check (list (option string)) "one form" [ None; None ] [ coding_of response; header "vary" response ];
  let failing = Compress.coding "zstd" (fun _ -> failwith "no memory") in
  check_raises "a function that fails" (Failure "no memory") (fun () ->
    ignore (load [ failing ] : Static.t));
  refuses "a name twice" (fun () -> ignore (load [ Compress.gzip; zstd; zstd ] : Static.t); "loaded")

(* -- Memory ------------------------------------------------------------------------------- *)

(* The files, and what the log says about them. *)
let load_and_log ?codings ~memory dir =
  let files = ref None in
  let log =
    Logged.by (fun () -> files := Some (Static.load_exn ?codings ~memory ~at:"/" dir))
  in
  Option.get !files, log

let says log words =
  match log with
  | [ line ] ->
    List.iter
      (fun word -> check bool (word ^ " in " ^ line) true (Test_responses.contains line word))
      words
  | lines -> failf "%d lines in the log" (List.length lines)

let is_in_memory response =
  match Response.body response with
  | String _ -> true
  | Stream _ | Upgrade _ | Problem _ -> false

let test_memory () =
  let a = String.make 400 'a' and b = String.make 100 'b' in
  with_files [ "a.bin", a; "b.bin", b ] @@ fun dir ->
  let test memory ~a:a_in_memory ~b:b_in_memory =
    let files = Static.load_exn ~memory ~at:"/" dir in
    let what name = Printf.sprintf "%s with %d bytes" name memory in
    let is name content in_memory =
      let response = ask files (Static.url files name) in
      check bool (what name) in_memory (is_in_memory response);
      shows (what name) content response;
      check (option string) (what name)
        (Some (Etag.to_string (Etag.generate content)))
        (header "etag" response)
    in
    is "a.bin" a a_in_memory;
    is "b.bin" b b_in_memory
  in
  test 500 ~a:true ~b:true;
  (* The small one comes first. *)
  test 499 ~a:false ~b:true;
  test 100 ~a:false ~b:true;
  test 99 ~a:false ~b:false

(* Most clients take gzip, so this form comes first. *)
let test_memory_for_gzip () =
  with_files [ "app.js", script ] @@ fun dir ->
  let plain = String.length script in
  let compressed = String.length (Compress.(encode gzip) script) in
  let test memory ~gzip ~plain:plain_in_memory =
    let files = Static.load_exn ~memory ~at:"/" dir in
    let what = Printf.sprintf "%d bytes" memory in
    let as_it_is = ask files "/app.js" in
    shows what script as_it_is;
    check bool (what ^ ": the plain one") plain_in_memory (is_in_memory as_it_is);
    check (option string) (what ^ ": gzip")
      (if gzip then Some "gzip" else None)
      (header "content-encoding" (ask ~headers:with_gzip files "/app.js"))
  in
  test (plain + compressed) ~gzip:true ~plain:true;
  test (plain + compressed - 1) ~gzip:true ~plain:false;
  test plain ~gzip:true ~plain:false;
  test (plain - 1) ~gzip:false ~plain:false

(* Most clients take the first coding. So the large text in this one comes before the small one in
   the next. *)
let test_memory_for_several_codings () =
  let large = String.concat "" [ script; script; script ] in
  with_files [ "small.js", script; "large.js", large ] @@ fun dir ->
  let memory = String.length (in_zstd script) + String.length large in
  let files, log = load_and_log ~codings:[ zstd; Compress.gzip ] ~memory dir in
  let is target codings expected =
    check (option string) (target ^ " for " ^ codings) expected
      (coding_of (ask_for files target codings))
  in
  is "/small.js" from_a_browser (Some "zstd");
  is "/small.js" "gzip" (Some "gzip");
  is "/large.js" from_a_browser (Some "zstd");
  is "/large.js" "gzip" None;
  shows "from the disk" large (ask_for files "/large.js" "gzip");
  says log [ {|"WARN"|}; "1 of the 2 files"; "large.js"; "without gzip." ];
  let _, log = load_and_log ~codings:[ zstd; Compress.gzip ] ~memory:0 dir in
  says log [ {|"WARN"|}; "small.js"; "without zstd, gzip." ];
  let _, log = load_and_log ~codings:[] ~memory:0 dir in
  says log [ {|"INFO"|}; "2 of the 2 files" ]

(* A picture from the disk is sent as fast as one from the memory. A script without gzip is
   several times as long. *)
let test_memory_for_many_pictures () =
  let picture = String.make 1000 'a' in
  let pictures = List.init 10 (fun i -> Printf.sprintf "%d.png" i, picture) in
  with_files (("app.js", script) :: ("app copy.js", script) :: pictures) @@ fun dir ->
  let coding files target = coding_of (ask ~headers:with_gzip files target) in
  (* Both scripts are the same, so they need one gzip form. *)
  let compressed = String.length (Compress.(encode gzip) script) in
  let test ~scripts =
    let files, log = load_and_log ~memory:((scripts + 1) * String.length script) dir in
    check (option string) "the script" (Some "gzip") (coding files "/app.js");
    check (option string) "the other one" (Some "gzip") (coding files "/app%20copy.js");
    let count targets =
      List.length (List.filter (fun target -> is_in_memory (ask files target)) targets)
    in
    check int "scripts as they are" scripts (count [ "/app.js"; "/app%20copy.js" ]);
    let room = String.length script - compressed in
    let in_memory = count (List.map (fun (name, _) -> "/" ^ name) pictures) in
    check int "pictures" (room / String.length picture) in_memory;
    says log [ {|"INFO"|}; Printf.sprintf "%d of the 12 files" (12 - scripts - in_memory) ]
  in
  test ~scripts:0;
  test ~scripts:1;
  let files, log = load_and_log ~memory:(String.length script - 1) dir in
  check (option string) "no room to compress it" None (coding files "/app.js");
  says log [ {|"WARN"|}; "app copy.js"; "without gzip" ];
  let _, log = load_and_log ~memory:1_000_000 dir in
  check int "room for all" 0 (List.length log)

(* A file that is not in the memory, and the function that asks for it. *)
let with_a_file_on_disk content f =
  with_files [ "a.bin", content ] @@ fun dir ->
  let path = Filename.concat dir "a.bin" in
  Unix.utimes path old_time old_time;
  let files = Static.load_exn ~memory:0 ~at:"/" dir in
  f path (fun () -> ask files (Static.url files "a.bin"))

let test_changed_on_disk () =
  let changes what change =
    with_a_file_on_disk "old" @@ fun path ask ->
    shows (what ^ ": before") "old" (ask ());
    change path;
    check string (what ^ ": nothing of it is sent") "" (Stream_body.sent_before_failure (ask ()))
  in
  changes "longer" (fun path ->
    write path "longer";
    Unix.utimes path old_time old_time);
  changes "of another time" (fun path -> write path "new");
  changes "another file" (fun path ->
    replace path "new";
    Unix.utimes path old_time old_time);
  changes "gone" Unix.unlink;
  (* To open a pipe can mean to wait until somebody opens the other end. *)
  ignore (Unix.alarm 60 : int);
  changes "a pipe" (fun path -> Unix.unlink path; Unix.mkfifo path 0o600);
  ignore (Unix.alarm 0 : int)

(* Somebody copies the next release into the directory of this one. What is mixed of both would
   stay in browsers for a year. *)
let test_written_over_while_sending () =
  let length = 200_000 in
  with_a_file_on_disk (String.make length 'a') @@ fun path ask ->
  let write_over _ = write path (String.make length 'b') in
  let sent = Stream_body.sent_before_failure ~send:write_over (ask ()) in
  check int "what was read before" 65_536 (String.length sent);
  check bool "all of it old" true (String.for_all (Char.equal 'a') sent)

(* -- Which files are shown ------------------------------------------------------------------ *)

let test_hidden () =
  with_files
    [
      ".env", "secret"; ".git/config", "secret"; "img/.DS_Store", "secret";
      ".well-known/security.txt", "contact"; ".well-known/.env", "secret";
    ]
  @@ fun dir ->
  let is_hidden kind files name =
    goes_on (kind ^ ": " ^ name) (ask files ("/assets/" ^ name));
    refuses (kind ^ ": " ^ name) (fun () -> Static.url files name)
  in
  let secrets = [ ".env"; ".git/config"; "img/.DS_Store"; ".well-known/.env" ] in
  both dir (fun kind files ->
    List.iter (is_hidden kind files) (".well-known/security.txt" :: secrets));
  both ~hidden:[ ".well-known" ] dir (fun kind files ->
    shows (kind ^ ": asked for") "contact" (ask files "/assets/.well-known/security.txt");
    List.iter (is_hidden kind files) secrets)

(* A path can look harmless and still lead out of the directory, through a link in
   the file system. No look at the text of the path finds that. These tests must
   not be deleted in a "tidy up" pass. *)
let test_links () =
  with_files [ "secret.txt", "PASSWORD"; "private/key", "PASSWORD" ] @@ fun outside ->
  with_files [ "real.txt", "ok"; "sub/page.txt", "ok" ] @@ fun dir ->
  let link name target = Unix.symlink target (Filename.concat dir name) in
  link "alias.txt" "real.txt";
  link "sub/up.txt" "../real.txt";
  link "folder" "sub";
  link "innocent.txt" (Filename.concat outside "secret.txt");
  link "innocent" (Filename.concat outside "private");
  link "dangling.txt" "missing.txt";
  link "itself" "itself";
  (* A directory next to this one whose name starts with the same letters. *)
  let neighbour = dir ^ "-private" in
  write (Filename.concat neighbour "key") "PASSWORD";
  Fun.protect ~finally:(fun () -> remove neighbour) @@ fun () ->
  link "neighbour" (Filename.concat neighbour "key");
  both dir @@ fun kind files ->
  let ask name = ask files ("/assets/" ^ name) in
  let is_shown name = shows (kind ^ ": " ^ name) "ok" (ask name) in
  let is_not_shown name = goes_on (kind ^ ": " ^ name) (ask name) in
  List.iter is_shown
    [ "real.txt"; "alias.txt"; "sub/page.txt"; "sub/up.txt"; "folder/page.txt" ];
  List.iter is_not_shown
    [
      "missing.txt"; "innocent.txt"; "innocent/key"; "neighbour"; "dangling.txt"; "itself";
      "real.txt/below"; String.make 300 'a';
    ]

let test_link_to_the_directory_above () =
  with_files [ "sub/page.txt", "ok" ] @@ fun dir ->
  Unix.symlink ".." (Filename.concat dir "sub/up");
  let files = Static.load_exn ~at:"/" dir in
  shows "the list has an end" "ok" (ask files "/sub/page.txt")

let test_link_as_directory () =
  with_files [ "releases/1/app.css", css ] @@ fun dir ->
  Unix.symlink "releases/1" (Filename.concat dir "current");
  both (Filename.concat dir "current") @@ fun kind files ->
  shows kind css (ask files "/assets/app.css")

(* Linux lets a file have such a name, and the server refuses every URL for it. *)
let test_not_utf_8 () =
  let name = "\xff.css" in
  with_files [] @@ fun dir ->
  match write (Filename.concat dir name) css with
  | exception Sys_error _ -> ()
  | () -> both dir (fun kind files -> refuses kind (fun () -> Static.url files name))

let test_other_kinds () =
  with_files [ "app.css", css ] @@ fun dir ->
  Unix.mkfifo (Filename.concat dir "pipe") 0o600;
  both dir @@ fun kind files ->
  goes_on (kind ^ ": a pipe") (ask files "/assets/pipe")

(* -- Paths ------------------------------------------------------------------------------------ *)

let site =
  [ "index.html", "home"; "docs/index.html", "docs"; "a b/index.html", "a b"; "img/a.png", "a" ]

let leads_to what expected response =
  check (pair int (option string)) what (307, Some expected) (status response, header "location" response)

let test_paths () =
  with_files site @@ fun dir ->
  both dir @@ fun kind files ->
  let ask path = ask files path in
  let shows path expected = shows (kind ^ ": " ^ path) expected (ask path) in
  let leads_to path expected = leads_to (kind ^ ": " ^ path) expected (ask path) in
  let goes_on path = goes_on (kind ^ ": " ^ path) (ask path) in
  shows "/assets/" "home";
  shows "/assets/index.html" "home";
  shows "/assets/docs/" "docs";
  shows "/assets/%64ocs/index%2Ehtml" "docs";
  shows "/assets/a%20b/" "a b";
  leads_to "/assets" "/assets/";
  leads_to "/assets/docs" "/assets/docs/";
  leads_to "/assets/docs?a=1&b=%20" "/assets/docs/?a=1&b=%20";
  leads_to "/assets/a%20b" "/assets/a%20b/";
  List.iter goes_on
    [
      "/"; "/asset"; "/assetsindex.html"; "/other/index.html"; "/assets/img"; "/assets/img/";
      "/assets//index.html"; "/assets/docs//"; "/assets/docs%2Findex.html"; "/assets/index.html/";
    ]

let test_paths_at_the_root () =
  with_files site @@ fun dir ->
  both ~at:"/" dir @@ fun kind files ->
  shows (kind ^ ": home") "home" (ask files "/");
  shows (kind ^ ": a file") "a" (ask files "/img/a.png");
  leads_to (kind ^ ": a directory") "/docs/" (ask files "/docs");
  goes_on (kind ^ ": another host") (ask files "//docs");
  goes_on (kind ^ ": the rest") (ask files "/api/users")

(* -- Old versions -------------------------------------------------------------------------------- *)

let test_unknown_version () =
  with_files [ "app.css", css ] @@ fun dir ->
  both dir @@ fun kind files ->
  let policy ?next name = header "cache-control" (ask ?next files ("/assets/" ^ name)) in
  let is what expected actual = check (option string) (kind ^ ": " ^ what) expected actual in
  is "another version" (Some "no-store") (policy "app.00000000.css");
  is "without an ending" (Some "no-store") (policy "LICENSE.00000000");
  is "seven digits" None (policy "app.0000000.css");
  is "not digits" None (policy "app.0000000g.css");
  is "only digits" None (policy "00000000.css");
  is "another name" None (policy "missing.css");
  goes_on kind (ask files "/assets/app.00000000.css");
  let kept _ = Kirin.not_found () |> Cache_control.(set (public 5)) in
  is "a policy of the application" (Some "public, max-age=5") (policy ~next:kept "app.00000000.css");
  let page _ = Kirin.html "page" in
  is "a page of the application" (Some "no-store") (policy ~next:page "app.00000000.css");
  is "a page with another name" None (policy ~next:page "about");
  (* The answer of the application to an exception. *)
  let on_exception _ _ _ = not_a_file () in
  let fails = Kirin.router ~on_exception [ Kirin.get "/*" (fun _ -> raise Not_found) ] in
  let response =
    Kirin.Server.answer (Kirin.static files fails)
      (Kirin.Request.make `GET "/assets/app.00000000.css")
  in
  goes_on kind response;
  is "an exception" (Some "no-store") (header "cache-control" response)

let test_file_of_the_last_release () =
  with_files [ "app.css", css; "app.15c42ab7.css", "body{color:red}" ] @@ fun dir ->
  let files = Static.load_exn ~at:"/" dir in
  shows "for old pages" "body{color:red}" (ask files "/app.15c42ab7.css");
  check string "for new pages" "/app.7c98040a.css" (Static.url files "app.css")

(* The page is the same in both releases. But what a client has of the first one names a style
   sheet that the second one does not have. *)
let test_page_of_the_next_release () =
  let release content f =
    with_files [ "app.css", content ] (fun dir -> f (Static.load_exn ~at:"/assets" dir))
  in
  let page files headers =
    Kirin.Conditional.respond
      (Kirin.Request.make ~headers `GET "/")
      ~etag:(Etag.weak [ "revision 3"; Static.version files ])
      (fun () -> Kirin.html (Static.url files "app.css"))
  in
  release css @@ fun first ->
  release "body{color:red}" @@ fun second ->
  let tag = Option.get (header "etag" (page first [])) in
  check int "the same release" 304 (status (page first [ "If-None-Match", tag ]));
  shows "the next one" "/assets/app.15c42ab7.css" (page second [ "If-None-Match", tag ])

let test_name_with_wrong_hash () =
  with_files [ "app.css", css; "app.7c98040a.css", "another content" ] @@ fun dir ->
  let files = Static.load_exn ~at:"/" dir in
  shows "the hash is right" css (ask files (Static.url files "app.css"))

(* -- A page for all paths ---------------------------------------------------------------------------- *)

let home = "<!doctype html>" ^ String.concat "" (List.init 50 (fun _ -> "<p>home</p>"))
let dist = [ "index.html", home; "assets/app.js", script; "LICENSE", "free" ]

(* What browsers send when somebody opens a page, for a script, and for a picture. *)
let to_open = [ "Accept", "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8" ]
let for_a_script = [ "Accept", "*/*" ]
let for_a_picture = [ "Accept", "image/avif,image/webp,image/png,image/svg+xml,image/*;q=0.8,*/*;q=0.5" ]

let with_page files =
  let app =
    Kirin.static files
    @@ Kirin.router
         [
           Kirin.get "/api/users" (fun _ -> Kirin.text "users");
           Kirin.get "/*" (Static.page files "index.html");
         ]
  in
  fun ?(headers = []) target -> app (Kirin.Request.make ~headers `GET target)

let policy response = header "cache-control" response

let test_page () =
  with_files dist @@ fun dir ->
  both ~at:"/" dir @@ fun kind files ->
  let ask = with_page files in
  let is_home path =
    let what = kind ^ ": " ^ path in
    let response = ask path in
    shows what home response;
    check (option string) what (Some "text/html; charset=utf-8") (header "content-type" response);
    check (option string) what (Some "no-cache") (policy response);
    let tag = Option.get (header "etag" response) in
    check int (what ^ ": the same") 304 (status (ask ~headers:[ "If-None-Match", tag ] path))
  in
  List.iter is_home
    [ "/"; "/index.html"; "/users"; "/users/7/"; "/about.html"; "/users/jane.doe"; "/v1.2" ];
  shows (kind ^ ": the application") "users" (ask "/api/users");
  shows (kind ^ ": a file") script (ask "/assets/app.js")

let test_page_with_gzip () =
  with_files dist @@ fun dir ->
  let ask = with_page (Static.load_exn ~at:"/" dir) in
  let response = ask ~headers:with_gzip "/users/7" in
  check (option string) "coding" (Some "gzip") (header "content-encoding" response);
  check string "the page" home (Test_responses.gunzip (body response))

(* The page is behind the router, so both middlewares see it. *)
let test_page_inside_compress () =
  with_files dist @@ fun dir ->
  let files = Static.load_exn ~at:"/" dir in
  let app =
    Kirin.static files @@ Kirin.compress @@ Kirin.etag
    @@ Kirin.router [ Kirin.get "/*" (Static.page files "index.html") ]
  in
  let ask headers = app (Kirin.Request.make ~headers:(headers @ with_gzip) `GET "/users/7") in
  let first = ask [] in
  check string "compressed once" home (Test_responses.gunzip (body first));
  let tag = Option.get (header "etag" first) in
  check int "still good" 304 (status (ask [ "If-None-Match", tag ]))

(* An old page asks for a script that the new release does not have. *)
let test_no_page_for_a_file () =
  with_files dist @@ fun dir ->
  both ~at:"/" dir @@ fun kind files ->
  let ask = with_page files in
  let is_missing headers path =
    let response = ask ~headers path in
    check (pair int (option string)) (kind ^ ": " ^ path) (404, Some "no-store")
      (status response, policy response)
  in
  List.iter (is_missing [])
    [ "/assets/app.OLD.js"; "/logo.PNG"; "/data.json"; "/LICENSE.00000000"; "/a.00000000.xyz" ];
  is_missing for_a_script "/assets/app.OLD.js";
  is_missing for_a_picture "/logo.png";
  is_missing [ "Accept", "text/html;q=0" ] "/report.pdf";
  (* A page of the application about a document, which somebody opens. *)
  let response = ask ~headers:to_open "/files/report.pdf" in
  shows (kind ^ ": opened") home response;
  check (option string) (kind ^ ": for nobody else") (Some "no-store") (policy response)

let test_page_that_is_not_there () =
  with_files dist @@ fun dir ->
  both ~at:"/" dir (fun kind files ->
    refuses kind (fun () ->
      ignore (Static.page files "home.html" : Kirin.Request.t -> Response.t);
      "a handler"));
  let page = Static.page (Static.live ~at:"/" dir) "index.html" in
  Unix.unlink (Filename.concat dir "index.html");
  let response = page (Kirin.Request.make `GET "/users") in
  check (pair int (option string)) "gone since then" (404, Some "no-store")
    (status response, policy response)

(* -- Mistakes that the start shows ----------------------------------------------------------------- *)

let test_load_errors () =
  with_files [ "app.css", css ] @@ fun dir ->
  let fails what path reason =
    match Static.load ~at:"/" path with
    | Ok (_ : Static.t) -> failf "%s: loaded" what
    | Error error ->
      check string what (path ^ ": " ^ reason) (Static.error_to_string error);
      check_raises what (Failure ("Static.load: " ^ path ^ ": " ^ reason)) (fun () ->
        ignore (Static.load_exn ~at:"/" path))
  in
  fails "no directory" (Filename.concat dir "missing") "No such file or directory";
  fails "a file" (Unix.realpath (Filename.concat dir "app.css")) "Not a directory"

let test_unreadable_file () =
  with_files [ "app.css", css ] @@ fun dir ->
  let path = Filename.concat dir "app.css" in
  Unix.chmod path 0o000;
  if not is_root then begin
    (match ask (Static.live ~at:"/" dir) "/app.css" with
     | response -> failf "answered with a %d" (status response)
     | exception _ -> ());
    match Static.load ~at:"/" dir with
    | Ok (_ : Static.t) -> fail "loaded"
    | Error { path = at; reason } ->
      check string "which one" (Unix.realpath path) at;
      check string "why" "Permission denied" reason
  end

(* -- Files that change -------------------------------------------------------------------------------- *)

let test_live () =
  with_files [] @@ fun parent ->
  let dir = Filename.concat parent "public" in
  let path = Filename.concat dir "app.css" in
  let files = Static.live ~at:"/assets" dir in
  let ask () = ask ~headers:with_gzip files "/assets/app.css" in
  let tag () = Option.get (header "etag" (ask ())) in
  goes_on "no directory yet" (ask ());
  refuses "no file yet" (fun () -> Static.url files "app.css");
  let make content =
    replace path content;
    Unix.utimes path old_time old_time
  in
  make script;
  shows "a new file" script (ask ());
  check string "its URL" "/assets/app.css" (Static.url files "app.css");
  check (option string) "asked for each time" (Some "no-cache") (header "cache-control" (ask ()));
  check (option string) "as it is" None (header "content-encoding" (ask ()));
  let first = tag () in
  check string "the same file" first (tag ());
  (* As long as before, and with the same time, which some build tools set. *)
  make (String.uppercase_ascii script);
  shows "another content" (String.uppercase_ascii script) (ask ());
  check bool "another tag" false (String.equal first (tag ()));
  Unix.unlink path;
  goes_on "gone" (ask ())

(* -- In a server ---------------------------------------------------------------------------------------- *)

module T = Test_socket

let test_connection () =
  let large = String.init 200_000 (fun i -> Char.chr (i * 7 mod 256)) in
  with_files [ "app.js", script; "large.bin", large ] @@ fun dir ->
  let files = Static.load_exn ~memory:100_000 ~at:"/" dir in
  let ask ?(headers = "") target = Printf.sprintf "GET %s HTTP/1.1\r\nHost: t\r\n%s\r\n" target headers in
  let answers =
    T.responses
      (T.exchange
         (Kirin.static files not_a_file)
         (String.concat ""
            [
              ask "/app.js"; ask "/large.bin"; ask ~headers:"Range: bytes=70000-199998\r\n" "/large.bin";
              ask ~headers:"If-None-Match: *\r\n" "/large.bin"; ask ~headers:"Connection: close\r\n" "/";
            ]))
  in
  let short text = String.length text, Digest.to_hex (Digest.string text) in
  check
    (list (pair int (pair int string)))
    "from memory and from the disk"
    [
      200, short script; 200, short large; 206, short (String.sub large 70000 129999);
      304, short ""; 404, short "next";
    ]
    (List.map (fun r -> r.T.status, short (T.body r)) answers);
  check (option string) "the length is known" (Some "200000")
    (T.header "content-length" (List.nth answers 1))

let test_load_in_eio () =
  with_files [ "app.css", css ] @@ fun dir ->
  Eio_main.run @@ fun _ ->
  both dir (fun kind files -> shows kind css (ask files "/assets/app.css"))

let () =
  let case name test = test_case name `Quick test in
  run "Static files"
    [
      ( "URLs",
        [
          case "with the hash" test_url;
          case "of a file that is not there" test_url_of_nothing;
          case "all of them" test_all_urls;
          case "a version of all of them" test_version;
          case "where the files are" test_at;
        ] );
      ( "answers",
        [
          case "with and without a hash" test_with_and_without_hash;
          case "for one user" test_for_one_user;
          case "policy and types of the application" test_cache_and_types;
          case "hashes of a build tool" test_hashes_of_a_build_tool;
          case "conditions and parts" test_conditions_and_parts;
          case "methods" test_methods;
        ] );
      ( "gzip",
        [
          case "two forms" test_two_forms;
          case "made once" test_shared_bodies;
          case "one form" test_one_form;
          case "inside of compress" test_inside_compress;
        ] );
      ( "other codings",
        [
          case "of an application" test_codings_of_an_application;
          case "a client with another form" test_client_with_another_form;
          case "what the start does" test_codings_at_the_start;
        ] );
      ( "memory",
        [
          case "small files first" test_memory;
          case "gzip first" test_memory_for_gzip;
          case "the first coding first" test_memory_for_several_codings;
          case "many pictures" test_memory_for_many_pictures;
          case "a file that has changed" test_changed_on_disk;
          case "a file that is written over while it is sent" test_written_over_while_sending;
        ] );
      ( "shown or not",
        [
          case "names with a dot" test_hidden;
          case "links" test_links;
          case "a link to the directory above" test_link_to_the_directory_above;
          case "a link as the directory" test_link_as_directory;
          case "a name that is not UTF-8" test_not_utf_8;
          case "neither file nor directory" test_other_kinds;
        ] );
      ( "paths",
        [ case "below a directory" test_paths; case "at the root" test_paths_at_the_root ] );
      ( "releases",
        [
          case "a version that is not there" test_unknown_version;
          case "a file of the last release" test_file_of_the_last_release;
          case "a file that looks like a version" test_name_with_wrong_hash;
          case "a page of the next release" test_page_of_the_next_release;
        ] );
      ( "a page for all paths",
        [
          case "with its version and policy" test_page;
          case "with gzip" test_page_with_gzip;
          case "inside of compress and etag" test_page_inside_compress;
          case "not for a file" test_no_page_for_a_file;
          case "that is not there" test_page_that_is_not_there;
        ] );
      ( "mistakes",
        [ case "directories" test_load_errors; case "a file" test_unreadable_file ] );
      "live", [ case "files that come, change and go" test_live ];
      "server", [ case "over a connection" test_connection; case "loaded in Eio" test_load_in_eio ];
    ]
