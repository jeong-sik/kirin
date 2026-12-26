(** Static files: their URLs, which ones are shown, and what a client gets. *)

open Alcotest
open Temp_files
module Static = Kirin.Static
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
      ]
      (fields response)
  in
  gets "public, max-age=31536000, immutable" "/assets/app.7c98040a.css";
  gets "no-cache" "/assets/app.css"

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
    [ "accept-ranges", "bytes"; "cache-control", "no-cache"; "etag", tag ]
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
  let app = Kirin.compress (Kirin.static (Static.load_exn ~at:"/" dir) not_a_file) in
  let ask headers = app (Kirin.Request.make ~headers `GET "/app.js") in
  let first = ask with_gzip in
  check string "compressed once" script (Test_responses.gunzip (body first));
  let tag = Option.get (header "etag" first) in
  check int "still good" 304 (status (ask (("If-None-Match", tag) :: with_gzip)))

(* -- Memory ------------------------------------------------------------------------------- *)

let is_in_memory response =
  match Response.body response with
  | String _ -> true
  | Stream _ | Upgrade _ -> false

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

let test_memory_for_gzip () =
  with_files [ "app.js", script ] @@ fun dir ->
  let plain = String.length script and compressed = String.length (Kirin.Compress.gzip script) in
  let coding memory =
    let files = Static.load_exn ~memory ~at:"/" dir in
    let response = ask ~headers:with_gzip files "/app.js" in
    check bool "the plain one is in memory" (memory >= plain) (is_in_memory response);
    header "content-encoding" response
  in
  check (option string) "room for both" (Some "gzip") (coding (plain + compressed));
  check (option string) "room for one" None (coding (plain + compressed - 1));
  check (option string) "no room" None (coding (plain - 1))

let test_changed_on_disk () =
  let old_time = 1_000_000_000. in
  let changes what change =
    with_files [ "a.bin", "old" ] @@ fun dir ->
    let path = Filename.concat dir "a.bin" in
    Unix.utimes path old_time old_time;
    let files = Static.load_exn ~memory:0 ~at:"/" dir in
    let ask () = ask files (Static.url files "a.bin") in
    shows (what ^ ": before") "old" (ask ());
    change path;
    check string (what ^ ": nothing of it is sent") "" (sent_before_failure (ask ()))
  in
  changes "longer" (fun path ->
    write path "longer";
    Unix.utimes path old_time old_time);
  changes "of another time" (fun path -> write path "new");
  changes "another file" (fun path ->
    replace path "new";
    Unix.utimes path old_time old_time);
  changes "gone" Unix.unlink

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
  check (pair int (option string)) what (302, Some expected) (status response, header "location" response)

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
  is "a page of the application" None (policy ~next:(fun _ -> Kirin.text "a") "app.00000000.css")

let test_file_of_the_last_release () =
  with_files [ "app.css", css; "app.15c42ab7.css", "body{color:red}" ] @@ fun dir ->
  let files = Static.load_exn ~at:"/" dir in
  shows "for old pages" "body{color:red}" (ask files "/app.15c42ab7.css");
  check string "for new pages" "/app.7c98040a.css" (Static.url files "app.css")

let test_name_with_wrong_hash () =
  with_files [ "app.css", css; "app.7c98040a.css", "another content" ] @@ fun dir ->
  let files = Static.load_exn ~at:"/" dir in
  shows "the hash is right" css (ask files (Static.url files "app.css"))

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
    check string "a request for it fails" ""
      (sent_before_failure (ask (Static.live ~at:"/" dir) "/app.css"));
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
  let old_time = 1_000_000_000. in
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
          case "where the files are" test_at;
        ] );
      ( "answers",
        [
          case "with and without a hash" test_with_and_without_hash;
          case "policy and types of the application" test_cache_and_types;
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
      ( "memory",
        [
          case "small files first" test_memory;
          case "gzip counts" test_memory_for_gzip;
          case "a file that has changed" test_changed_on_disk;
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
        ] );
      ( "mistakes",
        [ case "directories" test_load_errors; case "a file" test_unreadable_file ] );
      "live", [ case "files that come, change and go" test_live ];
      "server", [ case "over a connection" test_connection; case "loaded in Eio" test_load_in_eio ];
    ]
