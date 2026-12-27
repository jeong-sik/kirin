(** One file as the answer of a handler, and names for downloads. *)

open Alcotest
open Temp_files
module Etag = Kirin.Etag
module Response = Kirin.Response

let header name response = Response.header name response
let status = Response.status_code
let body = Response.body_to_string
let ask ?content_type ?(meth = `GET) ?(headers = []) path =
  Kirin.file ?content_type path (Kirin.Request.make ~headers meth "/")

(* -- Files ----------------------------------------------------------------------- *)

let with_file content f =
  with_files [ "report.pdf", content ] (fun dir -> f (Filename.concat dir "report.pdf"))

let test_file () =
  with_file "0123456789" @@ fun path ->
  let response = ask path in
  check int "status" 200 (status response);
  check string "content" "0123456789" (body response);
  check (option string) "type" (Some "application/pdf") (header "content-type" response);
  check (option string) "parts" (Some "bytes") (header "accept-ranges" response);
  check (option string) "no guessing" (Some "nosniff") (header "x-content-type-options" response);
  check (option string) "no policy" None (header "cache-control" response)

let test_version () =
  with_file "0123456789" @@ fun path ->
  let tag = Option.get (header "etag" (ask path)) in
  check bool "a strong tag" true (match Etag.parse tag with Some (Strong _) -> true | _ -> false);
  check int "the same file" 304 (status (ask ~headers:[ "If-None-Match", tag ] path));
  let rest () = ask ~headers:[ "Range", "bytes=8-"; "If-Range", tag ] path in
  check (pair int string) "the rest of it" (206, "89") (status (rest ()), body (rest ()));
  replace path "abcdefghij";
  check int "another file" 200 (status (ask ~headers:[ "If-None-Match", tag ] path));
  check (pair int string) "all of the new one" (200, "abcdefghij")
    (status (rest ()), body (rest ()))

let test_head () =
  with_file "0123456789" @@ fun path ->
  let response = ask ~meth:`HEAD ~headers:[ "Range", "bytes=0-3" ] path in
  check (pair int (option string)) "as for GET" (200, Some "application/pdf")
    (status response, header "content-type" response)

let test_no_file () =
  with_file "a" @@ fun path ->
  let is_missing what path = check int what 404 (status (ask path)) in
  is_missing "nothing there" (path ^ ".missing");
  is_missing "a directory" (Filename.dirname path);
  is_missing "below a file" (path ^ "/below");
  is_missing "a name that is too long"
    (Filename.concat (Filename.dirname path) (String.make 300 'a'));
  is_missing "a name with a NUL" (path ^ "\000")

(* The file may be there, so a 404 would be wrong. *)
let test_forbidden_directory () =
  with_file "a" @@ fun path ->
  let dir = Filename.dirname path in
  Unix.chmod dir 0o000;
  Fun.protect ~finally:(fun () -> Unix.chmod dir 0o700) @@ fun () ->
  if not is_root then
    match ask path with
    | response -> failf "answered with a %d" (status response)
    | exception _ -> ()

let test_content_type () =
  with_file "a" @@ fun path ->
  check (option string) "of the program" (Some "text/plain; charset=utf-8")
    (header "content-type" (ask ~content_type:"text/plain; charset=utf-8" path));
  match Kirin.file ~content_type:"text/plain\r\nSet-Cookie: a=b" path with
  | (_ : Kirin.handler) -> fail "accepted a line break"
  | exception Invalid_argument _ -> ()

let append path content =
  Out_channel.with_open_gen [ Open_append ] 0o600 path (fun channel ->
    Out_channel.output_string channel content)

(* A log can grow while it is sent. The client gets as much as the headers say. *)
let test_growing_file () =
  let grows content =
    with_file content @@ fun path ->
    let what part = Printf.sprintf "%d bytes: %s" (String.length content) part in
    let response = ask path in
    append path "def";
    check bool (what "what was there") true (String.equal content (body response));
    check bool (what "the next time all of it") true
      (String.equal (content ^ "def") (body (ask path)))
  in
  grows "abc";
  grows (String.make 65536 'a');
  grows (String.make 200_000 'a')

let largest_that_is_read_at_once = 65536

(* A small file is read at once, so its version and its content belong together. *)
let test_other_file_before_sending () =
  let content = String.make largest_that_is_read_at_once 'a' in
  with_file content @@ fun path ->
  let first = ask path in
  write path "abc";
  check bool "a shorter one" true (String.equal content (body first));
  let second = ask path in
  replace path "xyz";
  check string "another one" "abc" (body second);
  let third = ask path in
  Unix.unlink path;
  check string "none" "xyz" (body third)

(* A larger one is opened when it is sent. *)
let large c = String.make (largest_that_is_read_at_once + 1) c

let test_other_large_file_before_sending () =
  with_file (large 'a') @@ fun path ->
  let first = ask path in
  write path "abc";
  check string "a shorter one" "" (Stream_body.sent_before_failure first);
  write path (large 'a');
  let second = ask path in
  replace path (large 'b');
  check string "another one" "" (Stream_body.sent_before_failure second)

(* Each file is as long as the one before, and has the same time, which some build tools set.
   Another file has another number, and one that was written into has changed later. *)
let test_version_of_a_large_file () =
  let tag path = Option.get (header "etag" (ask path)) in
  let with_old_time path = Unix.utimes path 1_000_000_000. 1_000_000_000. in
  with_file (large 'a') @@ fun path ->
  with_old_time path;
  let first = tag path in
  check string "the same file" first (tag path);
  replace path (large 'b');
  with_old_time path;
  let second = tag path in
  check bool "another file" false (String.equal first second);
  let changed () = (Unix.stat path).st_ctime in
  let before = changed () in
  let write_again () =
    write path (large 'c');
    with_old_time path
  in
  write_again ();
  (* The clock of a file system has steps of some milliseconds. *)
  while changed () = before do write_again () done;
  check bool "another content" false (String.equal second (tag path))

(* A deployment at any moment while the handler runs. *)
let test_other_file_in_the_handler () =
  Eio_main.run @@ fun _ ->
  for turns = 0 to 300 do
    with_file "old" @@ fun path ->
    let response, () =
      Eio.Fiber.pair
        (fun () -> ask path)
        (fun () ->
          for _ = 1 to turns do Eio.Fiber.yield () done;
          replace path "a new one")
    in
    let content = body response in
    let what = Printf.sprintf "after %d turns: %S" turns content in
    check bool what true (List.mem content [ "old"; "a new one" ]);
    check (option string) what
      (Some (Etag.to_string (Etag.generate content)))
      (header "etag" response)
  done

(* The headers have promised the whole length. *)
let test_shorter_while_sending () =
  with_file (String.make 200_000 'a') @@ fun path ->
  let cut (_ : string) = Unix.truncate path 100_000 in
  check int "what was read before" largest_that_is_read_at_once
    (String.length (Stream_body.sent_before_failure ~send:cut (ask path)))

let test_long_file () =
  let content = String.init 200_001 (fun i -> Char.chr (i mod 251)) in
  with_file content @@ fun path ->
  (match Response.body (ask path) with
   | Stream { length; write = _ } -> check (option int) "its length is known" (Some 200_001) length
   | String _ | Upgrade _ | Problem _ -> fail "it is not read while it is sent");
  let blocks = Stream_body.blocks_in_turns (ask path) in
  check bool "all of it" true (String.equal content (String.concat "" blocks));
  let part = ask ~headers:[ "Range", "bytes=65530-131080" ] path in
  check bool "over the end of a block" true
    (String.equal (String.sub content 65530 65551) (body part))

let test_others_go_on () =
  with_file (String.make 200_000 'a') @@ fun path ->
  Eio_main.run @@ fun _ ->
  let is_read = ref false and turns = ref 0 in
  Eio.Fiber.both
    (fun () ->
      ignore (body (ask path));
      is_read := true)
    (fun () ->
      while not !is_read do
        incr turns;
        Eio.Fiber.yield ()
      done);
  check bool "other fibers run while the file is read" true (!turns > 0)

let open_files () = Array.length (Sys.readdir "/dev/fd")

(* What [send] raises when its client has left. *)
exception Has_left

(* To close a file can take as long as to read it. *)
let test_others_go_on_while_it_is_closed () =
  with_file (String.make 200_000 'a') @@ fun path ->
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let has_run = ref false in
  let send (_ : string) =
    (* The next time that this fiber waits, it is the turn of the other one. *)
    Eio.Fiber.fork ~sw (fun () -> Eio.Fiber.yield (); has_run := true);
    raise Has_left
  in
  check_raises "it fails" Has_left (fun () -> Stream_body.writer (ask path) send);
  check bool "another fiber has run" true !has_run

(* Nothing else can be read then. But the request of the client does not wait for that. *)
let test_leaving_while_a_disk_hangs () =
  with_file (String.make 200_000 'a') @@ fun path ->
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let has_begun, begin_ = Eio.Promise.create () and has_left, leave = Eio.Promise.create () in
  let send (_ : string) =
    Eio.Promise.resolve begin_ ();
    Eio.Promise.await has_left;
    raise Has_left
  in
  let write = Stream_body.writer (ask path) in
  let request = Eio.Fiber.fork_promise ~sw (fun () -> write send) in
  Eio.Promise.await has_begun;
  Hanging_disk.while_it_hangs @@ fun _ ->
  let before = open_files () in
  Eio.Promise.resolve leave ();
  check_raises "the request ends" Has_left (fun () -> Eio.Promise.await_exn request);
  check int "its file is closed" (before - 1) (open_files ())

(* A client that has gone leaves no file open. *)
let test_cancelled () =
  with_file (String.make 200_000 'a') @@ fun path ->
  Eio_main.run @@ fun _ ->
  let send_and_leave () =
    let write = Stream_body.writer (ask path) and first_block, resolve = Eio.Promise.create () in
    let send (_ : string) =
      Eio.Promise.resolve resolve ();
      Eio.Fiber.await_cancel ()
    in
    Eio.Fiber.first (fun () -> write send) (fun () -> Eio.Promise.await first_block)
  in
  send_and_leave ();
  let before = open_files () in
  for _ = 1 to 10 do send_and_leave () done;
  check int "open files" before (open_files ())

(* -- Names of downloads ---------------------------------------------------------------- *)

let named ?(status = `OK) name =
  Kirin.text ~status "a" |> Kirin.attachment name |> header "content-disposition"

let test_names () =
  let is what expected name = check (option string) what (Some expected) (named name) in
  is "plain" {|attachment; filename="report (2026).pdf"|} "report (2026).pdf";
  is "Korean" {|attachment; filename="___ 1.csv"; filename*=UTF-8''%EB%B3%B4%EA%B3%A0%EC%84%9C%201.csv|}
    "보고서 1.csv";
  is "an accent" {|attachment; filename="na_ve.txt"; filename*=UTF-8''na%C3%AFve.txt|} "naïve.txt";
  is "an emoji" {|attachment; filename="_"; filename*=UTF-8''%F0%9F%A6%92|} "\u{1F992}";
  is "a quotation mark" {|attachment; filename="a_b"; filename*=UTF-8''a%22b|} {|a"b|};
  is "a backslash" {|attachment; filename="a_"|} {|a\|};
  is "a percent sign" {|attachment; filename="100_.txt"; filename*=UTF-8''100%25.txt|} "100%.txt";
  is "a directory" {|attachment; filename=".._a"|} "../a";
  is "a directory in Korean" {|attachment; filename="___"; filename*=UTF-8''%EA%B0%80_%EB%82%98|}
    "가/나";
  is "not UTF-8" {|attachment; filename="a_"; filename*=UTF-8''a%EF%BF%BD|} "a\xff";
  is "nothing" {|attachment; filename=""|} ""

(* A line break would let the rest of the name go on as another header. *)
let test_control_characters () =
  let is expected name = check (option string) (String.escaped name) (Some expected) (named name) in
  is {|attachment; filename="a__b"|} "a\r\nb";
  is {|attachment; filename="a_b"|} "a\000b";
  is {|attachment; filename="a_b"|} "a\x7fb";
  is {|attachment; filename="__"; filename*=UTF-8''%EA%B0%80_|} "가\n"

let test_attachment_response () =
  check (option string) "an error is shown" None (named ~status:`Not_found "a.txt");
  let twice = Kirin.text "a" |> Kirin.attachment "a.txt" |> Kirin.attachment "b.txt" in
  check (list string) "the last name counts" [ {|attachment; filename="b.txt"|} ]
    (Http.Header.get_multi (Response.headers twice) "content-disposition")

let () =
  let case name test = test_case name `Quick test in
  run "Files and downloads"
    [
      ( "file",
        [
          case "answer" test_file;
          case "version" test_version;
          case "version of a large file" test_version_of_a_large_file;
          case "HEAD" test_head;
          case "no file" test_no_file;
          case "a directory that may not be searched" test_forbidden_directory;
          case "type" test_content_type;
          case "a file that grows" test_growing_file;
          case "another file before it is sent" test_other_file_before_sending;
          case "another large file before it is sent" test_other_large_file_before_sending;
          case "another file at any moment" test_other_file_in_the_handler;
          case "a file that gets shorter while it is sent" test_shorter_while_sending;
          case "a long file" test_long_file;
          case "other requests in the meantime" test_others_go_on;
          case "other requests while it is closed" test_others_go_on_while_it_is_closed;
          case "a client that leaves" test_cancelled;
          case "a client that leaves while a disk hangs" test_leaving_while_a_disk_hangs;
        ] );
      ( "names of downloads",
        [
          case "in any language" test_names;
          case "control characters" test_control_characters;
          case "the response" test_attachment_response;
        ] );
    ]
