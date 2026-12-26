(** Kirin Streaming Tests (Eio-native) *)

open Alcotest

(* What a body sends, by running its writer. How the server frames it and what
   happens when the client is slow or gone is in test_response_framing.ml. *)
let check_body what expected resp =
  check string what expected (Kirin.Response.body_to_string resp)

let is_streamed resp = Kirin.Stream.is_streaming resp

let test_response () =
  let resp =
    Kirin.Stream.response (fun send -> send "before"; send ""; send "after")
  in
  check bool "streamed" true (is_streamed resp);
  check_body "the chunks, in order" "beforeafter" resp;
  check_body "each run produces the body again" "beforeafter" resp

let test_response_keeps_headers () =
  let headers = Http.Header.of_list [ ("x-one", "1"); ("x-two", "2"); ("x-one", "3") ] in
  let resp = Kirin.Stream.response ~status:`Created ~headers (fun _ -> ()) in
  check int "status" 201 (Kirin.Response.status_code resp);
  check (list (pair string string)) "headers, in order"
    [ ("x-one", "1"); ("x-two", "2"); ("x-one", "3") ]
    (Http.Header.to_list (Kirin.Response.headers resp))

let test_negative_length () =
  check_raises "refused" (Invalid_argument "Response.stream: negative length -1") (fun () ->
    ignore (Kirin.Stream.response ~length:(-1) (fun _ -> ())))

let test_flow_response () =
  check_body "what is written to the flow" "abcd"
    (Kirin.Stream.flow_response (fun sink ->
       Eio.Flow.copy_string "ab" sink;
       Eio.Flow.write sink [ Cstruct.of_string "c"; Cstruct.of_string "d" ]))

let with_file content f =
  let path = Filename.temp_file "kirin_stream" ".txt" in
  Fun.protect ~finally:(fun () -> Sys.remove path) @@ fun () ->
  Out_channel.with_open_bin path (fun oc -> output_string oc content);
  f path

let test_file_response () =
  with_file "abcdefg" @@ fun path ->
  let resp = Kirin.Stream.file_response ~chunk_size:3 path in
  check_body "the file" "abcdefg" resp;
  match Kirin.Response.body resp with
  | Kirin.Response.Stream { length; write = _ } ->
    check (option int) "its size is declared" (Some 7) length
  | Kirin.Response.(String _ | Upgrade _ | Problem _) -> fail "a file is read while it is sent"

let test_file_grown_since () =
  with_file "abc" @@ fun path ->
  let resp = Kirin.Stream.file_response path in
  Out_channel.with_open_gen [ Open_append ] 0o600 path (fun oc -> output_string oc "def");
  check_body "only what was declared" "abc" resp

let test_missing_file () =
  let status path = Kirin.Response.status_code (Kirin.Stream.file_response path) in
  with_file "" @@ fun path ->
  check int "an empty file is a file" 200 (status path);
  check int "no file" 404 (status (path ^ ".missing"));
  check int "a directory" 404 (status (Filename.dirname path))

let streaming_tests = [
  test_case "response" `Quick test_response;
  test_case "response keeps headers" `Quick test_response_keeps_headers;
  test_case "a negative length is refused" `Quick test_negative_length;
  test_case "flow_response" `Quick test_flow_response;
  test_case "file_response" `Quick test_file_response;
  test_case "a file that grew" `Quick test_file_grown_since;
  test_case "a file that is not there" `Quick test_missing_file;
]

(* Header-injection regression tests.

   [Kirin.Stream.file_response]/[file_inline] interpolate caller-supplied
   [filename] and [content_type] strings into HTTP response header
   values via [Printf.sprintf]. CR/LF/NUL in either is CWE-113 response
   splitting and is rejected. A double-quote or backslash in [filename]
   would end or break the ["attachment; filename=\"...\""] quoted-string,
   so both are escaped as RFC 6266 quoted-pairs.

   These tests pin each disallowed byte individually so a future
   "simplification" that drops one case fails this suite instead of
   the regression sitting silent until exploited. *)
let expect_invalid_arg name f =
  match f () with
  | exception Invalid_argument _ -> ()
  | _ -> failf "%s: expected Invalid_argument, got success" name

let test_file_response_rejects_filename_crlf () =
  Eio_main.run @@ fun _env ->
  expect_invalid_arg "CR in filename"
    (fun () -> Kirin.Stream.file_response ~filename:"a\rb" "/tmp/test");
  expect_invalid_arg "LF in filename"
    (fun () -> Kirin.Stream.file_response ~filename:"a\nb" "/tmp/test");
  expect_invalid_arg "NUL in filename"
    (fun () -> Kirin.Stream.file_response ~filename:"a\x00b" "/tmp/test")

let content_disposition_for filename =
  with_file "x" @@ fun path ->
  Kirin.Stream.file_response ~filename path
  |> Kirin.Response.header "content-disposition"

let test_file_response_escapes_filename_quote () =
  (* A bare quote would close the quoted-string and let the caller append
     directives; escaped, it stays part of the name. *)
  check (option string) "quote escaped" (Some {|attachment; filename="a\"b.txt"|})
    (content_disposition_for {|a"b.txt|});
  check (option string) "quote and directive stay inside the name"
    (Some {|attachment; filename="a\";x=y"|})
    (content_disposition_for {|a";x=y|})

let test_file_response_escapes_filename_backslash () =
  (* A trailing backslash would escape the closing quote. *)
  check (option string) "backslash escaped" (Some {|attachment; filename="x\\"|})
    (content_disposition_for {|x\|})

let test_file_response_rejects_content_type_crlf () =
  Eio_main.run @@ fun _env ->
  expect_invalid_arg "CRLF in content_type"
    (fun () ->
       Kirin.Stream.file_response
         ~filename:"safe.txt"
         ~content_type:"text/plain\r\nSet-Cookie: x=y"
         "/tmp/test")

let test_file_inline_rejects_content_type_crlf () =
  Eio_main.run @@ fun _env ->
  expect_invalid_arg "CRLF in inline content_type"
    (fun () ->
       Kirin.Stream.file_inline
         ~content_type:"text/plain\r\nSet-Cookie: x=y"
         "/tmp/test")

let test_file_response_accepts_safe_filename () =
  (* The validator must not be over-eager: an ordinary name with spaces,
     dots and parens must still pass. *)
  check (option string) "unchanged" (Some {|attachment; filename="report (2026).pdf"|})
    (content_disposition_for "report (2026).pdf")

let header_injection_tests = [
  test_case "file_response rejects CRLF/NUL in filename" `Quick
    test_file_response_rejects_filename_crlf;
  test_case "file_response escapes double-quote in filename" `Quick
    test_file_response_escapes_filename_quote;
  test_case "file_response escapes backslash in filename" `Quick
    test_file_response_escapes_filename_backslash;
  test_case "file_response rejects CRLF in content_type" `Quick
    test_file_response_rejects_content_type_crlf;
  test_case "file_inline rejects CRLF in content_type" `Quick
    test_file_inline_rejects_content_type_crlf;
  test_case "file_response accepts safe filename" `Quick
    test_file_response_accepts_safe_filename;
]

let () =
  run "Streaming" [
    "Stream", streaming_tests;
    "Header Injection", header_injection_tests;
  ]
