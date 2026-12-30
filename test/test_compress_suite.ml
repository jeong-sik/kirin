(** Compression tests *)

open Alcotest
open Test_helpers

let test_compress_parse_accept_encoding () =
  check (option Alcotest.(testable (fun fmt -> function
    | Kirin.Compress.Gzip -> Format.fprintf fmt "Gzip"
    | Kirin.Compress.Deflate -> Format.fprintf fmt "Deflate"
  ) (=)))
    "gzip preferred" (Some Kirin.Compress.Gzip)
    (Kirin.Compress.parse_accept_encoding "gzip, deflate, br");

  check (option Alcotest.(testable (fun fmt -> function
    | Kirin.Compress.Gzip -> Format.fprintf fmt "Gzip"
    | Kirin.Compress.Deflate -> Format.fprintf fmt "Deflate"
  ) (=)))
    "deflate only" (Some Kirin.Compress.Deflate)
    (Kirin.Compress.parse_accept_encoding "deflate")

let test_compress_skip_for_images () =
  check bool "skip images" true (Kirin.Compress.skip_compression_for "image/png");
  check bool "skip video" true (Kirin.Compress.skip_compression_for "video/mp4");
  check bool "skip gzip" true (Kirin.Compress.skip_compression_for "application/gzip");
  check bool "compress text" false (Kirin.Compress.skip_compression_for "text/html");
  check bool "compress json" false (Kirin.Compress.skip_compression_for "application/json")

let test_compress_gzip () =
  (* Create a large enough input to compress *)
  let input = String.make 2000 'A' in
  let compressed = Kirin.compress_gzip input in
  check bool "compressed smaller" true (String.length compressed < String.length input);
  (* Gzip magic bytes: 0x1f 0x8b *)
  check bool "gzip magic" true
    (String.length compressed >= 2 &&
     Char.code compressed.[0] = 0x1f &&
     Char.code compressed.[1] = 0x8b)

let test_compress_deflate () =
  let input = String.make 2000 'B' in
  let compressed = Kirin.compress_deflate input in
  check bool "compressed smaller" true (String.length compressed < String.length input)

let test_compress_middleware () =
  (* Create a handler that returns large content *)
  let large_content = String.make 2000 'X' in
  let handler _req = Kirin.html large_content in
  let with_compress = Kirin.compress handler in

  (* Request with Accept-Encoding: gzip *)
  let req = make_test_request
    ~headers:[("accept-encoding", "gzip, deflate")]
    "/" in
  let resp = with_compress req in

  check (option string) "content-encoding" (Some "gzip") (Kirin.Response.header "content-encoding" resp);
  check bool "response compressed" true (String.length (response_body_to_string (Kirin.Response.body resp)) < 2000)

(* Pretty-printer for the algorithm option so the new RFC tests
   can use the existing [check (option ...)] shape without
   re-declaring the testable inline at every callsite. *)
let algo_testable =
  Alcotest.testable
    (fun fmt -> function
       | Kirin.Compress.Gzip -> Format.fprintf fmt "Gzip"
       | Kirin.Compress.Deflate -> Format.fprintf fmt "Deflate")
    (=)

let parsed = Kirin.Compress.parse_accept_encoding

(* RFC 9110 §8.4.1: coding names are case-insensitive. Browsers send
   lowercase, but proxies and custom HTTP clients may not; main ignored
   an uppercase coding and did not compress. *)
let test_accept_encoding_is_case_insensitive () =
  check (option algo_testable) "GZIP upper" (Some Kirin.Compress.Gzip) (parsed "GZIP, br");
  check (option algo_testable) "Gzip mixed" (Some Kirin.Compress.Gzip) (parsed "Gzip");
  check (option algo_testable) "DEFLATE upper" (Some Kirin.Compress.Deflate) (parsed "DEFLATE")

(* Regression guard: main already refused these, because it ignored any
   coding that carried a parameter. RFC 9110 §12.4.2: q=0 means "not
   acceptable". *)
let test_accept_encoding_q_zero_is_reject () =
  check (option algo_testable) "gzip rejected, no alternative" None (parsed "gzip;q=0");
  check (option algo_testable) "gzip rejected, deflate accepted"
    (Some Kirin.Compress.Deflate) (parsed "gzip;q=0, deflate");
  check (option algo_testable) "both rejected" None (parsed "gzip;q=0, deflate;q=0");
  check (option algo_testable) "uppercase Q=0 still rejects" None (parsed "gzip;Q=0")

(* main ignored a coding with a weight, so gzip;q=0.5 did not compress.
   The coding with the highest weight wins; on a tie gzip goes first. *)
let test_accept_encoding_highest_weight_wins () =
  check (option algo_testable) "gzip q=0.5 accepted" (Some Kirin.Compress.Gzip) (parsed "gzip;q=0.5");
  check (option algo_testable) "OWS around ;" (Some Kirin.Compress.Gzip) (parsed "gzip ; q=0.5");
  check (option algo_testable) "deflate has the higher weight"
    (Some Kirin.Compress.Deflate) (parsed "deflate;q=1.0, gzip;q=0.5");
  check (option algo_testable) "something before the weight" None (parsed "gzip;level=9;q=0");
  check (option algo_testable) "deflate first, gzip lower"
    (Some Kirin.Compress.Deflate) (parsed "deflate, gzip;q=0.9");
  check (option algo_testable) "tie goes to gzip" (Some Kirin.Compress.Gzip) (parsed "deflate, gzip")

(* Regression guard: main passed these too. *)
let test_accept_encoding_whitespace_tolerance () =
  check (option algo_testable) "spaces around = make no weight" None (parsed "gzip ; q = 0");
  check (option algo_testable) "spaces around comma"
    (Some Kirin.Compress.Gzip) (parsed "  gzip  ,  deflate  ")

(* RFC 9110 §12.4.2: qvalue = ( "0" [ "." 0*3DIGIT ] ) / ( "1" [ "." 0*3("0") ] ).
   A weight outside that syntax makes the element unusable, so it accepts
   nothing; float_of_string read q=inf, q=1_0 and q=0x1 as acceptance. *)
let test_accept_encoding_qvalue_syntax () =
  List.iter
    (fun header -> check (option algo_testable) header (Some Kirin.Compress.Gzip) (parsed header))
    [ "gzip;q=1"; "gzip;q=1."; "gzip;q=1.000"; "gzip;q=0.001"; "gzip;q=0.5" ];
  List.iter
    (fun header -> check (option algo_testable) header None (parsed header))
    [ "gzip;q=0.000"; "gzip;q=inf"; "gzip;q=1_0"; "gzip;q=0x1"; "gzip;q=nan"; "gzip;q=1.5";
      "gzip;q=1.001"; "gzip;q=0.0001"; "gzip;q=-0"; "gzip;q=+1"; "gzip;q=2"; "gzip;q=";
      "gzip;q=banana"; "gzip;q=1;q=1"; "gzip;level=9" ];
  check (option algo_testable) "a bad weight does not hide the next coding"
    (Some Kirin.Compress.Deflate) (parsed "gzip;q=inf, deflate")

(* RFC 9110 §12.5.3: "*" matches any coding the field does not name. *)
let test_accept_encoding_wildcard () =
  check (option algo_testable) "* alone" (Some Kirin.Compress.Gzip) (parsed "*");
  check (option algo_testable) "*;q=0" None (parsed "*;q=0");
  check (option algo_testable) "gzip named and refused, * covers deflate"
    (Some Kirin.Compress.Deflate) (parsed "*, gzip;q=0");
  check (option algo_testable) "* outweighs a named deflate"
    (Some Kirin.Compress.Gzip) (parsed "deflate;q=0.5, *");
  check (option algo_testable) "unsupported codings and a low *"
    (Some Kirin.Compress.Gzip) (parsed "br, *;q=0.1")

(* RFC 9110 §8.4.1.3: a recipient SHOULD treat x-gzip as gzip. *)
let test_accept_encoding_x_gzip () =
  check (option algo_testable) "x-gzip" (Some Kirin.Compress.Gzip) (parsed "x-gzip");
  check (option algo_testable) "X-GZIP" (Some Kirin.Compress.Gzip) (parsed "X-GZIP");
  check (option algo_testable) "x-gzip refused" (Some Kirin.Compress.Deflate)
    (parsed "x-gzip;q=0, deflate")

let tests = [
  test_case "parse accept-encoding" `Quick test_compress_parse_accept_encoding;
  test_case "skip compression for" `Quick test_compress_skip_for_images;
  test_case "gzip compression" `Quick test_compress_gzip;
  test_case "deflate compression" `Quick test_compress_deflate;
  test_case "compression middleware" `Quick test_compress_middleware;
  test_case "accept-encoding case insensitive" `Quick test_accept_encoding_is_case_insensitive;
  test_case "regression guard: accept-encoding q=0 rejects" `Quick
    test_accept_encoding_q_zero_is_reject;
  test_case "accept-encoding highest weight wins" `Quick test_accept_encoding_highest_weight_wins;
  test_case "regression guard: accept-encoding whitespace" `Quick
    test_accept_encoding_whitespace_tolerance;
  test_case "accept-encoding qvalue syntax" `Quick test_accept_encoding_qvalue_syntax;
  test_case "accept-encoding wildcard" `Quick test_accept_encoding_wildcard;
  test_case "accept-encoding x-gzip" `Quick test_accept_encoding_x_gzip;
]
