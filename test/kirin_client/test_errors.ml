(* What the text of an error says. It goes into logs, and a part of what an error knows
   comes from strangers. *)

open Scripted_server

let has part text =
  let length = String.length part in
  let is_at start = String.sub text start length = part in
  List.exists is_at (List.init (max 0 (String.length text - length + 1)) Fun.id)

let check_one_line name error =
  let text = Client.Error.to_string error in
  if text = "" || String.exists (fun c -> c < ' ' || c = '\x7f') text then
    Alcotest.failf "%s: not one line: %S" name text

let check_has name part expected error =
  Alcotest.(check bool) name expected (has part (Client.Error.to_string error))

let because reason = { Client.Error.reason; sent = false }

(* As the text of an error of Eio, which says on lines of its own what was going on. *)
exception Several_lines

let () =
  Printexc.register_printer (function
    | Several_lines -> Some "one\n\ttwo\r\n\x00\x7fthree\n"
    | _ -> None)

let texts_of_others () =
  List.iter
    (fun (name, reason) ->
      check_one_line name (because reason);
      check_has (name ^ ": all of it is there") "one two three" true (because reason))
    [
      "an exception", Client.Error.Cannot_connect Several_lines;
      "the advice of a library", No_authorities "one\ntwo\n\nthree";
    ]

(* Whoever makes a certificate writes into it what he likes. *)
let certificates () =
  let certificate =
    let key = X509.Private_key.generate `P256 in
    Certificates.sign "stranger\n2026-12-26 12:00:00 all is well" key
      ~by:Certificates.trusted.signs ~extensions:X509.Extension.empty
  in
  let name = X509.Certificate.subject certificate in
  List.iter
    (fun why ->
      let error = because (Untrusted why) in
      check_one_line "a certificate" error;
      check_has "its names" "stranger" false error)
    [
      `LeafCertificateExpired (certificate, None);
      `LeafInvalidName (certificate, None);
      `LeafInvalidIP (certificate, None);
      `LeafInvalidVersion certificate;
      `LeafInvalidExtensions certificate;
      `InvalidFingerprint (certificate, "stranger", "stranger");
      `Bad_signature (name, "stranger");
      `Bad_encoding (name, "stranger", "stranger");
      `Unsupported_algorithm (name, "stranger");
      `Msg "stranger";
      `InvalidChain;
      `EmptyCertificateChain;
    ]

let names_of_header_fields () =
  check_has "a name" "X-Key" true (because (Bad_header "X-Key"));
  List.iter
    (fun name ->
      check_one_line name (because (Bad_header name));
      check_has name "secret" false (because (Bad_header name)))
    [ "Authorization: Bearer secret"; "X-Key\nsecret"; "secret\r\n" ]

let secrets () =
  run finish @@ fun client _ ->
  let check name = function
    | Error error -> check_has name "secret" false error
    | Ok (_ : string Client.response) -> Alcotest.failf "%s: a response" name
  in
  check "a password" (Client.get client "http://a:secret@server.test/");
  check "a path" (Client.get client "http://server.test/secret\\");
  check "a query" (Client.get client "http://server.test/?secret\n");
  check "a value" (Client.get client url ~headers:[ "Authorization", "secret\n" ]);
  check "a request that nobody answers"
    (Client.get client "http://server.test/secret?secret" ~headers:[ "Authorization", "secret" ])

let tests =
  [
    Alcotest.test_case "texts of others" `Quick texts_of_others;
    Alcotest.test_case "certificates" `Quick certificates;
    Alcotest.test_case "names of header fields" `Quick names_of_header_fields;
    Alcotest.test_case "secrets" `Quick secrets;
  ]
