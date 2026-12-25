(** Password module tests *)

open Alcotest
module Password = Kirin_auth.Password

let to_hex s =
  String.concat "" (List.map (fun c -> Printf.sprintf "%02x" (Char.code c)) (List.of_seq (String.to_seq s)))

let answer =
  result bool
    (testable
       (fun ppf -> function
         | `Malformed_hash -> Fmt.string ppf "Malformed_hash"
         | `Too_many_iterations n -> Fmt.pf ppf "Too_many_iterations %d" n)
       ( = ))

(* -- PBKDF2 --------------------------------------------------------- *)

let check_vector what (password, salt, iterations, dk_len, expected) =
  check string what expected (to_hex (Password.pbkdf2 ~password ~salt ~iterations ~dk_len))

(* RFC 7914 section 11. *)
let test_rfc_vectors () =
  check_vector "1 iteration"
    ( "passwd", "salt", 1, 64,
      "55ac046e56e3089fec1691c22544b605f94185216dde0465e68b9d57c20dacbc\
       49ca9cccf179b645991664b39d77ef317c71b845b1e30bd509112041d3a19783" );
  check_vector "80000 iterations"
    ( "Password", "NaCl", 80000, 64,
      "4ddcd8f60b98be21830cee5ef22701f9641a4418d04c0414aeff08876b34ab56\
       a1d425a1225833549adb841b51c9b3176a272bdebba1d078478f62b397f33c8d" )

(* Random inputs; the results are those of hashlib.pbkdf2_hmac in Python 3.14.
   The passwords end below, at and above the 64 bytes that HMAC pads to, and
   the keys below, at and above the 32 bytes of a block. *)
let hashlib_vectors =
  [
    ( "", "\xf9\x3f\xcb\x08\x05\x55\x9a\x65", 443, 32,
      "935e64ab1169190514cb1ba77a654c4b63b4cc5fb17bca29022058ed1386508a" );
    ( "\xad\x7c\xf5\x91\xd0\x53\x44\x0b\x09", "\xcb", 1915, 20,
      "0bc16164830232522476b943909f2292881a542a" );
    ( "\x7e\x49\xd5\x09\x36\xe1\x09\x06\x2b\x16\x95\xdd\x93\xe4\xbc\x76\
       \xa6\xde\xff\xec\x7d\xe2\x69\xde\x9f\x28\x41\x1a\x7c\x7e\xbf\xee\
       \x62\xb8\x20\x95\xcb\xa0\xda\x11\x88\x6b\x25\x8a\xe8\x5b\xb9\x7a\
       \xd7\x03\x0d\x51\x1d\x77\x6e\x38\xc2\x19\x7c\x61\x17\xd5\x25",
      "\xbb\x85\xe0\x03\xd3\xe7\xe2\xfd\x23\x4f\xd1\x71\xde\x36\xda\x40", 737, 33,
      "011815bfdf7ff11c53e33f9b0e55ba73043755ed7b0b066477c2b7d403578816f9" );
    ( "\xf9\x5c\x6c\xef\x8f\x02\x7c\x3a\xc8\x27\xa2\xd9\x2c\x8c\x8d\x2f\
       \x88\x76\x71\xf9\x39\x59\x3a\x6b\x23\x1c\x8b\xf7\xc5\x1d\xcd\x6c\
       \xe0\xe1\xbf\xfe\xcb\xac\xf8\xc6\xa7\xef\x6f\x55\x3f\x31\x55\x0a\
       \x9b\xf9\x98\x1b\x12\x79\x4d\xd5\x5c\xd5\xe7\x04\xc8\xbf\xe2\x57",
      "\xdc\xf2\x51\x68\xa5\xb3\x00\x0f\xb9\xd1\x83\x4b\xa2\xb0\x49\x5e\
       \xee\x7a\xc5\x88\xff\x16\xc3\x62\x2d\x43\xed\xf0\xc6\xd0\xdd\xa1\
       \xe5\xb4\x0c\x3e\xbb\x44\x3d\x6c\x86\x45\xf2\x72\x49\xc0\x1b\x23\
       \x68\x71\xa2\xd6\x79\x14\x6e\xc8\x5a\x60\xfd\xa3", 1519, 64,
      "d46f764f230d3f9018f09321fbbd5ea592d50a85674d408ba4648ed727e0c39a\
       487341b75554097b74638df8e8289432851ff2abfbeb2452d828a31581f5000b" );
    ( "\xa8\x60\xce\x60\x27\xb8\xb1\xe0\x58\x00\x52\x67\xbd\x1a\x9c\x4e\
       \x4a\x2c\x4f\xcc\xd1\x74\x60\x50\x0b\x18\x92\xfd\x0e\x5c\xe4\xbd\
       \x16\x94\xfb\x96\x0c\x3b\x9c\x65\x6d\xfb\xbe\x05\x87\xcd\x5a\x93\
       \x80\x79\x33\x30\xd3\x9f\x14\x63\x7d\xac\x28\x4e\x22\xcf\x2c\x49\x70",
      "\xf9\xd8\xf6\x34\xe8\xa6\xd9\x2a\xc4\xa4\xfb\x1b\x50\x43\x6a\xc1\
       \x4c\x7e\x66\x53\x6d\x9c\x09\xed\x6d\x91\x26\x49\x86\x33\xd3\xc1", 1102, 65,
      "9007a3ef2cdb027dadd6e72e68dcfdfbef79a67122f76b5884d8d9da2c2f5daf\
       5841e4789fd41fee3f1e774e7af0b8558091146bf826d7c84992ed0c207f1ec1d3" );
    ( "\x85\x13\x56\x8c\xb6\x79\xdf\x0f\xdc\xd7\x07\x71\x6d\x3d\x6b\x8d\
       \x99\x50\xd5\x3d\x16\x2c\xa6\x3b\x5f\x5c\x9f\xe7\x87\x55\xfa\xe1\
       \xa2\x1a\xc1\xad\xd8\x7f\xc9\x94\x36\xdf\x6f\x9d\x06\xd1\x4b\x93\
       \x83\x63\x6e\x3d\xf8\x31\x7a\x7d\xfa\xf8\x59\xed\x04\x55\x2b\xdb\
       \xdb\x6c\xc3\x07\xc3\x45\x71\x13\xb4\xe1\x0f\x59\xfe\x43\xc1\xda\
       \x52\xed\x91\xdb\xc3\xa2\x21\x3a\xe3\xfd\xbb\xcc\xdf\x5d\x94\xcc\
       \xd7\x1b\xa7\x98\xcc\xfc\x7d\xe0\xc5\x38\x32\x4e\x90\xa2\x19\xe5\
       \x77\xa6\x76\x9b\x1f\x15\x35\x06\xdd\x0f\x88\x22\xd1\x4f\xa3\xe0\
       \x71\x05\x2d\xc8\xcc\x7c\xc9\xbe\x40\x52\x6b\x60\x22\x97\xab\x7a\
       \x0e\x38\x1d\x2c\x41\x41",
      "\x92\xa6\xea\xb9\x00\x51\xec\xb8\x75\x5b\xb5\xdf\xaf\xca\xcb\x1a", 1561, 100,
      "59ac42896fc470e9c4fd55da073622d83762ebbc33929f63e7337f43f28a1f70\
       841565dfa70aa8abe9fe6b5b84febc951b78b36a715c0b0c5072d8d8419a13b1\
       00f37306c0acb4ae33a96293af4f6e3ccb7e66737905f4a03c6874adf15950bb\
       3e267951" );
    ( String.make 1_000_000 'a', "salt", 2, 32,
      "f9bf654aa9de94115a01c05b19fb3372b1e5aca89566268b140689b113632504" );
  ]

let test_hashlib_vectors () =
  List.iter
    (fun ((password, _, _, dk_len, _) as vector) ->
      check_vector
        (Printf.sprintf "a password of %d bytes, a key of %d" (String.length password) dk_len)
        vector)
    hashlib_vectors

let refused what f =
  match f () with
  | exception Invalid_argument _ -> ()
  | (_ : string) -> failf "%s was accepted" what

let test_pbkdf2_arguments () =
  let pbkdf2 = Password.pbkdf2 ~password:"p" ~salt:"s" in
  refused "0 iterations" (fun () -> pbkdf2 ~iterations:0 ~dk_len:32);
  refused "-1 iterations" (fun () -> pbkdf2 ~iterations:(-1) ~dk_len:32);
  refused "a key of 0 bytes" (fun () -> pbkdf2 ~iterations:1 ~dk_len:0);
  refused "a key of -1 bytes" (fun () -> pbkdf2 ~iterations:1 ~dk_len:(-1));
  refused "a key above the limit of the RFC" (fun () ->
    pbkdf2 ~iterations:1 ~dk_len:((0xffff_ffff * 32) + 1))

(* The long password is hashed once, which costs about 16,000 of the steps that
   SHA-256 works in. The short one pays 200,000. If every iteration read the
   password again, the long one would cost 16 million. *)
let test_long_password_cost () =
  let cost length iterations =
    let start = Sys.time () in
    let (_ : string) =
      Password.pbkdf2 ~password:(String.make length 'a') ~salt:"salt" ~iterations ~dk_len:32
    in
    Sys.time () -. start
  in
  let short = cost 8 100_000 and long = cost 1_000_000 1000 in
  if long > short then
    failf "1 MB, 1000 iterations: %.3f s; 8 bytes, 100000 iterations: %.3f s" long short

let pbkdf2_tests =
  [
    test_case "the vectors of RFC 7914" `Quick test_rfc_vectors;
    test_case "the results of hashlib" `Quick test_hashlib_vectors;
    test_case "arguments" `Quick test_pbkdf2_arguments;
    test_case "a long password costs no more" `Quick test_long_password_cost;
  ]

(* -- stored hashes -------------------------------------------------- *)

(* Few iterations keep the tests short; the count changes nothing else. *)
let iterations = 10
let hash = Password.hash ~iterations

let b64 = Base64.encode_string ~pad:false
let of_b64 text = Base64.decode_exn ~pad:false text

let test_format () =
  match String.split_on_char '$' (hash "secret") with
  | [ ""; "pbkdf2-sha256"; "i=10,l=32"; salt; stored ] ->
    check int "salt length" 32 (String.length (of_b64 salt));
    check string "hash"
      (b64 (Password.pbkdf2 ~password:"secret" ~salt:(of_b64 salt) ~iterations ~dk_len:32))
      stored
  | _ -> fail "not the PHC string"

let test_default_iterations () =
  let stored = Password.hash "secret" in
  check bool "prefix" true (String.starts_with ~prefix:"$pbkdf2-sha256$i=600000,l=32$" stored);
  check bool "needs_rehash" false (Password.needs_rehash stored)

let test_hash_arguments () =
  refused "0 iterations" (fun () -> Password.hash ~iterations:0 "secret");
  refused "too many iterations" (fun () ->
    Password.hash ~iterations:(Password.max_iterations + 1) "secret")

let test_verify () =
  let stored = hash "secret" in
  check answer "right" (Ok true) (Password.verify "secret" stored);
  List.iter
    (fun wrong -> check answer (Printf.sprintf "%S" wrong) (Ok false) (Password.verify wrong stored))
    [ ""; "Secret"; "secret " ]

let test_new_salt () =
  check bool "two hashes of one password" false (hash "secret" = hash "secret")

(* Written by another implementation (hashlib), with a salt of 16 bytes. *)
let test_foreign_hash () =
  let stored =
    "$pbkdf2-sha256$i=1000,l=32$8PHy8/T19vf4+fr7/P3+/w$ZJgTHguUOXBpMqExTd2atAnk1fpgMRi9JRLSTqQM8SE"
  in
  check answer "right" (Ok true)
    (Password.verify "\xeb\xb9\x84\xeb\xb0\x80\xeb\xb2\x88\xed\x98\xb8" stored);
  check answer "wrong" (Ok false) (Password.verify "password" stored)

(* Stored by Kirin 2.1.4. *)
let older_hashes =
  [
    ( "correct horse",
      "$pbkdf2-sha256$1000$a1b7b5e0b334ef148a32bb473b95714b67e14563ba20472a29f9bbbfe9abe106\
       $048252c368d123f18c5e3608a4ae9a84a260a6afd009b9e215ea9ff51085ba5f" );
    ( "",
      "$pbkdf2-sha256$1$20a3d56e35e202201c29922d70d71fa26a0e1849c8b9d6e97bb99602adc82f4f\
       $d2516537add3ad0b83b987edd6d777840de22e8c17a316db8051b3f3ecc7a238" );
  ]

let test_older_hashes () =
  List.iter
    (fun (password, stored) ->
      check answer "right" (Ok true) (Password.verify password stored);
      check answer "wrong" (Ok false) (Password.verify (password ^ "x") stored);
      check bool "needs_rehash" true (Password.needs_rehash ~iterations:1 stored))
    older_hashes

let test_malformed () =
  let salt = String.make 43 'A' and hash = String.make 43 'A' in
  let old = snd (List.hd older_hashes) in
  let cut s n = String.sub s 0 (String.length s - n) in
  let phc params salt hash = Printf.sprintf "$pbkdf2-sha256$%s$%s$%s" params salt hash in
  check answer "the text that the others are made from" (Ok false)
    (Password.verify "secret" (phc "i=1,l=32" salt hash));
  List.iter
    (fun stored ->
      check answer (Printf.sprintf "%S" stored) (Error `Malformed_hash)
        (Password.verify "secret" stored);
      check bool "needs_rehash" true (Password.needs_rehash ~iterations:1 stored))
    [ "";
      "secret";
      "$argon2id$v=19$m=65536,t=3,p=4$c29tZXNhbHQ$RdescudvJCsgt3ub+b7dWRWJTmaaJObG";
      phc "i=1,l=32" salt (cut hash 1);
      phc "i=1,l=32" salt (hash ^ "A");
      phc "i=1,l=32" salt "";
      phc "i=1,l=32" "" hash;
      phc "i=1,l=32" (cut salt 2) hash;
      phc "i=1,l=32" (salt ^ "=") hash;
      phc "i=1,l=32" (cut salt 1 ^ "-") hash;
      phc "i=1,l=32" salt hash ^ "$";
      phc "i=0,l=32" salt hash;
      phc "i=-1,l=32" salt hash;
      phc "i=0x10,l=32" salt hash;
      phc "i=1_000,l=32" salt hash;
      phc "i=,l=32" salt hash;
      phc "i=99999999999999999999,l=32" salt hash;
      phc "i=1,l=31" salt hash;
      phc "i=1" salt hash;
      phc "l=32,i=1" salt hash;
      phc "1" salt hash;
      cut old 1;
      cut old 2;
      old ^ "00";
      phc "1000" (String.make 64 'g') (String.make 64 '0') ]

let test_too_many_iterations () =
  let n = Password.max_iterations + 1 in
  let hex = String.make 64 '0' and b64 = String.make 43 'A' in
  List.iter
    (fun stored ->
      check answer stored (Error (`Too_many_iterations n)) (Password.verify "secret" stored);
      check bool "needs_rehash" true (Password.needs_rehash ~iterations:1 stored))
    [ Printf.sprintf "$pbkdf2-sha256$i=%d,l=32$%s$%s" n b64 b64;
      Printf.sprintf "$pbkdf2-sha256$%d$%s$%s" n hex hex ]

let test_needs_rehash () =
  let stored = hash "secret" in
  check bool "the same count" false (Password.needs_rehash ~iterations stored);
  check bool "more wanted" true (Password.needs_rehash ~iterations:(iterations + 1) stored);
  check bool "fewer wanted" false (Password.needs_rehash ~iterations:(iterations - 1) stored)

let stored_tests =
  [
    test_case "format" `Quick test_format;
    test_case "default iterations" `Quick test_default_iterations;
    test_case "arguments" `Quick test_hash_arguments;
    test_case "verify" `Quick test_verify;
    test_case "every hash has its own salt" `Quick test_new_salt;
    test_case "a hash of another implementation" `Quick test_foreign_hash;
    test_case "hashes stored before 3.0" `Quick test_older_hashes;
    test_case "malformed" `Quick test_malformed;
    test_case "too many iterations" `Quick test_too_many_iterations;
    test_case "needs_rehash" `Quick test_needs_rehash;
  ]

(* -- strength ------------------------------------------------------- *)

let strength = testable (Fmt.of_to_string Password.strength_to_string) ( = )

let test_strength () =
  check strength "short" Password.Weak (Password.check_strength "abc");
  check strength "long and mixed" Password.Strong (Password.check_strength "MyStr0ng!P@ss")

let () =
  Alcotest.run "Password"
    [
      "pbkdf2", pbkdf2_tests;
      "stored", stored_tests;
      "strength", [ test_case "strength" `Quick test_strength ];
    ]
