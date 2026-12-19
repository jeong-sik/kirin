(** Secure_random tests *)

open Alcotest

module SR = Kirin.Secure_random

let is_lower_hex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

let is_base64url c =
  (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9')
  || c = '-' || c = '_'

let test_random_bytes_length () =
  check int "0 bytes" 0 (Bytes.length (SR.random_bytes 0));
  check int "1 byte" 1 (Bytes.length (SR.random_bytes 1));
  check int "100000 bytes (more than one read chunk)" 100_000
    (Bytes.length (SR.random_bytes 100_000))

let test_random_bytes_negative () =
  check_raises "negative length"
    (Invalid_argument "Secure_random.random_bytes: negative length")
    (fun () -> ignore (SR.random_bytes (-1)))

let test_random_hex_alphabet () =
  let s = SR.random_hex 12 in
  check int "2 chars per byte" 24 (String.length s);
  check bool "lowercase hex" true (String.for_all is_lower_hex s);
  check string "0 bytes" "" (SR.random_hex 0)

let test_random_base64url_alphabet () =
  let s = SR.random_base64url 32 in
  check int "unpadded length of 32 bytes" 43 (String.length s);
  check bool "base64url alphabet" true (String.for_all is_base64url s)

let test_two_calls_differ () =
  check bool "hex values differ" false
    (String.equal (SR.random_hex 16) (SR.random_hex 16));
  check bool "strings differ" false
    (String.equal (SR.random_string 16) (SR.random_string 16))

(* The values come from the OS, so resetting Stdlib.Random to the same seed
   must not reproduce them. *)
let test_independent_of_stdlib_random () =
  Random.init 7;
  let a = SR.random_hex 16 in
  Random.init 7;
  let b = SR.random_hex 16 in
  check bool "differ under the same Random seed" false (String.equal a b)

let tests = [
  test_case "random_bytes length" `Quick test_random_bytes_length;
  test_case "random_bytes negative" `Quick test_random_bytes_negative;
  test_case "random_hex alphabet" `Quick test_random_hex_alphabet;
  test_case "random_base64url alphabet" `Quick test_random_base64url_alphabet;
  test_case "two calls differ" `Quick test_two_calls_differ;
  test_case "independent of Stdlib.Random" `Quick test_independent_of_stdlib_random;
]
