module Sha256 = Digestif.SHA256

let default_iterations = 600_000

(* 16 times the default: room to raise the cost for years, and still an end to
   what a damaged row can ask for. *)
let max_iterations = 10_000_000

(* Bytes. *)
let salt_length = 32
let hash_length = Sha256.digest_size

(** {1 PBKDF2-HMAC-SHA256} *)

(* HMAC (RFC 2104) for one key. Both states have taken in the padded key, so
   the cost of a MAC does not depend on the length of the key. *)
type mac = { inner : Sha256.ctx; outer : Sha256.ctx }

(* The bytes that SHA-256 takes in at a time. *)
let block_length = 64

let mac_with key =
  let key =
    if String.length key > block_length then Sha256.(to_raw_string (digest_string key)) else key
  in
  let after pad =
    String.init block_length (fun i ->
      Char.chr (pad lxor if i < String.length key then Char.code key.[i] else 0))
    |> Sha256.feed_string Sha256.empty
  in
  { inner = after 0x36; outer = after 0x5c }

let mac { inner; outer } message =
  let digest state text = Sha256.(to_raw_string (get (feed_string state text))) in
  digest outer (digest inner message)

let xor_into sum text =
  for word = 0 to (hash_length / 8) - 1 do
    let i = 8 * word in
    Bytes.set_int64_ne sum i (Int64.logxor (Bytes.get_int64_ne sum i) (String.get_int64_ne text i))
  done

(* The function F of RFC 8018 section 5.2, for a first message that the caller
   has put together. *)
let block with_password ~iterations first =
  let u = ref (mac with_password first) in
  let sum = Bytes.of_string !u in
  for _ = 2 to iterations do
    u := mac with_password !u;
    xor_into sum !u
  done;
  Bytes.unsafe_to_string sum

let pbkdf2 ~password ~salt ~iterations ~dk_len =
  if iterations < 1 then invalid_arg "Password.pbkdf2: iterations must be positive";
  if dk_len < 1 || dk_len > 0xffff_ffff * hash_length then
    invalid_arg "Password.pbkdf2: dk_len must be positive and at most (2^32 - 1) * 32";
  let with_password = mac_with password in
  let numbered i =
    let number = Bytes.create 4 in
    Bytes.set_int32_be number 0 (Int32.of_int i);
    block with_password ~iterations (salt ^ Bytes.unsafe_to_string number)
  in
  let blocks = (dk_len + hash_length - 1) / hash_length in
  String.sub (String.concat "" (List.init blocks (fun i -> numbered (i + 1)))) 0 dk_len

(** {1 Stored hashes} *)

(* Kirin before 3.0 left the number of the block out of the first message. *)
type scheme = Rfc_8018 | Unnumbered

type stored = { scheme : scheme; iterations : int; salt : string; hash : string }

let derive scheme ~password ~salt ~iterations =
  match scheme with
  | Rfc_8018 -> pbkdf2 ~password ~salt ~iterations ~dk_len:hash_length
  | Unnumbered -> block (mac_with password) ~iterations salt

let id = "pbkdf2-sha256"

let to_b64 = Base64.encode_string ~pad:false

(* [Base64.decode] drops what is left over at the end of a cut text. *)
let of_b64 text =
  match Base64.decode ~pad:false text with
  | Ok bytes when String.equal (to_b64 bytes) text -> Some bytes
  | Ok _ | Error (`Msg _) -> None

(* 32 bytes, the length of the salt and of the hash that Kirin stored before
   3.0. *)
let of_hex text = Option.map Sha256.to_raw_string (Sha256.consistent_of_hex_opt text)

let decimal text =
  if String.for_all (function '0' .. '9' -> true | _ -> false) text then int_of_string_opt text
  else None

type error = [ `Malformed_hash | `Too_many_iterations of int ]

let parse text : (stored, error) result =
  let fields =
    match String.split_on_char '$' text with
    | [ ""; name; params; salt; hash ] when String.equal name id -> (
      match List.map (String.split_on_char '=') (String.split_on_char ',' params) with
      | [ [ "i"; i ]; [ "l"; l ] ] when decimal l = Some hash_length ->
        Some (Rfc_8018, decimal i, of_b64 salt, of_b64 hash)
      | [ [ i ] ] -> Some (Unnumbered, decimal i, of_hex salt, of_hex hash)
      | _ -> None)
    | _ -> None
  in
  match fields with
  | Some (scheme, Some iterations, Some salt, Some hash)
    when iterations >= 1 && salt <> "" && String.length hash = hash_length ->
    if iterations > max_iterations then Error (`Too_many_iterations iterations)
    else Ok { scheme; iterations; salt; hash }
  | _ -> Error `Malformed_hash

(* The work never waits for anything, so it takes a whole worker. *)
let run_on pool work = Eio.Executor_pool.submit_exn pool ~weight:1.0 work

let hash ~pool ?(iterations = default_iterations) password =
  if iterations < 1 || iterations > max_iterations then
    invalid_arg
      (Printf.sprintf "Password.hash: iterations must be between 1 and %d" max_iterations);
  run_on pool (fun () ->
    let salt = Kirin.Secure_random.random_string salt_length in
    let hash = derive Rfc_8018 ~password ~salt ~iterations in
    Printf.sprintf "$%s$i=%d,l=%d$%s$%s" id iterations hash_length (to_b64 salt) (to_b64 hash))

let verify ~pool password stored =
  Result.map
    (fun { scheme; iterations; salt; hash } ->
      run_on pool (fun () -> Kirin.Secret.equal hash (derive scheme ~password ~salt ~iterations)))
    (parse stored)

let needs_rehash ?(iterations = default_iterations) stored =
  match parse stored with
  | Ok { scheme = Rfc_8018; iterations = used; _ } -> used < iterations
  | Ok { scheme = Unnumbered; _ } | Error _ -> true

(** {1 Strength Checking} *)

(** Password strength level *)
type strength = Weak | Fair | Good | Strong

(** Check password strength *)
let check_strength password =
  let len = String.length password in
  let has_lower = String.exists (fun c -> c >= 'a' && c <= 'z') password in
  let has_upper = String.exists (fun c -> c >= 'A' && c <= 'Z') password in
  let has_digit = String.exists (fun c -> c >= '0' && c <= '9') password in
  let has_special = String.exists (fun c ->
    not (c >= 'a' && c <= 'z') &&
    not (c >= 'A' && c <= 'Z') &&
    not (c >= '0' && c <= '9')
  ) password in

  let score =
    (if len >= 8 then 1 else 0) +
    (if len >= 12 then 1 else 0) +
    (if has_lower then 1 else 0) +
    (if has_upper then 1 else 0) +
    (if has_digit then 1 else 0) +
    (if has_special then 1 else 0)
  in

  match score with
  | 0 | 1 | 2 -> Weak
  | 3 -> Fair
  | 4 | 5 -> Good
  | _ -> Strong

(** Get strength as string *)
let strength_to_string = function
  | Weak -> "weak"
  | Fair -> "fair"
  | Good -> "good"
  | Strong -> "strong"
