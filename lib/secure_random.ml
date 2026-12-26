(** Cryptographically secure random values read from the OS CSPRNG. *)

let urandom_path = "/dev/urandom"

(* The descriptor is read-only, so a failing close loses no data. Ignoring
   the error keeps [Fun.protect]'s finally from raising, which would replace
   the original exception with [Fun.Finally_raised]. *)
let close_ignoring_errors fd =
  try Unix.close fd with Unix.Unix_error _ -> ()

let read_exactly fd buf =
  let len = Bytes.length buf in
  let rec loop off =
    if off < len then begin
      let n = Unix.read fd buf off (len - off) in
      if n <= 0 then
        failwith "Secure_random.random_bytes: short read from /dev/urandom";
      loop (off + n)
    end
  in
  loop 0

let random_bytes len =
  if len < 0 then invalid_arg "Secure_random.random_bytes: negative length";
  let buf = Bytes.create len in
  if len > 0 then begin
    let fd = Unix.openfile urandom_path [Unix.O_RDONLY; Unix.O_CLOEXEC] 0 in
    Fun.protect
      ~finally:(fun () -> close_ignoring_errors fd)
      (fun () -> read_exactly fd buf)
  end;
  buf

let random_string len = Bytes.unsafe_to_string (random_bytes len)

let random_base64url len =
  Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet
    (random_string len)

let hex_digits = "0123456789abcdef"

let random_hex len =
  let raw = random_bytes len in
  String.init (2 * len) (fun i ->
    let byte = Char.code (Bytes.get raw (i / 2)) in
    let nibble = if i land 1 = 0 then byte lsr 4 else byte land 0xf in
    hex_digits.[nibble])
