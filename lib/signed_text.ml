type key = { current : string; previous : string list }

(* The output length of SHA-256. RFC 2104 section 3 discourages a shorter HMAC
   key. *)
let min_key_length = 32

let key ?(previous = []) current =
  if List.exists (fun k -> String.length k < min_key_length) (current :: previous) then
    invalid_arg (Printf.sprintf "Signed.key: a key needs %d bytes or more" min_key_length);
  { current; previous }

type t = { kind : string; name : string; key : key; valid_for : int }

let make ~kind ~key ~valid_for name =
  if valid_for <= 0 then
    invalid_arg (Printf.sprintf "Signed.make: %S: valid_for is not positive" name);
  { kind; name; key; valid_for }

(* Each field goes in after its length, so that no two different lists of fields
   sign the same bytes. *)
let signature t ~secret ~set_at ~valid_for value =
  [ t.kind; t.name; set_at; valid_for; value ]
  |> List.concat_map (fun field -> [ string_of_int (String.length field); ":"; field ])
  |> Digestif.SHA256.hmacv_string ~key:secret
  |> Digestif.SHA256.to_raw_string
  |> Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet

let time = function
  | Some clock -> Eio.Time.now clock
  | None -> Time_compat.now ()

(* The time is rounded up, so that no text ends early. *)
let write ?clock t value =
  let set_at = string_of_int (int_of_float (Float.ceil (time clock))) in
  let valid_for = string_of_int t.valid_for in
  let signature = signature t ~secret:t.key.current ~set_at ~valid_for value in
  String.concat "." [ set_at; valid_for; signature; value ]

(* How far the clock of another server may be ahead, in seconds. Kerberos
   recommends the same (RFC 4120 section 8.2). *)
let clock_skew = 300.

let read ?clock t text =
  match String.split_on_char '.' text with
  | set_at :: valid_for :: given :: (_ :: _ as rest) -> (
    let value = String.concat "." rest in
    let signed_with secret =
      Secret.equal given (signature t ~secret ~set_at ~valid_for value)
    in
    match int_of_string_opt set_at, int_of_string_opt valid_for with
    | Some set_at, Some valid_for
      when List.exists signed_with (t.key.current :: t.key.previous) ->
      let age = time clock -. float_of_int set_at in
      (* The declaration may have changed since. The shorter time counts. *)
      if age >= -.clock_skew && age < float_of_int (min valid_for t.valid_for) then
        Ok (set_at, value)
      else Error `Expired
    | (Some _ | None), (Some _ | None) -> Error `Invalid)
  | [] | [ _ ] | [ _; _ ] | [ _; _; _ ] -> Error `Invalid
