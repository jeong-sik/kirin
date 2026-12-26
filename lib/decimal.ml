(* The number is 0.DIGITS * 10^point. [digits] has no zero at either end and
   is empty for zero, which is never negative. *)
type t = { negative : bool; digits : string; point : int }

let make ~negative ~digits ~point =
  let length = String.length digits in
  let rec zeros_before i = if i < length && digits.[i] = '0' then zeros_before (i + 1) else i in
  let rec zeros_after i = if digits.[i - 1] = '0' then zeros_after (i - 1) else i in
  let first = zeros_before 0 in
  if first = length then { negative = false; digits = ""; point = 0 }
  else
    { negative; digits = String.sub digits first (zeros_after length - first); point = point - first }

(* A decimal number with 15 digits is still the same after it was a float. So
   if [f] can be written with fewer, its 15 digits are those and zeros. *)
let sure_digits = 15

(* Enough digits to tell any two floats apart. *)
let max_digits = 17

let of_float f =
  if not (Float.is_finite f) then None
  else
    let magnitude = Float.abs f in
    let rec shortest count =
      let text = Printf.sprintf "%.*e" (count - 1) magnitude in
      if count = max_digits || Float.equal (float_of_string text) magnitude then text
      else shortest (count + 1)
    in
    (* "1.25e+01". Floats below [Float.min_float] have fewer sure digits. *)
    let text = shortest (if magnitude < Float.min_float then 1 else sure_digits) in
    let e = String.index text 'e' in
    let digits = String.concat "" (String.split_on_char '.' (String.sub text 0 e)) in
    let exponent = int_of_string (String.sub text (e + 1) (String.length text - e - 1)) in
    Some (make ~negative:(Float.sign_bit f) ~digits ~point:(exponent + 1))

let round ~fraction_digits t =
  let kept = t.point + fraction_digits in
  if kept >= String.length t.digits then t
  else if kept < 0 then make ~negative:false ~digits:"" ~point:0
  else begin
    (* The zero in front takes the carry of 9.99. *)
    let digits = Bytes.of_string ("0" ^ String.sub t.digits 0 kept) in
    let rec add_one i =
      match Bytes.get digits i with
      | '9' ->
        Bytes.set digits i '0';
        add_one (i - 1)
      | digit -> Bytes.set digits i (Char.chr (Char.code digit + 1))
    in
    if t.digits.[kept] >= '5' then add_one kept;
    make ~negative:t.negative ~digits:(Bytes.to_string digits) ~point:(t.point + 1)
  end

let is_negative t = t.negative

let integer_part { digits; point; negative = _ } =
  let length = String.length digits in
  if point <= 0 then "0"
  else if point < length then String.sub digits 0 point
  else digits ^ String.make (point - length) '0'

let fraction_part { digits; point; negative = _ } =
  let length = String.length digits in
  if point >= length then ""
  else if point >= 0 then String.sub digits point (length - point)
  else String.make (-point) '0' ^ digits

let to_string t =
  let sign = if t.negative then "-" else "" in
  match fraction_part t with
  | "" -> sign ^ integer_part t
  | fraction -> String.concat "" [ sign; integer_part t; "."; fraction ]
