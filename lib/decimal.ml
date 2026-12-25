(* The number is 0.DIGITS * 10^point. [digits] has no zero at either end and
   is empty for zero, which is never negative. *)
type t = { negative : bool; digits : string; point : int }

(* Enough significant digits to tell any two floats apart. *)
let max_significant_digits = 17

let without_trailing_zeros digits =
  let rec length n = if n > 0 && digits.[n - 1] = '0' then length (n - 1) else n in
  String.sub digits 0 (length (String.length digits))

let of_float f =
  if not (Float.is_finite f) then None
  else
    let magnitude = Float.abs f in
    let rec shortest significant =
      let text = Printf.sprintf "%.*e" (significant - 1) magnitude in
      if significant = max_significant_digits || Float.equal (float_of_string text) magnitude
      then text
      else shortest (significant + 1)
    in
    (* "1.25e+01" *)
    let text = shortest 1 in
    let e = String.index text 'e' in
    let digits =
      String.sub text 0 e |> String.split_on_char '.' |> String.concat ""
      |> without_trailing_zeros
    in
    let exponent = int_of_string (String.sub text (e + 1) (String.length text - e - 1)) in
    if digits = "" then Some { negative = false; digits; point = 0 }
    else Some { negative = Float.sign_bit f; digits; point = exponent + 1 }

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
