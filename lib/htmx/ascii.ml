let address text =
  let out = Buffer.create (String.length text) in
  String.iter
    (function
      | '!' .. '~' as c -> Buffer.add_char out c
      | c -> Printf.bprintf out "%%%02X" (Char.code c))
    text;
  Buffer.contents out

(* https://www.w3.org/TR/css-syntax-3/#consume-escaped-code-point *)
let selector text =
  let out = Buffer.create (String.length text) in
  let rec from i =
    if i < String.length text then begin
      let decoded = String.get_utf_8_uchar text i in
      if text.[i] < '\128' then Buffer.add_char out text.[i]
      else Printf.bprintf out "\\%x " (Uchar.to_int (Uchar.utf_decode_uchar decoded));
      from (i + Uchar.utf_decode_length decoded)
    end
  in
  from 0;
  Buffer.contents out
