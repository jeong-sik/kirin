(* The white space of Unicode outside of ASCII, and the spaces without a width. The
   joiners U+200C and U+200D are not here: Persian and Hindi words need them. *)
let is_one c =
  match Uchar.to_int c with
  | 0x85 | 0xa0 | 0x1680 | 0x2028 | 0x2029 | 0x202f | 0x205f | 0x2060 | 0x3000 | 0xfeff -> true
  | code -> 0x2000 <= code && code <= 0x200b

let find text =
  let rec from i =
    if i >= String.length text then None
    else
      let decoded = String.get_utf_8_uchar text i in
      let c = Uchar.utf_decode_uchar decoded in
      if is_one c then Some c else from (i + Uchar.utf_decode_length decoded)
  in
  from 0
