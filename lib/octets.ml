(** Bytes from outside that stand for text. *)

let to_utf_8 bytes =
  if String.is_valid_utf_8 bytes then bytes
  else begin
    let text = Buffer.create (String.length bytes) in
    let rec from i =
      if i < String.length bytes then begin
        let decoded = String.get_utf_8_uchar bytes i in
        Buffer.add_utf_8_uchar text (Uchar.utf_decode_uchar decoded);
        from (i + Uchar.utf_decode_length decoded)
      end
    in
    from 0;
    Buffer.contents text
  end

let hexadecimal = function
  | '0' .. '9' as c -> Some (Char.code c - Char.code '0')
  | 'a' .. 'f' as c -> Some (Char.code c - Char.code 'a' + 10)
  | 'A' .. 'F' as c -> Some (Char.code c - Char.code 'A' + 10)
  | _ -> None

let escaped_byte text i =
  if i + 2 < String.length text && text.[i] = '%' then
    match hexadecimal text.[i + 1], hexadecimal text.[i + 2] with
    | Some high, Some low -> Some (Char.chr ((high * 16) + low))
    | None, _ | _, None -> None
  else None

let escape ~plain text =
  let escaped = Buffer.create (String.length text) in
  String.iter
    (fun c ->
      if plain c then Buffer.add_char escaped c
      else Printf.bprintf escaped "%%%02X" (Char.code c))
    text;
  Buffer.contents escaped
