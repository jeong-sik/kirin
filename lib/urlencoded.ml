(** [name=value] pairs as the URL standard reads them.
    https://url.spec.whatwg.org/#urlencoded-parsing *)

type error = Too_many_fields of { max_fields : int }

let error_message (Too_many_fields { max_fields }) =
  Printf.sprintf "more than %d fields" max_fields

let default_max_fields = 1000

let hex_value = function
  | '0' .. '9' as c -> Some (Char.code c - Char.code '0')
  | 'a' .. 'f' as c -> Some (Char.code c - Char.code 'a' + 10)
  | 'A' .. 'F' as c -> Some (Char.code c - Char.code 'A' + 10)
  | _ -> None

(* [bytes] with U+FFFD in place of what is not UTF-8. *)
let decode_utf_8 bytes =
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

let decode encoded =
  let length = String.length encoded in
  let bytes = Buffer.create length in
  let rec from i =
    if i < length then
      match encoded.[i] with
      | '+' -> Buffer.add_char bytes ' '; from (i + 1)
      | '%' as percent ->
        let digit offset = if i + offset < length then hex_value encoded.[i + offset] else None in
        (match digit 1, digit 2 with
         | Some high, Some low ->
           Buffer.add_char bytes (Char.chr ((high * 16) + low));
           from (i + 3)
         | (None | Some _), _ -> Buffer.add_char bytes percent; from (i + 1))
      | c -> Buffer.add_char bytes c; from (i + 1)
  in
  from 0;
  decode_utf_8 (Buffer.contents bytes)

let pair field =
  match String.index_opt field '=' with
  | None -> (decode field, "")
  | Some i ->
    ( decode (String.sub field 0 i),
      decode (String.sub field (i + 1) (String.length field - i - 1)) )

let parse ?(max_fields = default_max_fields) text =
  let length = String.length text in
  let rec from start count pairs =
    if start >= length then Ok (List.rev pairs)
    else
      let stop = Option.value (String.index_from_opt text start '&') ~default:length in
      if stop = start then from (stop + 1) count pairs
      else if count >= max_fields then Error (Too_many_fields { max_fields })
      else
        from (stop + 1) (count + 1) (pair (String.sub text start (stop - start)) :: pairs)
  in
  from 0 0 []
