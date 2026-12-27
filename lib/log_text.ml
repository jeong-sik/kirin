let max_length = 8192
let max_from_client = 512

let cut ~at text =
  let more = String.length text - at in
  if more <= 0 then text
  else Printf.sprintf "%s ... (%d more bytes)" (String.sub text 0 at) more

(* What does something in a terminal instead of being shown: C0, DEL, C1, the ends of
   lines and paragraphs, and what turns around the text that follows. *)
let is_order = function
  | code when code < 0x20 -> true
  | code when 0x7F <= code && code < 0xA0 -> true
  | code when 0x2028 <= code && code <= 0x202E -> true
  | code -> 0x2066 <= code && code <= 0x2069

(* These stay as they are. Most texts have no others, so they are copied together. *)
let is_plain ~in_quotes = function
  | '"' | '\\' -> not in_quotes
  | char -> ' ' <= char && char <= '~'

let escape buffer ~in_quotes text =
  let text = cut ~at:max_length text in
  let length = String.length text in
  let rec end_of_plain i =
    if i < length && is_plain ~in_quotes text.[i] then end_of_plain (i + 1) else i
  in
  let rec from start =
    let i = end_of_plain start in
    Buffer.add_substring buffer text start (i - start);
    if i < length then begin
      let decoded = String.get_utf_8_uchar text i in
      (* U+FFFD for what is not UTF-8. *)
      let char = Uchar.utf_decode_uchar decoded in
      (match Uchar.to_int char with
       | 0x09 -> Buffer.add_string buffer "\\t"
       | 0x0A -> Buffer.add_string buffer "\\n"
       | 0x0D -> Buffer.add_string buffer "\\r"
       | 0x22 -> Buffer.add_string buffer "\\\""
       | 0x5C -> Buffer.add_string buffer "\\\\"
       | code when is_order code -> Printf.bprintf buffer "\\u%04x" code
       | _ -> Buffer.add_utf_8_uchar buffer char);
      from (i + Uchar.utf_decode_length decoded)
    end
  in
  from 0

let add buffer text = escape buffer ~in_quotes:false text

let add_quoted buffer text =
  Buffer.add_char buffer '"';
  escape buffer ~in_quotes:true text;
  Buffer.add_char buffer '"'

let add_separated buffer add items =
  List.iteri
    (fun i item ->
      if i > 0 then Buffer.add_char buffer ',';
      add item)
    items

let rec add_json buffer (value : Yojson.Safe.t) =
  match value with
  | `String text -> add_quoted buffer text
  | `Float number when not (Float.is_finite number) ->
    add_quoted buffer (Float.to_string number)
  | `List items ->
    Buffer.add_char buffer '[';
    add_separated buffer (add_json buffer) items;
    Buffer.add_char buffer ']'
  | `Assoc members ->
    Buffer.add_char buffer '{';
    add_separated buffer
      (fun (name, value) ->
        add_quoted buffer name;
        Buffer.add_char buffer ':';
        add_json buffer value)
      members;
    Buffer.add_char buffer '}'
  | (`Null | `Bool _ | `Int _ | `Intlit _ | `Float _) as simple ->
    Buffer.add_string buffer (Yojson.Safe.to_string simple)

let is_word text =
  let is_plain = function '"' | '=' | '\\' -> false | c -> '!' <= c && c <= '~' in
  text <> "" && String.length text <= max_length && String.for_all is_plain text

let add_value buffer (value : Yojson.Safe.t) =
  match value with
  | `String text when is_word text -> Buffer.add_string buffer text
  | _ -> add_json buffer value
