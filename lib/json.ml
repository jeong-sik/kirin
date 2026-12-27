(** JSON text to values, strictly as RFC 8259 defines it, and values to text. *)

type reason =
  | Unexpected_end
  | Unexpected_character of char
  | Invalid_escape
  | Invalid_utf8
  | Number_out_of_range
  | Too_deep of { max_depth : int }

type error = { offset : int; reason : reason }

let error_message { offset; reason } =
  let what =
    match reason with
    | Unexpected_end -> "the text ends too early"
    | Unexpected_character c -> Printf.sprintf "unexpected %C" c
    | Invalid_escape -> "invalid escape sequence"
    | Invalid_utf8 -> "not valid UTF-8"
    | Number_out_of_range -> "number out of range"
    | Too_deep { max_depth } ->
      Printf.sprintf "more than %d arrays and objects inside each other" max_depth
  in
  Printf.sprintf "byte %d: %s" offset what

let default_max_depth = 128

exception Refused of error

let refuse offset reason = raise_notrace (Refused { offset; reason })

let is_high_surrogate code = code >= 0xD800 && code <= 0xDBFF
let is_low_surrogate code = code >= 0xDC00 && code <= 0xDFFF

(* A recursive descent over the text in one pass. The depth limit stops at the
   first bracket too many, before anything inside it is read, so it bounds both
   the stack and the work.

   [peek] answers NUL at the end of the text. NUL is not allowed anywhere in
   JSON text, so every caller ends up in [unexpected], which tells the two
   apart. *)
let parse ?(max_depth = default_max_depth) text =
  let length = String.length text in
  let pos = ref 0 in
  let peek () = if !pos < length then text.[!pos] else '\000' in
  let unexpected () =
    if !pos < length then refuse !pos (Unexpected_character text.[!pos])
    else refuse length Unexpected_end
  in
  let expect c = if Char.equal (peek ()) c then incr pos else unexpected () in
  let rec skip_space () =
    match peek () with
    | ' ' | '\t' | '\n' | '\r' -> incr pos; skip_space ()
    | _ -> ()
  in
  let literal word value = String.iter expect word; value in
  let rec skip_digits () =
    match peek () with
    | '0' .. '9' -> incr pos; skip_digits ()
    | _ -> ()
  in
  let one_or_more_digits () =
    match peek () with
    | '0' .. '9' -> skip_digits ()
    | _ -> unexpected ()
  in
  let number () =
    let start = !pos in
    if Char.equal (peek ()) '-' then incr pos;
    if Char.equal (peek ()) '0' then incr pos else one_or_more_digits ();
    let integer_end = !pos in
    if Char.equal (peek ()) '.' then begin
      incr pos;
      one_or_more_digits ()
    end;
    (match peek () with
     | 'e' | 'E' ->
       incr pos;
       (match peek () with '+' | '-' -> incr pos | _ -> ());
       one_or_more_digits ()
     | _ -> ());
    let digits = String.sub text start (!pos - start) in
    if !pos = integer_end then
      match int_of_string_opt digits with
      | Some i -> `Int i
      | None -> `Intlit digits
    else
      let f = float_of_string digits in
      if Float.is_finite f then `Float f else refuse start Number_out_of_range
  in
  let hex_digit () =
    let digit =
      match peek () with
      | '0' .. '9' as c -> Char.code c - Char.code '0'
      | 'a' .. 'f' as c -> Char.code c - Char.code 'a' + 10
      | 'A' .. 'F' as c -> Char.code c - Char.code 'A' + 10
      | _ -> unexpected ()
    in
    incr pos;
    digit
  in
  let four_hex_digits () =
    let rec read code left =
      if left = 0 then code else read ((code * 16) + hex_digit ()) (left - 1)
    in
    read 0 4
  in
  let unescaped = Buffer.create 64 in
  (* [pos] is at the character after the backslash. *)
  let escape () =
    let start = !pos - 1 in
    let invalid () = if !pos < length then refuse start Invalid_escape else unexpected () in
    let add c = incr pos; Buffer.add_char unescaped c in
    match peek () with
    | ('"' | '\\' | '/') as c -> add c
    | 'b' -> add '\b'
    | 'f' -> add '\012'
    | 'n' -> add '\n'
    | 'r' -> add '\r'
    | 't' -> add '\t'
    | 'u' ->
      incr pos;
      let code = four_hex_digits () in
      let code =
        if is_high_surrogate code then begin
          if Char.equal (peek ()) '\\' then incr pos else invalid ();
          if Char.equal (peek ()) 'u' then incr pos else invalid ();
          let low = four_hex_digits () in
          if not (is_low_surrogate low) then refuse start Invalid_escape;
          0x10000 + ((code - 0xD800) lsl 10) + (low - 0xDC00)
        end
        else code
      in
      if Uchar.is_valid code then Buffer.add_utf_8_uchar unescaped (Uchar.of_int code)
      else refuse start Invalid_escape
    | _ -> invalid ()
  in
  (* [pos] is after the opening quote. [chunk] is where the text not yet copied
     to [unescaped] starts. *)
  let string () =
    Buffer.clear unescaped;
    let rec scan chunk =
      match peek () with
      | '"' ->
        let last = String.sub text chunk (!pos - chunk) in
        incr pos;
        if Buffer.length unescaped = 0 then last
        else begin
          Buffer.add_string unescaped last;
          Buffer.contents unescaped
        end
      | '\\' ->
        Buffer.add_substring unescaped text chunk (!pos - chunk);
        incr pos;
        escape ();
        scan !pos
      | '\000' .. '\031' -> unexpected ()
      | '\032' .. '\127' -> incr pos; scan chunk
      | '\128' .. '\255' ->
        let decoded = String.get_utf_8_uchar text !pos in
        if not (Uchar.utf_decode_is_valid decoded) then refuse !pos Invalid_utf8;
        pos := !pos + Uchar.utf_decode_length decoded;
        scan chunk
    in
    scan !pos
  in
  let rec value depth : Yojson.Safe.t =
    skip_space ();
    match peek () with
    | '{' -> open_bracket depth; `Assoc (sequence '}' (fun () -> member (depth + 1)))
    | '[' -> open_bracket depth; `List (sequence ']' (fun () -> value (depth + 1)))
    | '"' -> incr pos; `String (string ())
    | '-' | '0' .. '9' -> number ()
    | 't' -> literal "true" (`Bool true)
    | 'f' -> literal "false" (`Bool false)
    | 'n' -> literal "null" `Null
    | _ -> unexpected ()
  and open_bracket depth =
    if depth >= max_depth then refuse !pos (Too_deep { max_depth });
    incr pos
  and member depth =
    skip_space ();
    expect '"';
    let name = string () in
    skip_space ();
    expect ':';
    (name, value depth)
  (* The items up to [closing], with commas between them. *)
  and sequence : 'a. char -> (unit -> 'a) -> 'a list = fun closing item ->
    let rec more items =
      let items = item () :: items in
      skip_space ();
      match peek () with
      | ',' -> incr pos; more items
      | c when Char.equal c closing -> incr pos; List.rev items
      | _ -> unexpected ()
    in
    skip_space ();
    if Char.equal (peek ()) closing then begin incr pos; [] end else more []
  in
  match
    let json = value 0 in
    skip_space ();
    if !pos < length then unexpected () else json
  with
  | json -> Ok json
  | exception Refused error -> Error error

(* {1 Writing} *)

let add_escape out code = Printf.bprintf out "\\u%04x" code

(* The first code point that takes two escapes, one for each half of a surrogate pair. *)
let first_astral = 0x10000

let add_character ~plain out character =
  let code = Uchar.to_int character in
  if plain code then Buffer.add_utf_8_uchar out character
  else if code < first_astral then add_escape out code
  else begin
    let above = code - first_astral in
    add_escape out (0xD800 lor (above lsr 10));
    add_escape out (0xDC00 lor (above land 0x3FF))
  end

(* [json] with escapes for the characters that are not [plain]. All of these are inside of
   strings: the rest of a JSON text is brackets, commas, colons, digits and three words. A
   text that needs none, as most do, is not copied. *)
let with_escapes ~plain json =
  let length = String.length json and out = Buffer.create 16 in
  (* What comes before [start] is in [out] already. From there to [i], all stays as it is. *)
  let rec from start i =
    if i = length then
      if start = 0 then json
      else begin
        Buffer.add_substring out json start (length - start);
        Buffer.contents out
      end
    else if json.[i] < '\128' && plain (Char.code json.[i]) then from start (i + 1)
    else begin
      let decoded = String.get_utf_8_uchar json i in
      let character = Uchar.utf_decode_uchar decoded in
      let next = i + Uchar.utf_decode_length decoded in
      if Uchar.utf_decode_is_valid decoded && plain (Uchar.to_int character) then from start next
      else begin
        Buffer.add_substring out json start (i - start);
        add_character ~plain out character;
        from next next
      end
    end
  in
  from 0 0

(* [<], [>] and [&], and two that ended a line in JavaScript before 2019, also inside of a
   string. *)
let for_script value =
  with_escapes (Yojson.Safe.to_string value)
    ~plain:(function 0x3C | 0x3E | 0x26 | 0x2028 | 0x2029 -> false | _ -> true)

let is_printable_ascii code = code >= Char.code ' ' && code <= Char.code '~'
let for_header value = with_escapes (Yojson.Safe.to_string value) ~plain:is_printable_ascii
