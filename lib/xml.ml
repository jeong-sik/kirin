type t =
  | Text of string
  | Element of string * (string * string) list * t list

let text s = Text s

(* A part of what https://www.w3.org/TR/xml/#NT-Name allows. *)
let is_name name =
  let can_begin = function 'a' .. 'z' | 'A' .. 'Z' | '_' | ':' -> true | _ -> false in
  let can_follow c = can_begin c || match c with '0' .. '9' | '-' | '.' -> true | _ -> false in
  name <> "" && can_begin name.[0] && String.for_all can_follow name

let el name attributes content =
  let check name =
    if not (is_name name) then invalid_arg (Printf.sprintf "Kirin.Xml: %S is not a name" name)
  in
  let names = List.map fst attributes in
  List.iter check (name :: names);
  if List.compare_lengths (List.sort_uniq String.compare names) names <> 0 then
    invalid_arg (Printf.sprintf "Kirin.Xml: an attribute of %S is there twice" name);
  Element (name, attributes, content)

(* https://www.w3.org/TR/xml/#charsets *)
let is_allowed c =
  match Uchar.to_int c with
  | 0x9 | 0xA | 0xD -> true
  | code -> (code >= 0x20 && code <= 0xD7FF) || (code >= 0xE000 && code <= 0xFFFD) || code >= 0x10000

(* A reader makes a space of a line break in an attribute, and a line feed of a carriage
   return anywhere, unless they are written as numbers. *)
let add_escaped ~is_attribute out s =
  let add c =
    match Uchar.to_int c with
    | 0x26 -> Buffer.add_string out "&amp;"
    | 0x3C -> Buffer.add_string out "&lt;"
    | 0x3E -> Buffer.add_string out "&gt;"
    | 0x22 -> Buffer.add_string out "&quot;"
    | 0xD -> Buffer.add_string out "&#13;"
    | (0x9 | 0xA) as code when is_attribute -> Printf.bprintf out "&#%d;" code
    | _ -> Buffer.add_utf_8_uchar out (if is_allowed c then c else Uchar.rep)
  in
  let rec from i =
    if i < String.length s then begin
      (* What is not UTF-8 is decoded as U+FFFD. *)
      let decoded = String.get_utf_8_uchar s i in
      add (Uchar.utf_decode_uchar decoded);
      from (i + Uchar.utf_decode_length decoded)
    end
  in
  from 0

let rec write out = function
  | Text s -> add_escaped ~is_attribute:false out s
  | Element (name, attributes, content) ->
    let add_attribute (name, value) =
      Printf.bprintf out " %s=\"" name;
      add_escaped ~is_attribute:true out value;
      Buffer.add_char out '"'
    in
    Printf.bprintf out "<%s" name;
    List.iter add_attribute attributes;
    if content = [] then Buffer.add_string out "/>"
    else begin
      Buffer.add_char out '>';
      List.iter (write out) content;
      Printf.bprintf out "</%s>" name
    end

let usual_size = 1024

let document name attributes content =
  let out = Buffer.create usual_size in
  Buffer.add_string out "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n";
  write out (el name attributes content);
  Buffer.add_char out '\n';
  Buffer.contents out
