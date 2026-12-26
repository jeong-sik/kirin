(* What cannot be in the name of a file. A program that does not know that a slash means
   nothing here would write into another directory. *)
let is_forbidden = function '/' | '\\' | '\x7f' -> true | c -> c < ' '

(* What every program reads the same way in a quoted string: some take a percent sign
   for an escape (RFC 6266, appendix D). *)
let is_plain = function '"' | '%' -> false | c -> c >= ' ' && c < '\x7f'

(* One [_] for each character, however many bytes it has. The bytes of UTF-8
   after the first one are 0x80 to 0xBF. *)
let in_ascii name =
  let text = Buffer.create (String.length name) in
  String.iter
    (fun c ->
      if is_plain c then Buffer.add_char text c
      else if c < '\x80' || c > '\xbf' then Buffer.add_char text '_')
    name;
  Buffer.contents text

(* The attr-char of RFC 8187, 3.2.1. *)
let is_attribute_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true
  | '!' | '#' | '$' | '&' | '+' | '-' | '.' | '^' | '_' | '`' | '|' | '~' -> true
  | _ -> false

let attachment name =
  let name = String.map (fun c -> if is_forbidden c then '_' else c) (Octets.to_utf_8 name) in
  let quoted = Printf.sprintf "attachment; filename=\"%s\"" (in_ascii name) in
  if String.for_all is_plain name then quoted
  else quoted ^ "; filename*=UTF-8''" ^ Octets.escape ~plain:is_attribute_char name
