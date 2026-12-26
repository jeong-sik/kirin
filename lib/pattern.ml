(** Regular expressions as JSON Schema means them.

    An expression becomes a list of states, and matching follows all of them at
    once. No text makes it go back, and none leaves anything behind. The library
    [re] is not used here: its syntaxes read [.] as one byte and [[가-힣]] as a
    set of bytes, and it remembers a new state for each new situation, which for
    [,.{0,80}$] was 157 MB after a text of 30 kB. *)

(** {1 Sets of characters} *)

(* A set is a list of ranges of scalar values, both ends included. *)

let last_scalar = 0x10FFFF
let digit = [ (0x30, 0x39) ]
let word = [ (0x30, 0x39); (0x41, 0x5A); (0x5F, 0x5F); (0x61, 0x7A) ]

let space =
  [ (0x09, 0x0D); (0x20, 0x20); (0xA0, 0xA0); (0x1680, 0x1680); (0x2000, 0x200A);
    (0x2028, 0x2029); (0x202F, 0x202F); (0x205F, 0x205F); (0x3000, 0x3000); (0xFEFF, 0xFEFF) ]

let line_end = [ (0x0A, 0x0A); (0x0D, 0x0D); (0x2028, 0x2029) ]

let complement set =
  let rec gaps start = function
    | [] -> if start > last_scalar then [] else [ (start, last_scalar) ]
    | (low, high) :: rest ->
      let after = gaps (max start (high + 1)) rest in
      if low > start then (start, low - 1) :: after else after
  in
  gaps 0 (List.sort compare set)

(* The same set, sorted and without overlaps. *)
let normal set = complement (complement set)

let rec contains set scalar =
  match set with
  | [] -> false
  | (low, high) :: rest -> (low <= scalar && scalar <= high) || contains rest scalar

(** {1 Matching} *)

type expression =
  | Character of (int * int) list
  | Text_start
  | Text_end
  | Sequence of expression list
  | Choice of expression * expression
  | Repeat of expression * int * int option  (** at least, and at most *)

(* A state is what still has to be matched, and [next] is the state after it. *)
type state =
  | Read of reader
  | Either of int * int
  | At_start of int
  | At_end of int
  | Matched

and reader = { set : (int * int) list; next : int }

type t = { source : string; states : state array; first : int }

let max_states = 10_000

let source pattern = pattern.source

let program source expression =
  let states = Dynarray.create () in
  let add state =
    if Dynarray.length states >= max_states then
      invalid_arg (Printf.sprintf "pattern %S is longer than %d steps" source max_states);
    Dynarray.add_last states state;
    Dynarray.length states - 1
  in
  (* The state that matches [expression] and goes on with [next]. *)
  let rec before next = function
    | Character set -> add (Read { set = normal set; next })
    | Text_start -> add (At_start next)
    | Text_end -> add (At_end next)
    | Sequence expressions -> List.fold_left before next (List.rev expressions)
    | Choice (one, other) ->
      let one = before next one in
      add (Either (one, before next other))
    | Repeat (body, least, Some most) ->
      let rec up_to copies rest =
        if copies = 0 then rest else up_to (copies - 1) (add (Either (before rest body, next)))
      in
      exactly least body (up_to (most - least) next)
    | Repeat (body, least, None) ->
      let loop = add (Either (next, next)) in
      Dynarray.set states loop (Either (before loop body, next));
      exactly least body loop
  and exactly copies body next =
    if copies = 0 then next else exactly (copies - 1) body (before next body)
  in
  let first = before (add Matched) expression in
  { source; states = Dynarray.to_array states; first }

let matches { states; first; source = _ } text =
  let length = String.length text in
  let added_at = Array.make (Array.length states) (-1) in
  (* [readers] and the readers that [state] leads to at byte [at] of the text.
     Raises [Exit] when it leads to the end of the expression. *)
  let rec add at readers state =
    if added_at.(state) = at then readers
    else begin
      added_at.(state) <- at;
      match states.(state) with
      | Read reader -> reader :: readers
      | Either (one, other) -> add at (add at readers one) other
      | At_start next -> if at = 0 then add at readers next else readers
      | At_end next -> if at = length then add at readers next else readers
      | Matched -> raise_notrace Exit
    end
  in
  let rec from at readers =
    (* A match may start here as well. *)
    let readers = add at readers first in
    at < length
    &&
    let decoded = String.get_utf_8_uchar text at in
    let scalar = Uchar.to_int (Uchar.utf_decode_uchar decoded) in
    let at = at + Uchar.utf_decode_length decoded in
    from at
      (List.fold_left
         (fun readers { set; next } -> if contains set scalar then add at readers next else readers)
         [] readers)
  in
  try from 0 [] with Exit -> true

(** {1 Syntax} *)

type cursor = { text : string; scalars : int array; mutable next : int }

(* All of the syntax is ASCII. *)
type symbol = Ascii of char | Other of int | End

let symbol cursor i =
  if i >= Array.length cursor.scalars then End
  else
    let scalar = cursor.scalars.(i) in
    if scalar < 0x80 then Ascii (Char.chr scalar) else Other scalar

let peek cursor = symbol cursor cursor.next

let take cursor =
  let taken = peek cursor in
  cursor.next <- cursor.next + 1;
  taken

let accept cursor char =
  let found = peek cursor = Ascii char in
  if found then cursor.next <- cursor.next + 1;
  found

let refuse cursor why =
  invalid_arg (Printf.sprintf "pattern %S, before character %d: %s" cursor.text (cursor.next + 1) why)

let rec digits cursor ~is_digit =
  match peek cursor with
  | Ascii char when is_digit char ->
    cursor.next <- cursor.next + 1;
    String.make 1 char ^ digits cursor ~is_digit
  | Ascii _ | Other _ | End -> ""

let is_decimal = function '0' .. '9' -> true | _ -> false
let is_hexadecimal = function '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true | _ -> false

(* In a class, a range has a character at each end. *)
type item = One of int | Set of (int * int) list

let set_of_item = function One scalar -> [ (scalar, scalar) ] | Set set -> set

let scalar_of_hexadecimal cursor text =
  match int_of_string_opt ("0x" ^ text) with
  | Some scalar when Uchar.is_valid scalar -> One scalar
  | Some _ | None -> refuse cursor "this is not the number of a Unicode character"

(* [text] of exactly [length] digits, for [\xHH] and [\uHHHH]. *)
let fixed_hexadecimal cursor length =
  let text =
    String.init length (fun _ ->
      match take cursor with
      | Ascii char when is_hexadecimal char -> char
      | Ascii _ | Other _ | End -> refuse cursor "a hexadecimal digit is missing")
  in
  scalar_of_hexadecimal cursor text

(* After a backslash. *)
let escape cursor ~in_class =
  match take cursor with
  | Ascii 'd' -> Set digit
  | Ascii 'D' -> Set (complement digit)
  | Ascii 'w' -> Set word
  | Ascii 'W' -> Set (complement word)
  | Ascii 's' -> Set space
  | Ascii 'S' -> Set (complement space)
  | Ascii 't' -> One 0x09
  | Ascii 'n' -> One 0x0A
  | Ascii 'v' -> One 0x0B
  | Ascii 'f' -> One 0x0C
  | Ascii 'r' -> One 0x0D
  | Ascii '0' when digits cursor ~is_digit:is_decimal = "" -> One 0
  | Ascii 'x' -> fixed_hexadecimal cursor 2
  | Ascii 'u' ->
    if accept cursor '{' then begin
      let scalar = scalar_of_hexadecimal cursor (digits cursor ~is_digit:is_hexadecimal) in
      if accept cursor '}' then scalar else refuse cursor "\\u{ without }"
    end
    else fixed_hexadecimal cursor 4
  | Ascii ('^' | '$' | '\\' | '.' | '*' | '+' | '?' | '(' | ')' | '[' | ']' | '{' | '}' | '|' | '/' as char) ->
    One (Char.code char)
  | Ascii 'b' when in_class -> One 0x08
  | Ascii '-' when in_class -> One (Char.code '-')
  | Ascii char -> refuse cursor (Printf.sprintf "\\%c is not supported" char)
  | Other _ -> refuse cursor "this character needs no backslash"
  | End -> refuse cursor "a backslash at the end"

let class_item cursor =
  match take cursor with
  | Ascii '\\' -> escape cursor ~in_class:true
  | Ascii char -> One (Char.code char)
  | Other scalar -> One scalar
  | End -> refuse cursor "[ without ]"

(* After "[". A "-" is a range between two items, and itself when it is the
   first or the last one. *)
let character_class cursor =
  let is_complement = accept cursor '^' in
  let rec items set =
    if accept cursor ']' then set
    else
      let low = class_item cursor in
      if peek cursor = Ascii '-' && symbol cursor (cursor.next + 1) <> Ascii ']' then begin
        cursor.next <- cursor.next + 1;
        match low, class_item cursor with
        | One low, One high when low <= high -> items ((low, high) :: set)
        | (One _ | Set _), (One _ | Set _) -> refuse cursor "this is not a range"
      end
      else items (set_of_item low @ set)
  in
  let set = items [] in
  if is_complement then complement set else set

(* After "{". *)
let counts cursor =
  let number () =
    match int_of_string_opt (digits cursor ~is_digit:is_decimal) with
    | Some number -> number
    | None -> refuse cursor "a number is missing"
  in
  let least = number () in
  let most =
    if not (accept cursor ',') then Some least
    else if peek cursor = Ascii '}' then None
    else Some (number ())
  in
  if not (accept cursor '}') then refuse cursor "{ without }";
  (match most with
   | Some most when most < least -> refuse cursor "the numbers are in the wrong order"
   | Some _ | None -> ());
  (least, most)

let repeated cursor atom =
  let times least most =
    (* A lazy form changes what is matched, not whether something is. *)
    ignore (accept cursor '?' : bool);
    Repeat (atom, least, most)
  in
  if accept cursor '*' then times 0 None
  else if accept cursor '+' then times 1 None
  else if accept cursor '?' then times 0 (Some 1)
  else if accept cursor '{' then
    let least, most = counts cursor in
    times least most
  else atom

let rec alternatives cursor =
  let first = sequence cursor [] in
  if accept cursor '|' then Choice (first, alternatives cursor) else first

and sequence cursor terms =
  match peek cursor with
  | End | Ascii ('|' | ')') -> Sequence (List.rev terms)
  | Ascii _ | Other _ -> sequence cursor (term cursor :: terms)

and term cursor =
  match take cursor with
  | Ascii '^' -> Text_start
  | Ascii '$' -> Text_end
  | Ascii '(' -> repeated cursor (group cursor)
  | Ascii '.' -> repeated cursor (Character (complement line_end))
  | Ascii '[' -> repeated cursor (Character (character_class cursor))
  | Ascii '\\' -> repeated cursor (Character (set_of_item (escape cursor ~in_class:false)))
  | Ascii ('*' | '+' | '?' | '{') -> refuse cursor "nothing to repeat"
  | Ascii (']' | '}' as char) -> refuse cursor (Printf.sprintf "%c needs a backslash" char)
  | Ascii char -> repeated cursor (Character (set_of_item (One (Char.code char))))
  | Other scalar -> repeated cursor (Character (set_of_item (One scalar)))
  | End -> refuse cursor "the expression ends here"

(* After "(". *)
and group cursor =
  if accept cursor '?' && not (accept cursor ':') then
    refuse cursor "of the groups that start with (? only (?: is supported";
  let inside = alternatives cursor in
  if accept cursor ')' then inside else refuse cursor "( without )"

let scalars text =
  let rec from i =
    if i >= String.length text then []
    else
      let decoded = String.get_utf_8_uchar text i in
      Uchar.to_int (Uchar.utf_decode_uchar decoded) :: from (i + Uchar.utf_decode_length decoded)
  in
  Array.of_list (from 0)

let compile text =
  if not (String.is_valid_utf_8 text) then invalid_arg (Printf.sprintf "pattern %S is not UTF-8" text);
  let cursor = { text; scalars = scalars text; next = 0 } in
  let expression = alternatives cursor in
  if peek cursor <> End then refuse cursor ") without (";
  program text expression
