type attribute = (string * string) option

type t =
  | Text of string
  | Raw of string
  | Group of t list
  | Void of { name : string; attributes : attribute list }
  | Element of { name : string; attributes : attribute list; content : t list }

(* Browsers read names of attributes without regard to case. *)
let same_name a b = String.equal (String.lowercase_ascii a) (String.lowercase_ascii b)

(* Browsers take the first of two attributes with one name, and drop the other. Here the
   last one counts, and classes add up. *)
let rec one_per_name = function
  | [] -> []
  | None :: rest -> one_per_name rest
  | Some (name, value) :: rest -> (
    let later = one_per_name rest in
    match List.partition (fun (other, _) -> same_name name other) later with
    | [], _ -> (name, value) :: later
    | (_, more) :: _, others when same_name name "class" -> (name, value ^ " " ^ more) :: others
    | _ :: _, others -> (name, value) :: others)

let write_attribute out (name, value) =
  Buffer.add_char out ' ';
  Buffer.add_string out name;
  Buffer.add_string out "=\"";
  Html_text.add_escaped out value;
  Buffer.add_char out '"'

let write_start_tag out name attributes =
  Buffer.add_char out '<';
  Buffer.add_string out name;
  List.iter (write_attribute out) (one_per_name attributes);
  Buffer.add_char out '>'

let write_end_tag out name =
  Buffer.add_string out "</";
  Buffer.add_string out name;
  Buffer.add_char out '>'

let rec write out = function
  | Text text -> Html_text.add_escaped out text
  | Raw html -> Buffer.add_string out html
  | Group parts -> List.iter (write out) parts
  | Void { name; attributes } -> write_start_tag out name attributes
  | Element { name; attributes; content } ->
    write_start_tag out name attributes;
    List.iter (write out) content;
    write_end_tag out name

let to_string t =
  let out = Buffer.create 1024 in
  write out t;
  Buffer.contents out
