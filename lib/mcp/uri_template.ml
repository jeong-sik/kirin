type variable = { name : string; takes_all : bool; after : string  (* the text up to the next one *) }
type t = { start : string; variables : variable list }

let is_name_character = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false
let is_name name = name <> "" && String.for_all is_name_character name

let parse template =
  let refuse why = invalid_arg (Printf.sprintf "Mcp.template: %S: %s" template why) in
  (* [name}and so on] *)
  let variable text =
    match String.split_on_char '}' text with
    | [ expression; after ] ->
      let takes_all = String.starts_with ~prefix:"+" expression in
      let name = if takes_all then String.sub expression 1 (String.length expression - 1) else expression in
      if not (is_name name) then refuse "a variable is {name} or {+name}, with letters, digits and _";
      { name; takes_all; after }
    | _ -> refuse "the braces do not match"
  in
  let rec check = function
    | [] -> refuse "it has no variable"
    | [ { takes_all = true; after; _ } ] when after <> "" -> refuse "{+name} has to be the end"
    | [ _ ] -> ()
    | { takes_all = true; _ } :: _ -> refuse "{+name} has to be the end"
    | { after = ""; _ } :: _ -> refuse "nobody can tell where a variable ends when another one follows"
    | _ :: variables -> check variables
  in
  match String.split_on_char '{' template with
  | [] -> refuse "it is empty"
  | start :: variables ->
    if String.contains start '}' then refuse "the braces do not match";
    let variables = List.map variable variables in
    check variables;
    { start; variables }

let variables t = List.map (fun variable -> variable.name) t.variables

let find text part ~from =
  let last = String.length text - String.length part in
  let rec at i =
    if i > last then None
    else if String.sub text i (String.length part) = part then Some i
    else at (i + 1)
  in
  at from

(* A variable ends where the text after it is found first. If the rest does not
   fit from there on, it fits from no later place either: whatever a later place
   would leave to this variable, the next one can have. *)
let values t uri =
  let rec read at = function
    | [] -> if at = String.length uri then Some [] else None
    | { name; takes_all; after } :: variables ->
      let ends =
        match variables with
        | [] when String.ends_with ~suffix:after uri -> Some (String.length uri - String.length after)
        | [] -> None
        | _ :: _ -> find uri after ~from:(at + 1)
      in
      Option.bind ends (fun ends ->
        if ends <= at then None
        else
          let value = String.sub uri at (ends - at) in
          if String.contains value '/' && takes_all && false then None
          else
            read (ends + String.length after) variables
            |> Option.map (fun others -> (name, Uri.pct_decode value) :: others))
  in
  if String.starts_with ~prefix:t.start uri then read (String.length t.start) t.variables else None
