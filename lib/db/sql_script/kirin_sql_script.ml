type dialect = Postgresql | Sqlite
type statement = { sql : string; line : int; words : string list }
type error = { line : int; opened_by : string }
type kind = Ordinary | Transaction_control | Savepoint | Outside_transaction
type request = One of kind | Several

(* {1 Tokens} *)

(* [Word] holds a word or a quoted text in lower case. The quotes stay, so that a
   column with the name "end" is not taken for END. *)
type token = Semicolon | Open | Close | Word of string | Other

let is_word_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\128' .. '\255' -> true
  | _ -> false

let rec skip_while text test i =
  if i < String.length text && test text.[i] then skip_while text test (i + 1) else i

let starts_with text part i =
  i + String.length part <= String.length text && String.sub text i (String.length part) = part

(* The next three return the place after the end of what is open at [i], or
   [None] if it has no end. *)

let rec after text part i =
  if i >= String.length text then None
  else if starts_with text part i then Some (i + String.length part)
  else after text part (i + 1)

(* Two closing quotes stand for one in the text. *)
let rec after_quote text ~close ~backslash i =
  if i >= String.length text then None
  else if backslash && text.[i] = '\\' then after_quote text ~close ~backslash (i + 2)
  else if text.[i] <> close then after_quote text ~close ~backslash (i + 1)
  else if starts_with text (String.make 2 close) i then
    after_quote text ~close ~backslash (i + 2)
  else Some (i + 1)

let rec after_comment text ~nested ~depth i =
  if i >= String.length text then None
  else if starts_with text "*/" i then
    if depth = 1 then Some (i + 2) else after_comment text ~nested ~depth:(depth - 1) (i + 2)
  else if nested && starts_with text "/*" i then
    after_comment text ~nested ~depth:(depth + 1) (i + 2)
  else after_comment text ~nested ~depth (i + 1)

(* [$$] or [$name$], if a dollar quote starts at [i], and not a parameter such
   as [$1]. *)
let dollar_tag text i =
  let name_end = skip_while text is_word_char (i + 1) in
  if starts_with text "$" name_end then Some (String.sub text i (name_end + 1 - i)) else None

(* The token at [i], or [None] for a blank or a comment, and the place after it.
   [Error] holds the quote or comment that has no end. *)
let token dialect text i =
  let until kind ~opened_by = function
    | Some j -> Ok (kind, j)
    | None -> Error opened_by
  in
  let word j = Some (Word (String.lowercase_ascii (String.sub text i (j - i)))) in
  let quoted ?(backslash = false) opened_by close =
    match after_quote text ~close ~backslash (i + String.length opened_by) with
    | Some j -> Ok (word j, j)
    | None -> Error opened_by
  in
  match text.[i], dialect with
  | (' ' | '\t' | '\n' | '\r' | '\011' | '\012'), _ -> Ok (None, i + 1)
  | '-', Postgresql when starts_with text "--" i ->
    Ok (None, skip_while text (fun char -> char <> '\n' && char <> '\r') i)
  | '-', Sqlite when starts_with text "--" i ->
    Ok (None, skip_while text (fun char -> char <> '\n') i)
  | '/', _ when starts_with text "/*" i ->
    until None ~opened_by:"/*"
      (after_comment text ~nested:(dialect = Postgresql) ~depth:1 (i + 2))
  | '\'', _ -> quoted "'" '\''
  | '"', _ -> quoted "\"" '"'
  | '`', Sqlite -> quoted "`" '`'
  | '[', Sqlite -> quoted "[" ']'
  | ('E' | 'e'), Postgresql when starts_with text "'" (i + 1) ->
    quoted ~backslash:true "E'" '\''
  | '$', Postgresql ->
    (match dollar_tag text i with
     | Some tag -> until (Some Other) ~opened_by:tag (after text tag (i + String.length tag))
     | None -> Ok (Some Other, i + 1))
  | ';', _ -> Ok (Some Semicolon, i + 1)
  | '(', _ -> Ok (Some Open, i + 1)
  | ')', _ -> Ok (Some Close, i + 1)
  | char, _ when is_word_char char ->
    let j = skip_while text (fun char -> is_word_char char || char = '$') i in
    Ok (word j, j)
  | _ -> Ok (Some Other, i + 1)

(* {1 Statements} *)

(* What a statement needs before a semicolon ends it. *)
type body =
  | Plain
  | Function of int  (* that many END, outside of parentheses *)
  | Trigger of last  (* a semicolon and END, right before it *)

and last = Last_semicolon | Last_end | Last_other

type current = {
  first : int;  (* where its first token starts *)
  first_words : string list;  (* the last one first *)
  parentheses : int;
  body : body;
}

(* Enough for CREATE OR REPLACE FUNCTION and ROLLBACK TRANSACTION TO. *)
let kept_words = 4

let body_after dialect current first_words token =
  match current.body, token with
  | Plain, Word _ ->
    (match dialect, List.rev first_words with
     | Postgresql,
       ( [ "create"; ("function" | "procedure") ]
       | [ "create"; "or"; "replace"; ("function" | "procedure") ] ) -> Function 0
     | Sqlite, ([ "create"; "trigger" ] | [ "create"; ("temp" | "temporary"); "trigger" ]) ->
       Trigger Last_other
     | (Postgresql | Sqlite), _ -> Plain)
  | Plain, (Semicolon | Open | Close | Other) -> Plain
  | Function ends, Word word when current.parentheses = 0 ->
    (match word with
     | "begin" -> Function (ends + 1)
     | "case" when ends > 0 -> Function (ends + 1)
     | "end" when ends > 0 -> Function (ends - 1)
     | _ -> Function ends)
  | Function ends, (Semicolon | Open | Close | Word _ | Other) -> Function ends
  | Trigger (Last_semicolon | Last_end | Last_other), Semicolon -> Trigger Last_semicolon
  | Trigger Last_semicolon, Word "end" -> Trigger Last_end
  | Trigger (Last_semicolon | Last_end | Last_other), (Open | Close | Word _ | Other) ->
    Trigger Last_other

let add dialect current token =
  let first_words =
    match token with
    | Word word when List.length current.first_words < kept_words -> word :: current.first_words
    | Semicolon | Open | Close | Word _ | Other -> current.first_words
  in
  let parentheses =
    match token with
    | Open -> current.parentheses + 1
    | Close -> max 0 (current.parentheses - 1)
    | Semicolon | Word _ | Other -> current.parentheses
  in
  { current with first_words; parentheses; body = body_after dialect current first_words token }

let semicolon_ends current =
  current.parentheses = 0
  &&
  match current.body with
  | Plain | Function 0 | Trigger Last_end -> true
  | Function _ | Trigger (Last_semicolon | Last_other) -> false

let newlines text ~from ~until =
  let rec count total i =
    if i >= until then total else count (if text.[i] = '\n' then total + 1 else total) (i + 1)
  in
  count 0 from

(* Editors on Windows write this character, U+FEFF, at the start of a file. *)
let byte_order_mark = "\u{feff}"

let split dialect text =
  let start =
    if String.starts_with ~prefix:byte_order_mark text then String.length byte_order_mark else 0
  in
  (* [found] holds each statement with the place of its end, the last one first.
     [current] is [None] between two statements. *)
  let rec next found current i =
    if i >= String.length text then
      Ok (match current with None -> found | Some current -> (current, i) :: found)
    else
      match token dialect text i, current with
      | Error opened_by, _ -> Error { line = 1 + newlines text ~from:0 ~until:i; opened_by }
      | Ok (None, j), _ -> next found current j
      | Ok (Some Semicolon, j), None -> next found None j
      | Ok (Some Semicolon, j), Some current when semicolon_ends current ->
        next ((current, i) :: found) None j
      | Ok (Some token, j), _ ->
        let begun = { first = i; first_words = []; parentheses = 0; body = Plain } in
        next found (Some (add dialect (Option.value current ~default:begun) token)) j
  in
  let statement (line, counted) (current, until) =
    let line = line + newlines text ~from:counted ~until:current.first in
    let sql = String.trim (String.sub text current.first (until - current.first)) in
    (line, current.first), { sql; line; words = List.rev current.first_words }
  in
  Result.map
    (fun found -> snd (List.fold_left_map statement (1, 0) (List.rev found)))
    (next [] None start)

(* {1 Kinds} *)

let kind_of_words dialect words =
  match dialect, words with
  | (Postgresql | Sqlite),
    ( ("commit" | "rollback") :: "prepared" :: _
    | "rollback" :: ("work" | "transaction") :: "to" :: _
    | "rollback" :: "to" :: _ ) -> Ordinary
  | (Postgresql | Sqlite),
    ( ("begin" | "start" | "commit" | "end" | "rollback" | "abort") :: _
    | "prepare" :: "transaction" :: _ ) -> Transaction_control
  | (Postgresql | Sqlite), "savepoint" :: _ -> Savepoint
  | Sqlite,
    ( "vacuum" :: _
    | "pragma" :: ("foreign_keys" | "journal_mode") :: _ :: _
    | "pragma" :: _ :: ("foreign_keys" | "journal_mode") :: _ :: _ ) -> Outside_transaction
  | (Postgresql | Sqlite), _ -> Ordinary

let kind dialect (statement : statement) = kind_of_words dialect statement.words

let first_words dialect text =
  let rec read words i =
    if i >= String.length text || List.length words = kept_words then List.rev words
    else
      match token dialect text i with
      | Error _ -> List.rev words
      | Ok (Some (Word word), j) -> read (word :: words) j
      | Ok ((None | Some (Semicolon | Open | Close | Other)), j) -> read words j
  in
  read [] 0

let request dialect text =
  if not (String.contains text ';') then One (kind_of_words dialect (first_words dialect text))
  else
    match split dialect text with
    | Ok [ statement ] -> One (kind dialect statement)
    | Ok (_ :: _ :: _) -> Several
    | Ok [] | Error _ -> One Ordinary
