let ( let* ) = Option.bind

let is_delimiter = function
  | '\x09' | '\x20' .. '\x2f' | '\x3b' .. '\x40' | '\x5b' .. '\x60' | '\x7b' .. '\x7e' -> true
  | _ -> false

let tokens text =
  String.map (fun c -> if is_delimiter c then ' ' else c) text
  |> String.split_on_char ' '
  |> List.filter (fun token -> token <> "")

let is_digit = function '0' .. '9' -> true | _ -> false

(* The number that [text] begins with, and what follows it. *)
let number text ~least ~most =
  let length = String.length text in
  let rec end_of_digits i = if i < length && is_digit text.[i] then end_of_digits (i + 1) else i in
  let digits = end_of_digits 0 in
  if digits < least || digits > most then None
  else Some (int_of_string (String.sub text 0 digits), String.sub text digits (length - digits))

(* What a token can be. Other letters may follow. *)

let day token = Option.map fst (number token ~least:1 ~most:2)
let year token = Option.map fst (number token ~least:2 ~most:4)

let time token =
  let field text = number text ~least:1 ~most:2 in
  let after_colon text =
    if String.starts_with ~prefix:":" text then field (String.sub text 1 (String.length text - 1))
    else None
  in
  let* hour, rest = field token in
  let* minute, rest = after_colon rest in
  let* second, _ = after_colon rest in
  Some (hour, minute, second)

let months =
  [ "jan"; "feb"; "mar"; "apr"; "may"; "jun"; "jul"; "aug"; "sep"; "oct"; "nov"; "dec" ]

let month token =
  let token = String.lowercase_ascii token in
  List.find_index (fun month -> String.starts_with ~prefix:month token) months
  |> Option.map succ

type found = {
  time : (int * int * int) option;
  day : int option;
  month : int option;
  year : int option;
}

(* A token is the first of the four that it can be and that is still missing. *)
let add found token =
  let unless_found part read put () =
    if Option.is_some part then None else Option.map put (read token)
  in
  [
    unless_found found.time time (fun time -> { found with time = Some time });
    unless_found found.day day (fun day -> { found with day = Some day });
    unless_found found.month month (fun month -> { found with month = Some month });
    unless_found found.year year (fun year -> { found with year = Some year });
  ]
  |> List.find_map (fun read -> read ())
  |> Option.value ~default:found

let first_year = 1601

let parse text =
  let nothing = { time = None; day = None; month = None; year = None } in
  let found = List.fold_left add nothing (tokens text) in
  let* (_, _, second) as time = found.time in
  let* day = found.day in
  let* month = found.month in
  let* year = found.year in
  (* Of two digits, 69 is the year 2069, and 70 is 1970. *)
  let year = if year < 70 then year + 2000 else if year < 100 then year + 1900 else year in
  (* [Ptime] knows leap seconds, and no other hour, minute or day that does not exist. *)
  if year < first_year || second > 59 then None
  else Option.map Ptime.to_float_s (Ptime.of_date_time ((year, month, day), (time, 0)))
