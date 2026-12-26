let days = [| "Sun"; "Mon"; "Tue"; "Wed"; "Thu"; "Fri"; "Sat" |]

let months =
  [| "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" |]

let first_year = 1900 (* the year 0 of [Unix.tm] *)

let to_string seconds =
  let t = Unix.gmtime seconds in
  Printf.sprintf "%s, %02d %s %04d %02d:%02d:%02d GMT" days.(t.tm_wday) t.tm_mday
    months.(t.tm_mon) (t.tm_year + first_year) t.tm_hour t.tm_min t.tm_sec

let ( let* ) = Option.bind

let long_days =
  [| "Sunday"; "Monday"; "Tuesday"; "Wednesday"; "Thursday"; "Friday"; "Saturday" |]

let position text names = Array.find_index (String.equal text) names

(* The day of the week in front of a comma. *)
let before_comma text names =
  let length = String.length text - 1 in
  if length >= 0 && text.[length] = ',' then position (String.sub text 0 length) names else None

let number ~digits text =
  if String.length text = digits && String.for_all (function '0' .. '9' -> true | _ -> false) text
  then Some (int_of_string text)
  else None

let time_of_day text =
  match String.split_on_char ':' text with
  | [ hours; minutes; seconds ] ->
    let* hours = number ~digits:2 hours in
    let* minutes = number ~digits:2 minutes in
    let* seconds = number ~digits:2 seconds in
    (* 60 is a leap second. *)
    if hours <= 23 && minutes <= 59 && seconds <= 60 then
      Some ((((hours * 60) + minutes) * 60) + seconds)
    else None
  | _ -> None

let seconds_per_day = 86_400

(* Days since 1970-01-01, for a [month] from 0 to 11. The year is counted from
   March here, so that the leap day is its last one. *)
let day_number ~year ~month ~day =
  let year, month = if month < 2 then year - 1, month + 10 else year, month - 2 in
  let days_before_month = ((153 * month) + 2) / 5 in
  (year * 365) + (year / 4) - (year / 100) + (year / 400) + days_before_month + day - 1 - 719_468

let instant ~weekday ~year ~month ~day ~time =
  let* month = position month months in
  let* time = time_of_day time in
  let midnight = day_number ~year ~month ~day * seconds_per_day in
  let real = Unix.gmtime (float_of_int midnight) in
  (* 30 February would be 1 or 2 March. *)
  if real.tm_mday = day && real.tm_mon = month && real.tm_wday = weekday then
    Some (float_of_int (midnight + time))
  else None

let parse text =
  match String.split_on_char ' ' text with
  | [ weekday; day; month; year; time; "GMT" ] ->
    let* weekday = before_comma weekday days in
    let* day = number ~digits:2 day in
    let* year = number ~digits:4 year in
    instant ~weekday ~year ~month ~day ~time
  | [ weekday; date; time; "GMT" ] -> (
      let* weekday = before_comma weekday long_days in
      match String.split_on_char '-' date with
      | [ day; month; year ] ->
        let* day = number ~digits:2 day in
        let* year = number ~digits:2 year in
        (* The day of the week tells the century: a hundred years later it is
           another one. *)
        List.find_map
          (fun century -> instant ~weekday ~year:(century + year) ~month ~day ~time)
          [ 1900; 2000 ]
      | _ -> None)
  | [ weekday; month; ""; day; time; year ] ->
    let* weekday = position weekday days in
    let* day = number ~digits:1 day in
    let* year = number ~digits:4 year in
    instant ~weekday ~year ~month ~day ~time
  | [ weekday; month; day; time; year ] ->
    let* weekday = position weekday days in
    let* day = number ~digits:2 day in
    let* year = number ~digits:4 year in
    instant ~weekday ~year ~month ~day ~time
  | _ -> None

type clock = {
  time : float Eio.Time.clock_ty Eio.Resource.t;
  mutable second : float;  (* the one [text] is for *)
  mutable text : string;
}

let clock time =
  { time = (time :> float Eio.Time.clock_ty Eio.Resource.t); second = nan; text = "" }

let now t =
  let second = Float.floor (Eio.Time.now t.time) in
  if second <> t.second then begin
    t.second <- second;
    t.text <- to_string second
  end;
  t.text
