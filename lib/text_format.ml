(** Kinds of text that {!Schema.string} can ask for. *)

type t = [ `Date | `Date_time | `Email | `Http_url | `Uuid ]

let name : t -> string = function
  | `Email -> "email"
  | `Uuid -> "uuid"
  | `Http_url -> "uri"
  | `Date -> "date"
  | `Date_time -> "date-time"

(* https://html.spec.whatwg.org/multipage/input.html#valid-e-mail-address *)
let email =
  let label = "[a-zA-Z0-9](?:[a-zA-Z0-9-]{0,61}[a-zA-Z0-9])?" in
  Pattern.compile
    (Printf.sprintf "^[a-zA-Z0-9.!#$%%&'*+/=?^_`{|}~-]+@%s(?:\\.%s)+$" label label)

let uuid = Pattern.compile "^[0-9a-fA-F]{8}-(?:[0-9a-fA-F]{4}-){3}[0-9a-fA-F]{12}$"

(* The host is a name or an IPv6 address. The characters that a name must not have
   are those of https://url.spec.whatwg.org/#forbidden-domain-code-point. *)
let http_url =
  let name = "[^\\s\\x00-\\x1F\\x7F#%/:<>?@\\[\\\\\\]^|]+" in
  let up_to_65535 =
    "(?:[0-9]{1,4}|[1-5][0-9]{4}|6[0-4][0-9]{3}|65[0-4][0-9]{2}|655[0-2][0-9]|6553[0-5])"
  in
  Pattern.compile
    (Printf.sprintf
       "^[hH][tT][tT][pP][sS]?://(?:%s|\\[[0-9a-fA-F:.]+\\])(?::%s)?(?:[/?#][^\\s\\x00-\\x1F\\x7F]*)?$"
       name up_to_65535)

let date = Pattern.compile "^\\d{4}-\\d{2}-\\d{2}$"

let date_time =
  Pattern.compile
    "^\\d{4}-\\d{2}-\\d{2}[Tt]\\d{2}:\\d{2}:\\d{2}(?:\\.\\d+)?(?:[Zz]|[+-]\\d{2}:\\d{2})$"

(* The number in the [length] digits at [start]. The patterns above have made
   sure that there are digits. *)
let number text start length = int_of_string (String.sub text start length)

let is_leap year = year mod 4 = 0 && (year mod 100 <> 0 || year mod 400 = 0)

let days_in_month ~year = function
  | 2 -> if is_leap year then 29 else 28
  | 4 | 6 | 9 | 11 -> 30
  | _ -> 31

(* [YYYY-MM-DD] at the start of the text. *)
let day_exists text =
  let year = number text 0 4 and month = number text 5 2 and day = number text 8 2 in
  1 <= month && month <= 12 && 1 <= day && day <= days_in_month ~year month

let minutes_per_day = 24 * 60

(* [HH:MM:SS] after the [T], and the offset at the end. *)
let time_exists text =
  let in_day hours minutes = hours <= 23 && minutes <= 59 in
  let hours = number text 11 2 and minutes = number text 14 2 and seconds = number text 17 2 in
  let length = String.length text in
  let offset =
    match text.[length - 1] with
    | 'Z' | 'z' -> Some 0
    | _ ->
      let hours = number text (length - 5) 2 and minutes = number text (length - 2) 2 in
      let offset = (hours * 60) + minutes in
      if not (in_day hours minutes) then None
      else if text.[length - 6] = '-' then Some (-offset)
      else Some offset
  in
  match offset with
  | None -> false
  | Some offset ->
    let in_utc = ((hours * 60) + minutes - offset + minutes_per_day) mod minutes_per_day in
    let is_leap_second = seconds = 60 && in_utc = minutes_per_day - 1 in
    in_day hours minutes && (seconds <= 59 || is_leap_second)

let matches (format : t) text =
  match format with
  | `Email -> Pattern.matches email text
  | `Uuid -> Pattern.matches uuid text
  | `Http_url -> Pattern.matches http_url text
  | `Date -> Pattern.matches date text && day_exists text
  | `Date_time -> Pattern.matches date_time text && day_exists text && time_exists text
