let days = [| "Sun"; "Mon"; "Tue"; "Wed"; "Thu"; "Fri"; "Sat" |]

let months =
  [| "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" |]

let first_year = 1900 (* the year 0 of [Unix.tm] *)

let to_string seconds =
  let t = Unix.gmtime seconds in
  Printf.sprintf "%s, %02d %s %04d %02d:%02d:%02d GMT" days.(t.tm_wday) t.tm_mday
    months.(t.tm_mon) (t.tm_year + first_year) t.tm_hour t.tm_min t.tm_sec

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
