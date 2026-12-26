(* Whole seconds from midnight to that time, both in UTC. *)
type t = float

let minute = 60.
let hour = 60. *. minute
let day = 24. *. hour

let make ~by ~at:(hours, minutes) ~utc_offset =
  if hours < 0 || hours > 23 || minutes < 0 || minutes > 59 then
    invalid_arg (by ^ ": at must be from (0, 0) to (23, 59)");
  if not (utc_offset >= -12. && utc_offset <= 14.) then
    invalid_arg (by ^ ": utc_offset must be from -12 to 14 hours");
  let there = (float_of_int hours *. hour) +. (float_of_int minutes *. minute) in
  Float.round (there -. (utc_offset *. hour))

(* With whole seconds the division cannot round a time that is almost there up to one
   that has come. *)
let next t ~after =
  let midnights = Float.floor ((Float.floor after -. t) /. day) in
  t +. (day *. (midnights +. 1.))
