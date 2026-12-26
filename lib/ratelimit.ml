(* A client may be able to choose its key, and what it has chosen is kept for a while. *)
type key =
  | Short of string
  | Sha_256 of string

let longest = 64

let key_of text =
  if String.length text <= longest then Short text
  else Sha_256 Digestif.SHA256.(to_raw_string (digest_string text))

let enough_clients = 100_000

(* What is known about the clients. [recent] has those who have come lately, and [before]
   those who have not come since. The older table goes as a whole, so no request has to
   look through the clients to find the ones that nobody needs any more. *)
module Clients = struct
  type 'a t = {
    mutable recent : (key, 'a) Hashtbl.t;
    mutable before : (key, 'a) Hashtbl.t;
  }

  let create () =
    (* Random, so that nobody can choose keys that all fall into one bucket. *)
    let table () = Hashtbl.create ~random:true 16 in
    { recent = table (); before = table () }

  let find t key =
    match Hashtbl.find_opt t.recent key with
    | Some _ as found -> found
    | None -> Hashtbl.find_opt t.before key

  let set t key value = Hashtbl.replace t.recent key value

  (* Whoever can make up keys can make up as many as there is memory for. *)
  let are_too_many t = Hashtbl.length t.recent >= enough_clients

  let forget_older t =
    Hashtbl.reset t.before;
    let empty = t.before in
    t.before <- t.recent;
    t.recent <- empty

  let forget_all t =
    Hashtbl.reset t.before;
    Hashtbl.reset t.recent
end

type count = {
  taken : (int, float) result;  (* what {!take} returns *)
  reset : float;  (* seconds until all of the limit is there again *)
}

type t = {
  requests : int;
  mutex : Mutex.t;  (* nothing waits while it is locked *)
  count : key -> count;
}

(* -- Coming back evenly ------------------------------------------------------ *)

(* The generic cell rate algorithm. A client that has used some of its limit gets
   it back evenly, so one number says all: the time when it has everything again.
   A client whose time has passed is like one that was never here.

   Times are whole nanoseconds. A float for the time of today is up to 0.1
   microseconds off, and that would add up with every request. *)
type evenly = {
  each : int;  (* so long it takes until there is one more *)
  full_at : int Clients.t;  (* when a client has everything again *)
  mutable began : int;  (* the clients in [recent] have come since then *)
}

let nanoseconds seconds = Float.to_int (seconds *. 1e9)
let seconds nanoseconds = Float.of_int nanoseconds /. 1e9

(* Time goes on in periods of [all], in which a client gets everything back. So whoever
   has not come since the period before this one is like one that was never here. *)
let forget t ~all now =
  let age = now - t.began in
  if age >= 2 * all then begin
    Clients.forget_all t.full_at;
    t.began <- now
  end
  else if age >= all then begin
    Clients.forget_older t.full_at;
    t.began <- t.began + all
  end
  (* Somebody has set the clock back. *)
  else if age < 0 then t.began <- now
  (* A period ends early. The next one is a whole one again, so nobody who comes now is
     forgotten before its time. *)
  else if Clients.are_too_many t.full_at then begin
    Clients.forget_older t.full_at;
    t.began <- now
  end

let count_evenly t ~requests key =
  let all = t.each * requests in
  let now = nanoseconds (Time_compat.now ()) in
  forget t ~all now;
  let used =
    match Clients.find t.full_at key with
    (* It is more than all when somebody has set the clock back. *)
    | Some full_at -> Int.min all (Int.max 0 (full_at - now))
    | None -> 0
  in
  let wait = Int.max 0 (used + t.each - all) in
  let reset = if wait = 0 then used + t.each else used in
  Clients.set t.full_at key (now + reset);
  let taken = if wait = 0 then Ok ((all - reset) / t.each) else Error (seconds wait) in
  { taken; reset = seconds reset }

(* -- Coming back all at once ------------------------------------------------- *)

type daily = {
  begins : Time_of_day.t;
  used : int Clients.t;
  mutable ends : float;  (* the day that [used] is about, in seconds since 1970 *)
}

let count_day t ~requests key =
  let now = Time_compat.now () in
  (* When the clock is set back by a little, the day is longer by that. Set back to more
     than a day before the day began, it was wrong until now, and so is the end. *)
  if now >= t.ends || t.ends -. now > 2. *. Time_of_day.day then begin
    Clients.forget_all t.used;
    t.ends <- Time_of_day.next t.begins ~after:now
  end
  else if Clients.are_too_many t.used then Clients.forget_older t.used;
  let reset = t.ends -. now in
  let used = Option.value (Clients.find t.used key) ~default:0 in
  let taken = if used < requests then Ok (requests - used - 1) else Error reset in
  (* Also when it is refused: whoever goes on asking is not one of those who are away. *)
  Clients.set t.used key (Int.min requests (used + 1));
  { taken; reset }

(* -- Limits ------------------------------------------------------------------ *)

let limit ~by ~requests count =
  if requests < 1 then invalid_arg (by ^ ": requests has to be at least 1");
  { requests; mutex = Mutex.create (); count = count ~requests }

(* Far more than anybody needs, and a time that far away still fits into an int. *)
let max_per = 1e9

let create ~requests ~per =
  let by = "Kirin.Ratelimit.create" in
  if not (per > 0. && per <= max_per) then
    invalid_arg (by ^ ": per has to be above 0, and at most a billion seconds");
  limit ~by ~requests (fun ~requests ->
    let each = Int.max 1 (nanoseconds per / requests) in
    count_evenly { each; full_at = Clients.create (); began = 0 } ~requests)

let daily ~requests ~at ~utc_offset =
  let by = "Kirin.Ratelimit.daily" in
  let begins = Time_of_day.make ~by ~at ~utc_offset in
  limit ~by ~requests (count_day { begins; used = Clients.create (); ends = neg_infinity })

let count t text =
  let key = key_of text in
  Mutex.protect t.mutex (fun () -> t.count key)

let take t key = (count t key).taken

let whole_seconds s = Printf.sprintf "%.0f" (Float.ceil s)

let too_many ~retry_after =
  Response.problem `Too_many_requests
  |> Response.set_header "retry-after" (whole_seconds retry_after)

(* -- For requests ------------------------------------------------------------ *)

(* The part of an IPv6 address that names a network and not a machine in it. *)
let network_bits = 64

let client req =
  match Request.client req with
  | None -> "unix"
  | Some ip ->
    Ip.to_string (Eio.Net.Ipaddr.fold ip ~v4:Fun.id ~v6:(Ip.network ~bits:network_bits))

let middleware ?(key = client) t handler req =
  let { taken; reset } = count t (key req) in
  let say_what_is_left _ response =
    (* A limit inside of this one has said it already, and that one is the closer one. *)
    if Option.is_some (Response.header "x-ratelimit-limit" response) then response
    else
      response
      |> Response.set_header "x-ratelimit-limit" (string_of_int t.requests)
      |> Response.set_header "x-ratelimit-remaining"
           (string_of_int (Result.value taken ~default:0))
      |> Response.set_header "x-ratelimit-reset" (whole_seconds reset)
  in
  let respond req =
    match taken with Ok _ -> handler req | Error seconds -> too_many ~retry_after:seconds
  in
  Middleware.on_response say_what_is_left respond req
