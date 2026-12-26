(* A client may be able to choose its key, and what it has chosen is kept for a while. *)
type key =
  | Short of string
  | Sha_256 of string

let longest = 64

let key_of text =
  if String.length text <= longest then Short text
  else Sha_256 Digestif.SHA256.(to_raw_string (digest_string text))

(* The generic cell rate algorithm. A client that has used some of its limit gets
   it back evenly, so one number says all: the time when it has everything again.
   A client whose time has passed is like one that was never here.

   Times are whole nanoseconds. A float for the time of today is up to 0.1
   microseconds off, and that would add up with every request. *)
type t = {
  requests : int;
  each : int;  (* so long it takes until there is one more *)
  mutex : Mutex.t;  (* nothing waits while it is locked *)
  (* When a client has everything again. *)
  mutable recent : (key, int) Hashtbl.t;  (* of those who have come since [began] *)
  mutable before : (key, int) Hashtbl.t;  (* of those who came in the period before that *)
  mutable began : int;
}

let nanoseconds seconds = Float.to_int (seconds *. 1e9)
let seconds nanoseconds = Float.of_int nanoseconds /. 1e9

(* Far more than anybody needs, and a time that far away still fits into an int. *)
let max_per = 1e9

let create ~requests ~per =
  if requests < 1 then invalid_arg "Kirin.Ratelimit.create: requests has to be at least 1";
  if not (per > 0. && per <= max_per) then
    invalid_arg "Kirin.Ratelimit.create: per has to be above 0, and at most a billion seconds";
  {
    requests;
    each = Int.max 1 (nanoseconds per / requests);
    mutex = Mutex.create ();
    (* Random, so that nobody can choose keys that all fall into one bucket. *)
    recent = Hashtbl.create ~random:true 16;
    before = Hashtbl.create ~random:true 16;
    began = 0;
  }

(* Time goes on in periods of [all], in which a client gets everything back. So whoever
   has not come since the period before this one is like one that was never here, and the
   older table can go as a whole: no request has to look through the clients. *)
let forget t ~all now =
  let age = now - t.began in
  if age >= 2 * all then begin
    Hashtbl.reset t.before;
    Hashtbl.reset t.recent;
    t.began <- now
  end
  else if age >= all then begin
    Hashtbl.reset t.before;
    let empty = t.before in
    t.before <- t.recent;
    t.recent <- empty;
    t.began <- t.began + all
  end
  (* Somebody has set the clock back. *)
  else if age < 0 then t.began <- now

type count = {
  wait : int;  (* until this request may come, 0 for now *)
  remaining : int;
  reset : int;  (* until all of the limit is there again *)
}

let count t text =
  let key = key_of text in
  let all = t.each * t.requests in
  Mutex.protect t.mutex @@ fun () ->
  let now = nanoseconds (Time_compat.now ()) in
  forget t ~all now;
  let full_at =
    match Hashtbl.find_opt t.recent key with
    | Some _ as full_at -> full_at
    | None -> Hashtbl.find_opt t.before key
  in
  let used =
    match full_at with
    (* It is more than all when somebody has set the clock back. *)
    | Some full_at -> Int.min all (Int.max 0 (full_at - now))
    | None -> 0
  in
  let wait = Int.max 0 (used + t.each - all) in
  let reset = if wait = 0 then used + t.each else used in
  Hashtbl.replace t.recent key (now + reset);
  { wait; remaining = (all - reset) / t.each; reset }

let take t key =
  let { wait; remaining; reset = _ } = count t key in
  if wait = 0 then Ok remaining else Error (seconds wait)

let whole_seconds s = Printf.sprintf "%.0f" (Float.ceil s)

let too_many ~retry_after =
  Response.problem `Too_many_requests
  |> Response.set_header "retry-after" (whole_seconds retry_after)

(* The part of an IPv6 address that names a network and not a machine in it. *)
let network_bits = 64

let client req =
  match Request.client req with
  | None -> "unix"
  | Some ip ->
    Ip.to_string (Eio.Net.Ipaddr.fold ip ~v4:Fun.id ~v6:(Ip.network ~bits:network_bits))

let middleware ?(key = client) t handler req =
  let { wait; remaining; reset } = count t (key req) in
  let say_what_is_left _ response =
    (* A limit inside of this one has said it already, and that one is the closer one. *)
    if Option.is_some (Response.header "x-ratelimit-limit" response) then response
    else
      response
      |> Response.set_header "x-ratelimit-limit" (string_of_int t.requests)
      |> Response.set_header "x-ratelimit-remaining" (string_of_int remaining)
      |> Response.set_header "x-ratelimit-reset" (whole_seconds (seconds reset))
  in
  let respond req = if wait = 0 then handler req else too_many ~retry_after:(seconds wait) in
  Middleware.on_response say_what_is_left respond req
