(* The generic cell rate algorithm. A client that has used some of its limit gets
   it back evenly, so one number says all: the time when it has everything again.
   A client whose time has passed is like one that was never here.

   Times are whole nanoseconds. A float for the time of today is up to 0.1
   microseconds off, and that would add up with every request. *)
type t = {
  requests : int;
  each : int;  (* so long it takes until there is one more *)
  mutex : Mutex.t;  (* nothing waits while it is locked *)
  full_at : (string, int) Hashtbl.t;
  mutable kept : int;  (* how many clients were left when it was last cleaned up *)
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
    (* A client may be able to choose its key. *)
    full_at = Hashtbl.create ~random:true 16;
    kept = 0;
  }

(* So many clients are not worth looking at. *)
let few = 1000

(* Looking at all of them each time their number has doubled costs little for each. *)
let clean_up t now =
  if Hashtbl.length t.full_at > 2 * Int.max t.kept few then begin
    Hashtbl.filter_map_inplace
      (fun _ full_at -> if full_at > now then Some full_at else None)
      t.full_at;
    t.kept <- Hashtbl.length t.full_at
  end

type count = {
  wait : int;  (* until this request may come, 0 for now *)
  remaining : int;
  reset : int;  (* until all of the limit is there again *)
}

let count t key =
  let now = nanoseconds (Time_compat.now ()) in
  let all = t.each * t.requests in
  Mutex.protect t.mutex @@ fun () ->
  let used =
    match Hashtbl.find_opt t.full_at key with
    (* It is more than all when somebody has set the clock back. *)
    | Some full_at -> Int.min all (Int.max 0 (full_at - now))
    | None -> 0
  in
  let wait = Int.max 0 (used + t.each - all) in
  let reset = if wait = 0 then used + t.each else used in
  if used = 0 then clean_up t now;
  Hashtbl.replace t.full_at key (now + reset);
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
    response
    |> Response.set_header "x-ratelimit-limit" (string_of_int t.requests)
    |> Response.set_header "x-ratelimit-remaining" (string_of_int remaining)
    |> Response.set_header "x-ratelimit-reset" (whole_seconds (seconds reset))
  in
  let respond req = if wait = 0 then handler req else too_many ~retry_after:(seconds wait) in
  Middleware.on_response say_what_is_left respond req
