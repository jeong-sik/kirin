type t = {
  clock : Eio.Time.Mono.ty Eio.Resource.t;
  domain : Domain.id;
  tick : float;
  shrink_by : unit -> float;  (* seconds *)
  limits : limit Lwt_dllist.t;  (* the ones that run *)
  (* Wakes the fiber that looks at the limits. It sleeps when there are none. *)
  mutable on_first : unit Eio.Promise.u option;
}

and limit = {
  group : t;
  shrinks : bool;
  mutable due : int;  (* nanoseconds on [group.clock]; [never] while it stands still *)
  mutable pause : pause option;
  on_end : unit -> unit;
  mutable place : limit Lwt_dllist.node option;  (* in [group.limits] *)
}

(* Several fibers can want it to stand still. It goes on after the last of them. *)
and pause = {
  left : float;  (* seconds *)
  mutable holders : int;
}

let nanoseconds_per_second = 1e9
let now_ns t = Int64.to_int (Mtime.to_uint64_ns (Eio.Time.Mono.now t.clock))
let now t = float_of_int (now_ns t) /. nanoseconds_per_second

let never = max_int

let from_now t seconds =
  let now = now_ns t in
  let nanoseconds = seconds *. nanoseconds_per_second in
  if nanoseconds < float_of_int (never - now) then now + int_of_float nanoseconds else never

let start limit seconds =
  limit.pause <- None;
  limit.due <- from_now limit.group seconds

let cancel limit =
  Option.iter Lwt_dllist.remove limit.place;
  limit.place <- None;
  (* Nothing stands still any more. *)
  Option.iter (fun { left; _ } -> start limit left) limit.pause

let expire limit =
  if Option.is_some limit.place then begin
    cancel limit;
    limit.on_end ()
  end

let check_domain t =
  if Domain.self () <> t.domain then
    invalid_arg "Kirin_http: a connection is used in another domain than its own"

let set limit seconds =
  check_domain limit.group;
  start limit seconds

let after ?(shrinks = false) t seconds on_end =
  (* The list would break without a word, sooner or later. *)
  check_domain t;
  let due = from_now t seconds in
  let limit = { group = t; shrinks; due; pause = None; on_end; place = None } in
  limit.place <- Some (Lwt_dllist.add_r limit t.limits);
  Option.iter (fun wake -> Eio.Promise.resolve wake ()) t.on_first;
  t.on_first <- None;
  limit

let end_what_is_due t =
  let now = now_ns t in
  (* For a limit that has become shorter it is as if it were later. *)
  let later = from_now t (t.shrink_by ()) in
  let is_due { due; shrinks; _ } = due <= now || (shrinks && due <> never && due <= later) in
  Lwt_dllist.iter_l (fun limit -> if is_due limit then expire limit) t.limits

let rec watch t =
  if Lwt_dllist.is_empty t.limits then begin
    let first, on_first = Eio.Promise.create () in
    t.on_first <- Some on_first;
    Eio.Promise.await first
  end;
  Eio.Time.Mono.sleep t.clock t.tick;
  end_what_is_due t;
  watch t

let never_shorter () = 0.

let create ~sw ~tick ?(shrink_by = never_shorter) clock =
  let t =
    {
      clock = (clock :> Eio.Time.Mono.ty Eio.Resource.t);
      domain = Domain.self ();
      tick;
      shrink_by;
      limits = Lwt_dllist.create ();
      on_first = None;
    }
  in
  Eio.Fiber.fork_daemon ~sw (fun () -> watch t);
  t

let beside ~sw t = create ~sw ~tick:t.tick t.clock

(* What the fiber sees as the reason when a limit cancels it. *)
exception Limit_ended

let within ?shrinks t seconds fn =
  let ended = ref false in
  match
    Eio.Cancel.sub (fun context ->
      let limit =
        after ?shrinks t seconds (fun () ->
          ended := true;
          Eio.Cancel.cancel context Limit_ended)
      in
      Fun.protect ~finally:(fun () -> cancel limit) (fun () -> fn limit))
  with
  | result -> Ok result
  (* When the fiber itself is being cancelled, that comes first. *)
  | exception _ when !ended && not (Eio.Fiber.is_cancelled ()) -> Error `Timeout

let left limit =
  match limit.pause with
  | Some { left; _ } -> left
  | None when limit.due = never -> infinity
  | None -> float_of_int (limit.due - now_ns limit.group) /. nanoseconds_per_second

let pause limit =
  match limit.pause with
  | Some pause -> pause
  | None ->
    let pause = { left = left limit; holders = 0 } in
    limit.pause <- Some pause;
    limit.due <- never;
    pause

let paused limit fn =
  (* A limit that was cancelled still says until when there was time. *)
  if Option.is_none limit.place then fn ()
  else begin
    let pause = pause limit in
    pause.holders <- pause.holders + 1;
    Fun.protect fn ~finally:(fun () ->
      pause.holders <- pause.holders - 1;
      (* After a [set] it is another one, or none. *)
      let is_over = match limit.pause with Some now -> now == pause | None -> false in
      if is_over && pause.holders = 0 then start limit pause.left)
  end

let inside limit fn =
  let seconds = left limit in
  paused limit (fun () -> within limit.group seconds fn)
