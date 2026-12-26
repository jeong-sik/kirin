let minute = 60.
let hour = 60. *. minute
let day = 24. *. hour

type times =
  | Every of float  (* seconds from the end of a run to the next one *)
  | Daily of float  (* whole seconds from midnight to the time, both in UTC *)

type work = {
  name : string;
  times : times;
  time_limit : float;
  fn : unit -> (unit, string) result;
}

let work ~name ~time_limit times fn =
  if not (time_limit > 0.) then invalid_arg "Schedule: time_limit must be above 0";
  { name; times; time_limit; fn }

let every pause ~name ~time_limit fn =
  if not (pause > 0. && Float.is_finite pause) then
    invalid_arg "Schedule.every: the pause must be a number above 0";
  work ~name ~time_limit (Every pause) fn

let daily ~at:(hours, minutes) ~utc_offset ~name ~time_limit fn =
  if hours < 0 || hours > 23 || minutes < 0 || minutes > 59 then
    invalid_arg "Schedule.daily: at must be from (0, 0) to (23, 59)";
  if not (utc_offset >= -12. && utc_offset <= 14.) then
    invalid_arg "Schedule.daily: utc_offset must be from -12 to 14 hours";
  let there = (float_of_int hours *. hour) +. (float_of_int minutes *. minute) in
  work ~name ~time_limit (Daily (Float.round (there -. (utc_offset *. hour)))) fn

(* {1 When} *)

(* The first run after a start, and the first try after a failure, come within this. *)
let soon = minute
let longest_retry = hour

let usual_pause = function Every pause -> pause | Daily _ -> infinity

let first_pause random = function
  | Every pause -> Random.State.float random (Float.min pause soon)
  | Daily _ -> infinity

let retry_pause times ~failures =
  Float.min longest_retry (Float.ldexp (Float.min (usual_pause times) soon) (failures - 1))

(* The first time after [after] that is [second] seconds after midnight. Unix time has
   no leap seconds, so all days are equally long. With whole seconds the division
   cannot round a time that is almost there up to one that has come. *)
let next_time ~second ~after =
  let midnights = Float.floor ((Float.floor after -. second) /. day) in
  second +. (day *. (midnights +. 1.))

let look_again_after = minute

(* Waits for the next time of a [Daily second], and returns it. [last] is the one
   before.

   [Eio.Time.sleep] does not notice when the clock is set, so this looks at it again and
   again. Set back by a little, the clock can show the same time twice. Set back by more
   than a day, it was wrong before, and so is [last]. *)
let rec await_time clock ~second ~last =
  let now = Eio.Time.now clock in
  let after = if last -. now > day then now else Float.max last now in
  let time = next_time ~second ~after in
  Eio.Time.sleep clock (Float.min (time -. now) look_again_after);
  if Eio.Time.now clock >= time then time else await_time clock ~second ~last

(* {1 Doing it} *)

type t = {
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  mono_clock : Eio.Time.Mono.ty Eio.Resource.t;
  stopping : unit Eio.Promise.t;
  mutable at_work : work list;
}

(* What one run comes to: a failure has a reason and, when it was an exception, the place.
   When the caller was cancelled, that is all that counts, whatever the function has made
   of it. *)
let attempt t work =
  let run () =
    match work.fn () with
    | Ok () -> Ok ()
    | Error reason -> Error (reason, None)
    | exception exn ->
      let backtrace = Printexc.get_raw_backtrace () in
      let reason = Printexc.to_string exn in
      (match exn with
       | Eio.Cancel.Cancelled _ -> ()
       | _ when Eio.Fiber.is_cancelled () ->
         Logger.error ~backtrace "Failed while it was cancelled: %s: %s" work.name reason
       | _ -> ());
      Eio.Fiber.check ();
      Error (reason, Some backtrace)
  in
  let limit () =
    Eio.Time.Mono.sleep t.mono_clock work.time_limit;
    Logger.error "Too slow: %s: cancelled after %gs" work.name work.time_limit;
    Error (Printf.sprintf "it took longer than %gs" work.time_limit, None)
  in
  t.at_work <- work :: t.at_work;
  let result = Eio.Fiber.first run limit in
  t.at_work <- List.filter (fun other -> other != work) t.at_work;
  Eio.Fiber.check ();
  result

(* Does [work] until [t.stopping]. [last] is the latest time of a [Daily] that has
   come. *)
let rec repeat t work ~last ~failures ~pause =
  let due =
    Eio.Fiber.any
      [
        (fun () -> Eio.Promise.await t.stopping; None);
        (fun () -> Eio.Time.Mono.sleep t.mono_clock pause; Some last);
        (fun () ->
          match work.times with
          | Every _ -> Eio.Fiber.await_cancel ()
          | Daily second -> Some (await_time t.clock ~second ~last));
      ]
  in
  match due with
  | None -> ()
  | Some last -> (
      match attempt t work with
      | Ok () ->
        if failures > 0 then Logger.info "Works again: %s, after %d failures" work.name failures;
        repeat t work ~last ~failures:0 ~pause:(usual_pause work.times)
      | Error (reason, backtrace) ->
        let failures = failures + 1 in
        let pause = retry_pause work.times ~failures in
        Logger.error ?backtrace "Failed: %s (%d in a row, next try within %gs): %s" work.name
          failures pause reason;
        repeat t work ~last ~failures ~pause)

let run_until await_stop ~grace ~env schedule =
  let stopping, stop = Eio.Promise.create () in
  let t =
    {
      clock = (Eio.Stdenv.clock env :> float Eio.Time.clock_ty Eio.Resource.t);
      mono_clock = (Eio.Stdenv.mono_clock env :> Eio.Time.Mono.ty Eio.Resource.t);
      stopping;
      at_work = [];
    }
  in
  let random = Random.State.make_self_init () in
  let begin_with work () =
    repeat t work ~last:neg_infinity ~failures:0 ~pause:(first_pause random work.times)
  in
  Eio.Fiber.first
    (fun () ->
      Eio.Fiber.all ((fun () -> Eio.Promise.await stopping) :: List.map begin_with schedule))
    (fun () ->
      await_stop ();
      Eio.Promise.resolve stop ();
      Eio.Time.Mono.sleep t.mono_clock grace;
      Logger.warn "Cancelling what did not end within %gs: %s" grace
        (String.concat ", " (List.map (fun work -> work.name) t.at_work)))

(* Seconds that a run has when it was cancelled, to roll back a transaction for
   example. *)
let after_cancelling = 1.

let run ?stop ?(grace = Server.default_config.grace) ~env schedule =
  match stop with
  | Some stop -> run_until (fun () -> Eio.Promise.await stop) ~grace ~env schedule
  | None ->
    let cleanup = Server.default_config.cleanup in
    let part = Stop_signals.register ~within:(grace +. after_cancelling +. cleanup) ~cleanup () in
    Fun.protect
      ~finally:(fun () -> Stop_signals.unregister part)
      (fun () -> run_until Stop_signals.await ~grace ~env schedule)
