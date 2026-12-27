type time = {
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  mono_clock : Eio.Time.Mono.ty Eio.Resource.t;
  sleep : float -> unit;
}

let time_of env =
  let clock = (Eio.Stdenv.clock env :> float Eio.Time.clock_ty Eio.Resource.t) in
  {
    clock;
    mono_clock = (Eio.Stdenv.mono_clock env :> Eio.Time.Mono.ty Eio.Resource.t);
    sleep = Eio.Time.sleep clock;
  }

let nanoseconds_per_second = 1e9

(* Rounded up: who waits for a time finds it there afterwards. *)
let nanoseconds seconds =
  let count = Float.ceil (seconds *. nanoseconds_per_second) in
  if count < Int64.to_float Int64.max_int then Int64.of_float (Float.max 0. count)
  else Int64.max_int

(* The clock of the event loop begins at 0, and this one at [start]. *)
module Wall_clock = struct
  type t = { start : float; since_start : Eio.Time.Mono.ty Eio.Resource.t }
  type time = float

  let now t =
    let passed = Mtime.to_uint64_ns (Eio.Time.Mono.now t.since_start) in
    t.start +. (Int64.to_float passed /. nanoseconds_per_second)

  let sleep_until t time =
    Eio.Time.Mono.sleep_until t.since_start (Mtime.of_uint64_ns (nanoseconds (time -. t.start)))
end

let wall_clock =
  let handler = Eio.Time.Pi.clock (module Wall_clock) in
  fun ~start since_start -> Eio.Resource.T ({ Wall_clock.start; since_start }, handler)

(* The clock of a mock event loop writes a line whenever it moves, from outside of all
   fibers of that loop. So the loop runs in a fiber of another one, for which such lines
   go nowhere. What a test writes itself with [traceln] is not concerned. *)
let without_the_lines_of_the_clock fn =
  Eio_mock.Backend.run_full @@ fun env ->
  let ignore_line ?__POS__:_ format = Format.ifprintf Format.err_formatter format in
  Eio.Fiber.with_binding env#debug#traceln { Eio.Debug.traceln = ignore_line } fn

(* The end of the test. *)
exception Over

(* The loop has nothing to do any more, and [sw] has not ended: something in it cannot be
   cancelled. What has gone wrong first is the reason for that end. *)
let stuck sw exn =
  match Option.bind sw Eio.Switch.get_error with
  | Some (Eio.Cancel.Cancelled Over) ->
    Failure
      "The test is over, but something in it waits for ever and cannot be cancelled, such as \
       a function of Eio.Switch.on_release"
  | Some (Eio.Cancel.Cancelled first) -> first
  (* The loop was another one, inside of the test. *)
  | Some _ | None -> exn

(* [in_loop test] calls [test] in an event loop, with a switch. This is what [fn] returns
   there. Then what still runs in the switch is cancelled. An exception of [fn] comes out
   alone: what else fails then has come of it. *)
let with_an_end in_loop fn =
  let result = ref None and switch = ref None in
  let test ~sw time =
    switch := Some sw;
    (match fn ~sw time with
     | value -> result := Some (Ok value)
     | exception exn ->
       let backtrace = Printexc.get_raw_backtrace () in
       (* Otherwise something in [sw] has failed first, and [fn] was cancelled. *)
       if not (Eio.Fiber.is_cancelled ()) then result := Some (Error (exn, backtrace)));
    Eio.Switch.fail sw Over
  in
  let failures =
    match in_loop test with
    | () | (exception Over) -> []
    | exception Eio.Exn.Multiple all -> List.filter (function Over, _ -> false | _ -> true) all
    | exception (Eio_mock.Backend.Deadlock_detected as exn) ->
      let backtrace = Printexc.get_raw_backtrace () in
      [ stuck !switch exn, backtrace ]
    | exception exn -> [ exn, Printexc.get_raw_backtrace () ]
  in
  match !result, failures with
  | Some (Ok value), [] -> value
  | Some (Error (exn, backtrace)), _ | (None | Some (Ok _)), [ (exn, backtrace) ] ->
    Printexc.raise_with_backtrace exn backtrace
  | (None | Some (Ok _)), several -> raise (Eio.Exn.Multiple several)

(* Servers do some things again and again, so the clock always goes on. It tells that a
   test waits for nothing when it has gone on for so long. *)
let patience = 7. *. 86_400.

let rec watch clock ~patient_until =
  let until = !patient_until in
  Eio.Time.sleep_until clock until;
  if !patient_until > until then watch clock ~patient_until
  else
    failwith
      "The test waits for something that does not come: a week has passed on its clock since \
       the last Kirin_testing.sleep"

(* The shortest time there is. When it is over, all fibers have done what they had to do
   before it. *)
let an_instant = Mtime.Span.ns

let run ~now fn =
  Kirin.Time_compat.restoring_clock @@ fun () ->
  without_the_lines_of_the_clock @@ fun () ->
  let in_loop test =
    Eio_mock.Backend.run_full @@ fun env ->
    let mono_clock = (Eio.Stdenv.mono_clock env :> Eio.Time.Mono.ty Eio.Resource.t) in
    let clock = wall_clock ~start:now mono_clock in
    Kirin.Time_compat.set_clock clock;
    Eio.Switch.run ~name:"test" @@ fun sw ->
    let patient_until = ref (now +. patience) in
    let sleep seconds =
      patient_until := Float.max !patient_until (Eio.Time.now clock +. seconds +. patience);
      (* The wall clock is a double: in the year 2000 it goes in steps of 119 ns. The other
         one, on which a server has its limits, counts every nanosecond. So the same number
         of seconds can end earlier on one of them. *)
      Eio.Fiber.both
        (fun () -> Eio.Time.sleep clock seconds)
        (fun () ->
          Eio.Time.Mono.sleep_span mono_clock (Mtime.Span.of_uint64_ns (nanoseconds seconds)));
      Eio.Time.Mono.sleep_span mono_clock an_instant
    in
    Eio.Fiber.fork_daemon ~sw (fun () -> watch clock ~patient_until);
    test ~sw { clock; mono_clock; sleep }
  in
  with_an_end in_loop fn
