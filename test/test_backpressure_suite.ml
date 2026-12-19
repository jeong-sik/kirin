(** Backpressure tests (Phase 9) *)

open Alcotest
open Test_helpers

module BP = Kirin.Backpressure

(* [within_deadline f] runs [f env] in a separate domain with its own Eio
   scheduler and fails if it has not returned after [deadline_s]. A loop
   that spins without yielding, or a wait inside [Eio.Cancel.protect],
   cannot be interrupted by an Eio timeout in the same domain; running it
   in another domain lets the test report the hang instead of hanging. On
   timeout that domain is left running and ends with the process. *)
let deadline_s = 5.0
let poll_interval_s = 0.001

let within_deadline f =
  let outcome = Atomic.make None in
  let domain =
    Domain.spawn (fun () ->
      let r = try Ok (Eio_main.run f) with e -> Error e in
      Atomic.set outcome (Some r))
  in
  let stop = Unix.gettimeofday () +. deadline_s in
  let rec wait () =
    match Atomic.get outcome with
    | Some r ->
      Domain.join domain;
      (match r with Ok v -> v | Error e -> raise e)
    | None ->
      if Unix.gettimeofday () > stop then
        failf "did not return within %.0f s" deadline_s
      else begin
        Unix.sleepf poll_interval_s;
        wait ()
      end
  in
  wait ()

(* How long a test waits before cancelling an operation that blocks. *)
let cancel_after_s = 0.05

let test_buffer_create () =
  let buf = BP.Buffer.create ~capacity:10 () in
  check bool "is empty" true (BP.Buffer.is_empty buf);
  check bool "not full" false (BP.Buffer.is_full buf);
  check int "length" 0 (BP.Buffer.length buf)

let test_buffer_push_pop () =
  let buf = BP.Buffer.create ~capacity:5 () in
  BP.Buffer.push buf 1;
  BP.Buffer.push buf 2;
  BP.Buffer.push buf 3;
  check int "length after push" 3 (BP.Buffer.length buf);
  let v1 = BP.Buffer.pop buf in
  check int "first pop" 1 v1;
  let v2 = BP.Buffer.pop buf in
  check int "second pop" 2 v2;
  check int "length after pop" 1 (BP.Buffer.length buf)

let test_buffer_try_pop () =
  let buf = BP.Buffer.create ~capacity:5 () in
  check (option int) "empty try_pop" None (BP.Buffer.try_pop buf);
  BP.Buffer.push buf 42;
  check (option int) "non-empty try_pop" (Some 42) (BP.Buffer.try_pop buf);
  check (option int) "empty again" None (BP.Buffer.try_pop buf)

let test_buffer_drop_oldest () =
  let buf = BP.Buffer.create ~capacity:3 ~strategy:Drop_oldest () in
  BP.Buffer.push buf 1;
  BP.Buffer.push buf 2;
  BP.Buffer.push buf 3;
  (* Buffer full, next push should drop oldest *)
  BP.Buffer.push buf 4;
  check int "length still 3" 3 (BP.Buffer.length buf);
  let v1 = BP.Buffer.pop buf in
  check int "oldest dropped" 2 v1  (* 1 was dropped *)

let test_channel_create () =
  let ch = BP.Channel.create ~capacity:100 () in
  check bool "not closed" false (BP.Channel.is_closed ch);
  check int "empty length" 0 (BP.Channel.length ch)

let test_channel_send_recv () =
  let ch = BP.Channel.create ~capacity:10 () in
  BP.Channel.send ch "hello";
  BP.Channel.send ch "world";
  check int "length" 2 (BP.Channel.length ch);
  let v1 = BP.Channel.recv ch in
  check string "first recv" "hello" v1;
  let v2 = BP.Channel.recv ch in
  check string "second recv" "world" v2

let test_channel_close () =
  let ch = BP.Channel.create ~capacity:10 () in
  BP.Channel.send ch "data";
  BP.Channel.close ch;
  check bool "is closed" true (BP.Channel.is_closed ch);
  (* Can still receive buffered data *)
  let v = BP.Channel.recv ch in
  check string "recv after close" "data" v;
  (* After buffer empty, raises Channel_closed *)
  check_raises "recv on closed empty" BP.Channel_closed (fun () ->
    ignore (BP.Channel.recv ch))

let test_rate_limiter_create () =
  let limiter = BP.RateLimiter.create ~rate:100.0 ~burst:10 () in
  let available = BP.RateLimiter.available limiter in
  check bool "has tokens" true (available > 0)

let test_rate_limiter_acquire () =
  let limiter = BP.RateLimiter.create ~rate:1000.0 ~burst:5 () in
  (* Should be able to acquire burst tokens immediately *)
  for _ = 1 to 5 do
    check bool "acquire" true (BP.RateLimiter.try_acquire limiter)
  done;
  (* After burst, should be empty (or nearly) *)
  check bool "burst exhausted" true (BP.RateLimiter.available limiter <= 1)

let test_window_create () =
  let win = BP.Window.create ~initial_size:1000 ~max_size:65536 () in
  check int "initial size" 1000 (BP.Window.current_size win);
  check int "available" 1000 (BP.Window.available win);
  check int "in flight" 0 (BP.Window.in_flight win)

let test_window_reserve_release () =
  let win = BP.Window.create ~initial_size:100 () in
  BP.Window.reserve win 30;
  check int "after reserve" 70 (BP.Window.available win);
  check int "in flight" 30 (BP.Window.in_flight win);
  BP.Window.release win 30;
  check int "after release" 100 (BP.Window.available win);
  check int "in flight after" 0 (BP.Window.in_flight win)

let test_window_update_size () =
  let win = BP.Window.create ~initial_size:100 ~max_size:500 () in
  BP.Window.update_size win 300;
  check int "new size" 300 (BP.Window.current_size win);
  (* Cannot exceed max *)
  BP.Window.update_size win 1000;
  check int "capped at max" 500 (BP.Window.current_size win)

(* Window validation:

   - [create ~max_size:0], a negative [initial_size] or
     [initial > max] is rejected; [initial_size = 0] is allowed and
     [reserve] waits for [update_size]
   - [reserve ~amount:0] or negative is rejected: a negative amount
     lowers [in_flight], breaking the invariant
   - [reserve ~amount:N] with [N > max_size] is rejected: the wait
     could never end, even after a full [release] / [update_size]
   - negative [update_size] and [release] are rejected *)

let test_window_create_rejects_zero_max () =
  check_raises "max_size 0"
    (Invalid_argument
       "Backpressure.Window.create: max_size must be > 0 (got 0)")
    (fun () -> ignore (BP.Window.create ~max_size:0 ()))

let test_window_create_rejects_negative_max () =
  check_raises "max_size -1"
    (Invalid_argument
       "Backpressure.Window.create: max_size must be > 0 (got -1)")
    (fun () -> ignore (BP.Window.create ~max_size:(-1) ()))

(* A zero window is a normal HTTP/2 state: the peer has granted no
   credit yet. reserve waits until update_size opens the window. *)
let test_window_zero_initial_waits_for_update () =
  let win = BP.Window.create ~initial_size:0 ~max_size:100 () in
  check int "starts closed" 0 (BP.Window.current_size win);
  Eio.Fiber.both
    (fun () -> BP.Window.reserve win 10)
    (fun () ->
      (* The first fiber runs until reserve blocks on the zero window. *)
      check int "reserve waits on a zero window" 0 (BP.Window.in_flight win);
      BP.Window.update_size win 50);
  check int "reserved after the update" 10 (BP.Window.in_flight win)

let test_window_create_rejects_negative_initial () =
  check_raises "initial -1"
    (Invalid_argument
       "Backpressure.Window.create: initial_size must be >= 0 (got -1)")
    (fun () -> ignore (BP.Window.create ~initial_size:(-1) ()))

let test_window_update_size_zero_and_negative () =
  let win = BP.Window.create ~initial_size:100 ~max_size:500 () in
  BP.Window.update_size win 0;
  check int "zero accepted" 0 (BP.Window.current_size win);
  check_raises "negative rejected"
    (Invalid_argument
       "Backpressure.Window.update_size: new_size must be >= 0 (got -5)")
    (fun () -> BP.Window.update_size win (-5));
  check int "size unchanged after rejection" 0 (BP.Window.current_size win)

let test_window_release_rejects_negative () =
  let win = BP.Window.create ~initial_size:100 () in
  BP.Window.reserve win 30;
  check_raises "negative release"
    (Invalid_argument
       "Backpressure.Window.release: amount must be >= 0 (got -5)")
    (fun () -> BP.Window.release win (-5));
  check int "in_flight unchanged" 30 (BP.Window.in_flight win)

let test_window_blocked_reserve_is_cancellable env =
  let clock = Eio.Stdenv.clock env in
  let win = BP.Window.create ~initial_size:10 ~max_size:100 () in
  BP.Window.reserve win 10;
  (match
     Eio.Time.with_timeout clock cancel_after_s (fun () ->
       BP.Window.reserve win 5;
       Ok ())
   with
   | Error `Timeout -> ()
   | Ok () -> fail "reserve on a full window returned");
  check int "cancelled reserve left in_flight unchanged" 10
    (BP.Window.in_flight win);
  BP.Window.release win 10;
  BP.Window.reserve win 5;
  check int "window usable after cancelled reserve" 5 (BP.Window.in_flight win)

exception Consumer_failed

let test_with_window_releases_on_exception () =
  let window = BP.Window.create ~initial_size:10 ~max_size:100 () in
  let producer yield = yield "item" in
  let windowed = BP.with_window ~window ~item_size:4 producer in
  check_raises "consumer exception propagates" Consumer_failed (fun () ->
    windowed (fun _ -> raise Consumer_failed));
  check int "reservation returned" 0 (BP.Window.in_flight window)

let test_window_create_rejects_initial_above_max () =
  check_raises "initial > max"
    (Invalid_argument
       "Backpressure.Window.create: initial_size (500) > max_size (100)")
    (fun () -> ignore (BP.Window.create ~initial_size:500 ~max_size:100 ()))

let test_window_reserve_rejects_nonpositive_amount () =
  let win = BP.Window.create ~initial_size:100 ~max_size:1000 () in
  check_raises "amount 0"
    (Invalid_argument
       "Backpressure.Window.reserve: amount must be > 0 (got 0)")
    (fun () -> BP.Window.reserve win 0);
  check_raises "amount -5"
    (Invalid_argument
       "Backpressure.Window.reserve: amount must be > 0 (got -5)")
    (fun () -> BP.Window.reserve win (-5));
  (* Invariant: in_flight stays at 0 — the rejected calls did not
     corrupt the counter. *)
  check int "in_flight unchanged" 0 (BP.Window.in_flight win)

let test_window_reserve_rejects_amount_above_max () =
  let win = BP.Window.create ~initial_size:100 ~max_size:200 () in
  check_raises "amount > max_size"
    (Invalid_argument
       "Backpressure.Window.reserve: amount 300 exceeds max_size 200 (would block forever)")
    (fun () -> BP.Window.reserve win 300);
  check int "in_flight unchanged" 0 (BP.Window.in_flight win)

let test_window_reserve_at_max_succeeds () =
  (* Boundary: exactly [max_size] amount is allowed (it will
     block until the window grows, but it is not an a-priori
     deadlock).  Pin so a future "off-by-one tightening" cannot
     regress the contract. *)
  let win = BP.Window.create ~initial_size:200 ~max_size:200 () in
  BP.Window.reserve win 200;
  check int "in_flight at cap" 200 (BP.Window.in_flight win)

(* Before this PR, [Drop_newest] inside [Buffer.push] was a fatal
   silent bug: the strategy's loop body was [()] inside
   [while is_full t], so once the buffer hit capacity the fiber
   spun the CPU forever — the strategy "drop the incoming item if
   the buffer is full" was effectively unimplemented. *)

let test_buffer_drop_newest_does_not_spin () =
  let buf = BP.Buffer.create ~capacity:2 ~strategy:Drop_newest () in
  BP.Buffer.push buf 1;
  BP.Buffer.push buf 2;
  (* Buffer at capacity.  These calls would spin forever before
     this PR; if the test returns at all, the push loop
     terminates. *)
  BP.Buffer.push buf 3;
  BP.Buffer.push buf 4;
  check int "size capped at capacity" 2 (BP.Buffer.length buf);
  (* The retained items are the original two in FIFO order; the
     newer ones must have been dropped. *)
  check int "first stays" 1 (BP.Buffer.pop buf);
  check int "second stays" 2 (BP.Buffer.pop buf);
  check int "buffer drained" 0 (BP.Buffer.length buf)

let test_buffer_drop_newest_room_after_pop () =
  (* Once the consumer drains an item the producer can refill the
     slot — Drop_newest is a per-push decision, not a permanent
     "buffer closed" state. *)
  let buf = BP.Buffer.create ~capacity:1 ~strategy:Drop_newest () in
  BP.Buffer.push buf 1;
  BP.Buffer.push buf 2;  (* dropped *)
  check int "first kept" 1 (BP.Buffer.pop buf);
  BP.Buffer.push buf 3;  (* room is back *)
  check int "third kept after drain" 3 (BP.Buffer.pop buf)

let test_buffer_capacity_zero_rejected () =
  check_raises "capacity 0"
    (Invalid_argument "Backpressure.Buffer.create: capacity must be > 0 (got 0)")
    (fun () -> ignore (BP.Buffer.create ~capacity:0 ()));
  check_raises "capacity -1"
    (Invalid_argument "Backpressure.Buffer.create: capacity must be > 0 (got -1)")
    (fun () -> ignore (BP.Buffer.create ~capacity:(-1) ()))

let test_buffer_error_strategy_keeps_buffer_usable () =
  let buf = BP.Buffer.create ~capacity:1 ~strategy:BP.Error () in
  BP.Buffer.push buf 1;
  check_raises "overflow" BP.Buffer_overflow (fun () -> BP.Buffer.push buf 2);
  check int "pop after overflow" 1 (BP.Buffer.pop buf);
  BP.Buffer.push buf 3;
  check int "push after overflow" 3 (BP.Buffer.pop buf)

let test_buffer_blocked_push_is_cancellable env =
  let clock = Eio.Stdenv.clock env in
  let buf = BP.Buffer.create ~capacity:1 () in
  BP.Buffer.push buf 1;
  (match
     Eio.Time.with_timeout clock cancel_after_s (fun () ->
       BP.Buffer.push buf 2;
       Ok ())
   with
   | Error `Timeout -> ()
   | Ok () -> fail "push on a full Block buffer returned");
  check int "cancelled push left the buffer unchanged" 1 (BP.Buffer.length buf);
  check int "pop after cancelled push" 1 (BP.Buffer.pop buf)

let test_buffer_blocked_pop_is_cancellable env =
  let clock = Eio.Stdenv.clock env in
  let buf = BP.Buffer.create ~capacity:1 () in
  (match
     Eio.Time.with_timeout clock cancel_after_s (fun () ->
       Ok (BP.Buffer.pop buf))
   with
   | Error `Timeout -> ()
   | Ok _ -> fail "pop on an empty buffer returned");
  BP.Buffer.push buf 7;
  check int "pop after cancelled pop" 7 (BP.Buffer.pop buf)

let test_channel_close_wakes_blocked_recv () =
  let ch = BP.Channel.create ~capacity:1 () in
  let outcome, () =
    Eio.Fiber.pair
      (fun () ->
        match BP.Channel.recv ch with
        | _ -> `Received
        | exception BP.Channel_closed -> `Closed)
      (fun () ->
        (* The first fiber runs until recv blocks on the empty channel. *)
        Eio.Fiber.yield ();
        BP.Channel.close ch)
  in
  match outcome with
  | `Closed -> ()
  | `Received -> fail "recv on a closed empty channel returned a value"

let test_channel_close_wakes_blocked_send () =
  let ch = BP.Channel.create ~capacity:1 () in
  BP.Channel.send ch 1;
  let outcome, () =
    Eio.Fiber.pair
      (fun () ->
        match BP.Channel.send ch 2 with
        | () -> `Sent
        | exception BP.Channel_closed -> `Closed)
      (fun () ->
        (* The first fiber runs until send blocks on the full channel. *)
        Eio.Fiber.yield ();
        BP.Channel.close ch)
  in
  (match outcome with
   | `Closed -> ()
   | `Sent -> fail "send on a closed full channel returned");
  check int "the value sent before close is still buffered" 1 (BP.Channel.recv ch)

let test_channel_to_seq_waits_for_producer () =
  (* Regression guard: this also passes with the old 1 ms polling loop,
     because the test process has a global clock set. The producer runs in
     the same domain, so [to_seq] must wait in a way that lets other
     fibers run. *)
  let ch = BP.Channel.create ~capacity:1 () in
  let received, () =
    Eio.Fiber.pair
      (fun () -> List.of_seq (BP.Channel.to_seq ch))
      (fun () ->
        List.iter (BP.Channel.send ch) [1; 2; 3];
        BP.Channel.close ch)
  in
  check (list int) "every value, then the end" [1; 2; 3] received

let tests = [
  test_case "buffer create" `Quick (with_eio test_buffer_create);
  test_case "buffer push pop" `Quick (with_eio test_buffer_push_pop);
  test_case "buffer try_pop" `Quick (with_eio test_buffer_try_pop);
  test_case "buffer drop oldest" `Quick (with_eio test_buffer_drop_oldest);
  test_case "buffer drop newest terminates" `Quick (fun () ->
    within_deadline (fun _env -> test_buffer_drop_newest_does_not_spin ()));
  test_case "buffer drop newest room after pop" `Quick (fun () ->
    within_deadline (fun _env -> test_buffer_drop_newest_room_after_pop ()));
  test_case "buffer error strategy keeps buffer usable" `Quick (fun () ->
    within_deadline (fun _env -> test_buffer_error_strategy_keeps_buffer_usable ()));
  test_case "buffer blocked push is cancellable" `Quick (fun () ->
    within_deadline test_buffer_blocked_push_is_cancellable);
  test_case "buffer blocked pop is cancellable" `Quick (fun () ->
    within_deadline test_buffer_blocked_pop_is_cancellable);
  test_case "buffer capacity <= 0 rejected" `Quick (with_eio test_buffer_capacity_zero_rejected);
  test_case "channel create" `Quick (with_eio test_channel_create);
  test_case "channel send recv" `Quick (with_eio test_channel_send_recv);
  test_case "channel close" `Quick (with_eio test_channel_close);
  test_case "channel close wakes blocked recv" `Quick (fun () ->
    within_deadline (fun _env -> test_channel_close_wakes_blocked_recv ()));
  test_case "channel close wakes blocked send" `Quick (fun () ->
    within_deadline (fun _env -> test_channel_close_wakes_blocked_send ()));
  test_case "channel to_seq waits for producer" `Quick (fun () ->
    within_deadline (fun _env -> test_channel_to_seq_waits_for_producer ()));
  test_case "rate limiter create" `Quick (with_eio test_rate_limiter_create);
  test_case "rate limiter acquire" `Quick (with_eio test_rate_limiter_acquire);
  test_case "window create" `Quick (with_eio test_window_create);
  test_case "window reserve release" `Quick (with_eio test_window_reserve_release);
  test_case "window update size" `Quick (with_eio test_window_update_size);
  test_case "window create rejects zero max" `Quick (with_eio test_window_create_rejects_zero_max);
  test_case "window create rejects negative max" `Quick (with_eio test_window_create_rejects_negative_max);
  test_case "window zero initial waits for update" `Quick (fun () ->
    within_deadline (fun _env -> test_window_zero_initial_waits_for_update ()));
  test_case "window create rejects negative initial" `Quick (with_eio test_window_create_rejects_negative_initial);
  test_case "window update_size zero and negative" `Quick (with_eio test_window_update_size_zero_and_negative);
  test_case "window release rejects negative" `Quick (with_eio test_window_release_rejects_negative);
  test_case "window blocked reserve is cancellable" `Quick (fun () ->
    within_deadline test_window_blocked_reserve_is_cancellable);
  test_case "with_window releases on exception" `Quick (with_eio test_with_window_releases_on_exception);
  test_case "window create rejects initial above max" `Quick (with_eio test_window_create_rejects_initial_above_max);
  test_case "window reserve rejects nonpositive amount" `Quick (with_eio test_window_reserve_rejects_nonpositive_amount);
  test_case "window reserve rejects amount above max" `Quick (with_eio test_window_reserve_rejects_amount_above_max);
  test_case "window reserve at exact max succeeds" `Quick (with_eio test_window_reserve_at_max_succeeds);
]
