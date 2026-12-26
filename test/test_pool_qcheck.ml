(** Kirin.Pool under random callers.

    Each caller comes at some time, holds its connection for a while and then
    returns, raises or is cancelled. The clock of the mock backend moves on when
    nothing else can happen, so a run takes no real time, and a caller that is
    never woken shows up as [Deadlock_detected]. *)

module Pool = Kirin.Pool

type ending = Returns | Raises | Cancelled_after of int

type caller = { comes_at : int; holds_for : int; ending : ending }

type plan = {
  own_domain : bool;
  min_size : int;
  max_size : int;
  idle_timeout : int;
  acquire_timeout : int;
  connect_takes : int;
  connect_fails : int -> bool;  (* by number of the attempt *)
  callers : caller list;
}

let show_caller { comes_at; holds_for; ending } =
  Printf.sprintf "at %d for %d, %s" comes_at holds_for
    (match ending with
     | Returns -> "returns"
     | Raises -> "raises"
     | Cancelled_after t -> Printf.sprintf "cancelled after %d" t)

let show_plan plan =
  Printf.sprintf
    "own domain %b, min %d, max %d, idle %d, acquire %d, connect takes %d, fails %s\n%s"
    plan.own_domain plan.min_size plan.max_size plan.idle_timeout plan.acquire_timeout
    plan.connect_takes
    (String.concat "," (List.filter_map (fun n -> if plan.connect_fails n then Some (string_of_int n) else None) (List.init 20 succ)))
    (String.concat "\n" (List.map show_caller plan.callers))

let plan =
  let open QCheck.Gen in
  let caller =
    let* comes_at = int_range 0 20 and* holds_for = int_range 0 10 in
    let* ending =
      oneof_weighted
        [ (4, return Returns); (1, return Raises);
          (2, map (fun t -> Cancelled_after t) (int_range 0 15)) ]
    in
    return { comes_at; holds_for; ending }
  in
  let gen =
    let* own_domain = bool and* max_size = int_range 1 4 in
    let* min_size = int_range 0 max_size in
    let* idle_timeout = int_range 1 10 and* acquire_timeout = int_range 1 10 in
    let* connect_takes = int_range 0 3 and* bad = list_size (int_range 0 4) (int_range 1 12) in
    let* callers = list_size (int_range 1 25) caller in
    return
      { own_domain; min_size; max_size; idle_timeout; acquire_timeout; connect_takes;
        connect_fails = (fun attempt -> List.mem attempt bad); callers }
  in
  QCheck.make gen ~print:show_plan

exception Borrower_failed

type seen = {
  mutable open_now : int;
  mutable most_open : int;
  mutable shared : bool;  (* a connection was lent to two callers at once *)
  mutable answered : int;  (* callers that got a result or their own exception *)
}

let run plan =
  let seen = { open_now = 0; most_open = 0; shared = false; answered = 0 } in
  let attempts = ref 0 in
  let left_over =
    Eio_mock.Backend.run_full @@ fun env ->
    let clock = Eio.Stdenv.mono_clock env in
    let sleep seconds = Eio.Time.Mono.sleep clock (float_of_int seconds) in
    let connect ~sw =
      incr attempts;
      let attempt = !attempts in
      seen.open_now <- seen.open_now + 1;
      seen.most_open <- max seen.most_open seen.open_now;
      Eio.Switch.on_release sw (fun () -> seen.open_now <- seen.open_now - 1);
      sleep plan.connect_takes;
      if plan.connect_fails attempt then Error "refused" else Ok (ref false)
    in
    let domain_mgr =
      if plan.own_domain then Some (Eio_mock.Domain_manager.create ()) else None
    in
    Eio.Switch.run @@ fun sw ->
    let pool =
      Pool.create ~sw ~clock ?domain_mgr ~min_size:plan.min_size ~max_size:plan.max_size
        ~idle_timeout:(float_of_int plan.idle_timeout)
        ~acquire_timeout:(float_of_int plan.acquire_timeout) connect
    in
    let borrow caller in_use =
      if !in_use then seen.shared <- true;
      in_use := true;
      Fun.protect ~finally:(fun () -> in_use := false) (fun () -> sleep caller.holds_for);
      if caller.ending = Raises then raise Borrower_failed
    in
    let use caller =
      match Pool.use pool (borrow caller) with
      | Ok () | Error (Pool.Timeout | Pool.Connect _) -> seen.answered <- seen.answered + 1
      | Error Pool.Closed -> ()
      | exception Borrower_failed -> seen.answered <- seen.answered + 1
    in
    Eio.Fiber.all
      (List.map
         (fun caller () ->
           sleep caller.comes_at;
           match caller.ending with
           | Returns | Raises -> use caller
           | Cancelled_after limit ->
             let limit = Eio.Time.Timeout.seconds clock (float_of_int limit) in
             (match Eio.Time.Timeout.run limit (fun () -> Ok (use caller)) with
              | Ok () -> ()
              | Error `Timeout -> seen.answered <- seen.answered + 1))
         plan.callers);
    Pool.stats pool
  in
  (seen, left_over)

let holds name property =
  QCheck.Test.make ~count:500 ~name plan (fun plan ->
    let seen, left_over = run plan in
    property plan seen left_over)

let () =
  Alcotest.run "Pool QCheck"
    [
      ( "random callers",
        List.map
          (QCheck_alcotest.to_alcotest ~speed_level:`Quick)
          [
            holds "never more than max_size connections" (fun plan seen _ ->
              seen.most_open <= plan.max_size);
            holds "one borrower at a time" (fun _ seen _ -> not seen.shared);
            holds "every caller gets an answer" (fun plan seen _ ->
              seen.answered >= List.length plan.callers);
            holds "nothing stays lent and nobody waits" (fun _ _ (left : Pool.stats) ->
              left.lent = 0 && left.waiting = 0);
            holds "every connection is closed in the end" (fun _ seen _ -> seen.open_now = 0);
          ] );
    ]
