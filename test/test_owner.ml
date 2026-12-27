(* Functions that run in the domain of the state. *)

open Owner_support

let check = Alcotest.check

(* -- Functions -------------------------------------------------------------- *)

let there_and_back () =
  with_owner @@ fun ~env owner ->
  let home = Domain.self () in
  elsewhere env @@ fun () ->
  check Alcotest.bool "the caller is somewhere else" false (Domain.self () = home);
  check domain "the function is at the owner" home (Owner.run owner Domain.self);
  check Alcotest.string "it may wait" "waited"
    (Owner.run owner (fun () -> Eio.Fiber.yield (); "waited"));
  Alcotest.check_raises "what it raises comes back" Out_of_stock (fun () ->
    Owner.run owner (fun () -> raise Out_of_stock));
  check Alcotest.int "the owner goes on" 1 (Owner.run owner (fun () -> 1))

(* A domain records backtraces when that was asked for there. *)
let with_backtraces fn =
  let before = Printexc.backtrace_status () in
  Printexc.record_backtrace true;
  Fun.protect fn ~finally:(fun () -> Printexc.record_backtrace before)

let where_it_was_raised () =
  with_backtraces @@ fun () ->
  with_owner @@ fun ~env owner ->
  let line = __LINE__ + 1 in
  let fail () = raise Out_of_stock in
  elsewhere env @@ fun () ->
  with_backtraces @@ fun () ->
  match Owner.run owner fail with
  | () -> Alcotest.fail "it returns"
  | exception Out_of_stock ->
    let slots = Printexc.backtrace_slots (Printexc.get_raw_backtrace ()) in
    let lines =
      Option.value slots ~default:[||]
      |> Array.to_list
      |> List.filter_map Printexc.Slot.location
      |> List.map (fun (place : Printexc.location) ->
           (Filename.basename place.filename, place.line_number))
    in
    check Alcotest.bool "the caller sees where" true (List.mem ("test_owner.ml", line) lines)

let in_its_own_domain () =
  with_owner @@ fun ~env:_ owner ->
  Eio.Switch.run @@ fun sw ->
  let others = ref 0 in
  Eio.Fiber.fork ~sw (fun () -> Eio.Fiber.yield (); incr others);
  let result = Owner.run owner (fun () -> !others) in
  check Alcotest.(pair int int) "nobody else had a turn" (0, 0) (result, !others)

(* Without the owner, some of these additions would get lost. *)
let from_many_domains () =
  with_owner @@ fun ~env owner ->
  let home = Domain.self () and count = ref 0 in
  let add () =
    if Domain.self () <> home then Alcotest.fail "the caller has run it";
    let before = !count in
    count := before + 1
  in
  let domains = 3 and fibers = 5 and times = 200 in
  let each number fn = Eio.Fiber.all (List.init number (fun _ -> fn)) in
  each domains (fun () ->
    elsewhere env (fun () ->
      each fibers (fun () -> for _ = 1 to times do Owner.run owner add done)));
  check Alcotest.int "all are there" (domains * fibers * times) !count

(* How many turns another fiber of the owner has until [is_so ()]. *)
let turns_until is_so =
  let turns = ref 0 in
  while not (is_so ()) do incr turns; Eio.Fiber.yield () done;
  !turns

let check_few_turns turns =
  if turns > 2 then Alcotest.failf "another fiber had %d turns meanwhile" turns

(* The owner does something else, and a hundred calls are there when it looks. Then its other
   fibers do not have a hundred turns before the last one begins. *)
let all_that_wait () =
  with_owner @@ fun ~env owner ->
  let calls = 100 and have_called = Atomic.make false and served = ref 0 in
  Eio.Fiber.both
    (fun () ->
      elsewhere env @@ fun () ->
      Eio.Switch.run @@ fun sw ->
      for _ = 1 to calls do
        Eio.Fiber.fork ~sw (fun () -> Owner.run owner (fun () -> incr served))
      done;
      Atomic.set have_called true)
    (fun () ->
      keep_busy_until have_called;
      check_few_turns (turns_until (fun () -> !served = calls)))

(* Each of these callers has its next call there as soon as it hears of the last one. So some
   wait nearly always, and never more than there are callers. *)
let calls_without_end () =
  with_owner @@ fun ~env owner ->
  let callers = 20 and enough = 2_000 and is_enough = Atomic.make false in
  let served = ref 0 and most_in_a_row = ref 0 in
  let call _ () =
    while not (Atomic.get is_enough) do Owner.run owner (fun () -> incr served) done
  in
  Eio.Fiber.both
    (fun () -> elsewhere env (fun () -> Eio.Fiber.all (List.init callers call)))
    (fun () ->
      while !served < enough do
        let before = !served in
        Eio.Fiber.yield ();
        most_in_a_row := Int.max !most_in_a_row (!served - before)
      done;
      Atomic.set is_enough true);
  if !most_in_a_row > callers then
    Alcotest.failf "%d calls without a turn for another fiber" !most_in_a_row

(* It cannot wait for the result, and the fibers of its domain go on beside it. *)
let a_system_thread () =
  with_owner @@ fun ~env:_ owner ->
  let has_run = ref false in
  let call () =
    match Owner.run owner (fun () -> has_run := true) with
    | () -> "it returns"
    | exception Effect.Unhandled _ -> "it is refused"
  in
  check Alcotest.string "a call" "it is refused" (Eio_unix.run_in_systhread call);
  for _ = 1 to 5 do Eio.Fiber.yield () done;
  check Alcotest.bool "the function never runs" false !has_run

(* -- When the caller is cancelled --------------------------------------------- *)

let while_it_runs () =
  with_owner @@ fun ~env owner ->
  let has_begun, begins = Eio.Promise.create () and has_ended = Atomic.make false in
  let work () =
    Eio.Promise.resolve begins ();
    Fun.protect Eio.Fiber.await_cancel ~finally:(fun () ->
      Eio.Cancel.protect (fun () -> for _ = 1 to 5 do Eio.Fiber.yield () done);
      Atomic.set has_ended true)
  in
  elsewhere env @@ fun () ->
  let had_ended = ref false in
  Eio.Fiber.first
    (fun () ->
      Fun.protect
        (fun () -> Owner.run owner work)
        ~finally:(fun () -> had_ended := Atomic.get has_ended))
    (fun () -> Eio.Promise.await has_begun);
  check Alcotest.bool "the function has ended before the caller goes on" true !had_ended

let before_it_begins () =
  with_owner @@ fun ~env owner ->
  let is_over = Atomic.make false and has_run = ref false in
  Eio.Fiber.both
    (fun () ->
      elsewhere env @@ fun () ->
      Eio.Fiber.first (fun () -> Owner.run owner (fun () -> has_run := true)) ignore;
      Atomic.set is_over true)
    (* The caller does not wait for that. *)
    (fun () -> keep_busy_until is_over);
  (* The owner takes the calls in order, so this one comes after the other. *)
  elsewhere env (fun () -> Owner.run owner ignore);
  check Alcotest.bool "the function never runs" false !has_run

let call_and_leave owner fn = Eio.Fiber.first (fun () -> Owner.run owner fn) ignore

let behind_those_that_left () =
  with_owner @@ fun ~env owner ->
  let is_there = Atomic.make false and have_run = ref 0 and is_served = ref false in
  Eio.Fiber.both
    (fun () ->
      elsewhere env @@ fun () ->
      for _ = 1 to 100 do call_and_leave owner (fun () -> incr have_run) done;
      Eio.Fiber.both
        (fun () -> Owner.run owner (fun () -> is_served := true))
        (fun () -> Atomic.set is_there true))
    (fun () ->
      keep_busy_until is_there;
      check_few_turns (turns_until (fun () -> !is_served)));
  check Alcotest.int "those that have left" 0 !have_run

(* With a whole handler, it is a request with its body that would stay in the memory. *)
let nothing_is_kept () =
  with_owner @@ fun ~env owner ->
  let has_left = Atomic.make false and value = Weak.create 1 in
  let call () =
    let text = Bytes.make 100_000 'x' in
    Weak.set value 0 (Some text);
    call_and_leave owner (fun () -> ignore (Sys.opaque_identity (Bytes.length text) : int))
  in
  Eio.Fiber.both
    (fun () -> elsewhere env (fun () -> call (); Atomic.set has_left true))
    (fun () ->
      keep_busy_until has_left;
      (* The owner has not looked at the line yet. *)
      Gc.full_major ();
      check Alcotest.bool "somebody still has it" false (Weak.check value 0))

(* As if the caller had called it here: what it has done is done, and the caller may have to
   know what. *)
let in_spite_of_it when_cancelled =
  with_owner @@ fun ~env owner ->
  let has_begun, begins = Eio.Promise.create () in
  let work () =
    Eio.Promise.resolve begins ();
    try Eio.Fiber.await_cancel () with Eio.Cancel.Cancelled _ -> when_cancelled ()
  in
  elsewhere env @@ fun () ->
  let result = ref None in
  let call () =
    result := Some (match Owner.run owner work with value -> Ok value | exception exn -> Error exn)
  in
  Eio.Fiber.first call (fun () -> Eio.Promise.await has_begun);
  !result

let a_result_in_spite_of_it () =
  match in_spite_of_it (fun () -> 7) with
  | Some (Ok 7) -> ()
  | Some (Ok _ | Error _) | None -> Alcotest.fail "the caller does not get it"

let an_exception_in_spite_of_it () =
  match in_spite_of_it (fun () -> raise Out_of_stock) with
  | Some (Error Out_of_stock) -> ()
  | Some (Ok () | Error _) | None -> Alcotest.fail "the caller does not hear of it"

(* -- When the owner ends ------------------------------------------------------ *)

let is_gone owner fn = Alcotest.check_raises "gone" Owner.Gone (fun () -> Owner.run owner fn)

let after_the_end () =
  Eio_main.run @@ fun env ->
  with_patience env @@ fun () ->
  let owner = Eio.Switch.run (fun sw -> Owner.here ~sw) in
  elsewhere env (fun () -> is_gone owner ignore)

(* [at_owner ~sw] is the program at the owner, and [caller owner] is somewhere else. *)
let with_both ~at_owner ~caller =
  Eio_main.run @@ fun env ->
  with_patience env @@ fun () ->
  let owner, set_owner = Eio.Promise.create () in
  Eio.Fiber.both
    (fun () ->
      let owner = Eio.Promise.await owner in
      elsewhere env (fun () -> caller owner))
    (fun () ->
      Eio.Switch.run @@ fun sw ->
      Eio.Promise.resolve set_owner (Owner.here ~sw);
      (* So that the caller has its domain. *)
      Eio.Fiber.yield ();
      at_owner ~sw)

(* The first one has woken the owner up already, the others are still in the line. *)
let while_calls_wait () =
  let have_called = Atomic.make false in
  with_both
    ~at_owner:(fun ~sw:_ -> keep_busy_until have_called)
    ~caller:(fun owner ->
      let call () = is_gone owner (fun () -> Alcotest.fail "it runs") in
      Eio.Fiber.all [ call; call; call; (fun () -> Atomic.set have_called true) ])

(* The owner has failed when they come, but nobody at the owner has had a turn since. *)
let while_it_fails () =
  let have_called = Atomic.make false in
  match
    with_both
      ~at_owner:(fun ~sw -> Eio.Switch.fail sw Out_of_stock; keep_busy_until have_called)
      ~caller:(fun owner ->
        let call () = is_gone owner (fun () -> Alcotest.fail "it runs") in
        Eio.Fiber.all [ call; call; call; (fun () -> Atomic.set have_called true) ])
  with
  | () -> Alcotest.fail "the program did not fail"
  | exception Out_of_stock -> ()

(* Nobody would ever answer what is sent to this one. *)
let too_late_to_begin () =
  Eio_main.run @@ fun _ ->
  let is_refused sw =
    match Owner.here ~sw with
    | (_ : Owner.t) -> false
    | exception (Invalid_argument _ | Eio.Cancel.Cancelled _) -> true
  in
  let ended = Eio.Switch.run Fun.id and failed = ref false in
  check Alcotest.bool "on a switch that has ended" true (is_refused ended);
  Alcotest.check_raises "its own exception" Out_of_stock (fun () ->
    Eio.Switch.run (fun sw ->
      Eio.Switch.fail sw Out_of_stock;
      failed := is_refused sw));
  check Alcotest.bool "on one that has failed" true !failed

let a_program_that_fails () =
  let has_begun, begins = Eio.Promise.create () in
  match
    with_both
      ~at_owner:(fun ~sw -> Eio.Promise.await has_begun; Eio.Switch.fail sw Out_of_stock)
      ~caller:(fun owner ->
        is_gone owner (fun () -> Eio.Promise.resolve begins (); Eio.Fiber.await_cancel ()))
  with
  | () -> Alcotest.fail "the program did not fail"
  | exception Out_of_stock -> ()

let what_runs_may_end () =
  let has_begun, begins = Eio.Promise.create () and has_ended = Atomic.make false in
  with_both
    ~at_owner:(fun ~sw:_ -> Eio.Promise.await has_begun)
    ~caller:(fun owner ->
      let result =
        Owner.run owner (fun () ->
          Eio.Promise.resolve begins ();
          for _ = 1 to 5 do Eio.Fiber.yield () done;
          7)
      in
      check Alcotest.int "the result" 7 result;
      Atomic.set has_ended true);
  check Alcotest.bool "the caller went on" true (Atomic.get has_ended)

let () =
  let case name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "owner"
    [
      ( "a function",
        [
          case "there and back" there_and_back;
          case "where it was raised" where_it_was_raised;
          case "in its own domain" in_its_own_domain;
          case "from many domains" from_many_domains;
          case "all that wait have their turn" all_that_wait;
          case "and so do the other fibers" calls_without_end;
          case "from a system thread" a_system_thread;
        ] );
      ( "a caller that is cancelled",
        [
          case "while the function runs" while_it_runs;
          case "before it begins" before_it_begins;
          case "nobody waits behind it" behind_those_that_left;
          case "nothing of it is kept" nothing_is_kept;
          case "a result in spite of it" a_result_in_spite_of_it;
          case "an exception in spite of it" an_exception_in_spite_of_it;
        ] );
      ( "an owner that ends",
        [
          case "before the call" after_the_end;
          case "while calls wait" while_calls_wait;
          case "while calls come" while_it_fails;
          case "with an error" a_program_that_fails;
          case "what runs may end" what_runs_may_end;
          case "before it begins" too_late_to_begin;
        ] );
    ]
