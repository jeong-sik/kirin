(* The code of API.md, "After a Response" and "Heavy Work", as it is there, and what it
   does: with domains, threads and programs of the computer. What hangs here is ended by
   an alarm. *)

(* {1 The application} *)

let create_user = Kirin.param "name"
let mails_sent = ref []
let while_sending = ref (fun () -> ())
let send_welcome_mail user = !while_sending (); mails_sent := user :: !mails_sent
let price = float_of_int

(* {1 API.md} *)

let with_permit semaphore fn =
  Eio.Semaphore.acquire semaphore;
  Fun.protect fn ~finally:(fun () -> Eio.Semaphore.release semaphore)

let mails = Eio.Semaphore.make 10

let sign_up ~clock req =
  let user = create_user req in
  Kirin.Request.background req (fun () ->
    with_permit mails (fun () ->
      Eio.Time.with_timeout_exn clock 30. (fun () -> send_welcome_mail user)));
  Kirin.redirect "/welcome"

let computations = Eio.Semaphore.make 2

let on_another_core ~env compute =
  with_permit computations (fun () ->
    Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) compute)

let sales ~env orders _ =
  let total =
    on_another_core ~env (fun () ->
      List.fold_left (fun sum order -> Eio.Fiber.yield (); sum +. price order) 0. orders)
  in
  Kirin.text (Printf.sprintf "%.2f" total)

let threads = Eio.Semaphore.make 4
let in_a_thread fn = ignore threads; Eio_unix.run_in_systhread fn

let programs = Eio.Semaphore.make 2

let output_of ~env ~max_size command =
  with_permit programs (fun () ->
    Eio.Switch.run @@ fun sw ->
    let manager = Eio.Stdenv.process_mgr env in
    let output, its_output = Eio.Process.pipe ~sw manager in
    let program =
      Eio.Process.spawn ~sw manager command
        ~stdin:(Eio.Flow.string_source "")
        ~stdout:its_output
    in
    Eio.Flow.close its_output;
    let text = Eio.Buf_read.parse_exn Eio.Buf_read.take_all output ~max_size in
    Eio.Process.await_exn program;
    text)

(* By what is in it, whatever its name says: "image/png" for example *)
let type_of_file ~env path =
  String.trim (output_of ~env ~max_size:1000 [ "file"; "--brief"; "--mime-type"; "--"; path ])

(* {1 What it does} *)

let patience = 60

let in_an_event_loop fn () =
  ignore (Unix.alarm patience : int);
  Fun.protect ~finally:(fun () -> ignore (Unix.alarm 0 : int)) (fun () -> Eio_main.run fn)

let rec wait_until condition = if not (condition ()) then (Eio.Fiber.yield (); wait_until condition)

(* [fn] is cancelled when [condition] holds. *)
let cancel_when condition fn =
  Eio.Fiber.first (fun () -> ignore (fn ())) (fun () -> wait_until condition)

let rec raise_to value atomic =
  let current = Atomic.get atomic in
  if value > current && not (Atomic.compare_and_set atomic current value) then raise_to value atomic

(* Other threads of this domain can run in the meantime. *)
let block_until condition = while not (condition ()) do Unix.sleepf 0.001 done

(* At most [most] of [work] run at once, and that many do. *)
let check_limit most work =
  let at_work = Atomic.make 0 and seen = Atomic.make 0 in
  let one () =
    raise_to (Atomic.fetch_and_add at_work 1 + 1) seen;
    (* The first ones go on when all of them are there. *)
    block_until (fun () -> Atomic.get seen >= most);
    Unix.sleepf 0.01;
    Atomic.decr at_work
  in
  Eio.Fiber.all (List.init (3 * most) (fun _ () -> work one));
  Alcotest.(check int) "at once" most (Atomic.get seen)

(* The function that [run] gets blocks its thread until another fiber has said something.
   If [run] stops the other fibers, that is for ever. *)
let check_others_go_on run =
  let said = Atomic.make false in
  Eio.Fiber.both
    (fun () -> run (fun () -> block_until (fun () -> Atomic.get said)))
    (fun () -> Atomic.set said true)

let a_computation =
  in_an_event_loop @@ fun env ->
  Alcotest.(check int) "its result" 42 (on_another_core ~env (fun () -> 42));
  Alcotest.check_raises "its exception" Exit (fun () -> on_another_core ~env (fun () -> raise Exit));
  Alcotest.(check string) "in a handler" "6.00"
    (Kirin.Response.body_to_string (sales ~env [ 1; 2; 3 ] (Kirin.Request.make `GET "/")));
  check_others_go_on (on_another_core ~env);
  check_limit 2 (on_another_core ~env)

(* The request waits for the end of the computation, which hears of the cancellation
   when it yields. *)
let a_cancelled_computation =
  in_an_event_loop @@ fun env ->
  let begun = Atomic.make false and ended = Atomic.make false in
  let compute () =
    Atomic.set begun true;
    Fun.protect
      ~finally:(fun () -> Atomic.set ended true)
      (fun () -> while true do Eio.Fiber.yield () done)
  in
  cancel_when (fun () -> Atomic.get begun) (fun () -> on_another_core ~env compute);
  Alcotest.(check bool) "it has ended" true (Atomic.get ended);
  (* One that waits for its turn never begins. *)
  let go_on = Atomic.make false and at_work = Atomic.make 0 in
  let busy () =
    Atomic.incr at_work;
    block_until (fun () -> Atomic.get go_on)
  in
  let run compute () = on_another_core ~env compute in
  Eio.Fiber.all
    [
      run busy;
      run busy;
      (fun () ->
        wait_until (fun () -> Atomic.get at_work = 2);
        let passed = ref 0 in
        cancel_when
          (fun () -> incr passed; !passed > 100)
          (run (fun () -> Alcotest.fail "it has begun"));
        Atomic.set go_on true);
    ];
  check_limit 2 (on_another_core ~env)

let a_function_that_blocks =
  in_an_event_loop @@ fun _ ->
  Alcotest.(check int) "its result" 42 (in_a_thread (fun () -> Unix.sleepf 0.001; 42));
  check_others_go_on in_a_thread;
  check_limit 4 in_a_thread

let is_running pid =
  match Unix.kill pid 0 with
  | () -> true
  | exception Unix.Unix_error (ESRCH, _, _) -> false

let with_file text fn =
  let path = Filename.temp_file "kirin-heavy" "" in
  Fun.protect ~finally:(fun () -> Sys.remove path) @@ fun () ->
  Out_channel.with_open_bin path (fun file -> Out_channel.output_string file text);
  fn path

(* A shell that leaves its process to [command], and its number in a file. *)
let with_its_number command fn =
  with_file "" @@ fun path ->
  let number () = int_of_string_opt (String.trim (In_channel.with_open_bin path In_channel.input_all)) in
  fn [ "sh"; "-c"; "echo $$ > \"$0\"; exec " ^ command; path ] number

let check_gone number =
  match number () with
  | None -> Alcotest.fail "it was never there"
  | Some pid -> Alcotest.(check bool) "it is gone" false (is_running pid)

let a_program =
  in_an_event_loop @@ fun env ->
  let output_of = output_of ~env ~max_size:1000 in
  Alcotest.(check string) "its output" "a; b\n" (output_of [ "echo"; "a; b" ]);
  Alcotest.(check string) "no input" "" (output_of [ "cat" ]);
  Unix.putenv "KIRIN_TEST_SECRET" "secret";
  Alcotest.(check string) "it sees no secrets" "PATH=/usr/bin:/bin\n" (output_of [ "env" ]);
  (match output_of [ "sh"; "-c"; "exit 3" ] with
   | _ -> Alcotest.fail "it has not failed"
   | exception Eio.Io (Eio.Process.E (Eio.Process.Child_error status), _) ->
     Alcotest.(check bool) "how it ended" true (status = `Exited 3));
  with_file "hello" (fun path ->
    Alcotest.(check string) "a file" "text/plain" (type_of_file ~env path));
  with_its_number "yes" (fun command number ->
    (match output_of command with
     | _ -> Alcotest.fail "all of it"
     | exception Failure _ -> ());
    check_gone number);
  with_its_number "sleep 60" (fun command number ->
    cancel_when (fun () -> Option.is_some (number ())) (fun () -> output_of command);
    check_gone number)

(* What API.md says of [~stdin]. *)
let a_program_that_does_not_read =
  in_an_event_loop @@ fun env ->
  let more_than_a_pipe_holds = String.make 1_000_000 'x' in
  match
    Eio.Process.run (Eio.Stdenv.process_mgr env) [ "true" ]
      ~stdin:(Eio.Flow.string_source more_than_a_pipe_holds)
  with
  | () -> Alcotest.fail "nobody has noticed"
  | exception Eio.Io _ -> ()

(* The requests here have no server, so [background] returns when the mail is sent. *)
let a_mail =
  in_an_event_loop @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let handler = Kirin.router [ Kirin.post "/users/:name" (sign_up ~clock) ] in
  let sign_up name = ignore (handler (Kirin.Request.make `POST ("/users/" ^ name)) : Kirin.Response.t) in
  sign_up "ann";
  Alcotest.(check (list string)) "it is sent" [ "ann" ] !mails_sent;
  let at_work = ref 0 and most = ref 0 in
  while_sending :=
    (fun () ->
      incr at_work;
      most := max !most !at_work;
      Eio.Time.sleep clock 0.001;
      decr at_work);
  Eio.Fiber.all (List.init 30 (fun _ () -> sign_up "bob"));
  Alcotest.(check int) "at once" 10 !most

let how_long =
  in_an_event_loop @@ fun env ->
  let manager = Eio.Stdenv.domain_mgr env in
  let median times = List.nth (List.sort Float.compare times) (List.length times / 2) in
  let measure fn =
    median
      (List.init 200 (fun _ ->
         let start = Unix.gettimeofday () in
         fn ();
         (Unix.gettimeofday () -. start) *. 1e6))
  in
  Eio.Switch.run @@ fun sw ->
  let pool = Eio.Executor_pool.create ~sw ~domain_count:1 manager in
  let domain = measure (fun () -> Eio.Domain_manager.run manager (fun () -> ())) in
  let in_pool = measure (fun () -> Eio.Executor_pool.submit_exn pool ~weight:1.0 (fun () -> ())) in
  let yields = measure (fun () -> for _ = 1 to 1000 do Eio.Fiber.yield () done) in
  let thread = measure (fun () -> Eio_unix.run_in_systhread (fun () -> ())) in
  Alcotest.failf "medians in microseconds: domain %.0f, pool %.0f, thread %.0f, 1000 yields %.0f"
    domain in_pool thread yields

let () =
  let case name test = Alcotest.test_case name `Quick test in
  Alcotest.run "Heavy work"
    [
      ( "elsewhere",
        [
          case "how long" how_long;
          case "a computation" a_computation;
          case "a cancelled computation" a_cancelled_computation;
          case "a function that blocks" a_function_that_blocks;
          case "a program" a_program;
          case "a program that does not read" a_program_that_does_not_read;
        ] );
      ("after a response", [ case "a mail" a_mail ]);
    ]
