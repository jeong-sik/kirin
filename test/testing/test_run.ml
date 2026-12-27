(* The time of a test, and its end. *)

module T = Kirin_testing
module Client = Kirin_client

let minute = 60.
let day = 86_400.
let the_year_2000 = 946_684_800.
let check_time = Alcotest.(check (float 1e-6))
let check_texts = Alcotest.(check (list string))

let result () = Alcotest.(check int) "what fn returns" 42 (T.run (fun _ -> 42))

let the_time () =
  T.run (fun t ->
    let clock = (T.env t)#clock in
    check_time "at first" the_year_2000 (T.now t);
    check_time "Kirin has the same" the_year_2000 (Kirin.Time_compat.now ());
    T.sleep t (31. *. day);
    check_time "a month later" (the_year_2000 +. (31. *. day)) (T.now t);
    check_time "for Kirin too" (T.now t) (Kirin.Time_compat.now ());
    Eio.Time.sleep_until clock (T.now t +. 0.25);
    check_time "part of a second" (the_year_2000 +. (31. *. day) +. 0.25) (Eio.Time.now clock));
  T.run ~now:1e9 (fun t -> check_time "a time of its own" 1e9 (T.now t));
  (* Somebody who looks at the clock again and waits for the rest would wait for ever. *)
  T.run ~now:0. (fun t ->
    let a_third = 1. /. 3. in
    Eio.Time.sleep_until (T.env t)#clock a_third;
    Alcotest.(check bool) "nobody wakes up too early" true (T.now t >= a_third));
  Alcotest.(check bool) "no clock is left" false (Kirin.Time_compat.has_clock ())

(* As when a test asks something that has a [run] of its own. *)
let inside_of_another () =
  T.run ~now:1e9 @@ fun t ->
  let kirin_is_back name = check_time name (T.now t) (Kirin.Time_compat.now ()) in
  let inside =
    T.run ~now:0. (fun inner ->
      T.sleep inner 5.;
      Kirin.Time_compat.now ())
  in
  check_time "it has a time of its own" 5. inside;
  kirin_is_back "the time from outside";
  Alcotest.check_raises "an exception" Exit (fun () -> T.run (fun _ -> raise Exit));
  kirin_is_back "after an exception"

(* What others had to do comes first, however many turns they need for it. *)
let sleep_is_last () =
  T.run @@ fun t ->
  let said = ref [] in
  let slowly text =
    for _ = 1 to 100 do
      Eio.Fiber.yield ()
    done;
    said := !said @ [ text ]
  in
  Eio.Fiber.fork ~sw:(T.switch t) (fun () ->
    slowly "at once";
    Eio.Time.sleep (T.env t)#clock 5.;
    slowly "after five seconds");
  T.sleep t 0.;
  check_texts "no time" [ "at once" ] !said;
  T.sleep t 5.;
  check_texts "five seconds" [ "at once"; "after five seconds" ] !said

(* {1 A test that would never end} *)

let ends name fn =
  match T.run fn with
  | () -> Alcotest.failf "%s: nothing was wrong" name
  | exception Failure why ->
    let expected = "The test waits for something that does not come" in
    Alcotest.(check bool) (name ^ ": " ^ why) true (String.starts_with ~prefix:expected why)

let beating _req = Kirin.Sse.stream ~heartbeat:15. (fun _send -> Eio.Fiber.await_cancel ())

let for_ever () =
  ends "nothing happens" (fun _ -> Eio.Fiber.await_cancel ());
  ends "a server does something again and again" (fun t ->
    T.serve t "http://localhost" beating;
    let body (response : _ Client.response) = Client.Body.to_string response.body in
    ignore (Client.with_response (T.client t) `GET "http://localhost" body));
  ends "the test takes every exception for something else" (fun _ ->
    try Eio.Fiber.await_cancel () with _ -> ())

let patience () =
  let wait t seconds = Eio.Time.sleep (T.env t)#clock seconds in
  T.run (fun t ->
    T.sleep t (30. *. day);
    wait t (6. *. day);
    T.sleep t minute;
    wait t (6. *. day));
  ends "eight days after the last sleep" (fun t ->
    T.sleep t (30. *. day);
    wait t (8. *. day))

(* {1 Exceptions} *)

exception Mine of int

let exception_of name fn =
  match T.run fn with
  | () -> Alcotest.failf "%s: there was no exception" name
  | exception exn -> exn

let mine = Alcotest.testable (Fmt.of_to_string Printexc.to_string) ( == )

let of_the_test () =
  let first = Mine 1 and cleaned = ref false in
  let exn =
    exception_of "the test" (fun t ->
      Eio.Switch.on_release (T.switch t) (fun () ->
        cleaned := true;
        raise (Mine 2));
      raise first)
  in
  Alcotest.check mine "the one of the test, and no other" first exn;
  Alcotest.(check bool) "but the rest was done" true !cleaned

let of_others () =
  let other = Mine 3 in
  let later t =
    Eio.Fiber.fork ~sw:(T.switch t) (fun () ->
      Eio.Time.sleep (T.env t)#clock 1.;
      raise other)
  in
  let check name fn = Alcotest.check mine name other (exception_of name fn) in
  check "while the test waits" (fun t ->
    later t;
    Eio.Fiber.await_cancel ());
  check "the test makes another one of it" (fun t ->
    later t;
    try Eio.Fiber.await_cancel () with _ -> raise Exit);
  check "when the test is over" (fun t ->
    Eio.Switch.on_release (T.switch t) (fun () -> raise other));
  match
    exception_of "two" (fun t ->
      Eio.Switch.on_release (T.switch t) (fun () -> raise (Mine 4));
      Eio.Switch.on_release (T.switch t) (fun () -> raise (Mine 5)))
  with
  | Eio.Exn.Multiple all -> Alcotest.(check int) "both" 2 (List.length all)
  | exn -> Alcotest.failf "only %s" (Printexc.to_string exn)

(* Eio does not cancel what a switch does at its end. *)
let not_to_be_cancelled () =
  let hold t =
    let never, _ = Eio.Promise.create () in
    Eio.Switch.on_release (T.switch t) (fun () -> Eio.Promise.await never)
  in
  (match T.run hold with
   | () -> Alcotest.fail "something still waits"
   | exception Failure why ->
     let expected = "The test is over, but something in it waits for ever" in
     Alcotest.(check bool) why true (String.starts_with ~prefix:expected why));
  let first = Mine 6 in
  let check name fn = Alcotest.check mine name first (exception_of name fn) in
  check "what the test says comes first" (fun t ->
    hold t;
    raise first);
  check "or what somebody else has said" (fun t ->
    hold t;
    Eio.Fiber.fork ~sw:(T.switch t) (fun () -> raise first));
  ends "or the week" (fun t ->
    hold t;
    Eio.Fiber.await_cancel ());
  Alcotest.(check bool) "no clock is left" false (Kirin.Time_compat.has_clock ())

let nothing_is_left () =
  let ended = ref [] in
  let until_the_end name () =
    Fun.protect Eio.Fiber.await_cancel ~finally:(fun () -> ended := name :: !ended)
  in
  T.run (fun t ->
    let sw = T.switch t in
    Eio.Fiber.fork ~sw (until_the_end "a fiber");
    Eio.Fiber.fork_daemon ~sw (until_the_end "a daemon");
    T.serve t "http://localhost" (fun _ -> until_the_end "a handler" ());
    let c = T.Connection.connect t "http://localhost" in
    T.Connection.send c "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n";
    T.sleep t 1.;
    check_texts "all of them run" [] !ended);
  check_texts "all have ended" [ "a daemon"; "a fiber"; "a handler" ] (List.sort compare !ended)

(* {1 What there is besides} *)

(* What [fn] writes to stderr. *)
let stderr_of fn =
  let path = Filename.temp_file "kirin" ".txt" in
  Fun.protect ~finally:(fun () -> Sys.remove path) @@ fun () ->
  flush stderr;
  let real = Unix.dup Unix.stderr in
  let file = Unix.openfile path [ O_WRONLY ] 0o600 in
  Unix.dup2 file Unix.stderr;
  Unix.close file;
  Fun.protect fn ~finally:(fun () ->
    flush stderr;
    Unix.dup2 real Unix.stderr;
    Unix.close real);
  In_channel.with_open_bin path In_channel.input_all

let silence () =
  let text =
    stderr_of (fun () ->
      T.run @@ fun t ->
      T.sleep t 10.;
      Eio.traceln "of the test";
      T.sleep t 10.)
  in
  Alcotest.(check string) "the clock says nothing" "+of the test\n" text

let other_domains () =
  T.run @@ fun t ->
  let pool = Eio.Executor_pool.create ~sw:(T.switch t) ~domain_count:2 (T.env t)#domain_mgr in
  let domain = Eio.Executor_pool.submit_exn pool ~weight:1. Domain.self in
  Alcotest.(check bool) "it is this one" true (domain = Domain.self ());
  let module Password = Kirin_auth.Password in
  let stored = Password.hash ~pool ~iterations:1 "secret" in
  Alcotest.(check bool) "a password" true (Password.verify ~pool "secret" stored = Ok true)

let without_a_server () =
  let slow _req = Kirin.Time_compat.sleep 60.; Kirin.text "a minute later" in
  let answer = T.run (fun _ -> Kirin.Server.answer slow (Kirin.Request.make `GET "/")) in
  Alcotest.(check string) "its answer" "a minute later" (Kirin.Response.body_to_string answer)

(* What an application has besides its handlers takes the clocks of the test. *)
let next_to_the_server () =
  T.run @@ fun t ->
  let env = T.env t in
  let read = ref 0 in
  let cache = Kirin.Cache.create ~clock:env#mono_clock ~default_ttl:minute () in
  let page _req =
    Kirin.text (Kirin.Cache.get_or_set cache "scores" (fun () -> string_of_int !read))
  in
  let every_ten_minutes =
    Kirin.Schedule.every (10. *. minute) ~name:"read the scores" ~time_limit:minute (fun () ->
      incr read;
      Ok ())
  in
  let never, _ = Eio.Promise.create () in
  Eio.Fiber.fork_daemon ~sw:(T.switch t) (fun () ->
    Kirin.Schedule.run ~stop:never ~env [ every_ten_minutes ];
    `Stop_daemon);
  T.serve t "http://localhost" page;
  let check name expected =
    let page = T.ok (Client.get (T.client t) "http://localhost") in
    Alcotest.(check string) name expected page.body
  in
  check "nothing was read" "0";
  T.sleep t (minute -. 1.);
  check "a page is kept for a minute" "0";
  T.sleep t 2.;
  check "then it is new" "1";
  T.sleep t (60. *. minute);
  check "an hour later" "7"

(* Kirin reads files without Eio when there is none. *)
let files () =
  let path = Filename.temp_file "kirin" ".txt" in
  Fun.protect ~finally:(fun () -> Sys.remove path) @@ fun () ->
  Out_channel.with_open_bin path (fun file -> Out_channel.output_string file "from a file");
  T.run @@ fun t ->
  T.serve t "http://localhost" (Kirin.file path);
  let page = T.ok (Client.get (T.client t) "http://localhost") in
  Alcotest.(check string) "a file" "from a file" page.body

(* A handler that needs more of Eio than there is gets an exception, and does not wait. *)
let not_there () =
  T.run @@ fun t ->
  let handler req =
    match Kirin.Request.path req with
    | "/sleep" -> Eio_unix.sleep 1.; Kirin.text "slept"
    | _ -> Eio_unix.run_in_systhread (fun () -> Kirin.text "a thread")
  in
  T.serve t "http://localhost" handler;
  let status path = (T.ok (Client.get (T.client t) ("http://localhost" ^ path))).status in
  let entries =
    Test_served.entries_of ~min_level:Warn (fun () ->
      Alcotest.(check int) "Eio_unix.sleep" 500 (Http.Status.to_int (status "/sleep"));
      Alcotest.(check int) "a thread" 500 (Http.Status.to_int (status "/thread")))
  in
  Alcotest.(check int) "and the log says why" 2 (List.length entries)

let tests =
  [
    "the result", `Quick, result;
    "the time", `Quick, the_time;
    "a run inside of another one", `Quick, inside_of_another;
    "sleep comes last", `Quick, sleep_is_last;
    "for ever", `Quick, for_ever;
    "patience", `Quick, patience;
    "an exception of the test", `Quick, of_the_test;
    "exceptions of others", `Quick, of_others;
    "what cannot be cancelled", `Quick, not_to_be_cancelled;
    "nothing is left", `Quick, nothing_is_left;
    "the clock is silent", `Quick, silence;
    "other domains", `Quick, other_domains;
    "without a server", `Quick, without_a_server;
    "next to the server", `Quick, next_to_the_server;
    "files", `Quick, files;
    "what is not there", `Quick, not_there;
  ]
