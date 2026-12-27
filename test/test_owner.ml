(* Functions and handlers that run in the domain of the state. All of this is about several
   domains, so the domains, the sockets and the clock are real ones. No test needs a certain
   speed: who waits for somebody else is told by a promise or an atomic. *)

module Owner = Kirin.Owner
module Request = Kirin.Request
module Response = Kirin.Response
module S = Test_observed
module T = Test_responses

let check = Alcotest.check

let domain =
  Alcotest.testable (fun ppf (id : Domain.id) -> Format.pp_print_int ppf (id :> int)) ( = )

(* Seconds, far more than any of these tests needs. *)
let patience = 20.

let with_patience env fn = Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) patience fn

(* [fn] runs in the domain of the owner. *)
let with_owner fn =
  Eio_main.run @@ fun env ->
  with_patience env @@ fun () ->
  Eio.Switch.run @@ fun sw -> fn ~env (Owner.here ~sw)

let elsewhere env fn = Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) fn

(* Nothing else happens in this domain meanwhile. *)
let keep_busy_until is_so =
  let start = Unix.gettimeofday () in
  while not (Atomic.get is_so) do
    if Unix.gettimeofday () -. start > patience /. 2. then
      Alcotest.fail "the other domain waits for this one";
    Domain.cpu_relax ()
  done

(* -- Functions -------------------------------------------------------------- *)

exception Out_of_stock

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
  let count = ref 0 in
  let add () =
    let before = !count in
    count := before + 1
  in
  let domains = 3 and fibers = 5 and times = 200 in
  let each number fn = Eio.Fiber.all (List.init number (fun _ -> fn)) in
  each domains (fun () ->
    elsewhere env (fun () ->
      each fibers (fun () -> for _ = 1 to times do Owner.run owner add done)));
  check Alcotest.int "all are there" (domains * fibers * times) !count

(* A hundred calls are there before the owner looks at the first one. *)
let turns () =
  with_owner @@ fun ~env owner ->
  let calls = 100 in
  let have_called = Atomic.make false in
  let served = ref 0 and in_a_row = ref 0 and most_in_a_row = ref 0 in
  let count () =
    incr served;
    incr in_a_row;
    most_in_a_row := Int.max !most_in_a_row !in_a_row
  in
  Eio.Fiber.both
    (fun () ->
      elsewhere env @@ fun () ->
      Eio.Switch.run @@ fun sw ->
      for _ = 1 to calls do
        Eio.Fiber.fork ~sw (fun () -> Owner.run owner count)
      done;
      Atomic.set have_called true)
    (fun () ->
      keep_busy_until have_called;
      while !served < calls do
        in_a_row := 0;
        Eio.Fiber.yield ()
      done);
  check Alcotest.int "calls without a turn for another fiber" 1 !most_in_a_row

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

(* As if the caller had called it here: what it has done is done, and the caller may have to
   know what. *)
let a_result_in_spite_of_it () =
  with_owner @@ fun ~env owner ->
  let has_begun, begins = Eio.Promise.create () in
  let work () =
    Eio.Promise.resolve begins ();
    try Eio.Fiber.await_cancel () with Eio.Cancel.Cancelled _ -> 7
  in
  elsewhere env @@ fun () ->
  let result = ref None in
  Eio.Fiber.first
    (fun () -> result := Some (Owner.run owner work))
    (fun () -> Eio.Promise.await has_begun);
  check Alcotest.(option int) "the caller gets it" (Some 7) !result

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

(* -- Requests ----------------------------------------------------------------- *)

(* [app] is served in a domain of its own. [fn] gets the address. *)
let with_server ?(config = Kirin.default_config) ~env app fn =
  let ready, set_ready = Eio.Promise.create () and stop, set_stop = Eio.Promise.create () in
  let serve () =
    elsewhere env @@ fun () ->
    Eio.Switch.run @@ fun sw ->
    Kirin.run app ~sw ~env ~port:0 ~stop
      ~config:{ config with on_finished = ignore }
      ~on_ready:(Eio.Promise.resolve set_ready)
  in
  let ask () =
    Fun.protect
      (fun () -> fn (Eio.Promise.await ready))
      ~finally:(fun () -> Eio.Promise.resolve set_stop ())
  in
  snd (Eio.Fiber.pair serve ask)

let get target = Printf.sprintf "GET %s HTTP/1.1\r\nHost: t\r\nConnection: close\r\n\r\n" target

let post target body =
  Printf.sprintf "POST %s HTTP/1.1\r\nHost: t\r\nConnection: close\r\nContent-Length: %d\r\n\r\n%s"
    target (String.length body) body

let connect ~sw ~env address = Eio.Net.connect ~sw (Eio.Stdenv.net env) address

let ask ~env address wire =
  Eio.Switch.run @@ fun sw ->
  let connection = connect ~sw ~env address in
  Eio.Flow.copy_string wire connection;
  T.only_response (Eio.Flow.read_all connection)

let who : string Eio.Fiber.key = Eio.Fiber.create_key ()

let what_goes_along () =
  let spans = ref [] in
  let config =
    { Kirin.default_config with
      tracer = Some (Kirin.Trace.create (fun batch -> spans := batch @ !spans)) }
  in
  let app owner =
    let at_owner () =
      Kirin.Trace.span "inside" (fun () -> Kirin.Logger.info "here");
      Option.value (Eio.Fiber.get who) ~default:"nobody"
    in
    let handler _ = Kirin.text (Kirin.Trace.span "outside" (fun () -> Owner.run owner at_owner)) in
    Kirin.router
      (Kirin.through
         [ Kirin.provide who (fun _ -> "outer"); Kirin.provide who (Kirin.param "who") ]
         [ Kirin.get "/:who" handler ])
  in
  let response = ref None in
  let entries =
    S.entries_of ~min_level:Info (fun () ->
      with_owner @@ fun ~env owner ->
      with_server ~config ~env (app owner) (fun address ->
        response := Some (ask ~env address (get "/ada"))))
  in
  let response = Option.get !response in
  check Alcotest.string "what is provided, the inner one" "ada" (T.body response);
  let span name = List.find (fun (span : Kirin.Trace.span) -> span.name = name) !spans in
  let inside = span "inside" and outside = span "outside" in
  check Alcotest.(option string) "the span is a part of the other" (Some outside.span_id)
    inside.parent_id;
  match List.filter (fun (e : Kirin.Logger.entry) -> e.message = "here") entries with
  | [ { request_id; span_id; _ } ] ->
    check Alcotest.(option string) "the line says for which request"
      (T.header "x-request-id" response) request_id;
    check Alcotest.(option string) "and in which span" (Some inside.span_id) span_id
  | entries -> Alcotest.failf "%d lines" (List.length entries)

(* A server that answers although the domain of the state does nothing for a while. *)
let a_busy_owner () =
  let app owner =
    let state _ = Kirin.text "state" in
    Kirin.router
      (Kirin.get "/health" (fun _ -> Kirin.text "ok")
       :: Kirin.through
            [ Kirin.time_limit 0.1; Owner.handler owner ]
            [ Kirin.get "/state" state ]
       @ Kirin.through [ Owner.handler owner ] [ Kirin.get "/later" state ])
  in
  with_owner @@ fun ~env owner ->
  with_server ~env (app owner) @@ fun address ->
  let have_answers = Atomic.make false in
  let answers = ref [] in
  Eio.Fiber.both
    (fun () ->
      elsewhere env @@ fun () ->
      answers :=
        List.map (fun target -> (ask ~env address (get target)).status) [ "/health"; "/state" ];
      Atomic.set have_answers true)
    (fun () -> keep_busy_until have_answers);
  check Alcotest.(list int) "one does not need the owner, the other does not wait for ever"
    [ 200; 504 ] !answers;
  check Alcotest.string "and later" "state" (T.body (ask ~env address (get "/later")))

(* -- Whole handlers ------------------------------------------------------------- *)

(* [routes ~where] are all for the owner. [where ()] says where it is called. *)
let with_routes ?config ?on_exception routes fn =
  with_owner @@ fun ~env owner ->
  let home = Domain.self () in
  let where () = if Domain.self () = home then "at the owner" else "elsewhere" in
  let app =
    Kirin.router ?on_exception (Kirin.through [ Owner.handler owner ] (routes ~where))
  in
  with_server ?config ~env app (fun address -> fn ~env address)

let the_whole_request () =
  let routes ~where =
    [
      Kirin.post "/things/:id" (fun req ->
        let query = Option.value (Kirin.query "q" req) ~default:"-" in
        Kirin.text ~status:`Created
          (String.concat "|" [ where (); Kirin.param "id" req; query; Kirin.body req ]));
    ]
  in
  with_routes routes @@ fun ~env address ->
  let body = String.make 100_000 'x' in
  let response = ask ~env address (post "/things/7?q=a%20b" body) in
  check Alcotest.(pair int string) "status and body" (201, "at the owner|7|a b|" ^ body)
    (response.status, T.body response)

let a_body_that_is_too_long () =
  let config =
    { Kirin.default_config with limits = { Kirin.Limits.default with body_size = 4 } }
  in
  let has_run = ref false in
  let routes ~where:_ = [ Kirin.post "/" (fun _ -> has_run := true; Kirin.text "ok") ] in
  with_routes ~config routes @@ fun ~env address ->
  check Alcotest.int "the status" 413 (ask ~env address (post "/" "12345")).status;
  check Alcotest.bool "the handler has not run" false !has_run

let an_exception () =
  let on_exception req exn backtrace =
    match exn with
    | Out_of_stock -> Kirin.problem `Conflict
    | exn -> Kirin.Router.on_exception req exn backtrace
  in
  let routes ~where:_ = [ Kirin.get "/" (fun _ -> raise Out_of_stock) ] in
  with_routes ~on_exception routes @@ fun ~env address ->
  check Alcotest.int "it is the one of the handler" 409 (ask ~env address (get "/")).status

let work_that_goes_on () =
  let in_the_background = Eio.Stream.create 1 and has_come, comes = Eio.Promise.create () in
  let routes ~where =
    let begin_in_the_background req =
      Request.background req (fun () -> Eio.Stream.add in_the_background (where ()))
    in
    let work req =
      begin_in_the_background req;
      Eio.Promise.await_exn (Request.fork req (fun () -> Eio.Fiber.yield (); where ()))
    in
    [
      Kirin.get "/handler" (fun req -> Kirin.text (work req));
      Kirin.get "/stream" (fun req -> Kirin.stream (fun send -> send (work req)));
      Kirin.get "/later" (fun req ->
        Request.background req (fun () ->
          Eio.Promise.await has_come;
          begin_in_the_background req);
        Kirin.text "at once");
    ]
  in
  with_routes routes @@ fun ~env address ->
  let body target = T.body (ask ~env address (get target)) in
  let check_background what =
    check Alcotest.string what "at the owner" (Eio.Stream.take in_the_background)
  in
  check Alcotest.string "fork in a handler" "at the owner" (body "/handler");
  check_background "background in a handler";
  check Alcotest.string "fork in a stream" "at the owner" (body "/stream");
  check_background "background in a stream";
  check Alcotest.string "a response" "at once" (body "/later");
  Eio.Promise.resolve comes ();
  check_background "background when the request is over"

let time () =
  let cancelled = ref 0 in
  let hang _ = Fun.protect Eio.Fiber.await_cancel ~finally:(fun () -> incr cancelled) in
  let short = Kirin.time_limit 0.05 in
  let say where = Kirin.on_response (fun _ -> Response.set_header "x-seen" where) in
  let routes ~where =
    [
      Kirin.get "/of-its-own" (fun req -> Request.set_time_limit 0.05 req; hang req);
      Kirin.get "/of-the-route" (short hang);
      Kirin.get "/seen" (fun req -> say (where ()) (short hang) req);
      Kirin.get "/in-time" (Kirin.time_limit patience (fun _ -> Kirin.text (where ())));
    ]
  in
  with_routes routes @@ fun ~env address ->
  let ask_for target = ask ~env address (get target) in
  let ask target =
    let response = ask_for target in
    (response.status, T.header "x-seen" response)
  in
  let answer = Alcotest.(pair int (option string)) in
  check answer "a handler with a limit of its own" (504, None) (ask "/of-its-own");
  check answer "a limit around it" (504, None) (ask "/of-the-route");
  check answer "a middleware in there sees the response" (504, Some "at the owner") (ask "/seen");
  check Alcotest.int "all are cancelled" 3 !cancelled;
  check Alcotest.string "with a limit around it, the handler is where it was" "at the owner"
    (T.body (ask_for "/in-time"))

(* For a handler that waits for something, but not forever. *)
let a_clock () =
  let clocks = ref [] in
  let routes ~where =
    [
      Kirin.get "/" (fun req ->
        let clock = Option.get (Request.timers req) in
        clocks := clock :: !clocks;
        match Kirin_http.Timers.within clock 0.05 (fun _ -> Eio.Fiber.await_cancel ()) with
        | Error `Timeout -> Kirin.text (where ())
        | Ok () -> Kirin.text "it has ended");
    ]
  in
  with_routes routes @@ fun ~env address ->
  let body () = T.body (ask ~env address (get "/")) in
  let first = body () in
  check Alcotest.(list string) "it works at the owner" [ "at the owner"; "at the owner" ]
    [ first; body () ];
  check Alcotest.bool "all requests share it" true
    (match !clocks with [ one; other ] -> one == other | _ -> false)

(* What is for the connection goes back through both. *)
let an_owner_in_another_one () =
  with_owner @@ fun ~env outer ->
  let inner, set_inner = Eio.Promise.create () and is_over, end_it = Eio.Promise.create () in
  let be_the_inner_one () =
    elsewhere env @@ fun () ->
    Eio.Switch.run @@ fun sw ->
    Eio.Promise.resolve set_inner (Owner.here ~sw, Domain.self ());
    Eio.Promise.await is_over
  in
  let ask_both () =
    let inner, home = Eio.Promise.await inner in
    let is_home () = if Domain.self () = home then "at the inner one" else "elsewhere" in
    let app =
      Kirin.router
        (Kirin.through
           [ Kirin.provide who (fun _ -> "ada"); Owner.handler outer; Owner.handler inner ]
           [
             Kirin.get "/who" (fun _ ->
               Kirin.text (Option.value (Eio.Fiber.get who) ~default:"nobody"));
             Kirin.get "/stream" (fun req ->
               let forked = Request.fork req is_home in
               Kirin.stream (fun send ->
                 List.iter send [ Eio.Promise.await_exn forked; ", "; is_home () ]));
             Kirin.get "/time" (fun req ->
               Request.set_time_limit 0.05 req;
               Eio.Fiber.await_cancel ());
           ])
    in
    with_server ~env app @@ fun address ->
    check Alcotest.string "a stream" "at the inner one, at the inner one"
      (T.body (ask ~env address (get "/stream")));
    check Alcotest.string "what is provided" "ada" (T.body (ask ~env address (get "/who")));
    check Alcotest.int "a limit" 504 (ask ~env address (get "/time")).status
  in
  Eio.Fiber.both be_the_inner_one (fun () ->
    Fun.protect ask_both ~finally:(Eio.Promise.resolve end_it))

(* -- Streams ---------------------------------------------------------------------- *)

(* Reads until [text] has come. *)
let await_text connection text =
  let received = Buffer.create 256 and chunk = Cstruct.create 256 in
  while not (T.contains (Buffer.contents received) text) do
    let length = Eio.Flow.single_read connection chunk in
    Buffer.add_string received (Cstruct.to_string ~len:length chunk)
  done

let a_stream () =
  let has_first, set_has_first = Eio.Promise.create () in
  let routes ~where =
    [
      Kirin.get "/" (fun _ ->
        Kirin.stream (fun send ->
          send "first";
          (* It would never come if the pieces waited for each other. *)
          Eio.Promise.await has_first;
          send (where ())));
    ]
  in
  with_routes routes @@ fun ~env address ->
  Eio.Switch.run @@ fun sw ->
  let connection = connect ~sw ~env address in
  Eio.Flow.copy_string (get "/") connection;
  await_text connection "first";
  Eio.Promise.resolve set_has_first ();
  await_text connection "at the owner"

(* What is somewhere else until it is sent, such as a file, waits until the connection can use
   it. *)
let a_body_in_turns () =
  with_owner @@ fun ~env owner ->
  let write { Response.await_turn; send; _ } = await_turn (); send "text" in
  let handler _ : Response.t =
    { (Kirin.text "") with body = Stream { length = None; write } }
  in
  elsewhere env @@ fun () ->
  let caller = Domain.self () and seen = ref [] in
  let note what = seen := (what, Domain.self ()) :: !seen in
  let response = Owner.handler owner handler (Request.make `GET "/") in
  Stream_body.writer response ~await_turn:(fun () -> note "a turn") note;
  check
    Alcotest.(list (pair string domain))
    "the connection hears of both in its own domain"
    [ ("a turn", caller); ("text", caller) ]
    (List.rev !seen)

(* It needs a clock in the domain of the owner. *)
let a_heartbeat () =
  let has_come, set_has_come = Eio.Promise.create () in
  let routes ~where:_ =
    [
      Kirin.get "/" (fun _ ->
        Kirin.Sse.stream ~heartbeat:0.05 (fun send ->
          Eio.Promise.await has_come;
          send (Kirin.Sse.data "last")));
    ]
  in
  with_routes routes @@ fun ~env address ->
  Eio.Switch.run @@ fun sw ->
  let connection = connect ~sw ~env address in
  Eio.Flow.copy_string (get "/") connection;
  await_text connection "\n:";
  Eio.Promise.resolve set_has_come ();
  await_text connection "data: last"

(* The function can call its connection until it has ended, although the connection is at its
   end too. What comes of that depends on the operating system. *)
let a_client_that_leaves () =
  let last, set_last = Eio.Promise.create () in
  let routes ~where =
    let try_to_send send =
      match send "last" with
      | () | exception Kirin_http.Output.Failed _ -> where ()
      | exception exn -> Printexc.to_string exn
    in
    [
      Kirin.get "/" (fun _ ->
        Kirin.stream (fun send ->
          send "first";
          Fun.protect Eio.Fiber.await_cancel ~finally:(fun () ->
            Eio.Cancel.protect (fun () -> Eio.Promise.resolve set_last (try_to_send send)))));
    ]
  in
  let entries =
    S.entries_of ~min_level:Warn @@ fun () ->
    with_routes routes @@ fun ~env address ->
    Eio.Switch.run (fun sw ->
      let connection = connect ~sw ~env address in
      Eio.Flow.copy_string (get "/") connection;
      await_text connection "first");
    check Alcotest.string "the stream is cancelled" "at the owner" (Eio.Promise.await last)
  in
  check Alcotest.(list string) "that is no failure" []
    (List.map (fun (e : Kirin.Logger.entry) -> e.message) entries)

let an_upgrade () =
  let routes ~where:_ =
    [ Kirin.get "/" (fun _ -> Response.upgrade ~protocol:"echo" (fun _ -> ())) ]
  in
  let status = ref 0 in
  let entries =
    S.entries_of ~min_level:Error (fun () ->
      with_routes routes @@ fun ~env address -> status := (ask ~env address (get "/")).status)
  in
  check Alcotest.int "it is refused" 500 !status;
  let says_why (e : Kirin.Logger.entry) = T.contains e.message "Kirin.Owner.handler" in
  check Alcotest.(list bool) "and the log says why" [ true ] (List.map says_why entries)

(* The body does not have to be in the memory, and a WebSocket is possible. *)
let a_handler_that_is_there_already () =
  with_owner @@ fun ~env:_ owner ->
  let req = Request.make `POST "/" ~body:"text" in
  let seen = ref None in
  let handler req = seen := Some req; Response.upgrade ~protocol:"echo" (fun _ -> ()) in
  let response = Owner.handler owner handler req in
  check Alcotest.bool "it gets the request as it is" true
    (match !seen with Some seen -> seen == req | None -> false);
  check Alcotest.int "and may answer anything" 101 (Response.status_code response)

(* No server has read it, so nobody has to go back to one. *)
let a_request_of_a_test () =
  with_owner @@ fun ~env owner ->
  let home = Domain.self () in
  let where () = if Domain.self () = home then "at the owner" else "elsewhere" in
  let handler req =
    Request.set_time_limit 60. req;
    let forked = Request.fork req where in
    Kirin.stream (fun send ->
      List.iter send [ Eio.Promise.await_exn forked; ", "; where (); ", "; Kirin.body req ])
  in
  elsewhere env @@ fun () ->
  let response = Owner.handler owner handler (Request.make `POST "/" ~body:"text") in
  check Alcotest.string "the body" "at the owner, at the owner, text"
    (Response.body_to_string response)

let () =
  let case name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "owner"
    [
      ( "a function",
        [
          case "there and back" there_and_back;
          case "in its own domain" in_its_own_domain;
          case "from many domains" from_many_domains;
          case "turns" turns;
          case "from a system thread" a_system_thread;
        ] );
      ( "a caller that is cancelled",
        [
          case "while the function runs" while_it_runs;
          case "before it begins" before_it_begins;
          case "a result in spite of it" a_result_in_spite_of_it;
        ] );
      ( "an owner that ends",
        [
          case "before the call" after_the_end;
          case "while calls wait" while_calls_wait;
          case "with an error" a_program_that_fails;
          case "what runs may end" what_runs_may_end;
          case "before it begins" too_late_to_begin;
        ] );
      ( "a request",
        [
          case "what goes along" what_goes_along;
          case "a busy owner" a_busy_owner;
        ] );
      ( "a whole handler",
        [
          case "what it gets" the_whole_request;
          case "a body that is too long" a_body_that_is_too_long;
          case "an exception" an_exception;
          case "work that goes on" work_that_goes_on;
          case "time" time;
          case "a clock" a_clock;
          case "an upgrade" an_upgrade;
          case "in the domain of the owner" a_handler_that_is_there_already;
          case "a request of a test" a_request_of_a_test;
          case "an owner in another one" an_owner_in_another_one;
        ] );
      ( "a stream",
        [
          case "piece by piece" a_stream;
          case "in turns" a_body_in_turns;
          case "a heartbeat" a_heartbeat;
          case "a client that leaves" a_client_that_leaves;
        ] );
    ]
