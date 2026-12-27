(* Requests that need the domain of the state, and handlers that run there. *)

open Owner_support
module Request = Kirin.Request
module Response = Kirin.Response
module S = Test_observed
module T = Test_responses

let check = Alcotest.check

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

(* Reads until [text] has come. *)
let await_text connection text =
  let received = Buffer.create 256 and chunk = Cstruct.create 256 in
  while not (T.contains (Buffer.contents received) text) do
    let length = Eio.Flow.single_read connection chunk in
    Buffer.add_string received (Cstruct.to_string ~len:length chunk)
  done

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

(* The application can bind it again for a part of its work, or take it away. The program at
   the owner has a name of its own, and that is not for a request. *)
let what_is_there_now () =
  Eio_main.run @@ fun env ->
  with_patience env @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  let owner = Eio.Fiber.with_binding who "the program" (fun () -> Owner.here ~sw) in
  let seen = ref [] in
  let look () =
    let name = Owner.run owner (fun () -> Eio.Fiber.get who) in
    seen := Option.value name ~default:"nobody" :: !seen
  in
  let handler _ =
    look ();
    Eio.Fiber.with_binding who "bob" look;
    Eio.Fiber.without_binding who look;
    Kirin.text "ok"
  in
  elsewhere env @@ fun () ->
  let app = Kirin.provide who (fun _ -> "ada") handler in
  ignore (app (Request.make `GET "/") : Response.t);
  check Alcotest.(list string) "who it is for the owner" [ "ada"; "bob"; "nobody" ] (List.rev !seen)

(* Both write down something about the same request, one of them at the owner. *)
let a_span_of_two_domains () =
  let spans = ref [] and each = 500 and ready = Atomic.make 0 in
  let config =
    { Kirin.default_config with
      tracer = Some (Kirin.Trace.create (fun batch -> spans := batch @ !spans)) }
  in
  let prefix = "test." in
  let add first () =
    Atomic.incr ready;
    while Atomic.get ready < 2 do Domain.cpu_relax () done;
    for i = first to first + each - 1 do Kirin.Trace.add [ (prefix ^ string_of_int i, `Int i) ] done
  in
  let app owner _ =
    Eio.Fiber.both (fun () -> Owner.run owner (add 0)) (add each);
    Kirin.text "ok"
  in
  (with_owner @@ fun ~env owner ->
   with_server ~config ~env (app owner) @@ fun address ->
   ignore (ask ~env address (get "/") : T.response));
  let attributes = List.concat_map (fun (span : Kirin.Trace.span) -> span.attributes) !spans in
  let ours = List.filter (fun (name, _) -> String.starts_with ~prefix name) attributes in
  check Alcotest.int "none is lost" (2 * each) (List.length ours)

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

(* What needs the owner fails, and nothing else. *)
let a_server_that_lives_longer () =
  let statuses = ref [] in
  let entries =
    S.entries_of ~min_level:Error @@ fun () ->
    Eio_main.run @@ fun env ->
    with_patience env @@ fun () ->
    let owner = Eio.Switch.run (fun sw -> Owner.here ~sw) in
    let ok _ = Kirin.text "ok" in
    let app =
      Kirin.router
        (Kirin.get "/health" ok
         :: Kirin.through [ Owner.handler owner ] [ Kirin.get "/state" ok ])
    in
    with_server ~env app @@ fun address ->
    let status target = (ask ~env address (get target)).status in
    statuses := List.map status [ "/state"; "/health" ]
  in
  check Alcotest.(list int) "the statuses" [ 500; 200 ] !statuses;
  let says_why (e : Kirin.Logger.entry) = T.contains e.message "Kirin.Owner.Gone" in
  check Alcotest.(list bool) "the log says why" [ true ] (List.map says_why entries)

(* -- Whole handlers ------------------------------------------------------------- *)

(* [fn ~where]: [where ()] says where it is called. Here is the owner. *)
let with_where fn =
  let home = Domain.self () in
  fn ~where:(fun () -> if Domain.self () = home then "at the owner" else "elsewhere")

(* [routes ~where] are all for the owner, and [on_exception ~where] is outside of it. *)
let with_routes ?config ?on_exception routes fn =
  with_owner @@ fun ~env owner ->
  with_where @@ fun ~where ->
  let on_exception = Option.map (fun on_exception -> on_exception ~where) on_exception in
  let app =
    Kirin.router ?on_exception (Kirin.through [ Owner.handler owner ] (routes ~where))
  in
  with_server ?config ~env app (fun address -> fn ~env address)

(* What a handler goes through that has one owner, or two. The nearest one is here. *)
let behind_one fn = with_owner (fun ~env owner -> fn ~env [ Owner.handler owner ])

let behind_two fn =
  with_owner @@ fun ~env inner ->
  with_another_owner ~env @@ fun outer ~sw:_ ->
  fn ~env [ Owner.handler outer; Owner.handler inner ]

(* A middleware that looks at the response, and changes nothing. *)
let look = Kirin.on_response (fun _ response -> response)

let messages = List.map (fun (e : Kirin.Logger.entry) -> e.message)

(* The lines about a function that was given to the background. Others can say that a request
   has failed, or that a server goes on without something that takes too long. *)
let about_the_background entries =
  let beginnings = [ "Failed in the"; "Not finished in the"; "Not done in the" ] in
  List.filter
    (fun message -> List.exists (fun prefix -> String.starts_with ~prefix message) beginnings)
    (messages entries)

let not_finished = "Not finished in the background: the server or the owner has already stopped"
let not_done = "Not done in the background: the server or the owner has already stopped"
let has_failed = "Failed in the background: " ^ Printexc.to_string Out_of_stock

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

let fail _ = raise Out_of_stock

(* The router outside has the last word on it, in its own domain and with the request of
   there. Behind a middleware that looks at the response, somebody asks for it at the owner. *)
let an_exception () =
  let told = Eio.Stream.create 1 in
  let on_exception ~where req exn backtrace =
    match exn with
    | Out_of_stock ->
      Request.background req (fun () -> Eio.Stream.add told (where ()));
      Kirin.text ~status:`Conflict (where ())
    | exn -> Kirin.Router.on_exception req exn backtrace
  in
  let routes ~where:_ =
    Kirin.get "/" fail
    :: Kirin.through
         [ Kirin.on_response (fun _ -> Response.set_header "x-seen" "yes") ]
         [ Kirin.get "/seen" fail ]
  in
  with_routes ~on_exception routes @@ fun ~env address ->
  let check_answer target seen =
    let response = ask ~env address (get target) in
    check Alcotest.(pair int string) target (409, "elsewhere") (response.status, T.body response);
    check Alcotest.(option string) "a middleware in there" seen (T.header "x-seen" response);
    check Alcotest.string "work for the background" "elsewhere" (Eio.Stream.take told)
  in
  check_answer "/" None;
  check_answer "/seen" (Some "yes")

(* The page about it can look into the state too. *)
let a_stream_about_an_exception () =
  with_owner @@ fun ~env owner ->
  with_where @@ fun ~where ->
  let on_exception _ _ _ = Kirin.stream (fun send -> send (where ())) in
  let body app = with_server ~env app (fun address -> T.body (ask ~env address (get "/"))) in
  check Alcotest.string "of a router at the owner" "at the owner"
    (body (Owner.handler owner (Kirin.router ~on_exception [ Kirin.get "/" fail ])));
  check Alcotest.string "of one outside" "elsewhere"
    (body
       (Kirin.router ~on_exception
          (Kirin.through [ Owner.handler owner; look ] [ Kirin.get "/" fail ])))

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

(* As in the domain of the connection: what a handler reads before one of these calls and
   writes after it needs no lock. *)
let nobody_comes_in_between () =
  let turns = ref 0 and is_over = ref false and seen = ref [] in
  let routes ~where:_ =
    [
      Kirin.get "/" (fun req ->
        let meanwhile what fn =
          let before = !turns in
          fn ();
          seen := (what, !turns - before) :: !seen
        in
        meanwhile "set_time_limit" (fun () -> Request.set_time_limit patience req);
        meanwhile "background" (fun () -> Request.background req Eio.Fiber.yield);
        meanwhile "fork" (fun () ->
          ignore (Request.fork req Eio.Fiber.yield : unit Eio.Promise.or_exn));
        meanwhile "on_response" (fun () ->
          ignore (look (fun _ -> Kirin.text "") req : Response.t));
        Kirin.text "ok");
    ]
  in
  with_routes routes @@ fun ~env address ->
  Eio.Fiber.both
    (fun () -> while not !is_over do incr turns; Eio.Fiber.yield () done)
    (fun () -> ignore (ask ~env address (get "/") : T.response); is_over := true);
  check
    Alcotest.(list (pair string int))
    "the turns of another fiber"
    [ ("set_time_limit", 0); ("background", 0); ("fork", 0); ("on_response", 0) ]
    (List.rev !seen)

(* The same with many handlers, whose requests come from three domains. *)
let handlers_without_a_lock () =
  let config = { Kirin.default_config with domains = 3 } in
  let requests = 60 and count = ref 0 in
  let routes ~where:_ =
    [
      Kirin.get "/" (fun req ->
        let before = !count in
        Request.set_time_limit patience req;
        Request.background req Eio.Fiber.yield;
        ignore (Request.fork req Eio.Fiber.yield : unit Eio.Promise.or_exn);
        let response = look (fun _ -> Kirin.text "ok") req in
        count := before + 1;
        response);
    ]
  in
  with_routes ~config routes @@ fun ~env address ->
  let ask _ () = ignore (ask ~env address (get "/") : T.response) in
  Eio.Fiber.all (List.init requests ask);
  check Alcotest.int "all are there" requests !count

(* An application that was written for one domain may have variables of its own. *)
let variables_of_the_application () =
  let as_ada handler req = Eio.Fiber.with_binding who "ada" (fun () -> handler req) in
  let answer _ = Kirin.text (Option.value (Eio.Fiber.get who) ~default:"nobody") in
  let routes ~where:_ = Kirin.through [ as_ada; look ] [ Kirin.get "/" answer ] in
  with_routes routes @@ fun ~env address ->
  check Alcotest.string "in the handler" "ada" (T.body (ask ~env address (get "/")))

(* Work that has to be finished belongs into the background, and this handler learns only now
   that there is some. *)
let work_of_a_cancelled_handler () =
  let in_the_background = Eio.Stream.create 1 in
  let routes ~where =
    let work () = Eio.Fiber.yield (); Eio.Stream.add in_the_background (where ()) in
    [
      Kirin.get "/" (fun req ->
        Request.set_time_limit 0.05 req;
        Fun.protect Eio.Fiber.await_cancel ~finally:(fun () -> Request.background req work));
    ]
  in
  with_routes routes @@ fun ~env address ->
  check Alcotest.int "its time is over" 504 (ask ~env address (get "/")).status;
  check Alcotest.string "the work" "at the owner" (Eio.Stream.take in_the_background)

let a_failure_in_the_background () =
  let id = ref None in
  let routes ~where:_ =
    let fail () = Eio.Fiber.yield (); raise Out_of_stock in
    [ Kirin.get "/" (fun req -> Request.background req fail; Kirin.text "ok") ]
  in
  let entries =
    S.entries_of ~min_level:Error @@ fun () ->
    with_routes routes @@ fun ~env address ->
    id := T.header "x-request-id" (ask ~env address (get "/"))
  in
  match entries with
  | [ { message; request_id; backtrace = Some backtrace; _ } ] ->
    check Alcotest.string "what the log says"
      ("Failed in the background: " ^ Printexc.to_string Out_of_stock) message;
    check Alcotest.(option string) "of which request" !id request_id;
    check Alcotest.bool backtrace true (T.contains backtrace "test_owner_requests.ml")
  | entries -> Alcotest.failf "%d lines" (List.length entries)

(* The server cancels a stream that goes on for too long. This one has some work left, which
   begins before the server can say that it is too late. *)
let work_that_comes_too_late () =
  let log_of behind_owners work =
    let stream req =
      let more_work () = Request.background req work in
      Kirin.stream (fun send ->
        send "first";
        Fun.protect Eio.Fiber.await_cancel ~finally:more_work)
    in
    about_the_background
    @@ S.entries_of ~min_level:Error
    @@ fun () ->
    behind_owners @@ fun ~env owners ->
    let app = Kirin.router (Kirin.through owners [ Kirin.get "/" stream ]) in
    Eio.Switch.run @@ fun sw ->
    with_server ~config:{ Kirin.default_config with grace = 0.05 } ~env app @@ fun address ->
    let connection = connect ~sw ~env address in
    Eio.Flow.copy_string (get "/") connection;
    await_text connection "first"
  in
  let check_behind owners behind_owners =
    let has_ended = ref 0 in
    let check what expected work =
      check Alcotest.(list string) (what ^ ", behind " ^ owners) expected
        (log_of behind_owners work)
    in
    (* Long enough for all domains to hear that it is too late. *)
    let take_a_moment () = Eio.Cancel.protect (fun () -> Eio_unix.sleep 0.1); incr has_ended in
    check "it is done" [] (fun () -> incr has_ended);
    check "it is done later" [] take_a_moment;
    check "it fails" [ has_failed ] fail;
    check "it fails later" [ has_failed ] (fun () -> take_a_moment (); fail ());
    check "it waits" [ not_finished ] Eio.Fiber.await_cancel;
    Alcotest.(check int) "so many have ended" 3 !has_ended
  in
  check_behind "one owner" behind_one;
  check_behind "two owners" behind_two

(* The server knows of what runs at the owner for its requests. *)
let when_the_server_stops () =
  let ended_by_itself = ref false and was_cancelled = ref false in
  let serve grace work =
    let routes ~where:_ =
      [ Kirin.get "/" (fun req -> Request.background req (work req); Kirin.text "ok") ]
    in
    with_routes ~config:{ Kirin.default_config with grace } routes @@ fun ~env address ->
    ignore (ask ~env address (get "/") : T.response)
  in
  let entries =
    S.entries_of ~min_level:Warn @@ fun () ->
    serve patience (fun req () ->
      Eio.Promise.await (Request.stopping req);
      Eio_unix.sleep 0.05;
      ended_by_itself := true);
    serve 0.05 (fun _ () ->
      Fun.protect Eio.Fiber.await_cancel ~finally:(fun () -> was_cancelled := true))
  in
  check Alcotest.bool "it waits" true !ended_by_itself;
  check Alcotest.bool "but not for ever" true !was_cancelled;
  let is_said (e : Kirin.Logger.entry) = T.contains e.message "work in the background: 1" in
  check Alcotest.(list bool) "the operator learns of it" [ true ] (List.map is_said entries)

(* The last step of some work is to give the rest to another function. Meanwhile the domain
   of the server does something else, and the server waits for nothing but this work. *)
let work_that_is_passed_on () =
  let is_held = Atomic.make false and may_go_on = Atomic.make false in
  let hold_the_domain _ _ _ =
    Atomic.set is_held true;
    keep_busy_until may_go_on;
    Kirin.text "held"
  in
  let kept = ref None and has_turn, take_turn = Eio.Promise.create () in
  let has_passed_on, pass_on = Eio.Promise.create () and is_done = ref false in
  let rest () = Eio_unix.sleep 0.05; is_done := true in
  let work req () =
    Eio.Promise.await has_turn;
    Request.background req rest;
    Eio.Promise.resolve pass_on ()
  in
  let handler req =
    kept := Some req;
    Request.background req (work req);
    Kirin.text "ok"
  in
  let entries =
    S.entries_of ~min_level:Error @@ fun () ->
    with_owner @@ fun ~env owner ->
    let app =
      Kirin.router ~on_exception:hold_the_domain
        (Kirin.through [ Owner.handler owner ] [ Kirin.get "/" handler ])
    in
    let config = { Kirin.default_config with grace = patience } in
    Eio.Switch.run @@ fun sw ->
    with_server ~config ~env app @@ fun address ->
    ignore (ask ~env address (get "/") : T.response);
    let req = Option.get !kept in
    Eio.Fiber.fork ~sw (fun () ->
      Eio.Promise.await (Request.stopping req);
      Eio_unix.sleep 0.05;
      Eio.Fiber.both
        (fun () ->
          match look fail req with
          | (_ : Response.t) -> Alcotest.fail "it does not fail"
          | exception Out_of_stock -> ())
        (fun () ->
          while not (Atomic.get is_held) do Eio.Fiber.yield () done;
          Eio.Promise.resolve take_turn ();
          Eio.Promise.await has_passed_on;
          Atomic.set may_go_on true))
  in
  check Alcotest.(list string) "the log" [] (messages entries);
  check Alcotest.bool "the server waits for the rest" true !is_done

(* The last thing that the handler does. When the owner in the middle hears of it, that one is
   in the middle of a turn. So the response is in front, and the work comes in the next turn,
   but the owner has something else to do in between. *)
let the_last_work_of_a_handler () =
  let check_before what answer =
    let is_done = ref false and is_over = Atomic.make false in
    let entries =
      S.entries_of ~min_level:Error @@ fun () ->
      with_owner @@ fun ~env inner ->
      Eio.Switch.run @@ fun sw ->
      with_another_owner ~env @@ fun outer ~sw:_ ->
      let is_held = Atomic.make false and has_answered = Atomic.make false in
      let hold_the_domain () =
        Atomic.set is_held true;
        keep_busy_until has_answered;
        Eio.Fiber.yield ();
        (* Time enough for a server that waits for nothing to end. *)
        let start = Unix.gettimeofday () in
        while not (Atomic.get is_over) && Unix.gettimeofday () -. start < 0.3 do
          Domain.cpu_relax ()
        done
      in
      let work () = Eio_unix.sleep 0.05; is_done := true in
      let handler req =
        Eio.Fiber.fork ~sw (fun () -> Owner.run outer hold_the_domain);
        while not (Atomic.get is_held) do Eio.Fiber.yield () done;
        (* This one has its turn when the handler has ended. *)
        Eio.Fiber.fork ~sw (fun () -> Eio.Fiber.yield (); Atomic.set has_answered true);
        Request.background req work;
        answer ()
      in
      let owners = [ Owner.handler outer; Owner.handler inner ] in
      let app = Kirin.router (Kirin.through owners [ Kirin.get "/" handler ]) in
      with_server ~config:{ Kirin.default_config with grace = patience } ~env app (fun address ->
        ignore (ask ~env address (get "/") : T.response));
      Atomic.set is_over true
    in
    check Alcotest.(list string) (what ^ ": the log") [] (about_the_background entries);
    check Alcotest.bool (what ^ ": the server waits for the work") true !is_done
  in
  check_before "a response" (fun () -> Kirin.text "ok");
  check_before "an exception" fail

(* It ends with its request, here when the response has been sent. *)
let a_fork_that_goes_on () =
  let ended = Eio.Stream.create 1 in
  let routes ~where =
    let wait () =
      Fun.protect Eio.Fiber.await_cancel ~finally:(fun () -> Eio.Stream.add ended (where ()))
    in
    [
      Kirin.get "/" (fun req ->
        ignore (Request.fork req wait : unit Eio.Promise.or_exn);
        Kirin.text "ok");
    ]
  in
  with_routes routes @@ fun ~env address ->
  ignore (ask ~env address (get "/") : T.response);
  check Alcotest.string "it is cancelled" "at the owner" (Eio.Stream.take ended)

(* The server goes on, but nothing of this request does. *)
let after_the_request () =
  let kept = ref None and was_cancelled = ref false in
  let routes ~where:_ = [ Kirin.get "/" (fun req -> kept := Some req; Kirin.text "ok") ] in
  with_routes routes @@ fun ~env address ->
  ignore (ask ~env address (get "/") : T.response);
  let wait () =
    Fun.protect Eio.Fiber.await_cancel ~finally:(fun () -> was_cancelled := true)
  in
  let forked = Request.fork (Option.get !kept) wait in
  check Alcotest.bool "the promise says so" true
    (Result.is_error (Eio.Promise.await forked));
  check Alcotest.bool "the function has ended" true !was_cancelled

(* A fiber of the program can still have a request when neither its connection nor the server is
   there any more. *)
let after_the_server () =
  let kept = ref None and has_run = ref false in
  let run () = has_run := true in
  let stream req = Kirin.stream (fun send -> kept := Some (req, send); send "text") in
  let entries =
    S.entries_of ~min_level:Error @@ fun () ->
    with_owner @@ fun ~env owner ->
    let app = Kirin.router (Kirin.through [ Owner.handler owner ] [ Kirin.get "/" stream ]) in
    with_server ~env app (fun address -> ignore (ask ~env address (get "/") : T.response));
    let req, send = Option.get !kept in
    (match Request.Private.within_its_time ignore req with
     | Ok () | Error `Timeout -> Alcotest.fail "nobody looks at this limit"
     | exception Owner.Gone -> ());
    Request.set_time_limit patience req;
    Request.background req run;
    check Alcotest.bool "fork says so" true
      (Result.is_error (Eio.Promise.await (Request.fork req run)));
    match send "more" with
    | () -> Alcotest.fail "send returns"
    | exception Invalid_argument _ -> ()
  in
  check Alcotest.bool "nothing runs" false !has_run;
  check Alcotest.(list string) "the log" [ not_done ] (messages entries)

(* The owner between the two is still there. It learns only now that the server is not, and has
   other things to do than to fail because of that. *)
let after_the_server_of_another_owner () =
  let entries =
    S.entries_of ~min_level:Error @@ fun () ->
    behind_two @@ fun ~env owners ->
    let kept = ref None in
    let handler req = kept := Some req; Kirin.text "ok" in
    let app = Kirin.router (Kirin.through owners [ Kirin.get "/" handler ]) in
    with_server ~env app (fun address -> ignore (ask ~env address (get "/") : T.response));
    let req = Option.get !kept and wait _ = Eio.Fiber.await_cancel () in
    (match Request.Private.within_its_time wait req with
     | Ok () | Error `Timeout -> Alcotest.fail "nobody looks at this limit"
     | exception Owner.Gone -> ());
    Request.set_time_limit patience req;
    Request.background req wait;
    check Alcotest.bool "fork says so" true
      (Result.is_error (Eio.Promise.await (Request.fork req wait)));
    with_server ~env app (fun address ->
      check Alcotest.int "it goes on for others" 200 (ask ~env address (get "/")).status)
  in
  check Alcotest.(list string) "the log" [ not_finished ] (messages entries)

(* The other way round: the server goes on, but what the owner has begun for it does not. *)
let an_owner_that_fails () =
  let id = ref None in
  let work req () =
    Fun.protect Eio.Fiber.await_cancel ~finally:(fun () -> Request.background req ignore)
  in
  let entries =
    S.entries_of ~min_level:Error @@ fun () ->
    Eio_main.run @@ fun env ->
    let owner, set_owner = Eio.Promise.create () and fails, fail = Eio.Promise.create () in
    let be_the_owner () =
      elsewhere env @@ fun () ->
      Eio.Switch.run @@ fun sw ->
      Eio.Promise.resolve set_owner (Owner.here ~sw);
      Eio.Promise.await fails;
      Eio.Switch.fail sw Out_of_stock
    in
    let ask_it () =
      let handler req = Request.background req (work req); Kirin.text "ok" in
      let app =
        Kirin.router
          (Kirin.through [ Owner.handler (Eio.Promise.await owner) ] [ Kirin.get "/" handler ])
      in
      with_server ~env app @@ fun address ->
      id := T.header "x-request-id" (ask ~env address (get "/"));
      Eio.Promise.resolve fail ()
    in
    Eio.Fiber.both
      (fun () ->
        match be_the_owner () with
        | () -> Alcotest.fail "it does not fail"
        | exception Out_of_stock -> ())
      ask_it
  in
  check Alcotest.(list string) "the log" [ not_done; not_finished ] (messages entries);
  let request_id (e : Kirin.Logger.entry) = e.request_id in
  check
    Alcotest.(list (option string))
    "both say of which request" [ !id; !id ] (List.map request_id entries)

(* The function runs at the inner one, which is still there. *)
let an_owner_in_the_middle_that_fails () =
  let log_of serve =
    about_the_background
    @@ S.entries_of ~min_level:Error
    @@ fun () ->
    with_owner @@ fun ~env inner ->
    Eio.Switch.run @@ fun here ->
    with_another_owner ~env @@ fun outer ~sw ->
    let fail () = Eio.Switch.fail sw Out_of_stock in
    let app handler =
      Kirin.router
        (Kirin.through [ Owner.handler outer; Owner.handler inner ] [ Kirin.get "/" handler ])
    in
    serve ~env ~here ~outer ~fail app
  in
  let wait req = Request.background req Eio.Fiber.await_cancel; Kirin.text "ok" in
  check Alcotest.(list string) "when it holds the function" [ not_finished ]
    (log_of (fun ~env ~here:_ ~outer ~fail app ->
       with_server ~env (app wait) @@ fun address ->
       ignore (ask ~env address (get "/") : T.response);
       try Owner.run outer fail with Owner.Gone -> ()));
  check Alcotest.(list string) "when that is still in its line" [ not_finished ]
    (log_of (fun ~env ~here ~outer ~fail app ->
       let is_held = Atomic.make false and has_work = Atomic.make false in
       let fail_soon () = Atomic.set is_held true; keep_busy_until has_work; fail () in
       let handler req =
         Eio.Fiber.fork ~sw:here (fun () -> try Owner.run outer fail_soon with Owner.Gone -> ());
         while not (Atomic.get is_held) do Eio.Fiber.yield () done;
         Fun.protect (fun () -> wait req) ~finally:(fun () -> Atomic.set has_work true)
       in
       with_server ~env (app handler) @@ fun address ->
       ignore (ask ~env address (get "/") : T.response)))

(* What it gives to [background] would run somewhere else than the handler itself. *)
let called_from_elsewhere () =
  let routes ~where:_ =
    let say fn =
      match Domain.join (Domain.spawn fn) with
      | () -> "accepted"
      | exception Invalid_argument _ -> "refused"
    in
    [
      Kirin.get "/background" (fun req ->
        Kirin.text (say (fun () -> Request.background req ignore)));
      Kirin.get "/limit" (fun req ->
        Kirin.text (say (fun () -> Request.set_time_limit patience req)));
    ]
  in
  with_routes routes @@ fun ~env address ->
  let body target = T.body (ask ~env address (get target)) in
  check Alcotest.string "a function from there" "refused" (body "/background");
  check Alcotest.string "a limit from there" "refused" (body "/limit")

(* The owner has a clock for all requests from the first one on. It must not keep what belongs
   to that one. *)
let nothing_of_the_first_request () =
  let value = Weak.create 1 and key : Bytes.t Eio.Fiber.key = Eio.Fiber.create_key () in
  let provided _ =
    let bytes = Bytes.make 100_000 'x' in
    Weak.set value 0 (Some bytes);
    bytes
  in
  with_owner @@ fun ~env owner ->
  let app =
    Kirin.router
      (Kirin.through
         [ Kirin.provide key provided; Owner.handler owner ]
         [
           Kirin.get "/" (fun req ->
             Kirin.text (string_of_bool (Option.is_some (Request.timers req))));
         ])
  in
  with_server ~env app (fun address ->
    check Alcotest.string "there is a clock" "true" (T.body (ask ~env address (get "/"))));
  Gc.full_major ();
  check Alcotest.bool "somebody still has it" false (Weak.check value 0)

(* Its answer is that the server has stopped when a function for the background is not called
   at once. *)
let health_checks () =
  with_owner @@ fun ~env owner ->
  let healthy name = (name, fun () -> Kirin.Health.Healthy) in
  let health = Kirin.Health.create [ healthy "database"; healthy "disk" ] in
  let app = Kirin.router (Kirin.through [ Owner.handler owner ] (Kirin.Health.routes health)) in
  with_server ~env app @@ fun address ->
  let ask_often () =
    let status _ = (ask ~env address (get "/ready")).status in
    check Alcotest.(list int) "all is well" [ 200 ]
      (List.sort_uniq Int.compare (List.init 10 status))
  in
  ask_often ();
  (* Now others wait for the owner too. *)
  let is_over = Atomic.make false in
  let call _ () = while not (Atomic.get is_over) do Owner.run owner ignore done in
  Eio.Fiber.both
    (fun () -> elsewhere env (fun () -> Eio.Fiber.all (List.init 20 call)))
    (fun () -> Fun.protect ask_often ~finally:(fun () -> Atomic.set is_over true))

let say where = Kirin.on_response (fun _ -> Response.set_header "x-seen" where)

let time () =
  let cancelled = ref 0 in
  let hang _ = Fun.protect Eio.Fiber.await_cancel ~finally:(fun () -> incr cancelled) in
  let short = Kirin.time_limit 0.05 in
  let answer_late req = try hang req with Eio.Cancel.Cancelled _ -> Kirin.text "late" in
  let routes ~where =
    [
      Kirin.get "/of-its-own" (fun req -> Request.set_time_limit 0.05 req; hang req);
      Kirin.get "/of-the-route" (short hang);
      Kirin.get "/seen" (fun req -> say (where ()) (short hang) req);
      Kirin.get "/late" (look (short answer_late));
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
  check Alcotest.string "one that has an answer all the same" "late" (T.body (ask_for "/late"));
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

(* What is for the connection finds its way past the outer one. *)
let an_owner_in_another_one () =
  with_owner @@ fun ~env inner ->
  with_another_owner ~env @@ fun outer ~sw:_ ->
  let in_the_background = Eio.Stream.create 1 in
  let here = Domain.self () and outside = Owner.run outer Domain.self in
  let where () =
    let domain = Domain.self () in
    if domain = here then "at the inner one"
    else if domain = outside then "at the outer one"
    else "at the server"
  in
  let on_exception _ _ _ = Kirin.text ~status:`Conflict (where ()) in
  let app =
    Kirin.router ~on_exception
      (Kirin.through
         [ Kirin.provide who (fun _ -> "ada"); Owner.handler outer; Owner.handler inner ]
         [
           Kirin.get "/who" (fun _ ->
             Kirin.text (Option.value (Eio.Fiber.get who) ~default:"nobody"));
           Kirin.get "/stream" (fun req ->
             let forked = Request.fork req where in
             Request.background req (fun () -> Eio.Stream.add in_the_background (where ()));
             Kirin.stream (fun send ->
               List.iter send [ Eio.Promise.await_exn forked; ", "; where () ]));
           Kirin.get "/time" (fun req ->
             let hang _ = Eio.Fiber.await_cancel () in
             say (where ()) (Kirin.time_limit 0.05 hang) req);
           Kirin.get "/exception" (look fail);
         ])
  in
  let failed address =
    let response = ask ~env address (get "/exception") in
    (response.status, T.body response)
  in
  (with_server ~env app @@ fun address ->
   check Alcotest.string "a stream" "at the inner one, at the inner one"
     (T.body (ask ~env address (get "/stream")));
   check Alcotest.string "in the background" "at the inner one"
     (Eio.Stream.take in_the_background);
   check Alcotest.string "what is provided" "ada" (T.body (ask ~env address (get "/who")));
   let late = ask ~env address (get "/time") in
   check
     Alcotest.(pair int (option string))
     "a limit, and a middleware that sees the response" (504, Some "at the inner one")
     (late.status, T.header "x-seen" late);
   check Alcotest.(pair int string) "an exception, for the router outside"
     (409, "at the server") (failed address));
  let between =
    Kirin.router ~on_exception
      (Kirin.through [ Owner.handler inner ] [ Kirin.get "/exception" (look fail) ])
  in
  with_server ~env (Owner.handler outer between) @@ fun address ->
  check Alcotest.(pair int string) "one for a router between the two" (409, "at the outer one")
    (failed address)

(* -- Streams ---------------------------------------------------------------------- *)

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
  let kept = ref ignore in
  let write { Response.await_turn; send; _ } =
    kept := await_turn;
    await_turn ();
    send "text"
  in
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
    (List.rev !seen);
  match !kept () with
  | () -> Alcotest.fail "there is a turn after the end"
  | exception Invalid_argument _ -> ()

(* The next piece is made when the connection has taken the last one, and not before. *)
let one_piece_after_the_other () =
  with_owner @@ fun ~env owner ->
  let pieces = 3 and taken = Atomic.make 0 and seen = ref [] in
  let handler _ =
    Kirin.stream (fun send ->
      for _ = 1 to pieces do
        send "text";
        seen := Atomic.get taken :: !seen
      done)
  in
  elsewhere env @@ fun () ->
  let response = Owner.handler owner handler (Request.make `GET "/") in
  Stream_body.writer response (fun _ ->
    for _ = 1 to 5 do Eio.Fiber.yield () done;
    Atomic.incr taken);
  check Alcotest.(list int) "taken when send returns" [ 1; 2; 3 ] (List.rev !seen)

(* A stream without an end hears that the server stops. *)
let a_server_that_stops () =
  with_owner @@ fun ~env owner ->
  let stream req =
    Kirin.stream (fun send ->
      send "first";
      Eio.Promise.await (Request.stopping req);
      send "last")
  in
  let app = Kirin.router (Kirin.through [ Owner.handler owner ] [ Kirin.get "/" stream ]) in
  Eio.Switch.run @@ fun sw ->
  let rest =
    with_server ~env app @@ fun address ->
    let connection = connect ~sw ~env address in
    Eio.Flow.copy_string (get "/") connection;
    await_text connection "first";
    (* From here on the server stops. *)
    Eio.Fiber.fork_promise ~sw (fun () ->
      let rest = Eio.Flow.read_all connection in
      Eio.Resource.close connection;
      rest)
  in
  check Alcotest.bool "the last piece comes" true
    (T.contains (Eio.Promise.await_exn rest) "last")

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

(* The handler has returned by then, but its client can still get another answer. The domain of
   the connection knows how much time is left, and the file is read at the owner. *)
let a_disk_that_hangs () =
  Temp_files.with_files [ ("report.txt", "42") ] @@ fun dir ->
  (* This one does not look at the disk before it sends the file. *)
  let files = Kirin.Static.load_exn ~memory:0 ~at:"/" dir in
  let limits = { Kirin.Limits.default with handler = 0.1 } in
  with_owner @@ fun ~env owner ->
  Hanging_disk.while_it_hangs @@ fun _ ->
  let app = Owner.handler owner (Kirin.static files (fun _ -> Kirin.not_found ())) in
  with_server ~config:{ Kirin.default_config with limits } ~env app @@ fun address ->
  check Alcotest.int "the status" 504 (ask ~env address (get "/report.txt")).status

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
  Alcotest.run "requests for an owner"
    [
      ( "a request",
        [
          case "what goes along" what_goes_along;
          case "what is provided there now" what_is_there_now;
          case "a span of two domains" a_span_of_two_domains;
          case "a busy owner" a_busy_owner;
          case "a server that lives longer" a_server_that_lives_longer;
        ] );
      ( "a whole handler",
        [
          case "what it gets" the_whole_request;
          case "a body that is too long" a_body_that_is_too_long;
          case "an exception" an_exception;
          case "a stream about an exception" a_stream_about_an_exception;
          case "work that goes on" work_that_goes_on;
          case "nobody comes in between" nobody_comes_in_between;
          case "without a lock" handlers_without_a_lock;
          case "variables of the application" variables_of_the_application;
          case "work of one that is cancelled" work_of_a_cancelled_handler;
          case "a failure in the background" a_failure_in_the_background;
          case "work that comes too late" work_that_comes_too_late;
          case "when the server stops" when_the_server_stops;
          case "work that is passed on" work_that_is_passed_on;
          case "the last work of a handler" the_last_work_of_a_handler;
          case "a fork that goes on" a_fork_that_goes_on;
          case "after the request" after_the_request;
          case "after the server" after_the_server;
          case "after the server of another owner" after_the_server_of_another_owner;
          case "an owner that fails" an_owner_that_fails;
          case "an owner in the middle that fails" an_owner_in_the_middle_that_fails;
          case "nothing of the first request" nothing_of_the_first_request;
          case "called from elsewhere" called_from_elsewhere;
          case "health checks" health_checks;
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
          case "one after the other" one_piece_after_the_other;
          case "in turns" a_body_in_turns;
          case "a heartbeat" a_heartbeat;
          case "a client that leaves" a_client_that_leaves;
          case "a disk that hangs" a_disk_that_hangs;
          case "a server that stops" a_server_that_stops;
        ] );
    ]
