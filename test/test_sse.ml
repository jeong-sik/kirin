(* Server-sent events, on a clock that needs no waiting. A browser of our own
   reads them: a mistake of the encoder cannot hide behind itself. *)

module C = Test_client
module T = Test_responses
module Sse = Kirin.Sse
module Hub = Kirin.Hub
module Limits = Kirin.Limits

(* -- the browser (HTML standard, sections 9.2.5 and 9.2.6) ------------------ *)

type seen = { name : string; data : string; id : string }

(* What a browser knows after [stream]: its events, the id it sends when it comes
   back, and how long it waits before that. *)
type browser = { events : seen list; last_id : string; retry : int option }

let new_browser = { events = []; last_id = ""; retry = None }

let lines stream =
  let n = String.length stream in
  let rec go from at acc =
    if at = n then List.rev acc  (* a line without an end does not count *)
    else
      let line () = String.sub stream from (at - from) in
      match stream.[at] with
      | '\r' when at + 1 < n && stream.[at + 1] = '\n' -> go (at + 2) (at + 2) (line () :: acc)
      | '\r' | '\n' -> go (at + 1) (at + 1) (line () :: acc)
      | _ -> go from (at + 1) acc
  in
  go 0 0 []

let without_last s = String.sub s 0 (String.length s - 1)

let read stream =
  let rec go b ~name ~data ~id = function
    | [] -> { b with events = List.rev b.events }
    | "" :: rest ->
      let events =
        if data = "" then b.events
        else
          { name = (if name = "" then "message" else name); data = without_last data; id }
          :: b.events
      in
      go { b with events; last_id = id } ~name:"" ~data:"" ~id rest
    | line :: rest ->
      let field, value =
        match String.index_opt line ':' with
        | None -> line, ""
        | Some i ->
          let value = String.sub line (i + 1) (String.length line - i - 1) in
          ( String.sub line 0 i,
            if String.starts_with ~prefix:" " value then
              String.sub value 1 (String.length value - 1)
            else value )
      in
      (match field with
       | "event" -> go b ~name:value ~data ~id rest
       | "data" -> go b ~name ~data:(data ^ value ^ "\n") ~id rest
       | "id" when not (String.contains value '\000') -> go b ~name ~data ~id:value rest
       | "retry" when value <> "" && String.for_all (function '0' .. '9' -> true | _ -> false) value
         ->
         go { b with retry = Some (int_of_string value) } ~name ~data ~id rest
       | _ -> go b ~name ~data ~id rest)
  in
  go new_browser ~name:"" ~data:"" ~id:"" (lines stream)

let pp_seen ppf e = Fmt.pf ppf "%s %S (%s)" e.name e.data e.id
let seen = Alcotest.testable pp_seen ( = )

(* -- events ----------------------------------------------------------------- *)

let as_written () =
  let check name expected e = Alcotest.(check string) name expected (Sse.encode e) in
  check "data alone" "data: hello\n\n" (Sse.data "hello");
  check "a name" "event: score\ndata: 3:2\n\n" (Sse.event "score" "3:2");
  check "everything" "event: a\ndata: b\nid: c\nretry: 10\n\n"
    (Sse.event "a" "b" |> Sse.with_id "c" |> Sse.with_retry 10);
  check "every kind of line end" "data: a\ndata: b\ndata: c\ndata: d\ndata: \n\n"
    (Sse.data "a\nb\rc\r\nd\n");
  check "no data" "data: \n\n" (Sse.data "")

let refused () =
  List.iter
    (fun (name, build) ->
      match build () with
      | exception Invalid_argument _ -> ()
      | (e : Sse.event) -> Alcotest.failf "%s: %S" name (Sse.encode e))
    [ "LF in a name", (fun () -> Sse.event "a\ndata: forged" "x");
      "CR in a name", (fun () -> Sse.event "a\rdata: forged" "x");
      "LF in an id", (fun () -> Sse.with_id "1\ndata: forged" (Sse.data "x"));
      "CR in an id", (fun () -> Sse.with_id "1\rdata: forged" (Sse.data "x"));
      "NUL in an id", (fun () -> Sse.with_id "1\0002" (Sse.data "x"));
      "a negative time", (fun () -> Sse.with_retry (-1) (Sse.data "x")) ]

(* A browser joins the lines of the data with LF, whatever was between them. *)
let with_lf s =
  let b = Buffer.create (String.length s) in
  String.iteri
    (fun i c ->
      match c with
      | '\n' when i > 0 && s.[i - 1] = '\r' -> ()
      | '\r' -> Buffer.add_char b '\n'
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

(* Whatever is in it, one event is one event for the browser. *)
let read_as_written =
  let open QCheck2 in
  let text =
    let piece =
      Gen.oneof
        [ Gen.pure "\n"; Gen.pure "\r"; Gen.pure ":"; Gen.pure " "; Gen.pure "data: x"; Gen.pure "id:";
          Gen.pure "\000"; Gen.pure "점수"; Gen.string_size ~gen:Gen.char (Gen.int_range 0 5) ]
    in
    Gen.map (String.concat "") (Gen.list_size (Gen.int_range 0 6) piece)
  in
  let without forbidden = Gen.map (String.map (fun c -> if String.contains forbidden c then '_' else c)) text in
  let event =
    Gen.(
      map
        (fun (name, data, id, retry) ->
          let e = match name with None -> Sse.data data | Some name -> Sse.event name data in
          let e = match id with None -> e | Some id -> Sse.with_id id e in
          match retry with None -> e | Some ms -> Sse.with_retry ms e)
        (quad (option (without "\r\n")) text (option (without "\r\n\000")) (option (int_range 0 9999))))
  in
  Test.make ~name:"a browser reads what was written" ~count:3000
    ~print:(fun events -> String.concat "" (List.map (fun e -> Printf.sprintf "%S " (Sse.encode e)) events))
    Gen.(list_size (int_range 0 5) event)
    (fun events ->
      let last_id = ref "" and retry = ref None in
      let expected =
        List.map
          (fun (e : Sse.event) ->
            Option.iter (fun id -> last_id := id) e.id;
            if Option.is_some e.retry then retry := e.retry;
            { name = (match e.event with None | Some "" -> "message" | Some name -> name);
              data = with_lf e.data; id = !last_id })
          events
      in
      let b = read (String.concat "" (List.map Sse.encode events)) in
      b.events = expected && b.last_id = !last_id && b.retry = !retry)

(* -- a client of the server ------------------------------------------------- *)

type response = {
  head : T.response;
  text : string;  (* what has arrived of the body *)
  complete : bool;
}

let response (c : C.t) =
  let received = C.received c in
  match T.find_from received "\r\n\r\n" 0 with
  | None -> Alcotest.failf "no response: %S" received
  | Some i ->
    let head =
      match T.parse_head (String.sub received 0 i) with
      | Ok (status, headers) -> { T.status; headers; body = T.No_body }
      | Error why -> Alcotest.fail why
    in
    let text = Buffer.create 1000 in
    let rec chunks at =
      match T.find_from received "\r\n" at with
      | None -> false
      | Some line_end ->
        let n = int_of_string ("0x" ^ String.sub received at (line_end - at)) in
        if n = 0 then true
        else if line_end + 2 + n + 2 > String.length received then false
        else begin
          Buffer.add_substring text received (line_end + 2) n;
          chunks (line_end + 2 + n + 2)
        end
    in
    let complete =
      match T.header "transfer-encoding" head with
      | Some _ -> chunks (i + 4)
      | None -> true
    in
    { head; text = Buffer.contents text; complete }

let browser c = read (response c).text
let events c = List.map (fun e -> e.name, e.data) (browser c).events
let check_events name expected c =
  Alcotest.(check (list (pair string string))) name expected (events c)

let check_troubles name expected (c : C.t) =
  Alcotest.(check (list string)) (name ^ ": failures") [] c.failures;
  Alcotest.(check (list string)) (name ^ ": troubles") expected c.troubles

(* A handler, for a request that came over a connection. *)
let serve handler request = Kirin.Response.to_http (handler (Kirin.Request.of_connection request))

let with_client ?limits ?last_id respond fn =
  let headers = match last_id with None -> [] | Some id -> [ "Last-Event-ID", id ] in
  C.with_client ?limits (fun ~sleep -> serve (respond ~sleep))
  @@ fun c ->
  C.send c (C.request ~headers "/events");
  c.sleep 0.01;
  fn c

(* Whatever a limit is, it ends up to a tick later. *)
let check_times name expected at =
  if List.compare_lengths expected at <> 0
     || List.exists2 (fun expected at -> at < expected || at > expected +. 1.1) expected at
  then
    Alcotest.failf "%s: at %a, not at %a" name
      Fmt.(Dump.list float) at Fmt.(Dump.list float) expected

(* When the client has got something that contains [text]. *)
let times_of text (c : C.t) =
  C.writes c |> List.filter (fun (_, bytes) -> T.contains bytes text) |> List.map fst

(* -- a stream with an end --------------------------------------------------- *)

let from_begin_to_end () =
  with_client (fun ~sleep _ ->
    Sse.stream (fun send ->
      sleep 5.;
      send (Sse.event "progress" "50");
      sleep 5.;
      send (Sse.event "progress" "100")))
  @@ fun c ->
  let { head; text; complete } = response c in
  Alcotest.(check int) "the head comes at once" 200 head.status;
  Alcotest.(check string) "and nothing else" "" text;
  Alcotest.(check bool) "the body goes on" false complete;
  List.iter
    (fun (name, value) -> Alcotest.(check (option string)) name (Some value) (T.header name head))
    [ "content-type", "text/event-stream"; "cache-control", "no-cache"; "x-accel-buffering", "no" ];
  c.sleep 6.;
  check_events "after six seconds" [ "progress", "50" ] c;
  c.sleep 5.;
  check_events "after eleven" [ "progress", "50"; "progress", "100" ] c;
  Alcotest.(check bool) "the body has ended" true (response c).complete;
  Alcotest.(check bool) "and the connection has not" false (C.is_closed c);
  check_troubles "no trouble" [] c

let heartbeats () =
  let quiet ?heartbeat () =
    with_client (fun ~sleep _ ->
      Sse.stream ?heartbeat (fun send ->
        sleep 40.;
        send (Sse.data "x");
        sleep 20.;
        send (Sse.data "y");
        sleep 5.))
  in
  (quiet () @@ fun c ->
   c.sleep 70.;
   check_times "after 15 seconds without an event" [ 15.; 30.; 55. ] (times_of ":\n\n" c);
   check_events "they are no events" [ "message", "x"; "message", "y" ] c;
   Alcotest.(check bool) "the end" true (response c).complete);
  (quiet ~heartbeat:30. () @@ fun c ->
   c.sleep 70.;
   check_times "after 30 seconds" [ 30. ] (times_of ":\n\n" c));
  (quiet ~heartbeat:infinity () @@ fun c ->
   c.sleep 70.;
   check_times "never" [] (times_of ":\n\n" c));
  List.iter
    (fun heartbeat ->
      match Sse.stream ~heartbeat ignore with
      | exception Invalid_argument _ -> ()
      | (_ : Kirin.Response.t) -> Alcotest.failf "a heartbeat every %g seconds" heartbeat)
    [ 0.; -1.; nan ]

(* The function returns while the client has taken only a part of a heartbeat. *)
let half_a_heartbeat () =
  with_client (fun ~sleep _ -> Sse.stream (fun _ -> sleep 20.)) @@ fun c ->
  C.take_only c 2;
  c.sleep 30.;
  Alcotest.(check bool) "not yet" false (response c).complete;
  C.take_only c 1000;
  c.sleep 1.;
  let { text; complete; _ } = response c in
  Alcotest.(check string) "the rest of it" ":\n\n" text;
  Alcotest.(check bool) "and the end" true complete;
  check_troubles "no trouble" [] c

let nobody_listens () =
  let left = ref None in
  let respond ~sleep _ =
    Sse.stream (fun send ->
      Fun.protect
        ~finally:(fun () -> left := Some ())
        (fun () ->
          send (Sse.data "x");
          sleep 1000.))
  in
  with_client respond @@ fun c ->
  c.sleep 3.;
  Alcotest.(check bool) "still there" true (Option.is_none !left);
  C.leave c;
  c.sleep 0.1;
  Alcotest.(check bool) "the function was cancelled" true (Option.is_some !left);
  check_troubles "that is no trouble" [] c

let a_defect () =
  with_client (fun ~sleep:_ _ ->
    Sse.stream (fun send ->
      send (Sse.data "x");
      failwith "a defect"))
  @@ fun c ->
  c.sleep 1.;
  check_events "what came before" [ "message", "x" ] c;
  Alcotest.(check bool) "the body is cut" false (response c).complete;
  Alcotest.(check int) "it is reported" 1 (List.length c.troubles)

let without_a_server () =
  Alcotest.(check string) "as a string" "data: a\n\ndata: b\n\n"
    (Kirin.Response.body_to_string
       (Sse.stream (fun send -> send (Sse.data "a"); send (Sse.data "b"))))

(* -- following a hub -------------------------------------------------------- *)

let numbers from until = List.init (until - from + 1) (fun i -> "number", string_of_int (from + i))
let publish_all hub from until = for i = from to until do Hub.publish hub i done

(* A page with the sum of all numbers so far, say. *)
let state = "state", "sum"
let snapshot () = [ Sse.data "first"; Sse.event "state" "sum" ]
let new_state = [ "message", "first"; state ]
let number n = Some (Sse.event "number" (string_of_int n))

let follow ?limits ?last_id ?heartbeat ?recent ?(snapshot = snapshot) ?(event = number) hub fn =
  with_client ?limits ?last_id
    (fun ~sleep:_ req -> Sse.follow ?heartbeat ?recent ~snapshot ~event hub req)
    fn

let somebody_new () =
  let hub = Hub.create () in
  publish_all hub 1 3;
  follow hub @@ fun c ->
  check_events "how things are" new_state c;
  publish_all hub 4 5;
  c.sleep 1.;
  Hub.publish hub 6;
  c.sleep 1.;
  check_events "and what changes" (new_state @ numbers 4 6) c;
  Alcotest.(check bool) "it goes on" false (response c).complete;
  check_troubles "no trouble" [] c

(* A message that comes while the state is read is not lost. *)
let while_the_state_is_read () =
  let hub = Hub.create () in
  let snapshot () =
    Hub.publish hub 1;
    snapshot ()
  in
  follow ~snapshot hub @@ fun c ->
  check_events "it follows the state" (new_state @ numbers 1 1) c

(* The connection breaks after any number of events. *)
let coming_back () =
  let hub = Hub.create () in
  let all =
    follow hub @@ fun c ->
    publish_all hub 1 8;
    c.sleep 1.;
    (browser c).events
  in
  let rec at_every_place before = function
    | [] -> ()
    | e :: rest ->
      follow ~last_id:e.id hub (fun c ->
        Alcotest.(check (list seen))
          (Printf.sprintf "%d events, and the others" (List.length before + 1))
          rest (browser c).events);
      at_every_place (e :: before) rest
  in
  match all with
  | first :: rest ->
    Alcotest.(check string) "before the state is complete there is no id" "" first.id;
    at_every_place [ first ] rest;
    Alcotest.(check int) "as many as there were" 10 (List.length all)
  | [] -> Alcotest.fail "no events"

let last_id c = (browser c).last_id

let a_new_state () =
  let hub = Hub.create ~keep:3 () in
  let id = follow hub last_id in
  publish_all hub 1 3;
  (follow ~last_id:id hub @@ fun c -> check_events "three missed" (numbers 1 3) c);
  Hub.publish hub 4;
  (follow ~last_id:id hub @@ fun c -> check_events "four are too many" new_state c);
  (follow ~last_id:"57" hub @@ fun c -> check_events "an id of somebody else" new_state c);
  (follow ~last_id:"57" ~recent:2 hub @@ fun c ->
   check_events "with the last two" (new_state @ numbers 3 4) c);
  follow ~snapshot:(fun () -> []) hub @@ fun c ->
  check_events "there is no state" [] c;
  Alcotest.(check bool) "but an id" true (last_id c <> "")

(* Nobody sees that there was a message for somebody else. *)
let messages_for_others () =
  let hub = Hub.create ~keep:10 () in
  let even n = if n mod 2 = 0 then number n else None in
  let id =
    follow ~event:even hub @@ fun c ->
    publish_all hub 1 5;
    c.sleep 1.;
    check_events "at the time" (new_state @ [ "number", "2"; "number", "4" ]) c;
    last_id c
  in
  (follow ~event:even ~last_id:id hub @@ fun c ->
   check_events "none since then" [] c;
   publish_all hub 6 7;
   c.sleep 1.;
   check_events "when it comes back" [ "number", "6" ] c);
  (* One after another, twenty messages for others: more than the hub keeps. *)
  let id =
    follow ~event:even ~last_id:id hub @@ fun c ->
    for _ = 1 to 20 do Hub.publish hub 1; c.sleep 0.5 done;
    c.sleep 6.;
    check_events "the one from before" [ "number", "6" ] c;
    last_id c
  in
  follow ~event:even ~last_id:id hub @@ fun c ->
  check_events "a heartbeat tells how far the client is" [] c

(* The client reads nothing for a while. The state it gets then is newer than
   everything it has missed. *)
let a_slow_client () =
  let hub = Hub.create ~keep:3 () in
  let version = ref 0 in
  let snapshot () = [ Sse.event "state" (string_of_int !version) ] in
  follow ~snapshot hub @@ fun c ->
  C.take_only c 0;
  for i = 1 to 20 do
    version := i;
    Hub.publish hub i;
    c.sleep 1.
  done;
  C.take_only c max_int;
  c.sleep 1.;
  version := 21;
  Hub.publish hub 21;
  c.sleep 1.;
  check_events "the event that was on its way, and a new state"
    [ "state", "0"; "number", "1"; "state", "20"; "number", "21" ] c;
  check_troubles "no trouble" [] c

let the_end () =
  let hub = Hub.create () in
  let id =
    follow hub @@ fun c ->
    Hub.publish hub 1;
    Hub.close hub;
    c.sleep 1.;
    check_events "what came before" (new_state @ numbers 1 1) c;
    Alcotest.(check bool) "the body has ended" true (response c).complete;
    check_troubles "no trouble" [] c;
    last_id c
  in
  (follow ~last_id:id hub @@ fun c ->
   Alcotest.(check int) "do not ask again" 204 (response c).head.status);
  follow hub @@ fun c ->
  check_events "somebody new gets the state" new_state c;
  Alcotest.(check bool) "and the end" true (response c).complete;
  Alcotest.(check string) "with the id that ends it" id (last_id c)

let the_server_stops () =
  let hub = Hub.create () in
  (follow hub @@ fun c ->
   c.sleep 100.;
   c.finish ();
   c.sleep 0.1;
   Alcotest.(check bool) "the body ends at once" true (response c).complete;
   check_troubles "no trouble" [] c);
  (* Somebody publishes all the time, and nobody ever rests. *)
  let given_up = ref false in
  let event n =
    if not !given_up then Hub.publish hub (n + 1);
    number n
  in
  let a_while () = for _ = 1 to 1000 do Eio.Fiber.yield () done in
  follow ~event hub @@ fun c ->
  Hub.publish hub 1;
  a_while ();
  Alcotest.(check bool) "it goes on" false (response c).complete;
  c.finish ();
  a_while ();
  let { complete; _ } = response c in
  given_up := true;
  Alcotest.(check bool) "also when there is always something new" true complete

(* As one write, and not with a packet for each. *)
let together () =
  let hub = Hub.create () in
  follow hub @@ fun c ->
  let before = List.length (C.writes c) in
  publish_all hub 1 100;
  c.sleep 1.;
  check_events "all of them" (new_state @ numbers 1 100) c;
  Alcotest.(check int) "in one write" 1 (List.length (C.writes c) - before)

(* A thousand messages of a kilobyte wait for this client, and the others are
   served meanwhile. *)
let taking_turns () =
  let hub = Hub.create () in
  let id = follow hub last_id in
  for _ = 1 to 1000 do Hub.publish hub 1 done;
  let kilobyte = Some (Sse.data (String.make 1000 'x')) in
  let turns = ref 0 in
  C.with_client_and_switch (fun ~sw ~sleep:_ ->
    serve @@ fun req ->
    Eio.Fiber.fork_daemon ~sw (fun () ->
      while true do incr turns; Eio.Fiber.yield () done;
      `Stop_daemon);
    Sse.follow hub req ~snapshot ~event:(fun _ -> kilobyte))
  @@ fun c ->
  C.send c (C.request ~headers:[ "Last-Event-ID", id ] "/events");
  while String.length (C.received c) < 1_000_000 do Eio.Fiber.yield () done;
  let largest = List.fold_left (fun n (_, bytes) -> max n (String.length bytes)) 0 (C.writes c) in
  Alcotest.(check bool) (Printf.sprintf "%d bytes at a time" largest) true (largest < 20_000);
  Alcotest.(check bool) (Printf.sprintf "%d turns for others" !turns) true (!turns > 50)

let () =
  let case name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "Sse"
    [ ( "events",
        [ case "as they are written" as_written;
          case "refused" refused;
          QCheck_alcotest.to_alcotest read_as_written ] );
      ( "stream",
        [ case "from begin to end" from_begin_to_end;
          case "heartbeats" heartbeats;
          case "half a heartbeat" half_a_heartbeat;
          case "nobody listens" nobody_listens;
          case "a defect" a_defect;
          case "without a server" without_a_server ] );
      ( "follow",
        [ case "somebody new" somebody_new;
          case "a message while the state is read" while_the_state_is_read;
          case "coming back" coming_back;
          case "a new state" a_new_state;
          case "messages for others" messages_for_others;
          case "a slow client" a_slow_client;
          case "the end" the_end;
          case "the server stops" the_server_stops;
          case "messages that come together" together;
          case "taking turns" taking_turns ] ) ]
