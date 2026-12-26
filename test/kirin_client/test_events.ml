(* Event streams: the text of the HTML standard (§9.2.6), and how it arrives. *)

open Scripted_server
module Events = Client.Events

let event ?(event = "message") ?id data = { Events.event; data; id }

let pp_event ppf (e : Events.event) =
  Fmt.pf ppf "{event = %S; data = %S; id = %a}" e.event e.data Fmt.(Dump.option Dump.string) e.id

let events = Alcotest.(list (testable pp_event ( = )))

let read_all t =
  let all = ref [] in
  Events.iter (fun event -> all := event :: !all) t;
  List.rev !all

let of_text text = Events.of_body (Client.Body.of_string text)
let check name expected text = Alcotest.check events name expected (read_all (of_text text))

(* {1 The format} *)

let examples_of_the_standard () =
  check "three lines" [ event "YHOO\n+2\n10" ] "data: YHOO\ndata: +2\ndata: 10\n\n";
  check "ids"
    [ event "first event" ~id:"1"; event "second event"; event " third event" ]
    ": test stream\n\ndata: first event\nid: 1\n\ndata:second event\nid\n\ndata:  third event\n\n";
  check "empty data" [ event ""; event "\n" ] "data\n\ndata\ndata\n\ndata:";
  check "one space" [ event "test"; event "test" ] "data:test\n\ndata: test\n\n"

let fields () =
  check "names" [ event "a" ~event:"add"; event "b" ] "event: add\ndata: a\n\ndata: b\n\n";
  check "a name without data" [ event "b" ] "event: add\n\ndata: b\n\n";
  check "the last name counts" [ event "a" ~event:"c" ] "event: b\nevent: c\ndata: a\n\n";
  check "unknown ones" [ event "a" ] "Data: b\nfoo: bar\n data: c\ndata: a\ndatas: d\n\n";
  check "colons in the value" [ event "a: b:c" ] "data: a: b:c\n\n";
  check "comments" [ event "a" ] ": b\n:\ndata: a\n:data: c\n\n";
  check "bytes that are not ASCII" [ event "\xed\x95\x9c\xf0\x9f\x98\x80\x00" ]
    "data: \xed\x95\x9c\xf0\x9f\x98\x80\x00\n\n"

let ids () =
  check "for those that follow" [ event "a" ~id:"1"; event "b" ~id:"1"; event "c" ~id:"2" ]
    "id: 1\ndata: a\n\ndata: b\n\nid: 2\ndata: c\n\n";
  check "with a NUL" [ event "a" ~id:"1"; event "b" ~id:"1" ]
    "id: 1\ndata: a\n\nid: 2\x003\ndata: b\n\n";
  let last_id text =
    let t = of_text text in
    ignore (read_all t : Events.event list);
    Events.last_id t
  in
  let check name expected text =
    Alcotest.(check (option string)) name expected (last_id text)
  in
  check "none" None "data: a\n\n";
  check "without data" (Some "1") "id: 1\n\n";
  check "taken back" None "id: 1\n\nid:\n\n";
  check "of an event that did not end" (Some "1") "id: 1\ndata: a\n\nid: 2\ndata: b\n"

let pauses () =
  let check name expected text =
    let t = of_text text in
    ignore (read_all t : Events.event list);
    Alcotest.(check (option (float 0.))) name expected (Events.pause t)
  in
  check "none" None "data: a\n\n";
  check "in milliseconds" (Some 1.5) "retry: 1500\n\n";
  check "the last one" (Some 0.) "retry: 1500\nretry: 0\n\n";
  List.iter
    (fun value -> check value (Some 1.) ("retry: 1000\nretry:" ^ value ^ "\n\n"))
    [ ""; " 1s"; " -1"; " 1.5"; " 0x10"; " 1_0"; "  1" ]

(* The same events, whatever ends the lines and wherever the text is cut. *)
let line_ends () =
  let lines = [ "\xEF\xBB\xBFdata: a"; "data: b"; ""; "event: x"; "data: c"; ""; "" ] in
  let expected = [ event "a\nb"; event "c" ~event:"x" ] in
  List.iter
    (fun line_end ->
      let text = String.concat line_end lines in
      let name = String.escaped line_end in
      check name expected text;
      for size = 1 to 3 do
        let script c =
          ignore (read_request c);
          send c "HTTP/1.1 200 OK\r\n\r\n";
          let rec go start =
            let length = min size (String.length text - start) in
            if length > 0 then begin
              send c (String.sub text start length);
              settle ();
              go (start + length)
            end
          in
          go 0;
          finish c
        in
        run script @@ fun client _ ->
        Alcotest.check (Alcotest.result events error)
          (Printf.sprintf "%s, %d at a time" name size)
          (Ok expected)
          (Client.with_response client `GET url (fun (response : _ Client.response) ->
             read_all (Events.of_body response.body)))
      done)
    [ "\n"; "\r"; "\r\n" ];
  check "different ones" [ event "a\nb\nc" ] "data: a\rdata: b\r\ndata: c\n\r\n";
  check "the mark counts only once" [ event "a" ] "\xEF\xBB\xBFdata: a\n\xEF\xBB\xBFdata: b\n\n";
  check "nothing" [] "";
  check "no blank line at the end" [] "data: a\n"

(* {1 How it arrives} *)

let respond_with_events write c =
  ignore (read_request c);
  send c "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nTransfer-Encoding: chunked\r\n\r\n";
  write (fun text -> send c (Printf.sprintf "%x\r\n%s\r\n" (String.length text) text));
  send c "0\r\n\r\n"

let follow client fn =
  Client.with_response client `GET url (fun (response : _ Client.response) ->
    Events.iter fn (Events.of_body response.body))

let as_they_come () =
  let script (c : connection) =
    respond_with_events
      (fun send ->
        c.sleep 1.;
        send "data: a\r\n\r";
        c.sleep 1.;
        send "\ndata: b\r\n";
        c.sleep 1.;
        send "\r\ndata: c\n\ndata: d\n\n")
      c
  in
  run script @@ fun client server ->
  let times = ref [] in
  let result = follow client (fun event -> times := (event.data, server.now ()) :: !times) in
  Alcotest.(check (result unit error)) "it ends" (Ok ()) result;
  Alcotest.(check (list (pair string (float 0.001)))) "each at its time"
    [ "a", 1.; "b", 3.; "c", 3.; "d", 3. ]
    (List.rev !times)

let how_long () =
  let hour = 3600. in
  let script (c : connection) =
    respond_with_events
      (fun send ->
        for _ = 1 to int_of_float (hour /. 50.) do
          c.sleep 50.;
          send ": still here\n"
        done;
        send "data: a\n\n";
        c.sleep 100.)
      c
  in
  run script @@ fun client server ->
  let count = ref 0 in
  let result = follow client (fun _ -> incr count) in
  Alcotest.(check (result unit error)) "silence ends it" (failed (Timed_out Silence)) result;
  check_int "not before" 1 !count;
  check_limit "a minute after the last event" (hour +. 60.) (server.now ())

let how_much () =
  let limits = { Client.Limits.default with body_size = 20 } in
  let check name write expected count =
    run ~limits (respond_with_events write) @@ fun client _ ->
    let seen = ref 0 in
    let result = follow client (fun _ -> incr seen) in
    Alcotest.(check (result unit error)) name expected result;
    check_int name count !seen
  in
  let too_large = failed (Too_large { limit = 20 }) in
  check "many events"
    (fun send -> for _ = 1 to 100 do send "data: 0123456789\n\n" done)
    (Ok ()) 100;
  check "a long line" (fun send -> send ("data: a\n\ndata: " ^ String.make 21 'x')) too_large 1;
  check "many lines"
    (fun send ->
      send "data: a\n\n";
      for _ = 1 to 10 do send "data: a\n" done)
    too_large 1

let tests =
  [
    Alcotest.test_case "examples of the standard" `Quick examples_of_the_standard;
    Alcotest.test_case "fields" `Quick fields;
    Alcotest.test_case "ids" `Quick ids;
    Alcotest.test_case "pauses" `Quick pauses;
    Alcotest.test_case "ends of lines" `Quick line_ends;
    Alcotest.test_case "as they come" `Quick as_they_come;
    Alcotest.test_case "how long" `Quick how_long;
    Alcotest.test_case "how much" `Quick how_much;
  ]
