(* MCP for the program that has started this one: a message in each line. *)

module M = Mcp_messages
module Mcp = Kirin_mcp
module Schema = Kirin.Schema

(* -- the other program ------------------------------------------------------ *)

(* [next] is what it writes next. [End_of_file] is the end. *)
module Input = struct
  type t = { mutable left : string; next : unit -> string }

  let read_methods = []

  let single_read t buffer =
    if t.left = "" then t.left <- t.next ();
    let n = min (Cstruct.length buffer) (String.length t.left) in
    Cstruct.blit_from_string t.left 0 buffer 0 n;
    t.left <- String.sub t.left n (String.length t.left - n);
    n
end

(* It takes a few bytes at a time. *)
module Output = struct
  type t = { taken : Buffer.t; wait : unit -> unit }

  let single_write t buffers =
    t.wait ();
    let data = Cstruct.concat buffers in
    let n = min 50 (Cstruct.length data) in
    Buffer.add_string t.taken (Cstruct.to_string ~len:n data);
    n

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src
end

type step =
  | Write of string
  | Wait of float  (* seconds *)

let server features = Mcp.server ~name:"test" ~version:"1" features

(* What [server ~sleep] has written until the other program was done with [steps]
   and closed its end, and when it returned. [take] is how long the program needs
   for the next few bytes. *)
let talk_to server principal ?(take = 0.) ?on_finished steps =
  Eio_mock.Backend.run_full @@ fun env ->
  let clock = Eio.Stdenv.mono_clock env in
  let sleep = Eio.Time.Mono.sleep clock in
  let steps = ref steps in
  let rec next () =
    match !steps with
    | [] -> raise End_of_file
    | step :: others ->
      steps := others;
      (match step with Write text -> text | Wait seconds -> sleep seconds; next ())
  in
  let taken = Buffer.create 1000 in
  let stdin = Eio.Resource.T ({ Input.left = ""; next }, Eio.Flow.Pi.source (module Input)) in
  let stdout =
    Eio.Resource.T ({ Output.taken; wait = (fun () -> sleep take) }, Eio.Flow.Pi.sink (module Output))
  in
  Mcp.stdio (server ~sleep) ?on_finished ~principal ~stdin ~stdout;
  let at = Int64.to_float (Mtime.to_uint64_ns (Eio.Time.Mono.now clock)) /. 1e9 in
  (Buffer.contents taken, at)

let talk ?take ?on_finished features steps =
  talk_to (fun ~sleep -> server (features ~sleep)) () ?take ?on_finished steps

(* Every line has to be a message, and nothing but that. *)
let messages text =
  match List.rev (String.split_on_char '\n' text) with
  | "" :: lines -> List.rev_map Yojson.Safe.from_string lines
  | _ -> Alcotest.failf "the last line has no end: %S" text

let line message = Write (message ^ "\n")

(* A request of 2026-07-28. *)
let ask ?(id = `Int 1) ?token meth params = line (M.message ~id meth (params @ [ M.meta ?token () ]))

let call ?id ?token name arguments = ask ?id ?token "tools/call" (M.call name arguments)
let text_of message = M.at "result.content.0.text" message

(* The answers, by their ids. *)
let answer id messages =
  match List.filter (fun message -> M.at "id" message = id) messages with
  | [ message ] -> message
  | found -> Alcotest.failf "%d answers to %s" (List.length found) (Yojson.Safe.to_string id)

let check_error name code message = Alcotest.check M.json name (`Int code) (M.at "error.code" message)

let echo =
  Mcp.tool "echo" ~description:"" Schema.(field "text" (string ())) (fun _ text ->
    if text = "fail" then failwith "a secret" else Ok [ Mcp.text text ])

let wait ~sleep ended =
  Mcp.tool "wait" ~description:"" Schema.(field "seconds" (float ())) (fun call seconds ->
    Mcp.progress call 1.;
    match sleep seconds with
    | () -> ended := "done" :: !ended; Ok [ Mcp.text "done" ]
    | exception (Eio.Cancel.Cancelled _ as exn) -> ended := "cancelled" :: !ended; raise exn)

let seconds n = [ ("seconds", `Float n) ]
let say text = [ ("text", `String text) ]

(* -------------------------------------------------------------------------- *)

let both_eras () =
  let written, _ =
    talk (fun ~sleep:_ -> [ echo ])
      [ line (M.initialize ()); line (M.message "notifications/initialized" []);
        line (M.message ~id:(`Int 1) "tools/call" (M.call "echo" (say "old")));
        call ~id:(`Int 2) "echo" (say "new"); ask ~id:(`Int 3) "server/discover" [];
        ask ~id:(`Int 4) "ping" []; line (M.message ~id:(`Int 5) "server/discover" []);
        line (M.message ~id:(`Int 6) "tools/list" [ M.meta ~version:"2027-01-01" () ]) ]
  in
  let messages = messages written in
  let answer id = answer (`Int id) messages in
  Alcotest.(check int) "one answer to each request" 7 (List.length messages);
  M.check_json "a handshake" {|"2025-11-25"|} (M.at "result.protocolVersion" (answer 0));
  M.check_json "a call after it" {|{ "content": [ { "type": "text", "text": "old" } ] }|}
    (M.at "result" (answer 1));
  M.check_json "a call without it" {|"new"|} (text_of (answer 2));
  M.check_json "as 2026 has it" {|"complete"|} (M.at "result.resultType" (answer 2));
  M.check_json "discovery" {|[ "2026-07-28" ]|} (M.at "result.supportedVersions" (answer 3));
  check_error "a method of 2025" (-32601) (answer 4);
  check_error "a method of 2026" (-32601) (answer 5);
  check_error "another revision" (-32022) (answer 6)

let what_goes_wrong () =
  let long = String.make (10 * 1024 * 1024) 'x' in
  let written, _ =
    talk (fun ~sleep:_ -> [ echo ])
      [ Write "no JSON\n[]\n"; Write long; Write long; Write "\n"; call ~id:(`Int 1) "echo" (say "fail");
        Write "{\"jsonrpc\":\"2.0\",\"id\":2}\r\n";
        (* The end comes before the end of the line. *)
        Write (M.message ~id:(`Int 3) "ping" []) ]
  in
  let messages = messages written in
  Alcotest.(check int) "one answer to each line" 6 (List.length messages);
  M.check_json "a tool that raises" {|"The tool failed because of an internal error."|}
    (text_of (answer (`Int 1) messages));
  M.check_json "and it goes on" "{}" (M.at "result" (answer (`Int 3) messages));
  match List.filter (fun message -> M.at "id" message = `Null) messages with
  | [ no_json; no_message; too_long; no_method ] ->
    check_error "no JSON" (-32700) no_json;
    check_error "no message" (-32600) no_message;
    check_error "a line that is too long" (-32600) too_long;
    M.check_json "it says so" {|"Invalid request: the line is too long"|} (M.at "error.message" too_long);
    check_error "no method" (-32600) no_method
  | others -> Alcotest.failf "%d answers without an id" (List.length others)

(* What reads an argument is a function of the application, too. *)
let what_goes_wrong_before_a_call () =
  let argument = Schema.(field "a" (map (fun _ -> failwith "a secret") (string ()))) in
  let features ~sleep:_ =
    [ Mcp.tool "tool" ~description:"" argument (fun _ () -> Ok []);
      Mcp.template ~name:"template" "a://{a}" argument (fun _ () -> None);
      Mcp.prompt "prompt" argument (fun _ () -> Ok []) ]
  in
  let written, _ =
    talk features
      [ call ~id:(`Int 1) "tool" [ ("a", `String "") ];
        ask ~id:(`Int 2) "resources/read" [ ("uri", `String "a://b") ];
        ask ~id:(`Int 3) "prompts/get" (M.call "prompt" [ ("a", `String "") ]);
        line (M.message ~id:(`Int 4) "ping" []) ]
  in
  let messages = messages written in
  M.check_json "a tool" {|"The tool failed because of an internal error."|} (text_of (answer (`Int 1) messages));
  check_error "a resource" (-32603) (answer (`Int 2) messages);
  check_error "a prompt" (-32603) (answer (`Int 3) messages);
  M.check_json "the program goes on" "{}" (M.at "result" (answer (`Int 4) messages))

(* Nobody waits for the call of somebody else. *)
let at_the_same_time () =
  let written, _ =
    talk (fun ~sleep -> [ wait ~sleep (ref []); echo ])
      [ call ~id:(`String "a") ~token:(`Int 7) "wait" (seconds 5.); call ~id:(`String "b") "echo" (say "quick");
        Wait 6. ]
  in
  match messages written with
  | [ report; quick; slow ] ->
    M.check_json "a report" {|{ "progressToken": 7, "progress": 1.0 }|} (M.at "params" report);
    M.check_json "the quick one" {|"b"|} (M.at "id" quick);
    M.check_json "the slow one" {|"a"|} (M.at "id" slow)
  | messages -> Alcotest.failf "%d messages" (List.length messages)

(* To find the server for somebody may take time. The first request has to wait for
   it, and only that one. *)
let a_slow_choice () =
  let talk steps =
    let choices = ref 0 in
    let choose ~sleep () =
      incr choices;
      if !choices = 1 then sleep 5.;
      server [ echo ]
    in
    let written, at = talk_to (fun ~sleep -> Mcp.server_for (choose ~sleep)) () steps in
    (List.map (M.at "id") (messages written), at)
  in
  let first = call ~id:(`Int 1) "echo" (say "slow") and second = call ~id:(`Int 2) "echo" (say "quick") in
  let check name (expected, expected_at) (ids, at) =
    Alcotest.(check (list M.json)) name expected ids;
    Alcotest.(check (float 0.1)) (name ^ ": the end") expected_at at
  in
  check "one after the other" ([ `Int 2; `Int 1 ], 6.) (talk [ first; second; Wait 6. ]);
  check "the client takes it back" ([ `Int 2 ], 6.)
    (talk [ first; second; Wait 1.; line (M.cancelled (`Int 1)); Wait 5. ]);
  check "the input ends" ([ `Int 2 ], 1.) (talk [ first; second; Wait 1. ])

let taken_back () =
  let ended = ref [] in
  let written, _ =
    talk (fun ~sleep -> [ wait ~sleep ended ])
      [ call ~id:(`Int 1) "wait" (seconds 100.); call ~id:(`Int 2) "wait" (seconds 5.);
        (* These three are about nothing. *)
        line (M.cancelled (`Int 3)); line (M.cancelled `Null); line (M.message "notifications/cancelled" []);
        Wait 1.; line (M.cancelled (`Int 1)); Wait 5. ]
  in
  Alcotest.(check (list string)) "the first call was cancelled, and the other one went on"
    [ "cancelled"; "done" ] (List.rev !ended);
  match messages written with
  | [ answer ] -> M.check_json "there is an answer to the other one" "2" (M.at "id" answer)
  | messages -> Alcotest.failf "%d messages" (List.length messages)

(* A client should not do that, but nothing stops it. *)
let the_same_id_twice () =
  let ended = ref [] in
  let call after = call ~id:(`Int 1) "wait" (seconds after) in
  let written, _ =
    talk (fun ~sleep -> [ wait ~sleep ended ])
      [ call 1.; call 5.; call 5.; Wait 2.; line (M.cancelled (`Int 1)); Wait 10. ]
  in
  Alcotest.(check (list string)) "it takes back all that are still running" [ "done"; "cancelled"; "cancelled" ]
    (List.rev !ended);
  Alcotest.(check int) "and has the answer of the other one" 1 (List.length (messages written))

(* The other program takes the answer in parts, and has cancelled the call after
   the first one. *)
let in_the_middle_of_a_line () =
  let written, _ =
    talk ~take:1. (fun ~sleep:_ -> [ echo ])
      [ call ~id:(`Int 1) "echo" (say (String.make 200 'x')); Wait 2.5; line (M.cancelled (`Int 1));
        call ~id:(`Int 2) "echo" (say "next"); Wait 30. ]
  in
  let messages = messages written in
  M.check_json "the next answer has its own line" {|"next"|} (text_of (answer (`Int 2) messages))

let the_end () =
  let ended = ref [] in
  let written, at =
    talk (fun ~sleep -> [ wait ~sleep ended ]) [ call "wait" (seconds 100.); Wait 3. ]
  in
  Alcotest.(check (list string)) "what still runs is cancelled" [ "cancelled" ] !ended;
  Alcotest.(check string) "it has no answer" "" written;
  Alcotest.(check (float 0.1)) "the server returns at once" 3. at;
  let written, _ =
    talk ~take:1. (fun ~sleep:_ -> [ echo ])
      (List.init 3 (fun i -> call ~id:(`Int i) "echo" (say "done")))
  in
  Alcotest.(check int) "the answers that are there go out" 3 (List.length (messages written))

(* [program ~sw ~write ~hang_up output] is the other program, with the pipes that a
   real one has. *)
let with_pipes features program =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let stdin, input = Eio_unix.pipe sw in
  let output, stdout = Eio_unix.pipe sw in
  Eio.Fiber.fork ~sw (fun () ->
    Mcp.stdio (server features) ~principal:() ~stdin ~stdout;
    Eio.Flow.close stdout);
  let write message = Eio.Flow.copy_string (message ^ "\n") input in
  program ~sw ~write ~hang_up:(fun () -> Eio.Flow.close input) output

(* They hold less than one of these messages. *)
let over_pipes () =
  let long = String.make 200_000 'x' in
  let written =
    with_pipes [ echo ] (fun ~sw ~write ~hang_up output ->
      let written = Eio.Fiber.fork_promise ~sw (fun () -> Eio.Flow.read_all output) in
      write (M.initialize ());
      write (M.message ~id:(`Int 1) "tools/call" (M.call "echo" (say long)));
      hang_up ();
      Eio.Promise.await_exn written)
  in
  let messages = messages written in
  M.check_json "a handshake" {|"2025-11-25"|} (M.at "result.protocolVersion" (answer (`Int 0) messages));
  Alcotest.(check bool) "a long answer" true (text_of (answer (`Int 1) messages) = `String long)

(* There is no web server that would have set the clock of [Kirin.Time_compat]. *)
let without_a_clock () =
  let nap =
    Mcp.tool "nap" ~description:"" (Schema.return ()) (fun _ () ->
      Kirin.Time_compat.sleep 0.2;
      Ok [ Mcp.text "done" ])
  in
  let ids =
    with_pipes [ nap ] (fun ~sw:_ ~write ~hang_up output ->
      let answers = Eio.Buf_read.of_flow output ~max_size:10_000 in
      write (M.message ~id:(`Int 1) "tools/call" (M.call "nap" []));
      write (M.message ~id:(`Int 2) "ping" []);
      let first = Eio.Buf_read.line answers in
      let second = Eio.Buf_read.line answers in
      hang_up ();
      List.map (fun answer -> M.at "id" (Yojson.Safe.from_string answer)) [ first; second ])
  in
  Alcotest.(check (list M.json)) "nobody waits for the one that sleeps" [ `Int 2; `Int 1 ] ids

let who_is_calling () =
  let who = Mcp.tool "who" ~description:"" (Schema.return ()) (fun call () -> Ok [ Mcp.text (Mcp.principal call) ]) in
  let written, _ = talk_to (fun ~sleep:_ -> server [ who ]) "the user" [ call "who" [] ] in
  M.check_json "the application knows" {|"the user"|} (text_of (answer (`Int 1) (messages written)))

(* A function for [on_finished], and what it has heard until now. *)
let listener () =
  let heard = ref [] in
  let on_finished (call : unit Mcp.finished) =
    let outcome =
      match call.outcome with
      | Answered -> "answered"
      | Failed _ -> "failed"
      | Refused why -> "refused: " ^ why
      | Raised _ -> "raised"
      | Cancelled -> "cancelled"
    in
    heard := (call.asked ^ " " ^ outcome) :: !heard
  in
  (on_finished, fun () -> List.rev !heard)

let what_has_become_of_calls () =
  let on_finished, heard = listener () in
  let of_the_future = M.call "echo" (say "x") @ [ M.meta ~version:"2027-01-01" () ] in
  let written, _ =
    talk ~on_finished
      (fun ~sleep -> [ wait ~sleep (ref []); echo ])
      [ call ~id:(`Int 1) "wait" (seconds 100.); call ~id:(`Int 2) "wait" (seconds 100.); ask ~id:(`Int 6) "tools/list" [];
        Wait 1.; call ~id:(`Int 3) "echo" (say "x"); Wait 1.; call ~id:(`Int 4) "bye" []; Wait 1.;
        line (M.message ~id:(`Int 5) "tools/call" of_the_future); Wait 1.; line (M.cancelled (`Int 1)); Wait 1. ]
  in
  Alcotest.(check int) "answers" 4 (List.length (messages written));
  Alcotest.(check (list string)) "each call once, and the last one at the end"
    [ "echo answered"; "bye refused: Unknown tool: bye"; "echo refused: Unsupported protocol version";
      "wait cancelled"; "wait cancelled" ]
    (heard ())

let cancelled_before_it_begins () =
  let check name expected choose steps =
    let on_finished, heard = listener () in
    let written, _ = talk_to (fun ~sleep -> Mcp.server_for (choose ~sleep)) () ~on_finished steps in
    Alcotest.(check string) (name ^ ": no answer") "" written;
    Alcotest.(check (list string)) (name ^ ": whoever listens") [ expected ] (heard ())
  in
  (* Who looks for the server need not notice that nobody waits any more. *)
  check "the input ends" "echo cancelled"
    (fun ~sleep () -> Eio.Cancel.protect (fun () -> sleep 5.); server [ echo ])
    [ call "echo" (say "x"); Wait 1. ];
  (* The server is found after five seconds, too. The client has begun to wait before,
     and so it is the first to go on. *)
  check "the client takes it back in that moment" "wait cancelled"
    (fun ~sleep () -> sleep 2.; sleep 3.; server [ wait ~sleep (ref []) ])
    [ call ~id:(`Int 1) "wait" (seconds 100.); Wait 5.; line (M.cancelled (`Int 1)); Wait 1. ]

let () =
  let case name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "mcp over stdio"
    [ ( "stdio",
        [ case "both eras" both_eras; case "what goes wrong" what_goes_wrong;
          case "what goes wrong before a call" what_goes_wrong_before_a_call;
          case "at the same time" at_the_same_time; case "a slow choice" a_slow_choice;
          case "taken back" taken_back; case "the same id twice" the_same_id_twice;
          case "in the middle of a line" in_the_middle_of_a_line;
          case "the end" the_end; case "over pipes" over_pipes; case "without a clock" without_a_clock;
          case "who is calling" who_is_calling; case "what has become of calls" what_has_become_of_calls;
          case "cancelled before it begins" cancelled_before_it_begins ] ) ]
