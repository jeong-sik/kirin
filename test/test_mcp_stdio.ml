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

(* What the server has written until the other program was done with [steps] and
   closed its end, and when the server returned. [take] is how long the program
   needs for the next few bytes. *)
let talk_as principal ?(take = 0.) features steps =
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
  Mcp.stdio (Mcp.server ~name:"test" ~version:"1" (features ~sleep)) ~principal ~stdin ~stdout;
  let at = Int64.to_float (Mtime.to_uint64_ns (Eio.Time.Mono.now clock)) /. 1e9 in
  (Buffer.contents taken, at)

let talk ?take features steps = talk_as () ?take features steps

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

(* The pipes of a real program. They hold less than one of these messages. *)
let over_pipes () =
  let long = String.make 200_000 'x' in
  let written =
    Eio_main.run @@ fun _ ->
    Eio.Switch.run @@ fun sw ->
    let stdin, input = Eio_unix.pipe sw in
    let output, stdout = Eio_unix.pipe sw in
    let written = Eio.Fiber.fork_promise ~sw (fun () -> Eio.Flow.read_all output) in
    let write message = Eio.Flow.copy_string (message ^ "\n") input in
    Eio.Fiber.both
      (fun () ->
        write (M.initialize ());
        write (M.message ~id:(`Int 1) "tools/call" (M.call "echo" (say long)));
        Eio.Flow.close input)
      (fun () ->
        Mcp.stdio (Mcp.server ~name:"test" ~version:"1" [ echo ]) ~principal:() ~stdin ~stdout;
        Eio.Flow.close stdout);
    Eio.Promise.await_exn written
  in
  let messages = messages written in
  M.check_json "a handshake" {|"2025-11-25"|} (M.at "result.protocolVersion" (answer (`Int 0) messages));
  Alcotest.(check bool) "a long answer" true (text_of (answer (`Int 1) messages) = `String long)

let who_is_calling () =
  let who = Mcp.tool "who" ~description:"" (Schema.return ()) (fun call () -> Ok [ Mcp.text (Mcp.principal call) ]) in
  let written, _ = talk_as "the user" (fun ~sleep:_ -> [ who ]) [ call "who" [] ] in
  M.check_json "the application knows" {|"the user"|} (text_of (answer (`Int 1) (messages written)))

let () =
  let case name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "mcp over stdio"
    [ ( "stdio",
        [ case "both eras" both_eras; case "what goes wrong" what_goes_wrong;
          case "at the same time" at_the_same_time; case "taken back" taken_back;
          case "in the middle of a line" in_the_middle_of_a_line; case "the end" the_end;
          case "over pipes" over_pipes; case "who is calling" who_is_calling ] ) ]
