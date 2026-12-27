(* The log: how a line looks, whatever is in it, and what becomes of the lines when
   nobody reads them.

   The log knows no event loop, so it has no clock that a test could turn. Two tests
   take a second or two for that reason. *)

module Logger = Kirin.Logger

let string = Alcotest.string
let check = Alcotest.check
let contains = Test_responses.contains

(* A test that waits for a log that nobody reads would wait for ever. *)
let seconds_for_a_test = 60

let within_its_time test () =
  let too_late _ =
    (* A server writes about a handler that fails, and would wait there again. *)
    Logger.configure ~output:stderr ~errors:stderr ();
    Alcotest.failf "not within %d seconds" seconds_for_a_test
  in
  let behaviour = Sys.signal Sys.sigalrm (Signal_handle too_late) in
  ignore (Unix.alarm seconds_for_a_test : int);
  Fun.protect test ~finally:(fun () ->
    ignore (Unix.alarm 0 : int);
    Sys.set_signal Sys.sigalrm behaviour)

(* Gives [fn] a file, and is what it writes there. *)
let written fn =
  let path = Filename.temp_file "kirin-logger" ".log" in
  Fun.protect ~finally:(fun () -> Sys.remove path) @@ fun () ->
  Out_channel.with_open_bin path (fun channel ->
    Fun.protect
      (fun () -> fn channel)
      ~finally:(fun () -> Logger.configure ~min_level:Info ~output:stderr ~errors:stderr ()));
  In_channel.with_open_bin path In_channel.input_lines

let lines_of ?min_level ~format fn =
  written (fun output -> Logger.configure ?min_level ~format ~output ~errors:output (); fn ())

let length_of_a_timestamp = String.length "2026-12-26T09:30:00.123Z"

(* The line without its time, which has to be the present one. *)
let without_time line =
  let line = if line.[0] = '{' then String.sub line 14 (String.length line - 14) else line in
  let timestamp = String.sub line 0 length_of_a_timestamp in
  let minute_of seconds =
    let t = Unix.gmtime seconds in
    Printf.sprintf "%04d-%02d-%02dT%02d:%02d:" (t.tm_year + 1900) (t.tm_mon + 1) t.tm_mday
      t.tm_hour t.tm_min
  in
  let now = Unix.time () in
  if
    not
      (List.exists
         (fun seconds -> String.starts_with ~prefix:(minute_of seconds) timestamp)
         [ now; now -. 60. ])
  then Alcotest.failf "not the time of now: %s" line;
  Scanf.sscanf (String.sub timestamp 17 7) "%2d.%3dZ%!" (fun (_ : int) (_ : int) -> ());
  String.sub line length_of_a_timestamp (String.length line - length_of_a_timestamp)

let check_lines name expected lines = check Alcotest.(list string) name expected (List.map without_time lines)

let in_both name ~text ~json fn =
  check_lines (name ^ ", text") text (lines_of ~format:`Text fn);
  check_lines (name ^ ", JSON") json (lines_of ~format:`Json fn)

(* -- How it begins ---------------------------------------------------------- *)

(* These two come first: as long as nobody has said which format. *)

let a_file () =
  let lines =
    written (fun output -> Logger.configure ~output (); Logger.info "Signed up" ~ctx:[ ("user", `Int 42) ])
  in
  check_lines "JSON" [ {|","level":"INFO","message":"Signed up","context":{"user":42}}|} ] lines

(* The end of a pseudo terminal that belongs to a program such as xterm. What is
   written there counts as typed, and the terminal shows it: it can be read again. Only
   Linux does that when nobody has opened the other end. *)
let a_terminal () =
  match Unix.openfile "/dev/ptmx" [ O_RDWR; O_NOCTTY; O_CLOEXEC ] 0 with
  | exception Unix.Unix_error _ -> Alcotest.skip ()
  | terminal when not (Sys.file_exists "/proc/self/fd") -> Unix.close terminal; Alcotest.skip ()
  | terminal ->
    let output = Unix.out_channel_of_descr terminal in
    Fun.protect ~finally:(fun () -> close_out_noerr output) @@ fun () ->
    Logger.configure ~output ();
    Logger.info "Signed up" ~ctx:[ ("user", `Int 42) ];
    Logger.configure ~output:stderr ();
    (* It ends its lines with two characters. *)
    check_lines "text" [ " INFO  Signed up user=42\r" ]
      [ input_line (Unix.in_channel_of_descr terminal) ]

(* -- Lines ------------------------------------------------------------------ *)

let values () =
  in_both "every kind of value" (fun () ->
    Logger.info "Done" ~ctx:
      [ ("word", `String "a/b:c-d"); ("words", `String "a b"); ("quoted", `String {|say "a\b"|});
        ("empty", `String ""); ("equals", `String "a=b"); ("int", `Int (-3)); ("float", `Float 0.5);
        ("no number", `Float nan); ("infinite", `Float infinity); ("yes", `Bool true); ("none", `Null);
        ("list", `List [ `Int 1; `String "a"; `List [] ]); ("object", `Assoc [ ("a", `Assoc []); ("b", `Int 2) ]) ])
    ~text:
      [ {| INFO  Done word=a/b:c-d words="a b" quoted="say \"a\\b\"" empty="" equals="a=b" int=-3 float=0.5 no number="nan" infinite="inf" yes=true none=null list=[1,"a",[]] object={"a":{},"b":2}|} ]
    ~json:
      [ {|","level":"INFO","message":"Done","context":{"word":"a/b:c-d","words":"a b","quoted":"say \"a\\b\"","empty":"","equals":"a=b","int":-3,"float":0.5,"no number":"nan","infinite":"inf","yes":true,"none":null,"list":[1,"a",[]],"object":{"a":{},"b":2}}}|} ]

(* A new line, an escape sequence, C1 as UTF-8 and as a byte, a mark that turns the
   text around, the end of a line in Unicode. *)
let hostile = "a\nb\tc\rd\027[2Je\xc2\x9bf\x9bg\xe2\x80\xaeh\xe2\x80\xa8i\x7fj\xed\x95\x9c"
let harmless = {|a\nb\tc\rd\u001b[2Je\u009bf|} ^ "\xef\xbf\xbd" ^ {|g\u202eh\u2028i\u007fj|} ^ "\xed\x95\x9c"

let one_line_for_a_message () =
  in_both "everywhere" (fun () -> Logger.info "%s" hostile ~ctx:[ (hostile, `String hostile) ])
    ~text:[ Printf.sprintf {| INFO  %s %s="%s"|} harmless harmless harmless ]
    ~json:
      [ Printf.sprintf {|","level":"INFO","message":"%s","context":{"%s":"%s"}}|} harmless harmless
          harmless ]

let long_texts () =
  let long = String.make 10_000 'x' in
  let short = String.make 8192 'x' ^ " ... (1808 more bytes)" in
  in_both "the beginning" (fun () -> Logger.info "%s" long ~ctx:[ ("a", `String long) ])
    ~text:[ Printf.sprintf {| INFO  %s a="%s"|} short short ]
    ~json:[ Printf.sprintf {|","level":"INFO","message":"%s","context":{"a":"%s"}}|} short short ]

let rec gen_value depth =
  QCheck2.Gen.(
    let text = string_size ~gen:char (int_range 0 30) in
    let simple =
      [ map (fun s -> `String s) text; map (fun n -> `Int n) int; map (fun f -> `Float f) float;
        map (fun b -> `Bool b) bool; pure `Null ]
    in
    if depth = 0 then oneof simple
    else
      let some gen = list_size (int_range 0 3) gen in
      let below = gen_value (depth - 1) in
      oneof
        ((map (fun l -> `List l) (some below) :: simple)
        @ [ map (fun l -> `Assoc l) (some (pair text below)) ]))

(* With U+FFFD in place of what is not UTF-8. *)
let in_utf_8 bytes =
  let text = Buffer.create 100 in
  let rec from i =
    if i < String.length bytes then begin
      let decoded = String.get_utf_8_uchar bytes i in
      Buffer.add_utf_8_uchar text (Uchar.utf_decode_uchar decoded);
      from (i + Uchar.utf_decode_length decoded)
    end
  in
  from 0;
  Buffer.contents text

(* What a program that reads the log gets for a value. *)
let rec as_read : Yojson.Safe.t -> Yojson.Safe.t = function
  | `String s -> `String (in_utf_8 s)
  | `Float f when not (Float.is_finite f) -> `String (Float.to_string f)
  | `List l -> `List (List.map as_read l)
  | `Assoc l -> `Assoc (List.map (fun (name, value) -> (in_utf_8 name, as_read value)) l)
  | other -> other

(* A strict reader finds everything again. *)
let any_json =
  QCheck2.Test.make ~name:"anything can be read as JSON" ~count:500
    QCheck2.Gen.(pair (string_size ~gen:char (int_range 0 100)) (gen_value 3))
    (fun (message, value) ->
      match lines_of ~format:`Json (fun () -> Logger.info "%s" message ~ctx:[ ("a", value) ]) with
      | [ line ] -> (
          match Kirin.Json.parse line with
          | Error error -> QCheck2.Test.fail_reportf "%s in %S" (Kirin.Json.error_message error) line
          | Ok (`Assoc [ _; _; ("message", said); ("context", `Assoc [ ("a", read) ]) ]) ->
            said = `String (in_utf_8 message) && read = as_read value
          | Ok _ -> false)
      | _ -> false)

let any_text =
  QCheck2.Test.make ~name:"any text is one line" ~count:500
    QCheck2.Gen.(pair (string_size ~gen:char (int_range 0 100)) (gen_value 3))
    (fun (message, value) ->
      match lines_of ~format:`Text (fun () -> Logger.info "%s" message ~ctx:[ (message, value) ]) with
      | [ line ] -> String.for_all (fun c -> c >= ' ' && c <> '\x7f') line && String.is_valid_utf_8 line
      | _ -> false)

let levels () =
  let made = ref 0 in
  let message () = incr made; "x" in
  let say_all () =
    Logger.debug "%t" message;
    Logger.info "%t" message;
    Logger.warn "%t" message;
    Logger.error "%t" message
  in
  let check_from min_level expected =
    made := 0;
    check_lines "what is written" expected (lines_of ~min_level ~format:`Text say_all);
    check Alcotest.int "what is made" (List.length expected) !made
  in
  let all = [ " DEBUG x"; " INFO  x"; " WARN  x"; " ERROR x" ] in
  check_from Debug all;
  check_from Info (List.tl all);
  check_from Warn (List.tl (List.tl all));
  check_from Error [ " ERROR x" ]

let errors_elsewhere () =
  let errors = ref [] in
  let normal =
    written (fun output ->
      errors :=
        written (fun errors ->
          Logger.configure ~min_level:Debug ~format:`Text ~output ~errors ();
          Logger.debug "1";
          Logger.info "2";
          Logger.warn "3";
          Logger.error "4";
          (* The rest stays as it is. *)
          Logger.configure ~format:`Json ();
          Logger.info "5";
          Logger.error "6"))
  in
  check_lines "output" [ " DEBUG 1"; " INFO  2"; {|","level":"INFO","message":"5"}|} ] normal;
  check_lines "errors" [ " WARN  3"; " ERROR 4"; {|","level":"ERROR","message":"6"}|} ] !errors

let caught ~recorded =
  let before = Printexc.backtrace_status () in
  Printexc.record_backtrace recorded;
  Fun.protect ~finally:(fun () -> Printexc.record_backtrace before) @@ fun () ->
  try Sys.opaque_identity (List.hd []) with exn -> (exn, Printexc.get_raw_backtrace ())

let backtraces () =
  let exn, backtrace = caught ~recorded:true in
  let say backtrace () = Logger.error ~backtrace "Failed: %s" (Printexc.to_string exn) in
  (match lines_of ~format:`Text (say backtrace) with
   | first :: below ->
     check string "the message" {| ERROR Failed: Failure("hd")|} (without_time first);
     check Alcotest.bool "where it was raised" true (contains (String.concat "\n" below) "Raised at");
     (* So nobody takes them for lines of their own. *)
     check Alcotest.bool "indented" true (List.for_all (String.starts_with ~prefix:"  ") below)
   | [] -> Alcotest.fail "nothing is written");
  (match lines_of ~format:`Json (say backtrace) with
   | [ line ] -> check Alcotest.bool ("a member: " ^ line) true (contains line {|","backtrace":"Raised at |})
   | lines -> Alcotest.failf "%d lines" (List.length lines));
  let _, nothing = caught ~recorded:false in
  in_both "nothing was recorded" (say nothing)
    ~text:[ {| ERROR Failed: Failure("hd")|} ]
    ~json:[ {|","level":"ERROR","message":"Failed: Failure(\"hd\")"}|} ]

(* -- Another logger --------------------------------------------------------- *)

let another_logger () =
  let got = ref [] in
  let before = Unix.gettimeofday () in
  let exn, backtrace = caught ~recorded:true in
  let lines =
    lines_of ~format:`Text (fun () ->
      Logger.info "before";
      Logger.redirect (fun entry -> got := entry :: !got);
      Logger.debug "not this one";
      Logger.info "%s" hostile ~ctx:[ ("a", `Int 1) ];
      Logger.error ~backtrace "%s" (Printexc.to_string exn);
      (* This does not say where the lines go. *)
      Logger.configure ~min_level:Debug ();
      Logger.debug "but this one")
  in
  check_lines "what is written here" [ " INFO  before" ] lines;
  (match List.rev !got with
   | [ a; b; c ] ->
     check string "as it was given" hostile a.message;
     check Alcotest.bool "its values" true (a.context = [ ("a", `Int 1) ] && a.level = Info);
     check Alcotest.bool "its time" true (before <= a.time && a.time <= Unix.gettimeofday ());
     check Alcotest.(option string) "no source" None a.source;
     check Alcotest.bool "the backtrace" true
       (a.backtrace = None && contains (Option.get b.backtrace) "Raised at");
     check string "the third" "but this one" c.message
   | entries -> Alcotest.failf "%d entries" (List.length entries));
  got := [];
  check_lines "back again" [ " INFO  here" ] (lines_of ~format:`Text (fun () -> Logger.info "here"));
  check Alcotest.int "and only there" 0 (List.length !got)

let another_logger_fails () =
  let lost = Logger.lost () in
  let written =
    lines_of ~format:`Text (fun () ->
      Logger.redirect (fun _ -> failwith "it is broken");
      Logger.info "a";
      Logger.info "b";
      (* Nobody has cancelled this one. The exception is that of somebody else, which a lazy
         value has kept, for example. *)
      Logger.redirect (fun _ -> raise (Eio.Cancel.Cancelled Exit));
      Logger.info "c";
      Eio_main.run (fun _ -> Logger.info "d"))
  in
  check Alcotest.(list string) "nothing is written" [] written;
  check Alcotest.int "what is lost" 4 (Logger.lost () - lost)

let who_is_cancelled_does_not_go_on () =
  let lost = Logger.lost () and goes_on = ref false in
  let written =
    lines_of ~format:`Text (fun () ->
      Logger.redirect (fun _ -> Eio.Fiber.await_cancel ());
      Eio_main.run @@ fun _ ->
      Eio.Fiber.first (fun () -> Logger.info "a"; goes_on := true) ignore)
  in
  check Alcotest.bool "it does not go on" false !goes_on;
  check Alcotest.(list string) "nothing is written" [] written;
  check Alcotest.int "what is lost" 1 (Logger.lost () - lost)

(* -- Logs ------------------------------------------------------------------- *)

let while_a_thread_writes fn =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  Logger.start sw;
  fn ()

let libraries () =
  let source = Logs.Src.create "a.library" in
  let tag = Logs.Tag.def "attempt" Format.pp_print_int in
  let numbers = List.init 200 Fun.id in
  let say () =
    Logs.info ~src:source (fun m -> m "Logs does not want this one");
    Logs.warn ~src:source (fun m -> m ~tags:Logs.Tag.(empty |> add tag 2) "%d open" 3);
    Logs.err ~src:source (fun m -> m ~header:"DB" "@[<hov>%a@]" Fmt.(list ~sep:sp int) numbers);
    Logs.Src.set_level source (Some Debug);
    Logs.debug ~src:source (fun m -> m "a@.b")
  in
  let lines = lines_of ~format:`Text (fun () -> while_a_thread_writes say) in
  let numbers = String.concat " " (List.map string_of_int numbers) in
  check_lines "in the same way"
    [ " WARN  a.library: 3 open attempt=2"; " ERROR a.library: " ^ numbers ^ " header=DB";
      {| DEBUG a.library: a\nb|} ]
    lines;
  check_lines "in JSON"
    [ {|","level":"DEBUG","source":"a.library","message":"x"}|} ]
    (lines_of ~format:`Json (fun () -> Logs.debug ~src:source (fun m -> m "x")));
  (* What [Logs] asks of a reporter. *)
  let over = ref 0 and result = ref "" in
  check_lines "and one that says when it is done"
    [ {|","level":"INFO","source":"a.library","message":"x"}|} ]
    (lines_of ~format:`Json (fun () ->
       result :=
         (Logger.reporter ()).Logs.report source Logs.Info
           ~over:(fun () -> incr over)
           (fun () -> "goes on")
           (fun m -> m "x")));
  check Alcotest.(pair int string) "once" (1, "goes on") (!over, !result);
  (* Somebody has a reporter already. *)
  let own = Logs.format_reporter () in
  Logs.set_reporter own;
  while_a_thread_writes ignore;
  check Alcotest.bool "it stays" true (Logs.reporter () == own)

(* -- Who writes ------------------------------------------------------------- *)

let numbered n = Printf.sprintf " INFO  %06d" n

let the_end_of_a_server () =
  let count = 1000 in
  let lines =
    lines_of ~format:`Text (fun () ->
      while_a_thread_writes (fun () -> for n = 1 to count do Logger.info "%06d" n done))
  in
  check_lines "all are there, in their order" (List.init count (fun n -> numbered (n + 1))) lines

(* [fn] gets both ends of a pipe that is the log, and what reads so many lines. *)
let with_pipe fn =
  let reader, writer = Unix.pipe ~cloexec:true () in
  let input = Unix.in_channel_of_descr reader and output = Unix.out_channel_of_descr writer in
  Fun.protect
    ~finally:(fun () ->
      Logger.configure ~min_level:Info ~output:stderr ~errors:stderr ();
      close_in_noerr input;
      close_out_noerr output)
    (fun () ->
      Logger.configure ~format:`Text ~output ~errors:output ();
      fn ~input ~output (fun count -> List.init count (fun _ -> input_line input)))

let padding = String.make 7500 '.'
let padded count = List.init count (fun n -> Printf.sprintf "%s %s" (numbered (n + 1)) padding)

(* 9 MB, and 8 MiB have room. The number of lines that are there, and that are not. *)
let more_than_has_room () =
  let before = Logger.lost () and count = 1200 in
  for n = 1 to count do Logger.info "%06d %s" n padding done;
  let lost = Logger.lost () - before in
  if lost <= 0 || lost > count / 4 then Alcotest.failf "%d lines are lost" lost;
  (count - lost, lost)

(* Short lines still have room there. How many they are: the next one is lost. *)
let fill_what_is_left () =
  let before = Logger.lost () in
  let rec go count = Logger.info "x"; if Logger.lost () = before then go (count + 1) else count in
  go 0

let missing lost = Printf.sprintf " WARN  %d lines are missing here: nobody has read the log" lost

(* What there is when somebody reads a log that was full. *)
let check_what_is_there read ~there ~lost ~short =
  check_lines "the first ones" (padded there) (read there);
  check_lines "how many are missing, where they are"
    (missing lost :: List.init short (fun _ -> " INFO  x"))
    (read (1 + short));
  Logger.info "after";
  check_lines "also at the end" [ missing 1; " INFO  after" ] (read 2)

let nobody_reads () =
  with_pipe @@ fun ~input:_ ~output:_ read ->
  while_a_thread_writes @@ fun () ->
  let before = Logger.lost () in
  let there, lost = more_than_has_room () in
  let short = fill_what_is_left () in
  check_what_is_there read ~there ~lost ~short;
  check Alcotest.int "nothing else is lost" (lost + 1) (Logger.lost () - before)

(* The errors have a channel of their own, and somebody reads that one. *)
let nobody_reads_one_of_two () =
  with_pipe @@ fun ~input:_ ~output:errors read_errors ->
  with_pipe @@ fun ~input:_ ~output read ->
  Logger.configure ~output ~errors ();
  while_a_thread_writes @@ fun () ->
  let there, lost = more_than_has_room () in
  (* So that the error, which is as short, would have no room among them. *)
  let short = fill_what_is_left () in
  Logger.error "a";
  check_lines "an error arrives" [ " ERROR a" ] (read_errors 1);
  check_what_is_there read ~there ~lost ~short;
  Logger.error "b";
  check_lines "and only there" [ " ERROR b" ] (read_errors 1)

let fill_the_pipe () = for _ = 1 to 100 do Logger.info "%s" (String.make 8000 '.') done

let check_the_pipe read =
  check Alcotest.int "what has filled the pipe" 100 (List.length (read 100))

(* Without a thread, this one would write, and wait for ever. It is a single line: of many,
   the thread of the other server could still take one, and be the one that waits. *)
let the_end_of_another_server () =
  with_pipe @@ fun ~input:_ ~output:_ read ->
  while_a_thread_writes @@ fun () ->
  Eio.Switch.run Logger.start;
  let count = 100 and value = String.make 8000 '.' in
  Logger.info "a" ~ctx:(List.init count (fun n -> (string_of_int n, `String value)));
  let line = List.hd (read 1) in
  check Alcotest.bool "the whole line" true (String.length line > count * String.length value)

let a_whole_server () =
  with_pipe @@ fun ~input:_ ~output:_ read ->
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let address, set_address = Eio.Promise.create () in
  let stop, set_stop = Eio.Promise.create () in
  let handler _ = fill_the_pipe (); Kirin.text "still here" in
  Eio.Fiber.both
    (fun () ->
      Kirin.run handler ~sw ~env ~port:0 ~stop ~on_ready:(Eio.Promise.resolve set_address))
    (fun () ->
      let flow = Eio.Net.connect ~sw (Eio.Stdenv.net env) (Eio.Promise.await address) in
      Eio.Flow.copy_string "GET / HTTP/1.1\r\nHost: t\r\nConnection: close\r\n\r\n" flow;
      let answer = Eio.Flow.read_all flow in
      check Alcotest.bool answer true (contains answer "still here");
      check_the_pipe read;
      Eio.Promise.resolve set_stop ())

(* It takes the second that the documentation says. *)
let nobody_reads_at_the_end () =
  with_pipe @@ fun ~input ~output:_ _ ->
  let start = Mtime_clock.counter () in
  while_a_thread_writes fill_the_pipe;
  let seconds = Mtime.Span.to_float_ns (Mtime_clock.count start) /. 1e9 in
  if seconds < 0.9 then Alcotest.failf "it gave up after %gs" seconds;
  (* The thread still waits. Now it finds out that nobody will ever read. *)
  close_in input

(* That second begins again whenever somebody has read. *)
let a_slow_reader () =
  with_pipe @@ fun ~input:_ ~output:_ read ->
  let count = ref 0 and is_slow = ref true in
  let take lines = count := !count + List.length (read lines) in
  let reader =
    Thread.create (fun () ->
      for _ = 1 to 4 do take 10; Thread.delay 0.4 done;
      is_slow := false;
      take 60) ()
  in
  while_a_thread_writes fill_the_pipe;
  check Alcotest.bool "the server has waited" false !is_slow;
  Thread.join reader;
  check Alcotest.int "all lines" 100 !count

(* Others have the same pipe and have made it non-blocking. *)
let a_channel_that_does_not_wait () =
  with_pipe @@ fun ~input:_ ~output read ->
  Unix.set_nonblock (Unix.descr_of_out_channel output);
  while_a_thread_writes @@ fun () ->
  let count = 100 and padding = String.make 8000 '.' in
  for n = 1 to count do Logger.info "%06d %s" n padding done;
  check_lines "all lines"
    (List.init count (fun n -> Printf.sprintf "%s %s" (numbered (n + 1)) padding))
    (read count)

let a_channel_that_refuses () =
  let path = Filename.temp_file "kirin-logger" ".log" in
  let output = open_out path in
  Logger.configure ~output ~errors:output ();
  close_out output;
  Sys.remove path;
  let before = Logger.lost () in
  Logger.info "a";
  Logger.error "b";
  Logger.configure ~output:stderr ~errors:stderr ();
  check Alcotest.int "both are lost" 2 (Logger.lost () - before)

(* A disk that is full takes a part of a line. Here it is a reader who leaves. *)
let a_line_in_part () =
  with_pipe @@ fun ~input ~output _ ->
  let before = Logger.lost () in
  let reader = Thread.create (fun () -> ignore (input_char input : char); close_in input) () in
  Logger.info "a" ~ctx:(List.init 100 (fun n -> (string_of_int n, `String padding)));
  Thread.join reader;
  check Alcotest.int "it is lost" 1 (Logger.lost () - before);
  let after =
    written (fun file ->
      (* The channel takes something again. *)
      Unix.dup2 ~cloexec:true (Unix.descr_of_out_channel file) (Unix.descr_of_out_channel output);
      Logger.info "b";
      Logger.info "c")
  in
  match after with
  | end_of_the_first :: after ->
    check Alcotest.string "nothing hangs on it" "" end_of_the_first;
    check_lines "the next ones" [ " INFO  b"; " INFO  c" ] after;
    check Alcotest.int "are not lost" 1 (Logger.lost () - before)
  | [] -> Alcotest.fail "nothing is written"

exception From_outside

(* As [Sys.Break], which comes when somebody presses Ctrl-C while the log waits. *)
let an_exception_from_outside () =
  with_pipe @@ fun ~input:_ ~output read ->
  let has_come = ref false in
  let come _ = if not !has_come then begin has_come := true; raise From_outside end in
  let behaviour = Sys.signal Sys.sigusr1 (Signal_handle come) in
  Fun.protect ~finally:(fun () -> Sys.set_signal Sys.sigusr1 behaviour) @@ fun () ->
  let before = Logger.lost () and count = ref 0 in
  let is_full () =
    match Unix.select [] [ Unix.descr_of_out_channel output ] [] 0. with
    | _, room, _ -> room = []
  in
  let interrupt () =
    ignore (Thread.sigmask Unix.SIG_BLOCK [ Sys.sigusr1 ] : int list);
    while not (is_full ()) do Thread.delay 0.001 done;
    while not !has_come do Thread.delay 0.05; Unix.kill (Unix.getpid ()) Sys.sigusr1 done
  in
  let interrupter = Thread.create interrupt () in
  (match while true do incr count; Logger.info "%06d %s" !count padding done with
   | () -> ()
   | exception From_outside -> ());
  Thread.join interrupter;
  let writer = Thread.create (fun () -> Logger.info "after") () in
  check_lines "all lines, and each of them whole" (padded !count) (read !count);
  check_lines "it goes on" [ " INFO  after" ] (read 1);
  Thread.join writer;
  check Alcotest.int "none is lost" 0 (Logger.lost () - before)

(* The runtime calls a function of [Gc.finalise_last] in the middle of anything, also of the
   log. *)
let finalisers () =
  let before = Logger.lost () and said = ref 0 in
  let say () = incr said; Logger.info "a" in
  let lines =
    lines_of ~format:`Text (fun () ->
      for _ = 1 to 20_000 do
        Gc.finalise_last say (Sys.opaque_identity (ref 0));
        say ()
      done;
      Gc.full_major ())
  in
  if !said < 30_000 then Alcotest.failf "only %d lines, so few have run" !said;
  check Alcotest.int "a line is written, or it counts as lost" !said
    (List.length lines + Logger.lost () - before)

(* Its file is closed when [configure] returns. *)
let another_channel () =
  while_a_thread_writes @@ fun () ->
  let before = Logger.lost () and count = 1000 in
  let lines =
    lines_of ~format:`Text (fun () -> for n = 1 to count do Logger.info "%06d %s" n padding done)
  in
  check_lines "all lines" (padded count) lines;
  check Alcotest.int "none is lost" 0 (Logger.lost () - before)

let several_domains () =
  let domains = 4 and count = 2000 in
  let lines =
    lines_of ~format:`Text (fun () ->
      while_a_thread_writes (fun () ->
        List.init domains (fun domain ->
          Domain.spawn (fun () ->
            for n = 1 to count do Logger.info "%d" n ~ctx:[ ("domain", `Int domain) ] done))
        |> List.iter Domain.join))
  in
  check Alcotest.int "all of them" (domains * count) (List.length lines);
  List.iter
    (fun domain ->
      let ending = Printf.sprintf " domain=%d" domain in
      let own = List.filter (String.ends_with ~suffix:ending) (List.map without_time lines) in
      check Alcotest.(list string) "whole, and in their order"
        (List.init count (fun n -> Printf.sprintf " INFO  %d%s" (n + 1) ending))
        own)
    (List.init domains Fun.id)

(* The event loop has a handler for the signal that comes when a child ends. On macOS it
   interrupts whoever waits for that. *)
let rec how_it_ended child =
  match Unix.waitpid [] child with
  | (_ : int), status -> status
  | exception Unix.Unix_error (EINTR, _, _) -> how_it_ended child

(* This comes before all tests that have a second domain. *)
let a_forked_process () =
  with_pipe @@ fun ~input ~output:_ _ ->
  let lines_of_child =
    written (fun file ->
      while_a_thread_writes (fun () ->
        (* The thread is stuck in the middle of a line, and others wait. *)
        fill_the_pipe ();
        match Unix.fork () with
        | 0 ->
          let status =
            match
              Logger.configure ~output:file ~errors:file ();
              Logger.info "from the child"
            with
            | () -> 0
            | exception _ -> 1
          in
          Unix._exit status
        | child ->
          (match how_it_ended child with
           | WEXITED 0 -> ()
           | WEXITED _ | WSIGNALED _ | WSTOPPED _ -> Alcotest.fail "the child has failed");
          close_in input))
  in
  check_lines "its own lines, and at once" [ " INFO  from the child" ] lines_of_child

(* A handler that raises would end the thread of the log.

   This comes before all other tests with a server. When one ends, a thread of Eio writes
   the rest of its log, and nobody waits until that thread is gone. It would get the signal
   that is for this one. *)
let signals () =
  let handled = ref 0 in
  let behaviour = Sys.signal Sys.sigusr1 (Signal_handle (fun _ -> incr handled)) in
  Fun.protect ~finally:(fun () -> Sys.set_signal Sys.sigusr1 behaviour) @@ fun () ->
  let lines =
    lines_of ~format:`Text (fun () ->
      while_a_thread_writes (fun () ->
        Logger.info "a";
        let mask = Thread.sigmask Unix.SIG_BLOCK [ Sys.sigusr1 ] in
        Unix.kill (Unix.getpid ()) Sys.sigusr1;
        for _ = 1 to 100 do Logger.info "b"; Thread.delay 0.0001 done;
        check Alcotest.int "it waits for a thread of the program" 0 !handled;
        ignore (Thread.sigmask Unix.SIG_SETMASK mask : int list);
        Thread.yield ();
        check Alcotest.int "which gets it" 1 !handled))
  in
  check Alcotest.int "the log goes on" 101 (List.length lines)

let test name fn = Alcotest.test_case name `Quick (within_its_time fn)

let () =
  Sys.set_signal Sys.sigpipe Signal_ignore;
  Alcotest.run "logger"
    [
      ("how it begins", [ test "a file" a_file; test "a terminal" a_terminal ]);
      ("signals", [ test "who gets them" signals ]);
      ("a forked process", [ test "its log" a_forked_process ]);
      ( "lines",
        [
          test "values" values;
          test "one line for a message" one_line_for_a_message;
          test "long texts" long_texts;
          QCheck_alcotest.to_alcotest any_json;
          QCheck_alcotest.to_alcotest any_text;
          test "levels" levels;
          test "errors elsewhere" errors_elsewhere;
          test "backtraces" backtraces;
        ] );
      ( "another logger",
        [
          test "it gets values" another_logger;
          test "it fails" another_logger_fails;
          test "who is cancelled does not go on" who_is_cancelled_does_not_go_on;
        ] );
      ("libraries", [ test "Logs" libraries ]);
      ( "who writes",
        [
          test "the end of a server" the_end_of_a_server;
          test "the end of another server" the_end_of_another_server;
          test "nobody reads" nobody_reads;
          test "nobody reads one of two" nobody_reads_one_of_two;
          test "a whole server that nobody reads" a_whole_server;
          test "nobody reads at the end" nobody_reads_at_the_end;
          test "a slow reader" a_slow_reader;
          test "a channel that does not wait" a_channel_that_does_not_wait;
          test "a channel that refuses" a_channel_that_refuses;
          test "a line in part" a_line_in_part;
          test "an exception from outside" an_exception_from_outside;
          test "finalisers" finalisers;
          test "another channel" another_channel;
          test "several domains" several_domains;
        ] );
    ]
