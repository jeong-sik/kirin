(* How a server starts and ends, seen from outside: app.ml runs as a process of
   its own, and gets signals and requests. *)

module T = Test_responses

(* What takes longer than this has failed. Nothing here needs nearly as long. *)
let patience = 30.

(* Calls [fn] again and again until it has something to say. *)
let eventually what fn =
  let deadline = Unix.gettimeofday () +. patience in
  let rec go () =
    match fn () with
    | Some x -> x
    | None ->
      if Unix.gettimeofday () > deadline then Alcotest.failf "%s: not within %gs" what patience;
      Unix.sleepf 0.01;
      go ()
  in
  go ()

(* -- the program ----------------------------------------------------- *)

type app = {
  pid : int;
  output : Unix.file_descr;
  mutable unread : string;
  log : string;  (* the file that has its standard error *)
  mutable status : Unix.process_status option;
}

(* [through] is a command that runs the program, and [log_to] gets its standard error in
   place of the file. *)
let launch ?(through = []) ?log_to mode arguments =
  let log = Filename.temp_file "kirin-lifecycle" ".log" in
  let output, its_output = Unix.pipe ~cloexec:true () in
  let its_log =
    match log_to with
    | Some descriptor -> Unix.dup ~cloexec:true descriptor
    | None -> Unix.openfile log [ O_WRONLY; O_CLOEXEC ] 0
  in
  let its_input = Unix.openfile "/dev/null" [ O_RDONLY; O_CLOEXEC ] 0 in
  let command = through @ ("./app.exe" :: mode :: arguments) in
  let pid =
    Unix.create_process (List.hd command) (Array.of_list command) its_input its_output its_log
  in
  List.iter Unix.close [ its_input; its_output; its_log ];
  { pid; output; unread = ""; log; status = None }

let log app = In_channel.with_open_bin app.log In_channel.input_all

let await_log app text =
  eventually (Printf.sprintf "%S in the log" text) (fun () ->
    if T.contains (log app) text then Some () else None)

(* The next line that the program says, or [None] when it has ended. *)
let rec next_line app =
  match String.index_opt app.unread '\n' with
  | Some i ->
    let line = String.sub app.unread 0 i in
    app.unread <- String.sub app.unread (i + 1) (String.length app.unread - i - 1);
    Some line
  | None -> (
      match Unix.select [ app.output ] [] [] patience with
      | [], _, _ -> Alcotest.failf "the program says nothing. Its log: %s" (log app)
      | _ :: _, _, _ -> (
          let chunk = Bytes.create 1000 in
          match Unix.read app.output chunk 0 (Bytes.length chunk) with
          | 0 -> None
          | n ->
            app.unread <- app.unread ^ Bytes.sub_string chunk 0 n;
            next_line app))

let line app =
  match next_line app with
  | Some line -> line
  | None -> Alcotest.failf "the program has ended. Its log: %s" (log app)

let says app expected = Alcotest.(check string) "it says" expected (line app)
let port app = Scanf.sscanf (line app) "port %d" Fun.id
let signal app signal = Unix.kill app.pid signal

let status app =
  match app.status with
  | Some status -> status
  | None ->
    let status =
      eventually "the program ends" (fun () ->
        match Unix.waitpid [ WNOHANG ] app.pid with
        | 0, _ -> None
        | _, status -> Some status)
    in
    app.status <- Some status;
    status

let show_status : Unix.process_status -> string = function
  | WEXITED n -> Printf.sprintf "exit %d" n
  | WSIGNALED n | WSTOPPED n -> (
      let names = [ (Sys.sigalrm, "SIGALRM"); (Sys.sigkill, "SIGKILL"); (Sys.sigterm, "SIGTERM") ] in
      match List.assoc_opt n names with
      | Some name -> name
      | None -> Printf.sprintf "signal %d" n)

(* The program says these lines, and ends with this status. *)
let ends app ?(saying = []) how =
  let rec rest () = match next_line app with Some line -> line :: rest () | None -> [] in
  let said = rest () in
  Alcotest.(check string) ("how it ends: " ^ log app) how (show_status (status app));
  Alcotest.(check (list string)) "what it says at the end" saying said

(* Also the processes that it has started, and has left behind. *)
let kill_what_is_left app =
  let kill pid = try Unix.kill pid Sys.sigkill with Unix.Unix_error (ESRCH, _, _) -> () in
  kill (-app.pid);
  if Option.is_none app.status then begin
    kill app.pid;
    ignore (Unix.waitpid [] app.pid : int * Unix.process_status)
  end

let with_app ?through ?log_to ?(mode = "run") arguments fn =
  let app = launch ?through ?log_to mode arguments in
  Fun.protect
    ~finally:(fun () ->
      kill_what_is_left app;
      Unix.close app.output;
      Sys.remove app.log)
    (fun () -> fn app)

(* Somebody presses Ctrl-C until that has an effect. *)
let interrupt app =
  eventually "Ctrl-C ends it" (fun () ->
    match Unix.waitpid [ WNOHANG ] app.pid with
    | 0, _ -> signal app Sys.sigint; None
    | _, status -> app.status <- Some status; Some ())

(* What the program says when everything goes well. *)
let good_end = [ "stopped"; "closed the database" ]

(* -- its clients ------------------------------------------------------ *)

let connect port =
  let socket = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  Unix.setsockopt_float socket SO_RCVTIMEO patience;
  match Unix.connect socket (ADDR_INET (Unix.inet_addr_loopback, port)) with
  | () -> Ok socket
  | exception Unix.Unix_error (error, _, _) ->
    Unix.close socket;
    Error error

let connect_exn port =
  match connect port with
  | Ok socket -> socket
  | Error error -> Alcotest.failf "no connection: %s" (Unix.error_message error)

let await_refusal port =
  eventually "no new clients" (fun () ->
    match connect port with
    | Error ECONNREFUSED -> Some ()
    | Error _ -> None
    | Ok socket -> Unix.close socket; None)

let ask ?(headers = "") socket path =
  let wire = Printf.sprintf "GET %s HTTP/1.1\r\nHost: t\r\n%s\r\n" path headers in
  ignore (Unix.write_substring socket wire 0 (String.length wire) : int)

(* Reads until [enough received], or until the server ends the connection. *)
let read_until enough socket =
  let chunk = Bytes.create 10_000 in
  let rec go received =
    if enough received then received
    else
      match Unix.read socket chunk 0 (Bytes.length chunk) with
      | 0 | (exception Unix.Unix_error (ECONNRESET, _, _)) -> received
      | n -> go (received ^ Bytes.sub_string chunk 0 n)
  in
  go ""

let everything = read_until (fun _ -> false)

let response socket =
  let is_whole received =
    match T.parse_responses received with Ok (_ :: _) -> true | Ok [] | Error _ -> false
  in
  match T.responses (read_until is_whole socket) with
  | [ response ] -> response
  | responses -> Alcotest.failf "%d responses" (List.length responses)

(* One request on a connection of its own. *)
let get port path =
  let socket = connect_exn port in
  Fun.protect
    ~finally:(fun () -> Unix.close socket)
    (fun () ->
      ask socket path;
      response socket)

let check_response what ?(closes = false) (status, body) (r : T.response) =
  Alcotest.(check (pair int string)) what (status, body) (r.status, T.body r);
  Alcotest.(check bool) (what ^ ": connection: close") closes (T.header "connection" r = Some "close")

(* -- starting ---------------------------------------------------------- *)

(* What the program has opened before is closed then too. *)
let refused app why =
  ends app ~saying:[ "closed the database" ] "exit 2";
  if not (T.contains (log app) why) then Alcotest.failf "%S is not in %s" why (log app)

let ports () =
  with_app [] @@ fun first ->
  let port = port first in
  check_response "it answers" (200, "ok") (get port "/");
  let same = Printf.sprintf "port=%d" port in
  with_app [ same ] (fun second ->
    refused second (Printf.sprintf "cannot listen on \"127.0.0.1\", port %d: Address already in use" port));
  check_response "the first one goes on" (200, "ok") (get port "/");
  signal first Sys.sigterm;
  ends first ~saying:good_end "exit 0"

(* Standard output belongs to the program. *)
let announcement () =
  with_app ~mode:"quiet" [] @@ fun app ->
  let before_the_port = "running on http://127.0.0.1:" in
  await_log app before_the_port;
  let log = log app in
  let start = Option.get (T.find_from log before_the_port 0) + String.length before_the_port in
  let port = Scanf.sscanf (String.sub log start (String.length log - start)) "%d" Fun.id in
  check_response "it answers there" (200, "ok") (get port "/");
  signal app Sys.sigterm;
  ends app ~saying:[] "exit 0"

let shared_port () =
  with_app [ "reuse_port=true" ] @@ fun first ->
  let port_of_both = port first in
  with_app [ "reuse_port=true"; Printf.sprintf "port=%d" port_of_both ] @@ fun second ->
  Alcotest.(check int) "both have it" port_of_both (port second)

let hosts () =
  with_app [ "host=" ] (fun app -> refused app "there is no address for this name");
  (* An address for examples (RFC 5737), so no machine has it. *)
  with_app [ "host=192.0.2.1" ] (fun app -> refused app "assign requested address");
  with_app [ "host=localhost" ] (fun app ->
    check_response "a name" (200, "ok") (get (port app) "/"))

(* -- stopping ---------------------------------------------------------- *)

let idle () =
  List.iter
    (fun (mode, saying) ->
      List.iter
        (fun asked ->
          with_app ~mode [] @@ fun app ->
          let port = port app in
          (* It has served somebody, whose connection is still open. *)
          let socket = connect_exn port in
          ask socket "/";
          check_response "a client" (200, "ok") (response socket);
          signal app asked;
          ends app ~saying "exit 0";
          Alcotest.(check string) "the connection has ended" "" (everything socket);
          Unix.close socket)
        [ Sys.sigterm; Sys.sigint ])
    [ ("run", good_end); ("start", []) ]

(* A client asks for [path], and the server gets a signal when it is at work on
   that. *)
let stopped_at_work app path =
  let port = port app in
  let socket = connect_exn port in
  ask socket path;
  says app "working";
  signal app Sys.sigterm;
  (port, socket)

let running_request () =
  with_app [] @@ fun app ->
  let _, socket = stopped_at_work app "/slow" in
  (* Some programs send both signals to say it once. *)
  await_log app "Stopping";
  signal app Sys.sigterm;
  signal app Sys.sigint;
  check_response "the whole response" ~closes:true (200, "done") (response socket);
  ends app ~saying:good_end "exit 0"

let waiting_request ?mode () =
  with_app ?mode [] @@ fun app ->
  let _, socket = stopped_at_work app "/until-the-end" in
  check_response "it hears of the end" ~closes:true (200, "nothing new") (response socket);
  ends app ~saying:good_end "exit 0"

let too_slow ?mode () =
  with_app ?mode [ "grace=0.3" ] @@ fun app ->
  let _, socket = stopped_at_work app "/endless" in
  Alcotest.(check string) "no response" "" (everything socket);
  ends app ~saying:("cancelled" :: good_end) "exit 0";
  await_log app "Open connections: 1"

(* The program goes on without what cannot be cancelled. *)
let stuck () =
  with_app [ "grace=0.2"; "cleanup=0.5" ] @@ fun app ->
  let _, socket = stopped_at_work app "/stuck" in
  ends app ~saying:[ "stopped" ] "SIGALRM";
  Unix.close socket

let streams () =
  with_app [ "domains=3" ] @@ fun app ->
  let port = port app in
  let follow () =
    let socket = connect_exn port in
    ask socket "/news";
    says app "working";
    (socket, read_until (fun received -> T.contains received "hello") socket)
  in
  let followers = List.init 12 (fun _ -> follow ()) in
  signal app Sys.sigterm;
  List.iter
    (fun (socket, received) ->
      match T.responses (received ^ everything socket) with
      | [ { body = Chunked body; _ } ] ->
        Alcotest.(check bool) "a whole stream" true (T.contains body "hello")
      | _ -> Alcotest.fail "not one whole stream")
    followers;
  ends app ~saying:good_end "exit 0"

(* The domain of the first request is held. It can have taken one more client by then, but
   not two. dune asks every domain for backtraces, and here only the program does. *)
let several_domains () =
  with_app ~through:[ "env"; "OCAMLRUNPARAM=" ] [ "domains=2" ] @@ fun app ->
  let port = port app in
  let ask_for_company () =
    let socket = connect_exn port in
    ask socket "/meet";
    socket
  in
  let first = ask_for_company () in
  says app "working";
  let all = first :: List.init 2 (fun _ -> ask_for_company ()) in
  List.iter
    (fun socket ->
      check_response "each domain works" (200, "together, with backtraces") (response socket);
      Unix.close socket)
    all

let background ?mode () =
  with_app ?mode [] @@ fun app ->
  let port = port app in
  check_response "at once" (200, "soon") (get port "/later");
  signal app Sys.sigterm;
  ends app ~saying:("sent the mail" :: good_end) "exit 0"

(* The handlers run in another domain than the server. The program ends the same way. *)
let with_an_owner () =
  waiting_request ~mode:"owner" ();
  background ~mode:"owner" ();
  too_slow ~mode:"owner" ()

(* A trace does not lose its end. *)
let last_spans () =
  with_app [ "spans=print" ] @@ fun app ->
  let port = port app in
  check_response "it answers" (200, "ok") (get port "/");
  signal app Sys.sigterm;
  ends app ~saying:("span GET /" :: good_end) "exit 0"

(* The time for them does not come out of that for the cleanup. *)
let spans_that_nobody_takes () =
  with_app [ "spans=hang"; "grace=0.1"; "cleanup=0.5" ] @@ fun app ->
  let port = port app in
  check_response "it answers" (200, "ok") (get port "/");
  signal app Sys.sigterm;
  ends app ~saying:good_end "exit 0";
  await_log app "1 spans of traces were lost in all"

(* The program writes them to its standard output, and more of them than a pipe takes. *)
let spans_that_nobody_reads () =
  with_app ~mode:"show-spans" [] @@ fun app ->
  let port = port app in
  check_response "it makes them" (200, "ok") (get port "/spans");
  (match Unix.select [ app.output ] [] [] patience with
   | [], _, _ -> Alcotest.failf "no span is written. Its log: %s" (log app)
   | _ :: _, _, _ -> ());
  for _ = 1 to 5 do check_response "it still answers" (200, "ok") (get port "/") done

let notice () =
  with_app [ "notice=60" ] @@ fun app ->
  let port = port app in
  let ready () = get port "/ready" in
  check_response "ready" (200, {|{"status":"ready"}|}) (ready ());
  let old = connect_exn port in
  ask old "/";
  check_response "before" (200, "ok") (response old);
  signal app Sys.sigterm;
  let not_ready =
    eventually "not ready" (fun () ->
      let r = ready () in
      if r.status = 200 then None else Some r)
  in
  check_response "not ready" ~closes:true
    (503, {|{"status":"not_ready","reason":"stopping"}|})
    not_ready;
  check_response "but alive" ~closes:true (200, {|{"status":"alive"}|}) (get port "/live");
  check_response "new clients are served" ~closes:true (200, "ok") (get port "/");
  ask old "/";
  check_response "the last response of a connection" ~closes:true (200, "ok") (response old);
  Alcotest.(check string) "says so" "" (everything old);
  interrupt app;
  ends app "exit 130"

let after_the_notice () =
  with_app [ "notice=0.3" ] @@ fun app ->
  let port = port app in
  signal app Sys.sigterm;
  await_refusal port;
  ends app ~saying:good_end "exit 0"

let in_a_hurry () =
  with_app [ "grace=60" ] @@ fun app ->
  let port, socket = stopped_at_work app "/endless" in
  await_refusal port;
  interrupt app;
  ends app "exit 130";
  Unix.close socket

(* An idle server needs nothing of its 60 seconds, and [cleanup] begins when it
   has stopped. *)
let hanging mode () =
  with_app ~mode [ "grace=60"; "cleanup=0.5" ] @@ fun app ->
  ignore (port app : int);
  signal app Sys.sigterm;
  ends app ~saying:[ "stopped"; "hanging" ] "SIGALRM"

(* The server cannot even begin to stop. *)
let hanging_handler () =
  with_app [ "grace=0.2"; "cleanup=0.2" ] @@ fun app ->
  let socket = connect_exn (port app) in
  ask socket "/hang";
  says app "hanging";
  signal app Sys.sigterm;
  ends app "SIGALRM";
  Unix.close socket

(* As the first process of a container, which Linux protects from signals. [stop ()] sends
   SIGTERM to that one. *)
let in_a_container ?mode arguments fn =
  if Sys.getenv_opt "KIRIN_TEST_NAMESPACES" = None then Alcotest.skip ();
  let through = [ "unshare"; "--user"; "--pid"; "--fork"; "--kill-child" ] in
  with_app ~through ?mode arguments @@ fun app ->
  let stop () =
    let children = Printf.sprintf "/proc/%d/task/%d/children" app.pid app.pid in
    let first_process =
      Scanf.sscanf (In_channel.with_open_bin children In_channel.input_all) "%d" Fun.id
    in
    Unix.kill first_process Sys.sigterm
  in
  fn app ~stop

let hanging_in_a_container () =
  in_a_container ~mode:"hang" [ "cleanup=0.5" ] @@ fun app ~stop ->
  ignore (port app : int);
  stop ();
  ends app ~saying:[ "stopped"; "hanging" ] "exit 142"

(* The server goes on without a thread that waits for a disk, but the switch of the program
   does not. *)
let ends_without_its_thread app ~stop how =
  let socket = connect_exn (port app) in
  ask socket "/hang-in-a-thread";
  says app "hanging";
  stop ();
  ends app ~saying:[ "stopped" ] how;
  Unix.close socket

let little_time = [ "grace=0.1"; "cleanup=0.5" ]

let hanging_thread () =
  with_app little_time @@ fun app ->
  ends_without_its_thread app ~stop:(fun () -> signal app Sys.sigterm) "SIGALRM"

let hanging_thread_in_a_container () =
  in_a_container little_time @@ fun app ~stop -> ends_without_its_thread app ~stop "exit 142"

let two_servers () =
  with_app ~mode:"two" [] @@ fun app ->
  let first = port app in
  let ports = [ first; port app ] in
  List.iter (fun port -> check_response "it answers" (200, "ok") (get port "/")) ports;
  signal app Sys.sigterm;
  ends app ~saying:[ "stopped"; "stopped" ] "exit 0"

(* The program has as much time as the one that needs the most. *)
let hurried_and_patient () =
  with_app ~mode:"hurried-and-patient" [ "cleanup=0.1" ] @@ fun app ->
  ignore (port app : int);
  let _, socket = stopped_at_work app "/slower" in
  check_response "the whole response" ~closes:true (200, "done") (response socket);
  ends app ~saying:[ "stopped"; "stopped" ] "exit 0"

(* A run goes on to its end, alone in a domain or next to a server that has stopped. *)
let schedule () =
  List.iter
    (fun mode ->
      with_app ~mode [] @@ fun app ->
      says app "working";
      signal app Sys.sigterm;
      ends app ~saying:[ "worked"; "stopped" ] "exit 0")
    [ "schedule"; "server-and-schedule" ]

let endless_schedule () =
  with_app ~mode:"endless-schedule" [ "grace=0.2" ] @@ fun app ->
  says app "working";
  signal app Sys.sigterm;
  ends app ~saying:[ "stopped" ] "exit 0";
  await_log app "Cancelling what did not end within 0.2s: the work"

(* No server is there, so the signal does what it does to every program. *)
let no_server () =
  let other = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close other) @@ fun () ->
  Unix.bind other (ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen other 1;
  let taken =
    match Unix.getsockname other with ADDR_INET (_, port) -> port | ADDR_UNIX _ -> 0
  in
  with_app ~mode:"wait" [ Printf.sprintf "port=%d" taken ] @@ fun app ->
  says app "waiting";
  (* It has tried 100 times. The threads that write the log are gone with each try. *)
  let threads = Printf.sprintf "/proc/%d/task" app.pid in
  if Sys.file_exists threads then
    eventually "few threads" (fun () ->
      if Array.length (Sys.readdir threads) < 20 then Some () else None);
  signal app Sys.sigterm;
  ends app "SIGTERM"

(* -- several processes --------------------------------------------------- *)

let free_port () =
  let socket = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  Unix.bind socket (ADDR_INET (Unix.inet_addr_loopback, 0));
  let port =
    match Unix.getsockname socket with
    | ADDR_INET (_, port) -> port
    | ADDR_UNIX _ -> Alcotest.fail "not a port"
  in
  Unix.close socket;
  port

let is_alive pid =
  match Unix.kill pid 0 with
  | () -> true
  | exception Unix.Unix_error (ESRCH, _, _) -> false

let on_a_shared_port port = [ "reuse_port=true"; Printf.sprintf "port=%d" port ]

let cluster ?log_to () =
  let free = free_port () in
  with_app ?log_to ~mode:"cluster" (on_a_shared_port free) @@ fun app ->
  let a_worker_is_up () = Alcotest.(check int) "a worker" free (port app) in
  a_worker_is_up ();
  a_worker_is_up ();
  let worker = int_of_string (T.body (get free "/pid")) in
  Alcotest.(check bool) "not the master" false (worker = app.pid);
  Unix.kill worker Sys.sigkill;
  a_worker_is_up ();
  Alcotest.(check bool) "another one" false (int_of_string (T.body (get free "/pid")) = worker);
  signal app Sys.sigterm;
  ends app ~saying:[ "all workers have ended" ] "exit 0";
  match connect free with
  | Error ECONNREFUSED -> ()
  | Error error -> Alcotest.failf "not refused: %s" (Unix.error_message error)
  | Ok _ -> Alcotest.fail "somebody is still there"

(* Until not a single byte has room. *)
let fill pipe =
  Unix.set_nonblock pipe;
  let rec fill_by size =
    match Unix.single_write_substring pipe (String.make size '.') 0 size with
    | (_ : int) -> fill_by size
    | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) -> if size > 1 then fill_by 1
  in
  fill_by 4096;
  Unix.clear_nonblock pipe

(* Its workers start, are replaced and stop all the same. *)
let a_log_that_nobody_reads () =
  let reader, writer = Unix.pipe ~cloexec:true () in
  Fun.protect ~finally:(fun () -> List.iter Unix.close [ reader; writer ]) (fun () ->
    fill writer;
    cluster ~log_to:writer ())

(* Each worker has numbers of its own, and a port where they are. *)
let the_numbers_of_each_worker () =
  let free = free_port () in
  with_app ~mode:"cluster-with-metrics" (on_a_shared_port free) @@ fun app ->
  let said = List.init 4 (fun _ -> line app) in
  let ports = List.filter_map (fun line -> Scanf.sscanf_opt line "metrics %d%!" Fun.id) said in
  Alcotest.(check int) "two ports" 2 (List.length (List.sort_uniq compare ports));
  let count = 20 in
  for _ = 1 to count do check_response "it answers" (200, "ok") (get free "/") done;
  let requests_of port =
    let count line =
      Scanf.sscanf_opt line "http_server_request_duration_seconds_count{%_[^}]} %d%!" Fun.id
    in
    String.split_on_char '\n' (T.body (get port "/"))
    |> List.filter_map count
    |> List.fold_left ( + ) 0
  in
  (* A request is counted when its response is out, which the client may see before. *)
  eventually "all requests are counted, each of them once" (fun () ->
    let counted = List.fold_left (fun sum port -> sum + requests_of port) 0 ports in
    if counted = count then Some () else None)

let stubborn_workers () =
  let check name arguments stop =
    with_app ~mode:"stubborn" arguments @@ fun app ->
    let worker () = Scanf.sscanf (line app) "worker %d" Fun.id in
    let first = worker () in
    let workers = [ first; worker () ] in
    stop app;
    ends app ~saying:[ "all workers have ended" ] "exit 0";
    Alcotest.(check (list bool)) name [ false; false ] (List.map is_alive workers)
  in
  check "killed in the end" [ "grace=0.3" ] (fun app -> signal app Sys.sigterm);
  check "killed at once" [ "grace=60" ] (fun app ->
    signal app Sys.sigint;
    await_log app "Stopping 2 workers";
    signal app Sys.sigint)

let () =
  let case name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "Lifecycle"
    [
      ( "starting",
        [
          case "the address in the log" announcement;
          case "ports" ports;
          case "a shared port" shared_port;
          case "hosts" hosts;
          case "several domains" several_domains;
        ] );
      ( "stopping",
        [
          case "idle" idle;
          case "a running request" running_request;
          case "a request that waits" (fun () -> waiting_request ());
          case "a request that is too slow" (fun () -> too_slow ());
          case "a request that cannot be cancelled" stuck;
          case "event streams in several domains" streams;
          case "background work" (fun () -> background ());
          case "with an owner" with_an_owner;
          case "the last spans" last_spans;
          case "spans that nobody takes" spans_that_nobody_takes;
          case "spans that nobody reads" spans_that_nobody_reads;
          case "notice" notice;
          case "after the notice" after_the_notice;
          case "in a hurry" in_a_hurry;
          case "a cleanup that hangs" (hanging "hang");
          case "a switch that hangs" (hanging "hang-at-close");
          case "a handler that hangs" hanging_handler;
          case "a cleanup that hangs in a container" hanging_in_a_container;
          case "a thread that hangs" hanging_thread;
          case "a thread that hangs in a container" hanging_thread_in_a_container;
          case "two servers" two_servers;
          case "a hurried server and a patient one" hurried_and_patient;
          case "a schedule" schedule;
          case "a run that does not end" endless_schedule;
          case "a server that could not begin" no_server;
        ] );
      ( "cluster",
        [
          case "workers" (fun () -> cluster ());
          case "a log that nobody reads" a_log_that_nobody_reads;
          case "the numbers of each worker" the_numbers_of_each_worker;
          case "stubborn workers" stubborn_workers;
        ] );
    ]
