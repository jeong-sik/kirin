(** A disk in the network whose server is gone: to close a file can take as long there as to
    read it. *)

open Alcotest

type disk = Answers | Hangs | Fails

(* What happens to those who close the file at this path. *)
external from_now_on : disk -> string -> unit = "slow_close_from_now_on"

(* How many of them wait. *)
external waiting : unit -> int = "slow_close_waiting"

(* So many files are being closed at the same time, says with_or_without_eio.mli. *)
let places = 64

(* [f path] with a file that is larger than what a connection takes at once. If somebody waits
   for ever, the alarm ends the program. *)
let with_large_file f =
  Temp_files.with_files [ "a.bin", "" ] @@ fun dir ->
  let path = Filename.concat dir "a.bin" in
  Unix.truncate path 100_000_000;
  ignore (Unix.alarm 60 : int);
  Fun.protect ~finally:(fun () -> ignore (Unix.alarm 0 : int)) (fun () -> f path)

let while_it disk path f =
  from_now_on disk path;
  Fun.protect ~finally:(fun () -> from_now_on Answers path) f

let open_files () = Array.length (Sys.readdir "/dev/fd")
let rec wait_until f = if not (f ()) then begin Eio.Fiber.yield (); wait_until f end
let send_with send path = Stream_body.writer (Kirin.file path (Kirin.Request.make `GET "/")) send

(* What [send] raises when its client has left. *)
exception Has_left

let test_clients_that_leave () =
  with_large_file @@ fun path ->
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let before = open_files () in
  let begun = ref 0 and has_left, leave = Eio.Promise.create () in
  let send (_ : string) =
    incr begun;
    Eio.Promise.await has_left;
    raise Has_left
  in
  let more = 10 in
  let all = places + more in
  let downloads =
    List.init all (fun _ -> Eio.Fiber.fork_promise ~sw (fun () -> send_with send path))
  in
  let ended () = List.length (List.filter Eio.Promise.is_resolved downloads) in
  wait_until (fun () -> !begun = all);
  while_it Hangs path (fun () ->
    Eio.Promise.resolve leave ();
    (* This fiber would not run any more if one of them waited in the event loop. *)
    wait_until (fun () -> waiting () + ended () = all);
    check int "threads that wait for the disk" places (waiting ());
    check int "requests that do not" more (ended ()));
  let has_ended download =
    check_raises "a client that has left" Has_left (fun () -> Eio.Promise.await_exn download)
  in
  List.iter has_ended downloads;
  check int "all files are closed" before (open_files ());
  (* The threads are there for others again. *)
  for _ = 0 to places do
    check_raises "a later one" Has_left (fun () -> send_with (fun _ -> raise Has_left) path)
  done;
  check int "and all of these" before (open_files ())

(* Nothing is wrong with what was read before. *)
let test_disk_that_fails () =
  with_large_file @@ fun path ->
  Unix.truncate path 100_000;
  Eio_main.run @@ fun _ ->
  let sent = ref 0 in
  while_it Fails path (fun () ->
    send_with (fun block -> sent := !sent + String.length block) path);
  check int "all of it" 100_000 !sent

(* A server that stops cannot cancel this. It goes on without it. *)
let test_end_of_the_server () =
  with_large_file @@ fun path ->
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let stop, set_stop = Eio.Promise.create () and address, set_address = Eio.Promise.create () in
  let config = { Kirin.default_config with grace = 0.1 } in
  let server =
    Eio.Fiber.fork_promise ~sw (fun () ->
      Kirin.run ~config ~port:0 ~stop ~on_ready:(Eio.Promise.resolve set_address) ~sw ~env
        (Kirin.file path))
  in
  let client = Eio.Net.connect ~sw (Eio.Stdenv.net env) (Eio.Promise.await address) in
  Eio.Flow.copy_string "GET / HTTP/1.1\r\nHost: t\r\n\r\n" client;
  (* The response has begun, and this client takes no more of it. *)
  Eio.Flow.read_exact client (Cstruct.create 1);
  while_it Hangs path (fun () ->
    Eio.Promise.resolve set_stop ();
    Eio.Promise.await_exn server;
    check int "the file is still open" 1 (waiting ()))

let () =
  let case name test = test_case name `Quick test in
  run "A disk that hangs when a file is closed"
    [
      ( "downloads",
        [
          case "clients that leave" test_clients_that_leave;
          case "a disk that fails" test_disk_that_fails;
          case "the end of the server" test_end_of_the_server;
        ] );
    ]
