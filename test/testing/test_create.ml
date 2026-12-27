(* The same network in the event loop of the operating system. *)

module T = Kirin_testing
module Client = Kirin_client

let home = "http://localhost"

let with_text text fn =
  let path = Filename.temp_file "kirin" ".txt" in
  Fun.protect ~finally:(fun () -> Sys.remove path) @@ fun () ->
  Out_channel.with_open_bin path (fun file -> Out_channel.output_string file text);
  fn path

(* The servers do not keep the switch of the test from ending. *)
let files_and_time () =
  with_text "from a file" @@ fun path ->
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let t = T.create ~sw ~env () in
  T.serve t home (fun _ -> Kirin.text (Eio.Path.load Eio.Path.(Eio.Stdenv.fs env / path)));
  T.serve t "https://shop.example" (fun _ -> Kirin.text "with TLS");
  let get url = (T.ok (Client.get (T.client t) url)).body in
  Alcotest.(check string) "a file" "from a file" (get home);
  Alcotest.(check string) "https" "with TLS" (get "https://shop.example");
  Alcotest.(check (float 60.)) "the real time" (Unix.gettimeofday ()) (T.now t);
  let before = Unix.gettimeofday () in
  T.sleep t 0.05;
  Alcotest.(check bool) "sleep takes time" true (Unix.gettimeofday () -. before >= 0.049);
  let is_done = ref false in
  Eio.Fiber.fork ~sw (fun () ->
    Eio.Time.sleep (Eio.Stdenv.clock env) 0.05;
    is_done := true);
  T.wait_until t (fun () -> !is_done);
  (match T.wait_until t ~within:0.05 (fun () -> false) with
   | () -> Alcotest.fail "this never comes"
   | exception Failure _ -> ());
  T.stop t home;
  match Client.get (T.client t) home with
  | Error { reason = Cannot_connect _; _ } -> ()
  | Error error -> Alcotest.fail (Client.Error.to_string error)
  | Ok _ -> Alcotest.fail "the server has stopped"

let tests = [ "files, and the real time", `Quick, files_and_time ]
