(* A guest book, and the work next to it that would keep a visitor waiting: again and
   again, after a response, on another core, and in another program.

   dune exec examples/background_work/main.exe
   curl -X POST localhost:8000/visits/Ann
   curl localhost:8000/
   curl localhost:8000/primes/2000000
   curl localhost:8000/system *)

(* What the requests and the schedule share. They run on one core, in turns. *)
let visits = ref []
let report = ref "No report yet"

(* {1 Again and again} *)

let write_report () =
  report := Printf.sprintf "%d visits: %s" (List.length !visits) (String.concat ", " !visits);
  Ok ()

let forget_visits () = visits := []; Ok ()

let schedule =
  Kirin.Schedule.
    [
      every 10. ~name:"write the report" ~time_limit:5. write_report;
      daily ~at:(0, 0) ~utc_offset:9. ~name:"forget the visits" ~time_limit:5. forget_visits;
    ]

(* {1 After a response} *)

let visit ~clock req =
  let name = Kirin.param "name" req in
  Kirin.Request.background req (fun () ->
    (* As if this wrote a mail, too. *)
    Eio.Time.Mono.sleep clock 1.;
    visits := name :: !visits);
  Kirin.text ~status:`Accepted "Thank you"

(* {1 On another core} *)

let with_permit semaphore fn =
  Eio.Semaphore.acquire semaphore;
  Fun.protect fn ~finally:(fun () -> Eio.Semaphore.release semaphore)

let computations = Eio.Semaphore.make 2

let on_another_core ~env compute =
  with_permit computations (fun () ->
    Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) compute)

let is_prime n =
  let rec has_no_divisor_from d = d * d > n || (n mod d <> 0 && has_no_divisor_from (d + 1)) in
  n > 1 && has_no_divisor_from 2

let count_primes limit =
  let count = ref 0 in
  for n = 2 to limit do
    if is_prime n then incr count;
    (* Here it ends when the visitor has left. *)
    if n mod 1000 = 0 then Eio.Fiber.yield ()
  done;
  !count

let largest_limit = 10_000_000

let primes ~env req =
  match int_of_string_opt (Kirin.param "limit" req) with
  | Some limit when limit <= largest_limit ->
    let count = on_another_core ~env (fun () -> count_primes limit) in
    Kirin.text (Printf.sprintf "%d primes up to %d" count limit)
  | Some _ | None ->
    Kirin.problem `Bad_request ~detail:(Printf.sprintf "A number up to %d, please" largest_limit)

(* {1 In another program} *)

let programs = Eio.Semaphore.make 2

let output_of ~env ~max_size command =
  with_permit programs (fun () ->
    Eio.Switch.run @@ fun sw ->
    let manager = Eio.Stdenv.process_mgr env in
    let output, its_output = Eio.Process.pipe ~sw manager in
    let program =
      Eio.Process.spawn ~sw manager command
        ~stdin:(Eio.Flow.string_source "")
        ~stdout:its_output
        ~env:[| "PATH=/usr/bin:/bin" |]
    in
    Eio.Flow.close its_output;
    let text = Eio.Buf_read.parse_exn Eio.Buf_read.take_all output ~max_size in
    Eio.Process.await_exn program;
    text)

let system ~env _ = Kirin.text (output_of ~env ~max_size:10_000 [ "uname"; "-a" ])

(* {1 All of it} *)

let routes ~env =
  Kirin.router
    [
      Kirin.get "/" (fun _ -> Kirin.text !report);
      Kirin.post "/visits/:name" (visit ~clock:(Eio.Stdenv.mono_clock env));
      Kirin.get "/primes/:limit" (primes ~env);
      Kirin.get "/system" (system ~env);
    ]

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  Eio.Fiber.both
    (fun () -> Kirin.run ~sw ~env (routes ~env))
    (fun () -> Kirin.Schedule.run ~env schedule)
