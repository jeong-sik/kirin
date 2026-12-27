(* The program that test_lifecycle.ml starts and stops.

   usage: app.exe MODE [NAME=VALUE ...], where the names are those of
   Kirin.Server.config. It says on standard output what it does, one line for
   each thing. *)

let say fmt = Printf.printf (fmt ^^ "\n%!")

(* As in a program whose log shall say where something has failed. *)
let () = Printexc.record_backtrace true

let print_names = List.iter (fun (span : Kirin.Trace.span) -> say "span %s" span.name)

let config =
  let set (config : Kirin.Server.config) argument =
    match String.split_on_char '=' argument with
    | [ "host"; host ] -> { config with host }
    | [ "port"; port ] -> { config with port = int_of_string port }
    | [ "domains"; domains ] -> { config with domains = int_of_string domains }
    | [ "reuse_port"; reuse_port ] -> { config with reuse_port = bool_of_string reuse_port }
    | [ "notice"; notice ] -> { config with notice = float_of_string notice }
    | [ "grace"; grace ] -> { config with grace = float_of_string grace }
    | [ "cleanup"; cleanup ] -> { config with cleanup = float_of_string cleanup }
    | [ "spans"; "print" ] -> { config with tracer = Some (Kirin.Trace.create print_names) }
    | [ "spans"; "hang" ] ->
      { config with tracer = Some (Kirin.Trace.create (fun _ -> Eio.Fiber.await_cancel ())) }
    | _ -> failwith ("what is " ^ argument)
  in
  Array.to_list Sys.argv |> List.tl |> List.tl
  |> List.fold_left set { Kirin.default_config with port = 0 }

let on_ready = function
  | `Tcp (_, port) -> say "port %d" port
  | `Unix path -> say "path %s" path

let sleep = Kirin.Time_compat.sleep

(* It never ends, not even when it is cancelled, and nothing else happens in its domain. *)
let hang () = say "hanging"; while true do Unix.sleepf 1. done

let at_work = Atomic.make 0
let have_met = Atomic.make false

(* Holds its domain until another one does this as well, or for some seconds. *)
let meet _ =
  if Atomic.fetch_and_add at_work 1 > 0 then Atomic.set have_met true;
  say "working";
  let deadline = Unix.gettimeofday () +. 5. in
  while not (Atomic.get have_met) && Unix.gettimeofday () < deadline do Unix.sleepf 0.001 done;
  Atomic.decr at_work;
  Kirin.text
    (String.concat ", "
       [
         (if Atomic.get have_met then "together" else "alone");
         (if Printexc.backtrace_status () then "with backtraces" else "without backtraces");
       ])

let health = Kirin.Health.create []
let news : string Kirin.Hub.t = Kirin.Hub.create ()

let routes =
  Kirin.router
    (Kirin.Health.routes health
     @ [
         Kirin.get "/" (fun _ -> Kirin.text "ok");
         Kirin.get "/pid" (fun _ -> Kirin.text (string_of_int (Unix.getpid ())));
         (* A request that takes some time, and one that takes too much. *)
         Kirin.get "/slow" (fun _ -> say "working"; sleep 0.5; Kirin.text "done");
         Kirin.get "/slower" (fun _ -> say "working"; sleep 2.; Kirin.text "done");
         Kirin.get "/endless" (fun _ ->
           say "working";
           Fun.protect Eio.Fiber.await_cancel ~finally:(fun () -> say "cancelled"));
         Kirin.get "/hang" (fun _ -> hang ());
         (* Like a disk that does not answer. The domain goes on. *)
         Kirin.get "/hang-in-a-thread" (fun _ -> Eio_unix.run_in_systhread hang);
         Kirin.get "/meet" meet;
         (* Like a statement that a database has not answered yet. *)
         Kirin.get "/stuck" (fun _ ->
           say "working";
           Eio.Cancel.protect (fun () -> sleep 60.);
           Kirin.text "late");
         Kirin.get "/news" (fun req ->
           say "working";
           Kirin.Sse.follow news req
             ~snapshot:(fun () -> [ Kirin.Sse.data "hello" ])
             ~event:(fun text -> Some (Kirin.Sse.data text)));
         Kirin.get "/until-the-end" (fun req ->
           say "working";
           Eio.Promise.await (Kirin.Request.stopping req);
           Kirin.text "nothing new");
         Kirin.get "/later" (fun req ->
           Kirin.Request.background req (fun () -> sleep 0.5; say "sent the mail");
           Kirin.text "soon");
         (* More spans than are exported together. *)
         Kirin.get "/spans" (fun _ ->
           for _ = 1 to 600 do Kirin.Trace.span "work" ignore done;
           Kirin.text "ok");
       ])

let in_a_switch fn = Eio_main.run @@ fun env -> Eio.Switch.run @@ fun sw -> fn ~sw ~env

let run ?(close = fun () -> say "closed the database") ?(after = ignore) () =
  in_a_switch @@ fun ~sw ~env ->
  Eio.Switch.on_release sw close;
  Kirin.run ~config ~on_ready ~sw ~env routes;
  say "stopped";
  after ()

(* All handlers run in the first domain, and the server in another one. *)
let with_an_owner () =
  in_a_switch @@ fun ~sw ~env ->
  Eio.Switch.on_release sw (fun () -> say "closed the database");
  let owner = Kirin.Owner.here ~sw in
  Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) (fun () ->
    Eio.Switch.run (fun sw ->
      Kirin.run ~config ~on_ready ~sw ~env (Kirin.Owner.handler owner routes)));
  say "stopped"

(* The exporter of API.md. *)
let export ~env spans =
  let json = Kirin.Trace.otlp spans ~resource:[ ("service.name", `String "shop") ] in
  Eio.Flow.copy_string (Yojson.Safe.to_string json ^ "\n") (Eio.Stdenv.stdout env)

let show_spans () =
  in_a_switch @@ fun ~sw ~env ->
  let config = { config with tracer = Some (Kirin.Trace.create (export ~env)) } in
  Kirin.run ~config ~on_ready ~sw ~env routes

let two_servers () =
  in_a_switch @@ fun ~sw ~env ->
  let serve () = Kirin.run ~config ~on_ready ~sw ~env routes; say "stopped" in
  Eio.Fiber.both serve serve

(* The second server gives its requests a minute, the first one no time at all. *)
let hurried_and_patient () =
  in_a_switch @@ fun ~sw ~env ->
  let is_ready, set_ready = Eio.Promise.create () in
  let serve grace on_ready =
    Kirin.run ~config:{ config with grace } ~on_ready ~sw ~env routes;
    say "stopped"
  in
  Eio.Fiber.both
    (fun () -> serve 0. (fun address -> on_ready address; Eio.Promise.resolve set_ready ()))
    (fun () -> Eio.Promise.await is_ready; serve 60. on_ready)

(* Work that is done again and again. Its first run does [fn], and says so. *)
let schedule fn ~env =
  let is_first = ref true in
  let work () =
    if !is_first then begin
      is_first := false;
      say "working";
      fn ();
      say "worked"
    end;
    Ok ()
  in
  Kirin.Schedule.run ~grace:config.grace ~env
    [ Kirin.Schedule.every 0.01 ~name:"the work" ~time_limit:infinity work ]

let schedule_in_another_domain fn =
  in_a_switch (fun ~sw:_ ~env ->
    Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) (fun () -> schedule fn ~env));
  say "stopped"

let server_and_schedule fn =
  in_a_switch (fun ~sw ~env ->
    Eio.Fiber.both
      (fun () -> Kirin.run ~config ~on_ready:ignore ~sw ~env routes)
      (fun () -> schedule fn ~env));
  say "stopped"

(* The program tries again and again, because the other server may give the port up. *)
let wait_for_the_port () =
  in_a_switch @@ fun ~sw ~env ->
  for _ = 1 to 100 do
    match Kirin.run ~config ~on_ready ~sw ~env routes with
    | () -> failwith "the port was free"
    | exception Kirin.Server.Cannot_listen _ -> ()
  done;
  say "waiting";
  sleep 60.

(* The example of API.md for the metrics of several processes. *)
let metrics = Kirin.Metrics.create ()

let rec serve_metrics ~sw ~env port =
  let on_ready _ = say "metrics %d" port in
  match Kirin.run ~sw ~env ~port ~on_ready (Kirin.Metrics.handler metrics) with
  | () -> ()
  | exception Kirin.Server.Cannot_listen { error = System EADDRINUSE; _ } ->
    serve_metrics ~sw ~env (port + 1)

let worker_with_metrics () =
  in_a_switch @@ fun ~sw ~env ->
  let config = { config with metrics = Some metrics } in
  Eio.Fiber.both
    (fun () -> Kirin.run ~sw ~env ~config ~on_ready routes)
    (fun () -> serve_metrics ~sw ~env (config.port + 1))

(* Of two workers, one that goes on after SIGTERM. *)
let stubborn_worker () =
  Sys.set_signal Sys.sigterm Signal_ignore;
  say "worker %d" (Unix.getpid ());
  while true do Unix.sleepf 1. done

let () =
  (* The test can kill this process together with those that it starts. *)
  ignore (Unix.setsid () : int);
  match Sys.argv.(1) with
  | "start" -> Kirin.start ~config ~on_ready routes
  | "quiet" -> Kirin.start ~config routes
  | "run" -> run ()
  | "show-spans" -> show_spans ()
  | "hang" -> run ~after:hang ()
  | "hang-at-close" -> run ~close:hang ()
  | "two" -> two_servers ()
  | "owner" -> with_an_owner ()
  | "hurried-and-patient" -> hurried_and_patient ()
  | "schedule" -> schedule_in_another_domain (fun () -> Eio_unix.sleep 0.5)
  | "server-and-schedule" -> server_and_schedule (fun () -> Eio_unix.sleep 0.5)
  | "endless-schedule" -> server_and_schedule Eio.Fiber.await_cancel
  | "wait" -> wait_for_the_port ()
  | "cluster" ->
    Kirin.Cluster.start ~workers:2 (fun () -> Kirin.start ~config ~on_ready routes);
    say "all workers have ended"
  | "cluster-with-metrics" -> Kirin.Cluster.start ~workers:2 worker_with_metrics
  | "stubborn" ->
    Kirin.Cluster.start ~workers:2 ~grace:config.grace stubborn_worker;
    say "all workers have ended"
  | mode -> failwith ("what is " ^ mode)
