(* The program that test_lifecycle.ml starts and stops.

   usage: app.exe MODE [NAME=VALUE ...], where the names are those of
   Kirin.Server.config. It says on standard output what it does, one line for
   each thing. *)

let say fmt = Printf.printf (fmt ^^ "\n%!")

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
    | _ -> failwith ("what is " ^ argument)
  in
  Array.to_list Sys.argv |> List.tl |> List.tl
  |> List.fold_left set { Kirin.default_config with port = 0 }

let on_ready = function
  | `Tcp (_, port) -> say "port %d" port
  | `Unix path -> say "path %s" path

let sleep = Kirin.Time_compat.sleep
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
         Kirin.get "/endless" (fun _ ->
           say "working";
           Fun.protect Eio.Fiber.await_cancel ~finally:(fun () -> say "cancelled"));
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
       ])

let run ~after () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  Eio.Switch.on_release sw (fun () -> say "closed the database");
  Kirin.run ~config ~on_ready ~sw ~env routes;
  say "stopped";
  after ()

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
  | "run" -> run ~after:ignore ()
  (* What comes after the server never ends, not even when it is cancelled. *)
  | "hang" -> run ~after:(fun () -> say "hanging"; while true do Unix.sleepf 1. done) ()
  | "cluster" ->
    Kirin.Cluster.start ~workers:2 (fun () -> Kirin.start ~config ~on_ready routes);
    say "all workers have ended"
  | "stubborn" ->
    Kirin.Cluster.start ~workers:2 ~grace:config.grace stubborn_worker;
    say "all workers have ended"
  | mode -> failwith ("what is " ^ mode)
