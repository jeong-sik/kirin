(* A server of Kirin whose clients do what a test says, on a clock that needs no
   time. *)

module C = Test_client
module T = Test_responses

type t = {
  connect : unit -> C.t;  (* one more client *)
  fail : exn -> unit;  (* what comes instead of the next client *)
  now : unit -> float;
  sleep : float -> unit;
  stop : unit -> unit;
}

(* [handler] gets the function to sleep with. The server stops when [fn] has
   returned. *)
let with_server ?config ?peer handler fn =
  Eio_mock.Backend.run_full @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let mono_clock = Eio.Stdenv.mono_clock env in
  let sleep = Eio.Time.Mono.sleep mono_clock in
  let now () = Int64.to_float (Mtime.to_uint64_ns (Eio.Time.Mono.now mono_clock)) /. 1e9 in
  let socket, arrive = C.socket ~sw ~mono_clock ?peer () in
  let net = Kirin_testing.create ~sw ~env () in
  let connect () =
    let client = C.create net in
    arrive (Client client);
    client
  in
  let stopped, set_stopped = Eio.Promise.create () in
  let stop () = if not (Eio.Promise.is_resolved stopped) then Eio.Promise.resolve set_stopped () in
  let result = ref None in
  Eio.Fiber.both
    (fun () -> Kirin.Server.serve ?config ~stop:stopped ~env ~socket (handler ~sleep))
    (fun () ->
      result := Some (fn { connect; fail = (fun exn -> arrive (Fails exn)); now; sleep; stop });
      stop ());
  Option.get !result

(* What one client gets who sends [wire] and waits for the end of the connection. *)
let exchange ?config ?peer handler wire =
  with_server ?config ?peer handler @@ fun { connect; _ } ->
  let client = connect () in
  C.send client wire;
  ignore (C.await_closed client : float);
  C.received client

let responses ?config ?peer handler wire = T.responses (exchange ?config ?peer handler wire)

(* What a metric has for these labels. *)
let measured ?(labels = []) metrics name =
  List.find_map
    (fun (family : Kirin.Metrics.family) ->
      if family.name = name then List.assoc_opt labels family.series else None)
    (Kirin.Metrics.read metrics)

let number ?labels metrics name =
  match measured ?labels metrics name with
  | Some (Number x) -> Some x
  | Some (Distribution _) -> failwith (name ^ " is a histogram")
  | None -> None

(* What [fn] says to the log, as values. *)
let entries_of ?(min_level = Kirin.Logger.Debug) fn =
  let entries = ref [] and lock = Mutex.create () in
  Kirin.Logger.configure ~min_level ();
  Kirin.Logger.redirect (fun entry ->
    Mutex.protect lock (fun () -> entries := entry :: !entries));
  Fun.protect fn ~finally:(fun () ->
    Kirin.Logger.configure ~min_level:Info ~output:stderr ());
  List.rev !entries

(* The lines that it writes meanwhile. *)
let lines_of ~format fn =
  let path = Filename.temp_file "kirin" ".log" in
  Fun.protect ~finally:(fun () -> Sys.remove path) @@ fun () ->
  Out_channel.with_open_bin path (fun output ->
    Kirin.Logger.configure ~format ~output ();
    Fun.protect fn ~finally:(fun () -> Kirin.Logger.configure ~output:stderr ()));
  In_channel.with_open_bin path In_channel.input_lines
