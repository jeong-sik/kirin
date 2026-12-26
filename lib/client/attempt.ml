module Flow = Kirin_tls.Flow
module Timers = Kirin_http.Timers

let ( let* ) = Result.bind

(* The connection belongs to the caller when [fn] is [Ok]. *)
let or_abandon socket fn =
  match fn () with
  | Ok result -> Ok result
  | Error reason ->
    Connections.abandon socket;
    Error reason
  | exception exn ->
    let backtrace = Printexc.get_raw_backtrace () in
    Connections.abandon socket;
    Printexc.raise_with_backtrace exn backtrace

let connect connections secure (url : Url.t) =
  let* socket = Connections.connect connections url in
  or_abandon socket @@ fun () ->
  let transport = Connections.transport socket in
  match url.scheme with
  | `Http ->
    let was_cut () = Transport.was_cut transport in
    Ok (Connections.connection socket url (Transport.flow transport) ~was_cut)
  | `Https ->
    let* tls = Secure.start secure url.host transport in
    let was_cut () = Flow.ending tls <> Some `Goodbye in
    Ok (Connections.connection socket url (Flow.flow tls) ~was_cut)

let run connections secure (message : Message.t) ~timers ~(limits : Limits.t) ~sent use =
  (* The outcome, and whether something of the request has left. *)
  let send_over (connection : Connections.connection) =
    let transport = Connections.transport connection.socket in
    let before = Transport.written transport in
    let give_back fate =
      let has_left = Transport.written transport > before in
      if has_left then sent := true;
      Connections.give_back connections connection fate;
      has_left
    in
    match Exchange.run connection message ~timers ~limits use with
    | outcome, fate -> outcome, give_back fate
    | exception exn ->
      let backtrace = Printexc.get_raw_backtrace () in
      ignore (give_back Cut : bool);
      Printexc.raise_with_backtrace exn backtrace
  in
  (* [`New] or [`Used] says whether the connection has had a request before. *)
  let a_new_one () =
    Result.map (fun connection -> connection, `New) (connect connections secure message.url)
  in
  let an_idle_or_a_new_one () =
    match Connections.take connections message.url with
    | Some connection -> Ok (connection, `Used)
    | None -> a_new_one ()
  in
  let rec send get_connection =
    let* connection, age =
      match Timers.within timers limits.connect (fun _ -> get_connection ()) with
      | Ok result -> result
      | Error `Timeout -> Error (Error.Timed_out Connect)
    in
    match send_over connection, age with
    | (Exchange.Answered result, _), _ -> Ok result
    | (Failed reason, _), _ -> Error reason
    | (Unanswered, has_left), `Used when (not has_left) || Message.is_idempotent message ->
      send a_new_one
    | (Unanswered, _), (`Used | `New) -> Error Connection_lost
  in
  send an_idle_or_a_new_one
