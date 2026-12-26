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
  let send_over_a_new_one () =
    let* connection =
      match
        Timers.within timers limits.connect (fun _ -> connect connections secure message.url)
      with
      | Ok result -> result
      | Error `Timeout -> Error (Error.Timed_out Connect)
    in
    match send_over connection with
    | Exchange.Answered result, _ -> Ok result
    | Failed reason, _ -> Error reason
    | Unanswered, _ -> Error Connection_lost
  in
  match Connections.take connections message.url with
  | None -> send_over_a_new_one ()
  | Some connection -> (
    match send_over connection with
    | Exchange.Answered result, _ -> Ok result
    | Failed reason, _ -> Error reason
    | Unanswered, has_left ->
      if has_left && not (Message.is_idempotent message) then Error Connection_lost
      else send_over_a_new_one ())
