module Input = Kirin_http.Input

type socket = {
  transport : Transport.t;
  orders : order Eio.Stream.t;  (* for the fiber that holds the connection *)
}

and order =
  | End of { goodbye : Network.flow option }
  | Look_after of stay

and connection = {
  socket : socket;
  url : Url.t;
  flow : Network.flow;
  input : Input.t;
  was_cut : unit -> bool;
}

(* The time between two requests. Whoever takes [stay] out of [idle] resolves [wake],
   and nobody else does. *)
and stay = {
  connection : connection;
  seconds : float;
  woken : wake Eio.Promise.t;
  wake : wake Eio.Promise.u;
  (* After [Use]: whether the connection was still open. *)
  is_open : bool Eio.Promise.t;
  set_is_open : bool Eio.Promise.u;
}

and wake =
  | Use
  | Give_way

(* [mutex] is for [idle]. Nobody waits while holding it. *)
type t = {
  network : Network.t;
  allow : Eio.Net.Ipaddr.v4v6 -> bool;
  clock : Eio.Time.Mono.ty Eio.Resource.t;
  openings : (unit -> unit) Eio.Stream.t;  (* to run in the domain of the client *)
  closing : unit Eio.Promise.t;
  mutex : Mutex.t;
  mutable idle : stay list;  (* the last one used first *)
}

let max_head_size = 64 * 1024
let longest_idle = 30.
let most_idle_for_one_origin = 8
let most_idle = 64

let closing t = t.closing
let transport socket = socket.transport

(* The change of [idle] is one step for the other domains. *)
let update_idle t fn =
  Mutex.protect t.mutex (fun () ->
    let result, idle = fn t.idle in
    t.idle <- idle;
    result)

let without stay idle = List.filter (fun other -> other != stay) idle

let connection socket url flow ~was_cut =
  { socket; url; flow; input = Input.create ~max_size:max_head_size flow; was_cut }

let order socket order = Eio.Stream.add socket.orders order
let abandon socket = order socket (End { goodbye = None })
let close connection = order connection.socket (End { goodbye = Some connection.flow })

(* {1 The fiber of a connection} *)

let seconds_for_a_goodbye = 1.

(* With TLS a server cannot tell a connection that was cut from one that is over,
   unless it is told (RFC 9112 §9.8). *)
let say_goodbye t flow =
  try
    Eio.Fiber.first
      (fun () -> Eio.Flow.shutdown flow `Send)
      (fun () -> Eio.Time.Mono.sleep t.clock seconds_for_a_goodbye)
  with Eio.Io _ -> ()

(* Returns when the server has closed the connection, or has sent something: nobody has
   asked for anything. *)
let await_end connection =
  match Eio.Flow.single_read connection.flow (Cstruct.create 1) with
  | _ | (exception (End_of_file | Eio.Io _)) -> ()

let has_ended connection =
  Option.is_some
    (Transport.without_waiting connection.socket.transport (fun () -> await_end connection))

type end_of_stay =
  | Woken of wake
  | Ended  (* {!await_end} has returned *)
  | Too_long

let await_end_of_stay t stay =
  (* Two of them can happen at the same time. *)
  let combine a b =
    match a, b with
    | Ended, _ | _, Ended -> Ended
    | (Woken _ as woken), _ | _, (Woken _ as woken) -> woken
    | Too_long, Too_long -> Too_long
  in
  match
    Eio.Fiber.any ~combine
      [
        (fun () -> Woken (Eio.Promise.await stay.woken));
        (fun () ->
          await_end stay.connection;
          Ended);
        (fun () ->
          Eio.Time.Mono.sleep t.clock stay.seconds;
          Too_long);
      ]
  with
  (* Somebody may have wanted the connection at once. Then the read above was cancelled
     before it began, and nobody has looked until now. *)
  | Woken Use when has_ended stay.connection -> Ended
  | (Woken (Use | Give_way) | Ended | Too_long) as ending -> ending

(* [true] when the connection was taken for another request. *)
let look_after t stay =
  let over () =
    update_idle t (fun idle -> (), without stay idle);
    ignore (Eio.Promise.try_resolve stay.set_is_open false)
  in
  match await_end_of_stay t stay with
  | Woken Use ->
    Eio.Promise.resolve stay.set_is_open true;
    true
  | Woken Give_way | Ended | Too_long ->
    over ();
    false
  | exception exn ->
    let backtrace = Printexc.get_raw_backtrace () in
    over ();
    Printexc.raise_with_backtrace exn backtrace

(* Returns when the connection has to be closed. A request that uses it gives it back,
   also when the client ends, so this waits for that. *)
let rec hold t socket =
  match Eio.Cancel.protect (fun () -> Eio.Stream.take socket.orders) with
  | End { goodbye } -> Option.iter (say_goodbye t) goodbye
  | Look_after stay ->
    if look_after t stay then hold t socket else say_goodbye t stay.connection.flow

(* {1 Opening} *)

type opening =
  | Opened of socket
  | Refused of Error.reason
  | Raised of exn * Printexc.raw_backtrace  (* by a function that the program gave *)

let open_connection t url (over, set_over) =
  let finish result = ignore (Eio.Promise.try_resolve set_over result) in
  let offer flow =
    let socket = { transport = Transport.create flow; orders = Eio.Stream.create max_int } in
    if Eio.Promise.try_resolve set_over (Opened socket) then hold t socket
  in
  match Dial.connect t.network ~clock:t.clock ~allow:t.allow ~over url offer with
  | Ok () -> ()
  | Error reason -> finish (Refused reason)
  | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
  | exception exn -> finish (Raised (exn, Printexc.get_raw_backtrace ()))

let connect t url =
  let ((over, set_over) as opening) = Eio.Promise.create () in
  Eio.Stream.add t.openings (fun () -> open_connection t url opening);
  match Eio.Promise.await over with
  | Opened socket -> Ok socket
  | Refused reason -> Error reason
  | Raised (exn, backtrace) -> Printexc.raise_with_backtrace exn backtrace
  | exception exn ->
    let backtrace = Printexc.get_raw_backtrace () in
    (* This ends the attempts that are running, unless one of them has just succeeded.
       Nobody reads the reason. *)
    if not (Eio.Promise.try_resolve set_over (Refused Connection_lost)) then begin
      match Eio.Promise.peek over with
      | Some (Opened socket) -> abandon socket
      | Some (Refused _ | Raised _) | None -> ()
    end;
    Printexc.raise_with_backtrace exn backtrace

let create ~sw ~clock ~allow network =
  Eio.Switch.check sw;
  let closing, set_closing = Eio.Promise.create () in
  let t =
    {
      network;
      allow;
      clock = (clock :> Eio.Time.Mono.ty Eio.Resource.t);
      openings = Eio.Stream.create max_int;
      closing;
      mutex = Mutex.create ();
      idle = [];
    }
  in
  let rec open_connections () =
    let run = Eio.Stream.take t.openings in
    Eio.Fiber.fork_daemon ~sw (fun () ->
      run ();
      `Stop_daemon);
    open_connections ()
  in
  Eio.Fiber.fork_daemon ~sw open_connections;
  Eio.Fiber.fork_daemon ~sw (fun () ->
    Fun.protect Eio.Fiber.await_cancel ~finally:(Eio.Promise.resolve set_closing));
  t

(* {1 Idle connections} *)

let to_same_origin (a : stay) (b : stay) = Url.same_origin a.connection.url b.connection.url

let rec last = function
  | [] -> None
  | [ stay ] -> Some stay
  | _ :: rest -> last rest

(* [idle] was within the bounds until [stay] came. *)
let one_too_many stay idle =
  let same_origin = List.filter (to_same_origin stay) idle in
  if List.length same_origin > most_idle_for_one_origin then last same_origin
  else if List.length idle > most_idle then last idle
  else None

let keep t connection ~seconds =
  let woken, wake = Eio.Promise.create () in
  let is_open, set_is_open = Eio.Promise.create () in
  let stay = { connection; seconds; woken; wake; is_open; set_is_open } in
  let gives_way =
    update_idle t (fun idle ->
      let idle = stay :: idle in
      match one_too_many stay idle with
      | Some oldest -> Some oldest, without oldest idle
      | None -> None, idle)
  in
  order connection.socket (Look_after stay);
  Option.iter (fun oldest -> Eio.Promise.resolve oldest.wake Give_way) gives_way

let rec take t url =
  let taken =
    update_idle t (fun idle ->
      match List.find_opt (fun stay -> Url.same_origin stay.connection.url url) idle with
      | Some stay -> Some stay, without stay idle
      | None -> None, idle)
  in
  match taken with
  | None -> None
  | Some stay -> (
      Eio.Promise.resolve stay.wake Use;
      match Eio.Promise.await stay.is_open with
      | true -> Some stay.connection
      | false -> take t url
      | exception exn ->
        let backtrace = Printexc.get_raw_backtrace () in
        close stay.connection;
        Printexc.raise_with_backtrace exn backtrace)

type fate =
  | Keep of float
  | Close
  | Cut

let give_back t connection = function
  | Keep seconds -> keep t connection ~seconds
  | Close -> close connection
  | Cut -> abandon connection.socket
