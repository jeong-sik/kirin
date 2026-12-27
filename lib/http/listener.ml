type event =
  | Opened
  | Closed
  | Full of int
  | Cannot_accept of exn
  | Not_opened of exn
  | Not_secured of Eio.Net.Sockaddr.stream * Secure.failure
  | Failed of exn * Printexc.raw_backtrace

let pause = 1.

let pp_event ppf = function
  | Opened -> Format.pp_print_string ppf "a connection was accepted"
  | Closed -> Format.pp_print_string ppf "a connection is closed"
  | Full n -> Format.fprintf ppf "%d connections are open, new ones have to wait" n
  | Cannot_accept exn ->
    Format.fprintf ppf "cannot accept a connection, trying again in %gs: %s" pause
      (Printexc.to_string exn)
  | Not_opened exn ->
    Format.fprintf ppf "a connection failed before it was accepted: %s" (Printexc.to_string exn)
  | Not_secured (peer, failure) ->
    Format.fprintf ppf "no TLS with %a: %a" Eio.Net.Sockaddr.pp peer Secure.pp_failure failure
  | Failed (exn, _) -> Format.fprintf ppf "a connection failed: %s" (Printexc.to_string exn)

type slots = {
  count : int;
  free : Eio.Semaphore.t;  (* each domain keeps one for its next connection *)
  is_full : bool Atomic.t;  (* and [Full] was reported *)
  open_connections : int Atomic.t;
}

let slots count =
  {
    count;
    free = Eio.Semaphore.make count;
    is_full = Atomic.make false;
    open_connections = Atomic.make 0;
  }

let open_connections slots = Atomic.get slots.open_connections

let take_slot slots ~on_event =
  let is_full = Eio.Semaphore.get_value slots.free = 0 in
  let was_full = Atomic.exchange slots.is_full is_full in
  if is_full && not was_full then on_event (Full slots.count);
  Eio.Semaphore.acquire slots.free

let unix_error : exn -> Unix.error option = function
  (* On macOS, Eio lets those of bind(2) and listen(2) through as they are. *)
  | Unix.Unix_error (error, _, _) -> Some error
  | Eio.Io
      ( ( Eio.Exn.X cause
        | Eio.Net.E (Connection_reset cause)
        | Eio.Fs.E (Permission_denied cause) ),
        _ ) -> (
      match cause with Eio_unix.Unix_error (error, _, _) -> Some error | _ -> None)
  | _ -> None

(* The numbers of ENONET and EPROTO on Linux, which [Unix.error] does not name. *)
let linux_enonet = 64
let linux_eproto = 71

type reason =
  | This_connection  (* it failed before it was accepted *)
  | No_resources
  | This_socket

(* Linux reports errors of the network of a new connection here, and accept(2)
   asks to go on after them. EPERM is a rule of the firewall. *)
let reason exn =
  match unix_error exn with
  | Some
      ( ECONNABORTED | ECONNRESET | EPERM | ENETDOWN | ENOPROTOOPT | EHOSTDOWN | EHOSTUNREACH
      | EOPNOTSUPP | ENETUNREACH ) ->
    This_connection
  | Some (EUNKNOWNERR n) when n = linux_enonet || n = linux_eproto -> This_connection
  | Some (EMFILE | ENFILE | ENOBUFS | ENOMEM) -> No_resources
  | Some _ | None -> This_socket

let with_descriptor flow fn =
  match Eio_unix.Resource.fd_opt flow with
  | Some fd -> Eio_unix.Fd.use fd fn ~if_closed:ignore
  | None -> ()

(* A response goes out in as many writes as it has parts. Without this the
   operating system would hold back a small one until the client has
   acknowledged the one before, which takes a client up to 40 ms. *)
let send_at_once peer flow =
  match (peer : Eio.Net.Sockaddr.stream) with
  | `Unix _ -> ()
  | `Tcp _ ->
    with_descriptor flow (fun fd ->
      (* The client may have gone already. *)
      try Unix.setsockopt fd TCP_NODELAY true with Unix.Unix_error _ -> ())

(* Lets the operating system end the connection with a reset when it is
   closed. *)
let reset flow () =
  with_descriptor flow (fun fd ->
    try Unix.setsockopt_optint fd SO_LINGER (Some 0) with Unix.Unix_error _ -> ())

let serve shared flow peer =
  Fun.protect
    ~finally:(fun () -> Eio.Resource.close flow)
    (fun () ->
      send_at_once peer flow;
      Connection.serve shared ~peer ~reset:(reset flow) flow)

let run ~stop ~slots ~on_event ~mono_clock share socket =
  Eio.Switch.run ~name:"listener" @@ fun sw ->
  let shared = share sw in
  let give_back () = Eio.Semaphore.release slots.free in
  let serve_and_count flow peer =
    Atomic.incr slots.open_connections;
    on_event Opened;
    Fun.protect
      (fun () ->
        match serve shared flow peer with
        | Ok () -> ()
        | Error failure -> on_event (Not_secured (peer, failure)))
      ~finally:(fun () ->
        Atomic.decr slots.open_connections;
        give_back ();
        on_event Closed)
  in
  let rec accept () =
    take_slot slots ~on_event;
    (match Eio.Net.accept ~sw socket with
     | flow, peer ->
       Eio.Fiber.fork ~sw (fun () ->
         match serve_and_count flow peer with
         | () -> ()
         | exception exn when not (Eio.Fiber.is_cancelled ()) ->
           on_event (Failed (exn, Printexc.get_raw_backtrace ())))
     | exception exn ->
       give_back ();
       (match reason exn with
        | This_connection -> on_event (Not_opened exn)
        | No_resources ->
          on_event (Cannot_accept exn);
          Eio.Time.Mono.sleep mono_clock pause
        (* Somebody has closed it, because the server stops. *)
        | This_socket when Eio.Promise.is_resolved stop -> Eio.Fiber.await_cancel ()
        | This_socket -> raise exn));
    accept ()
  in
  Eio.Fiber.first accept (fun () -> Eio.Promise.await stop);
  Connection.finish shared
