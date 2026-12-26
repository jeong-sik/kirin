type 'err error =
  | Timeout
  | Closed
  | Connect of 'err

(* An open connection. The fiber that opened it waits for [closing] and then
   closes it. Resolving [close] is the only way to ask for that. *)
type 'conn slot = {
  conn : 'conn;
  opened_at : float;
  mutable idle_since : float;
  mutable ending : bool;  (* its switch was cancelled: do not lend it again *)
  closing : unit Eio.Promise.t;
  close : unit Eio.Promise.u;
}

type ('conn, 'err) answer =
  | Lend of 'conn slot
  | Refuse of 'err error
  | Raise of exn * Printexc.raw_backtrace  (* [connect] raised this. *)

(* Waiting callers by ticket number, so that the smallest is the first. *)
module Tickets = Map.Make (Int)

(* [mutex] guards the mutable fields, those of the slots included. It is held
   for a few reads and writes at a time and never while a fiber waits or while
   code of the user runs, so a cancellation cannot leave it locked. A waiting
   caller leaves [waiters] and gets its answer under one lock: it is either in
   [waiters] or its promise is resolved. *)
type ('conn, 'err) t = {
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  connect : sw:Eio.Switch.t -> ('conn, 'err) result;
  check : 'conn -> bool;
  min_size : int;
  max_size : int;
  idle_timeout : float;
  max_age : float;
  acquire_timeout : float;
  mutex : Mutex.t;
  mutable closed : bool;
  mutable size : int;  (* idle, lent, opening, and those being closed *)
  mutable opening : int;
  mutable lent : int;
  mutable idle : 'conn slot list;  (* the last one used first *)
  mutable waiters : ('conn, 'err) answer Eio.Promise.u Tickets.t;
  next_ticket : int Atomic.t;
  mutable refill_at : float;  (* no opening for [min_size] before this time *)
  bell : Eio.Semaphore.t;  (* rung when there may be a connection to open *)
}

(* The pause before the pool tries again to open a connection for [min_size]. *)
let refill_pause = 1.0

let locked pool f = Mutex.protect pool.mutex f

let now pool = Eio.Time.now pool.clock

(* Wait until [promise] is resolved, but not longer than until [time]. *)
let await_until pool time promise =
  if time = infinity then ignore (Eio.Promise.await promise)
  else
    Eio.Fiber.first
      (fun () -> ignore (Eio.Promise.await promise))
      (fun () -> Eio.Time.sleep_until pool.clock time)

(* {1 State changes, all called with the mutex held} *)

let take_waiter pool =
  match Tickets.min_binding_opt pool.waiters with
  | None -> None
  | Some (ticket, waiter) ->
    pool.waiters <- Tickets.remove ticket pool.waiters;
    Some waiter

(* [slot] is free: lend it to the first waiter, or keep it for the next. *)
let offer pool slot ~now =
  if pool.closed || slot.ending then Eio.Promise.resolve slot.close ()
  else
    match take_waiter pool with
    | Some waiter ->
      pool.lent <- pool.lent + 1;
      Eio.Promise.resolve waiter (Lend slot)
    | None ->
      slot.idle_since <- now;
      pool.idle <- slot :: pool.idle

let close_idle pool slot =
  pool.idle <- List.filter (fun other -> other != slot) pool.idle;
  Eio.Promise.resolve slot.close ()

(* Close [slot] if it is idle and was idle for too long or is too old. *)
let retire_if_due pool slot ~now =
  let spare () = List.length pool.idle + pool.lent + pool.opening > pool.min_size in
  if
    List.memq slot pool.idle
    && (now >= slot.opened_at +. pool.max_age
        || (now >= slot.idle_since +. pool.idle_timeout && spare ()))
  then close_idle pool slot

(* When to look at [slot] again after [retire_if_due] left it open. A time that
   has passed then does not matter: the connection is lent, and [give_back]
   looks at its age, or it is needed for [min_size]. *)
let next_look pool slot ~now =
  let or_later time ~later = if time > now then time else later in
  let idle_since = if List.memq slot pool.idle then slot.idle_since else now in
  Float.min
    (or_later (slot.opened_at +. pool.max_age) ~later:infinity)
    (or_later (idle_since +. pool.idle_timeout) ~later:(now +. pool.idle_timeout))

let shut pool =
  pool.closed <- true;
  List.iter (fun slot -> Eio.Promise.resolve slot.close ()) pool.idle;
  pool.idle <- [];
  Tickets.iter (fun _ waiter -> Eio.Promise.resolve waiter (Refuse Closed)) pool.waiters;
  pool.waiters <- Tickets.empty

(* How many connections to open now. They count from here on. *)
let reserve_openings pool ~now =
  let for_waiters = Tickets.cardinal pool.waiters - pool.opening in
  let for_minimum = if now >= pool.refill_at then pool.min_size - pool.size else 0 in
  let count = max 0 (min (max for_waiters for_minimum) (pool.max_size - pool.size)) in
  pool.size <- pool.size + count;
  pool.opening <- pool.opening + count;
  count

(* {1 The fibers of the pool} *)

let opened pool conn =
  let closing, close = Eio.Promise.create () in
  let now = now pool in
  let slot = { conn; opened_at = now; idle_since = now; ending = false; closing; close } in
  locked pool (fun () ->
    pool.opening <- pool.opening - 1;
    offer pool slot ~now);
  slot

(* Tell the first waiter. Nobody waits when the connection was meant for
   [min_size], when the waiter gave up, or when the pool is closed. *)
let opening_failed pool answer ~reason =
  let now = now pool in
  let unheard =
    locked pool (fun () ->
      pool.opening <- pool.opening - 1;
      pool.refill_at <- now +. refill_pause;
      match take_waiter pool with
      | Some waiter -> Eio.Promise.resolve waiter answer; false
      | None -> not pool.closed)
  in
  if unheard then Logger.warn "Pool: cannot open a connection: %s" reason

(* Return when the connection has to be closed. *)
let rec stay pool slot =
  let now = now pool in
  let look_at =
    locked pool (fun () ->
      retire_if_due pool slot ~now;
      next_look pool slot ~now)
  in
  if not (Eio.Promise.is_resolved slot.closing) then
    match await_until pool look_at slot.closing with
    | () -> stay pool slot
    | exception Eio.Cancel.Cancelled _ ->
      (* The switch of the pool ends, or a fiber that [connect] started for this
         connection failed. A borrower may still use the connection. *)
      locked pool (fun () ->
        slot.ending <- true;
        if List.memq slot pool.idle then close_idle pool slot);
      Eio.Cancel.protect (fun () -> Eio.Promise.await slot.closing)

(* The life of one connection, for which [reserve_openings] made room. *)
let keep pool =
  let was_opened = ref false in
  (match
     Eio.Switch.run @@ fun sw ->
     match pool.connect ~sw with
     | Error err -> Some err
     | Ok conn ->
       was_opened := true;
       stay pool (opened pool conn);
       None
   with
   | None -> ()
   | Some err ->
     opening_failed pool (Refuse (Connect err)) ~reason:"connect returned an error"
   | exception exn ->
     let bt = Printexc.get_raw_backtrace () in
     if not !was_opened then begin
       if Eio.Fiber.is_cancelled () then locked pool (fun () -> shut pool);
       opening_failed pool (Raise (exn, bt)) ~reason:(Printexc.to_string exn)
     end
     else
       match exn with
       | Eio.Cancel.Cancelled _ -> ()
       | _ -> Logger.warn "Pool: a connection failed: %s" (Printexc.to_string exn));
  locked pool (fun () -> pool.size <- pool.size - 1);
  Eio.Semaphore.release pool.bell

let rec open_connections pool ~sw =
  let now = now pool in
  let count, look_at =
    locked pool (fun () ->
      let count = reserve_openings pool ~now in
      (count, if pool.size < pool.min_size then pool.refill_at else infinity))
  in
  for _ = 1 to count do
    Eio.Fiber.fork_daemon ~sw (fun () -> keep pool; `Stop_daemon)
  done;
  if look_at = infinity then Eio.Semaphore.acquire pool.bell
  else
    Eio.Fiber.first
      (fun () -> Eio.Semaphore.acquire pool.bell)
      (fun () -> Eio.Time.sleep_until pool.clock look_at);
  open_connections pool ~sw

(* {1 Interface} *)

let create ~sw ~clock ?(min_size = 0) ?(max_size = 10) ?(idle_timeout = 300.0)
    ?(max_age = infinity) ?(acquire_timeout = 30.0) ?(check = fun _ -> true) connect =
  if max_size < 1 then invalid_arg "Pool.create: max_size must be at least 1";
  if min_size < 0 || min_size > max_size then
    invalid_arg "Pool.create: min_size must be between 0 and max_size";
  if not (idle_timeout > 0.0 && max_age > 0.0) then
    invalid_arg "Pool.create: idle_timeout and max_age must be positive";
  if not (acquire_timeout >= 0.0) then
    invalid_arg "Pool.create: acquire_timeout must not be negative";
  Eio.Switch.check sw;
  let pool =
    {
      clock = (clock :> float Eio.Time.clock_ty Eio.Resource.t);
      connect; check; min_size; max_size; idle_timeout; max_age; acquire_timeout;
      mutex = Mutex.create ();
      closed = false; size = 0; opening = 0; lent = 0; idle = [];
      waiters = Tickets.empty; next_ticket = Atomic.make 0; refill_at = neg_infinity;
      bell = Eio.Semaphore.make 0;
    }
  in
  Eio.Fiber.fork_daemon ~sw (fun () ->
    Fun.protect
      ~finally:(fun () -> locked pool (fun () -> shut pool))
      (fun () -> open_connections pool ~sw));
  pool

type ('conn, 'err) reply =
  | Now of ('conn, 'err) answer
  | Idle of 'conn slot
  | Wait of ('conn, 'err) answer Eio.Promise.t

(* Take an idle connection if [or_idle], or get in line with [ticket]. *)
let ask pool ~ticket ~or_idle =
  locked pool (fun () ->
    if pool.closed then Now (Refuse Closed)
    else
      match pool.idle with
      | slot :: rest when or_idle ->
        pool.idle <- rest;
        pool.lent <- pool.lent + 1;
        Idle slot
      | [] | _ :: _ ->
        let answer, waiter = Eio.Promise.create () in
        pool.waiters <- Tickets.add ticket waiter pool.waiters;
        if pool.size < pool.max_size then Eio.Semaphore.release pool.bell;
        Wait answer)

let give_back pool slot =
  let now = now pool in
  locked pool (fun () ->
    pool.lent <- pool.lent - 1;
    if now >= slot.opened_at +. pool.max_age then Eio.Promise.resolve slot.close ()
    else offer pool slot ~now)

let discard pool slot =
  locked pool (fun () ->
    pool.lent <- pool.lent - 1;
    Eio.Promise.resolve slot.close ())

let await_answer pool ~deadline ~ticket answer =
  let leave () =
    locked pool (fun () ->
      pool.waiters <- Tickets.remove ticket pool.waiters;
      Eio.Promise.peek answer)
  in
  match await_until pool deadline answer with
  | () -> Option.value (leave ()) ~default:(Refuse Timeout)
  | exception exn ->
    let bt = Printexc.get_raw_backtrace () in
    (match leave () with
     | Some (Lend slot) -> give_back pool slot
     | Some (Refuse _ | Raise _) | None -> ());
    Printexc.raise_with_backtrace exn bt

(* After a check that failed, the caller does not take another idle connection.
   All of them may be dead, and a check of a connection on which nothing arrives
   any more takes until its time limit. *)
let rec borrow pool ~deadline ~ticket ~or_idle =
  match ask pool ~ticket ~or_idle with
  | Now answer -> answer
  | Wait answer -> await_answer pool ~deadline ~ticket answer
  | Idle slot ->
    (match pool.check slot.conn with
     | true -> Lend slot
     | false -> discard pool slot; borrow pool ~deadline ~ticket ~or_idle:false
     | exception exn ->
       let bt = Printexc.get_raw_backtrace () in
       discard pool slot;
       Printexc.raise_with_backtrace exn bt)

let use pool f =
  let deadline = now pool +. pool.acquire_timeout in
  let ticket = Atomic.fetch_and_add pool.next_ticket 1 in
  match borrow pool ~deadline ~ticket ~or_idle:true with
  | Refuse error -> Error error
  | Raise (exn, bt) -> Printexc.raise_with_backtrace exn bt
  | Lend slot ->
    (* [borrow] can return a connection although the caller was cancelled
       meanwhile. Nobody has touched it yet. *)
    if Eio.Fiber.is_cancelled () then give_back pool slot;
    Eio.Fiber.check ();
    (match f slot.conn with
     | result -> give_back pool slot; Ok result
     | exception exn ->
       let bt = Printexc.get_raw_backtrace () in
       discard pool slot;
       Printexc.raise_with_backtrace exn bt)

type stats = {
  idle : int;
  lent : int;
  opening : int;
  waiting : int;
}

let stats (pool : _ t) =
  locked pool (fun () ->
    {
      idle = List.length pool.idle;
      lent = pool.lent;
      opening = pool.opening;
      waiting = Tickets.cardinal pool.waiters;
    })

let pp_error pp_connect_error ppf = function
  | Timeout -> Format.pp_print_string ppf "no connection came free in time"
  | Closed -> Format.pp_print_string ppf "the connection pool is closed"
  | Connect err -> Format.fprintf ppf "cannot open a connection: %a" pp_connect_error err
