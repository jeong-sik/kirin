type 'err error =
  | Timeout
  | Closed
  | Connect of 'err

(* An open connection. The fiber that opened it waits for [closing] and then
   closes it. Resolving [close] is the only way to ask for that. *)
type 'conn slot = {
  conn : 'conn;
  opened_at : int;
  mutable idle_since : int;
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
   [waiters] or its promise is resolved.

   Times and durations are whole nanoseconds on [clock]. *)
type ('conn, 'err) t = {
  clock : Eio.Time.Mono.ty Eio.Resource.t;
  connect : sw:Eio.Switch.t -> ('conn, 'err) result;
  check : 'conn -> bool;
  pp_connect_error : Format.formatter -> 'err -> unit;
  min_size : int;
  max_size : int;
  max_opening : int;  (* at the same time *)
  idle_timeout : int;
  max_age : int;
  acquire_timeout : int;
  mutex : Mutex.t;
  mutable closed : bool;
  mutable size : int;  (* idle, lent, opening, and those being closed *)
  mutable opening : int;
  mutable lent : int;
  mutable idle : 'conn slot list;  (* the last one used first *)
  mutable waiters : ('conn, 'err) answer Eio.Promise.u Tickets.t;
  next_ticket : int Atomic.t;
  mutable refill_at : int;  (* no opening for [min_size] before this time *)
  bell : Eio.Semaphore.t;  (* rung when there may be a connection to open *)
}

let locked pool f = Mutex.protect pool.mutex f

(* {1 Time} *)

let never = max_int

let nanoseconds seconds =
  let duration = Float.ceil (seconds *. 1e9) in
  if duration < float_of_int never then int_of_float duration else never

let ( ++ ) time duration = if duration < never - time then time + duration else never

(* The pause before the pool tries again to open a connection for [min_size]. *)
let refill_pause = nanoseconds 1.0

let now pool = Int64.to_int (Mtime.to_uint64_ns (Eio.Time.Mono.now pool.clock))

let sleep_until pool time =
  Eio.Time.Mono.sleep_until pool.clock (Mtime.of_uint64_ns (Int64.of_int time))

(* Wait until [promise] is resolved, but not longer than until [time]. *)
let await_until pool time promise =
  if time = never then ignore (Eio.Promise.await promise)
  else
    Eio.Fiber.first
      (fun () -> ignore (Eio.Promise.await promise))
      (fun () -> sleep_until pool time)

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
    && (now >= slot.opened_at ++ pool.max_age
        || (now >= slot.idle_since ++ pool.idle_timeout && spare ()))
  then close_idle pool slot

(* When to look at [slot] again after [retire_if_due] left it open. A time that
   has passed then does not matter: the connection is lent, and [give_back]
   looks at its age, or it is needed for [min_size]. *)
let next_look pool slot ~now =
  let or_later time ~later = if time > now then time else later in
  let idle_since = if List.memq slot pool.idle then slot.idle_since else now in
  min
    (or_later (slot.opened_at ++ pool.max_age) ~later:never)
    (or_later (idle_since ++ pool.idle_timeout) ~later:(now ++ pool.idle_timeout))

let answer_all pool answer =
  Tickets.iter (fun _ waiter -> Eio.Promise.resolve waiter answer) pool.waiters;
  pool.waiters <- Tickets.empty

let shut pool =
  pool.closed <- true;
  List.iter (fun slot -> Eio.Promise.resolve slot.close ()) pool.idle;
  pool.idle <- [];
  answer_all pool (Refuse Closed)

(* How many connections to open now, which count from here on, and when to look
   again if nobody rings the bell before. *)
let reserve_openings pool ~now =
  let for_callers = Tickets.cardinal pool.waiters - pool.opening in
  let missing = pool.min_size - pool.size in
  let too_early = now < pool.refill_at in
  let needed = max for_callers (if too_early then 0 else missing) in
  let room = min (pool.max_size - pool.size) (pool.max_opening - pool.opening) in
  let count = max 0 (min needed room) in
  pool.size <- pool.size + count;
  pool.opening <- pool.opening + count;
  (count, if missing > 0 && too_early then pool.refill_at else never)

(* {1 The fibers of the pool} *)

let opened pool conn =
  let closing, close = Eio.Promise.create () in
  let now = now pool in
  let slot = { conn; opened_at = now; idle_since = now; ending = false; closing; close } in
  locked pool (fun () ->
    pool.opening <- pool.opening - 1;
    offer pool slot ~now);
  (* The next one may be opened now. *)
  Eio.Semaphore.release pool.bell;
  slot

(* Tell everybody who waits: another attempt would most likely fail in the same
   way, and take as long. Nobody waits when the connection was meant for
   [min_size], when the callers gave up, or when the pool is closed. *)
let opening_failed pool answer ~reason =
  let now = now pool in
  let unheard =
    locked pool (fun () ->
      pool.opening <- pool.opening - 1;
      pool.refill_at <- now ++ refill_pause;
      let nobody_waits = Tickets.is_empty pool.waiters in
      Option.iter (fun waiter -> Eio.Promise.resolve waiter answer) (take_waiter pool);
      nobody_waits && not pool.closed)
  in
  if unheard then Logger.warn "Pool: cannot open a connection: %s" (reason ())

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
  let connecting = ref true in
  let live ~sw =
    let result = pool.connect ~sw in
    connecting := false;
    match result with
    | Ok conn -> stay pool (opened pool conn)
    | Error err ->
      opening_failed pool (Refuse (Connect err)) ~reason:(fun () ->
        ignore pool.pp_connect_error; ignore err; "connect returned an error")
  in
  (match Eio.Switch.run (fun sw -> live ~sw) with
   | () -> ()
   | exception exn when !connecting ->
     let bt = Printexc.get_raw_backtrace () in
     (* At the end of the pool its callers get [Closed], and not this. *)
     if Eio.Fiber.is_cancelled () then locked pool (fun () -> shut pool);
     opening_failed pool (Raise (exn, bt)) ~reason:(fun () -> Printexc.to_string exn)
   | exception Eio.Cancel.Cancelled _ -> ()
   | exception exn ->
     Logger.warn "Pool: a connection failed, or could not be closed: %s" (Printexc.to_string exn));
  locked pool (fun () -> pool.size <- pool.size - 1);
  Eio.Semaphore.release pool.bell

let rec open_connections pool ~sw =
  let now = now pool in
  let count, look_at = locked pool (fun () -> reserve_openings pool ~now) in
  for _ = 1 to count do
    Eio.Fiber.fork ~sw (fun () -> keep pool)
  done;
  if look_at = never then Eio.Semaphore.acquire pool.bell
  else
    Eio.Fiber.first
      (fun () -> Eio.Semaphore.acquire pool.bell)
      (fun () -> sleep_until pool look_at);
  open_connections pool ~sw

(* {1 Interface} *)

let no_details ppf _ = Format.pp_print_string ppf "connect returned an error"

let positive ~name seconds =
  if not (seconds > 0.0) then invalid_arg (name ^ " must be positive");
  nanoseconds seconds

let create ~sw ~clock ?domain_mgr ?(min_size = 0) ?(max_size = 10) ?(idle_timeout = 300.0)
    ?(max_age = infinity) ?(acquire_timeout = 30.0) ?(check = fun _ -> true)
    ?(pp_connect_error = no_details) connect =
  if max_size < 1 then invalid_arg "Pool.create: max_size must be at least 1";
  if min_size < 0 || min_size > max_size then
    invalid_arg "Pool.create: min_size must be between 0 and max_size";
  let idle_timeout = positive ~name:"Pool.create: idle_timeout" idle_timeout in
  let max_age = positive ~name:"Pool.create: max_age" max_age in
  let acquire_timeout = positive ~name:"Pool.create: acquire_timeout" acquire_timeout in
  Eio.Switch.check sw;
  let pool =
    {
      clock = (clock :> Eio.Time.Mono.ty Eio.Resource.t);
      connect; check; pp_connect_error; min_size; max_size; idle_timeout; max_age; acquire_timeout;
      (* Two calls that block one domain take as long at once as one by one. One
         by one, the pool knows how the first ended before it makes the next. *)
      max_opening = (if Option.is_some domain_mgr then 1 else max_size);
      mutex = Mutex.create ();
      closed = false; size = 0; opening = 0; lent = 0; idle = [];
      waiters = Tickets.empty; next_ticket = Atomic.make 0;
      refill_at = 0; bell = Eio.Semaphore.make 0;
    }
  in
  let work () = Eio.Switch.run (fun sw -> open_connections pool ~sw) in
  Eio.Fiber.fork_daemon ~sw (fun () ->
    match domain_mgr with
    | None -> work ()
    | Some domain_mgr -> Eio.Domain_manager.run domain_mgr work);
  (* Here and not in [work], which cannot do it while [connect] blocks. *)
  Eio.Fiber.fork_daemon ~sw (fun () ->
    Fun.protect ~finally:(fun () -> locked pool (fun () -> shut pool)) Eio.Fiber.await_cancel);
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
    if now >= slot.opened_at ++ pool.max_age then Eio.Promise.resolve slot.close ()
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

let use ?acquire_timeout pool f =
  let limit =
    match acquire_timeout with
    | None -> pool.acquire_timeout
    | Some seconds -> positive ~name:"Pool.use: acquire_timeout" seconds
  in
  let deadline = now pool ++ limit in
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
