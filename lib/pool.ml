(** Kirin Connection Pool

    Generic, high-performance connection pool for managing expensive resources
    like database connections, HTTP clients, or any reusable connections.

    {b Features:}
    - Generic over any connection type
    - Configurable pool size (min/max)
    - Health checks with configurable interval
    - Idle connection timeout
    - Wait queue when pool is exhausted
    - Thread-safe via Eio Mutex
    - Direct-style async (no callbacks)

    {b Example - Database Pool:}
    {[
      let pool = Pool.create
        ~min_size:2
        ~max_size:10
        ~create:(fun () -> Db.connect "postgres://localhost/mydb")
        ~destroy:(fun conn -> Db.close conn)
        ~validate:(fun conn -> Db.ping conn)
        ()

      (* Use a connection *)
      Pool.use pool (fun conn ->
        Db.query conn "SELECT * FROM users")
    ]}

    {b Example - HTTP Client Pool:}
    {[
      let http_pool = Pool.create
        ~max_size:20
        ~create:(fun () -> Http_client.create ())
        ~destroy:(fun client -> Http_client.close client)
        ()

      Pool.use http_pool (fun client ->
        Http_client.get client "https://api.example.com/data")
    ]}
*)

(** {1 Types} *)

(** Pool configuration *)
type config = {
  min_size : int;           (** Minimum connections to keep (default: 1) *)
  max_size : int;           (** Maximum connections allowed (default: 10) *)
  idle_timeout : float;     (** Seconds before idle connection is closed (default: 300.0) *)
  max_wait_time : float;    (** Max seconds to wait for connection (default: 30.0) *)
  health_check_interval : float;  (** Seconds between health checks (default: 60.0) *)
}

(** Pool statistics *)
type stats = {
  total_connections : int;      (** Total connections created *)
  active_connections : int;     (** Currently in use *)
  idle_connections : int;       (** Available in pool *)
  waiting_requests : int;       (** Requests waiting for connection *)
  total_acquisitions : int;     (** Total successful acquires *)
  total_timeouts : int;         (** Total timeout errors *)
  total_errors : int;           (** Total connection errors *)
}

(** Pooled connection wrapper *)
type 'a pooled = {
  conn : 'a;
  created_at : float;
  mutable last_used : float;
  mutable use_count : int;
}

(** Connection pool *)
type 'a t = {
  config : config;
  create : unit -> 'a;
  destroy : 'a -> unit;
  validate : ('a -> bool) option;
  mutable connections : 'a pooled list;
  mutable in_use : int;
  mutable waiting : int;
  mutable stats : stats;
  mutex : Eio.Mutex.t;
  condition : Eio.Condition.t;
}

(** Pool errors *)
type error =
  | Timeout
  | Pool_exhausted
  | Connection_failed of string
  | Validation_failed
  | Clock_not_set

exception Pool_error of error

(** {1 Configuration} *)

(** Default pool configuration *)
let default_config = {
  min_size = 1;
  max_size = 10;
  idle_timeout = 300.0;
  max_wait_time = 30.0;
  health_check_interval = 60.0;
}

(** {1 Pool Creation} *)

(** Create a new connection pool.

    @param min_size Minimum connections to maintain (default: 1)
    @param max_size Maximum connections allowed (default: 10)
    @param idle_timeout Seconds before closing idle connection (default: 300)
    @param max_wait_time Max seconds to wait when pool exhausted (default: 30)
    @param create Function to create a new connection
    @param destroy Function to close a connection
    @param validate Optional function to check connection health
*)
let create
    ?(min_size = 1)
    ?(max_size = 10)
    ?(idle_timeout = 300.0)
    ?(max_wait_time = 30.0)
    ?(health_check_interval = 60.0)
    ~create
    ~destroy
    ?validate
    () =
  let config = {
    min_size;
    max_size;
    idle_timeout;
    max_wait_time;
    health_check_interval;
  } in
  let stats = {
    total_connections = 0;
    active_connections = 0;
    idle_connections = 0;
    waiting_requests = 0;
    total_acquisitions = 0;
    total_timeouts = 0;
    total_errors = 0;
  } in
  {
    config;
    create;
    destroy;
    validate;
    connections = [];
    in_use = 0;
    waiting = 0;
    stats;
    mutex = Eio.Mutex.create ();
    condition = Eio.Condition.create ();
  }

(** {1 Internal Helpers} *)

let now () = Time_compat.now ()

(** Run [f] with the mutex locked.

    Every [f] passed here only reads and writes pool fields: it never calls
    a user callback ([create], [destroy], [validate]) and never blocks, so it
    cannot raise and disable ("poison") the mutex.  The lock is taken inside
    [Eio.Cancel.protect] because [use_rw ~protect] still lets the wait for
    the lock be cancelled, and the sections that give a reserved slot back
    must run even in a fiber that is being cancelled. *)
let with_lock mutex f =
  Eio.Cancel.protect (fun () -> Eio.Mutex.use_rw ~protect:false mutex f)

(** Create a new pooled connection *)
let create_pooled pool =
  let conn = pool.create () in
  let time = now () in
  {
    conn;
    created_at = time;
    last_used = time;
    use_count = 0;
  }

(** Validate a connection if validator is set *)
let is_valid pool pooled =
  match pool.validate with
  | None -> true
  | Some validate ->
    try validate pooled.conn
    with Eio.Io _ | Failure _ -> false

(** Check if connection is too old *)
let is_expired pool ~now pooled =
  let age = now -. pooled.last_used in
  age > pool.config.idle_timeout

(** Update stats *)
let update_stats pool f =
  pool.stats <- f pool.stats

(** {2 Slot reservation}

    [in_use] counts reserved slots: connections handed out, plus those the
    pool is creating, checking or destroying outside the lock.  A slot is
    reserved under the lock before any user callback runs, and given back
    under the lock afterwards, whatever the callback did.  So
    [in_use + List.length connections] never passes [max_size] while
    callbacks run without the lock held. *)

(** What {!try_reserve} reserved.  The caller owns one slot either way and
    must end it with exactly one of {!restore_idle}, {!unreserve} or
    {!discard}, or hand the connection out. *)
type 'a reservation =
  | Reuse of 'a pooled  (** an idle connection, not yet checked *)
  | Create              (** room for a new connection *)

(** Whether {!try_reserve} would succeed.  Call with the mutex held. *)
let can_reserve pool =
  match pool.connections with
  | _ :: _ -> true
  | [] -> pool.in_use < pool.config.max_size

let try_reserve pool =
  with_lock pool.mutex (fun () ->
    match pool.connections with
    | pooled :: rest ->
      pool.connections <- rest;
      pool.in_use <- pool.in_use + 1;
      Some (Reuse pooled)
    | [] when pool.in_use < pool.config.max_size ->
      pool.in_use <- pool.in_use + 1;
      Some Create
    | [] -> None)

(** Suspend until {!can_reserve} holds, with the check and the [await] under
    one lock so that no [broadcast] is missed in between.  Nothing is
    reserved here, so a caller that is cancelled while waiting has nothing to
    give back.  [use_ro] unlocks rather than poisons the mutex when [await]
    raises [Cancelled]; [waiting] is restored on every exit, so the state is
    consistent then. *)
let await_reservable pool =
  Eio.Mutex.use_ro pool.mutex (fun () ->
    if not (can_reserve pool) then begin
      pool.waiting <- pool.waiting + 1;
      Fun.protect
        ~finally:(fun () -> pool.waiting <- pool.waiting - 1)
        (fun () ->
          while not (can_reserve pool) do
            Eio.Condition.await pool.condition pool.mutex
          done)
    end)

(** Take the idle connections matching [pred] off the idle list, reserving a
    slot for each. *)
let take_idle pool pred =
  with_lock pool.mutex (fun () ->
    let taken, kept = List.partition pred pool.connections in
    pool.connections <- kept;
    pool.in_use <- pool.in_use + List.length taken;
    taken)

(** Put reserved connections back at the head of the idle list, in order. *)
let restore_idle pool pooleds =
  with_lock pool.mutex (fun () ->
    pool.in_use <- pool.in_use - List.length pooleds;
    pool.connections <- pooleds @ pool.connections;
    Eio.Condition.broadcast pool.condition)

(** Give back [slots] reserved slots that never got a connection, counting
    [errors] failed [create] calls. *)
let unreserve pool ~slots ~errors =
  with_lock pool.mutex (fun () ->
    pool.in_use <- pool.in_use - slots;
    update_stats pool (fun s -> { s with total_errors = s.total_errors + errors });
    Eio.Condition.broadcast pool.condition)

(** Destroy reserved connections, then give their slots back.

    [destroy] runs outside the lock and protected from cancellation, the way
    [Eio.Switch.on_release] runs cleanup, so a connection the pool drops is
    always closed and its slot always returned.  A [destroy] that raises is
    counted in [total_errors] and logged rather than raised: the connection
    is gone either way, and the caller (often an [acquire] that only met a
    stale connection) cannot do anything about it.  [Cancelled] is the
    exception: it is raised again after the bookkeeping. *)
let discard pool pooleds =
  let failures =
    List.filter_map
      (fun pooled ->
        match Eio.Cancel.protect (fun () -> pool.destroy pooled.conn) with
        | () -> None
        | exception exn -> Some (exn, Printexc.get_raw_backtrace ()))
      pooleds
  in
  let count = List.length pooleds in
  with_lock pool.mutex (fun () ->
    pool.in_use <- pool.in_use - count;
    update_stats pool (fun s ->
      { s with
        total_connections = s.total_connections - count;
        total_errors = s.total_errors + List.length failures;
      });
    Eio.Condition.broadcast pool.condition);
  List.iter
    (fun (exn, bt) ->
      match exn with
      | Eio.Cancel.Cancelled _ -> Printexc.raise_with_backtrace exn bt
      | _ -> Logger.warn "Pool: destroy failed: %s" (Printexc.to_string exn))
    failures

(** {1 Pool Operations} *)

(** Get current pool statistics *)
let stats pool =
  Eio.Mutex.use_ro pool.mutex (fun () ->
    { pool.stats with
      active_connections = pool.in_use;
      idle_connections = List.length pool.connections;
      waiting_requests = pool.waiting;
    }
  )

(** Get pool size info *)
let size pool =
  Eio.Mutex.use_ro pool.mutex (fun () ->
    (pool.in_use, List.length pool.connections, pool.config.max_size)
  )

(** [Time_compat.sleep] without a clock does not suspend the fiber: it
    either blocks the whole domain in [Unix.sleepf] (mcp_protocol 1.2.0) or
    raises [Failure] (later versions).  So the clock is checked before
    waiting, at the moment a wait is needed: [create] is often called at
    module initialisation, before any clock exists. *)
let require_clock () =
  if not (Time_compat.has_clock ()) then raise (Pool_error Clock_not_set)

(** Wait for a slot until [deadline] and reserve it.

    The wait is [Eio.Time.with_timeout] spelled out with [Time_compat.sleep],
    because the global clock is only reachable through [Time_compat].
    [require_clock] runs right before [Fiber.first], which starts the sleep
    at once without letting another fiber of this domain run, so the sleep
    sees the clock that was checked.

    The race only waits; the slot is reserved afterwards by [try_reserve]
    in this fiber.  That matters because [Fiber.first] drops a branch's
    result when both branches finish or when the caller is cancelled, and
    a slot reserved inside it would leak. *)
let reserve pool ~deadline =
  let rec loop () =
    match try_reserve pool with
    | Some reservation -> reservation
    | None ->
      let remaining = deadline -. now () in
      if remaining <= 0.0 then begin
        with_lock pool.mutex (fun () ->
          update_stats pool (fun s -> { s with total_timeouts = s.total_timeouts + 1 }));
        raise (Pool_error Timeout)
      end;
      require_clock ();
      Eio.Fiber.first
        (fun () -> Time_compat.sleep remaining)
        (fun () -> await_reservable pool);
      loop ()
  in
  loop ()

(** Acquire a connection from the pool.

    Blocks while the pool is at max capacity, for at most [max_wait_time]
    seconds on the [Time_compat] clock, and wakes as soon as a [release]
    frees a slot.  Raises [Pool_error Timeout] when the time runs out, and
    [Pool_error Clock_not_set] at once if it has to wait but no clock is
    set.  [create] and [validate] run outside the pool lock, on a slot
    reserved for this caller; if they raise, the slot is given back first. *)
let acquire pool =
  let deadline = now () +. pool.config.max_wait_time in
  let rec loop () =
    match reserve pool ~deadline with
    | Reuse pooled ->
      begin match
        (not (is_expired pool ~now:(now ()) pooled)) && is_valid pool pooled
      with
      | true ->
        pooled.last_used <- now ();
        pooled.use_count <- pooled.use_count + 1;
        with_lock pool.mutex (fun () ->
          update_stats pool (fun s ->
            { s with total_acquisitions = s.total_acquisitions + 1 }));
        pooled
      | false ->
        (* Stale: drop it and try the next idle connection, or create one. *)
        discard pool [pooled];
        loop ()
      | exception exn ->
        let bt = Printexc.get_raw_backtrace () in
        discard pool [pooled];
        Printexc.raise_with_backtrace exn bt
      end
    | Create ->
      begin match create_pooled pool with
      | pooled ->
        pooled.use_count <- 1;
        with_lock pool.mutex (fun () ->
          update_stats pool (fun s ->
            { s with
              total_connections = s.total_connections + 1;
              total_acquisitions = s.total_acquisitions + 1;
            }));
        pooled
      | exception exn ->
        let bt = Printexc.get_raw_backtrace () in
        let errors = match exn with Eio.Cancel.Cancelled _ -> 0 | _ -> 1 in
        unreserve pool ~slots:1 ~errors;
        Printexc.raise_with_backtrace exn bt
      end
  in
  loop ()

(** Release a connection back to the pool *)
let release pool pooled =
  pooled.last_used <- now ();
  match is_valid pool pooled with
  | true ->
    let kept =
      with_lock pool.mutex (fun () ->
        (* Room is short only when [ensure_minimum] overfilled the pool
           ([min_size > max_size]). *)
        let room =
          pool.in_use - 1 + List.length pool.connections < pool.config.max_size
        in
        if room then begin
          pool.in_use <- pool.in_use - 1;
          pool.connections <- pooled :: pool.connections;
          Eio.Condition.broadcast pool.condition
        end;
        room)
    in
    if not kept then discard pool [pooled]
  | false -> discard pool [pooled]
  | exception exn ->
    let bt = Printexc.get_raw_backtrace () in
    discard pool [pooled];
    Printexc.raise_with_backtrace exn bt

(** Use a connection with the pooled wrapper (includes metadata).

    Not [Fun.protect ~finally:release]: [release] runs the user [validate]
    outside the lock, where it can raise (for example [Cancelled] when [f]
    was cancelled), and [Fun.protect] would turn that into
    [Fun.Finally_raised].  When both [f] and [release] raise, the two
    exceptions are combined the way [Eio.Switch] combines them. *)
let use_pooled pool f =
  let pooled = acquire pool in
  match f pooled with
  | result ->
    release pool pooled;
    result
  | exception exn ->
    let bt = Printexc.get_raw_backtrace () in
    begin match release pool pooled with
    | () -> Printexc.raise_with_backtrace exn bt
    | exception release_exn ->
      let exn, bt =
        Eio.Exn.combine (exn, bt) (release_exn, Printexc.get_raw_backtrace ())
      in
      Printexc.raise_with_backtrace exn bt
    end

(** Use a connection from the pool with automatic release.

    The connection is automatically returned to the pool when the
    function completes, even if an exception is raised.

    {[
      Pool.use pool (fun conn ->
        Db.query conn "SELECT * FROM users")
    ]}
*)
let use pool f =
  use_pooled pool (fun pooled -> f pooled.conn)

(** {1 Pool Maintenance} *)

(** Remove idle connections that have exceeded idle_timeout *)
let cleanup_idle pool =
  let expired = take_idle pool (is_expired pool ~now:(now ())) in
  discard pool expired;
  List.length expired

(** Ensure minimum connections are maintained *)
let ensure_minimum pool =
  let needed =
    with_lock pool.mutex (fun () ->
      let current = pool.in_use + List.length pool.connections in
      let needed = max 0 (pool.config.min_size - current) in
      pool.in_use <- pool.in_use + needed;
      needed)
  in
  (* [remaining] slots are still reserved for the connections not yet made. *)
  let rec fill created remaining =
    if remaining = 0 then created
    else
      match create_pooled pool with
      | pooled ->
        with_lock pool.mutex (fun () ->
          pool.in_use <- pool.in_use - 1;
          pool.connections <- pooled :: pool.connections;
          update_stats pool (fun s ->
            { s with total_connections = s.total_connections + 1 });
          Eio.Condition.broadcast pool.condition);
        fill (created + 1) (remaining - 1)
      | exception (Eio.Io _ | Failure _) ->
        unreserve pool ~slots:1 ~errors:1;
        fill created (remaining - 1)
      | exception exn ->
        let bt = Printexc.get_raw_backtrace () in
        unreserve pool ~slots:remaining ~errors:0;
        Printexc.raise_with_backtrace exn bt
  in
  fill 0 needed

(** Validate all idle connections, removing invalid ones *)
let validate_all pool =
  let idle = take_idle pool (fun _ -> true) in
  let rec partition valid invalid = function
    | [] -> (List.rev valid, invalid)
    | pooled :: rest ->
      match is_valid pool pooled with
      | true -> partition (pooled :: valid) invalid rest
      | false -> partition valid (pooled :: invalid) rest
      | exception exn ->
        (* Put back what passed or was not checked yet; drop the rest. *)
        let bt = Printexc.get_raw_backtrace () in
        restore_idle pool (List.rev_append valid rest);
        discard pool (pooled :: invalid);
        Printexc.raise_with_backtrace exn bt
  in
  let valid, invalid = partition [] [] idle in
  restore_idle pool valid;
  discard pool invalid;
  List.length invalid

(** {1 Pool Lifecycle} *)

(** Initialize the pool with minimum connections *)
let init pool =
  ignore (ensure_minimum pool)

(** Close all idle connections.  Connections in use are not closed here;
    [release] returns them to the idle list as usual. *)
let shutdown pool =
  discard pool (take_idle pool (fun _ -> true))

(** {1 Error Handling} *)

(** Convert error to string *)
let error_to_string = function
  | Timeout -> "Connection pool timeout"
  | Pool_exhausted -> "Connection pool exhausted"
  | Connection_failed msg -> Printf.sprintf "Connection failed: %s" msg
  | Validation_failed -> "Connection validation failed"
  | Clock_not_set ->
    "Connection pool must wait but no Eio clock is set: call \
     Time_compat.set_clock (Eio.Stdenv.clock env) or run under Kirin.start"

(** {1 Utilities} *)

(** Get connection metadata *)
let connection_info pooled =
  let age = now () -. pooled.created_at in
  let idle = now () -. pooled.last_used in
  (age, idle, pooled.use_count)

(** Check if pool has available connections *)
let has_available pool =
  Eio.Mutex.use_ro pool.mutex (fun () ->
    List.length pool.connections > 0 || pool.in_use < pool.config.max_size
  )

(** Get number of idle connections *)
let idle_count pool =
  Eio.Mutex.use_ro pool.mutex (fun () ->
    List.length pool.connections
  )

(** Get number of active connections *)
let active_count pool =
  Eio.Mutex.use_ro pool.mutex (fun () ->
    pool.in_use
  )
