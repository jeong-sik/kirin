module type CONNECTION = Caqti_eio.CONNECTION

type server = Postgresql | Sqlite | Other

type isolation = Read_committed | Repeatable_read | Serializable

(* Who ends a transaction. *)
type owner =
  | Caller  (* with [commit] or [rollback] of the connection *)
  | Kirin  (* [in_transaction], when its function returns *)

(* What errors did to a transaction. *)
type damage =
  | Undamaged
  | Statement_failed
  | Undone  (* the database has ended it by itself, or nobody knows *)

type transaction = {
  owner : owner;
  mutable timeout : float option;  (* of its statements, if it has its own *)
  mutable damage : damage;
}

type t = {
  raw : (module CONNECTION);  (* Caqti's. Every call goes through [exchange]. *)
  server : server;
  uri : Uri.t;
  clock : Eio.Time.Mono.ty Eio.Resource.t;
  connect_timeout : float;
  default_timeout : float;  (* of a statement *)
  prepared_statements : bool;
  mutable statement_timeout : float;
  mutable usable : bool;  (* it takes statements *)
  mutable reusable : bool;  (* [disconnect] was not called *)
  mutable transaction : transaction option;  (* the one that is open *)
  mutable answered_at : Mtime.t option;  (* [None] if the last call failed *)
}

(* How much longer than PostgreSQL kirin waits for the end of a statement. The
   server has to give up first: then the statement is lost, but not the
   connection. *)
let reply_grace = 5.0

(* A session that answered this recently is lent without a question. *)
let trusted_for = Mtime.Span.s

let ( let* ) = Result.bind

let server_of_uri uri =
  match Uri.scheme uri with
  | Some ("postgresql" | "postgres") -> Postgresql
  | Some "sqlite3" -> Sqlite
  | Some _ | None -> Other

let reusable session = session.usable && session.reusable
let transaction_is_open session = Option.is_some session.transaction

(* {1 Requests} *)

let once request =
  Caqti_request.(
    create ~oneshot:true (param_type request) (row_type request) (row_mult request)
      (query request))

let insert_into ~table ~columns row_type =
  let query =
    Caqti_query.(
      concat ""
        [ L "INSERT INTO "; L table; L " ("; L (String.concat ", " columns); L ") VALUES (";
          concat ", " (List.mapi (fun i _ -> P i) columns); L ")" ])
  in
  Caqti_request.create row_type Caqti_type.unit Caqti_mult.zero (fun _ -> query)

let command sql = Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit) ~oneshot:true sql
let select_1 = Caqti_request.Infix.(Caqti_type.unit ->! Caqti_type.int) ~oneshot:true "SELECT 1"

(* {1 Calls of the driver} *)

(* [Ok (f ())], or [Error `Timeout] after [limit] seconds. The time starts when
   [f] waits for the first time. libpq blocks the domain while it logs in, and
   may need its time limit for the first address before it gets an answer from
   the second one. Eio would find the timer expired and never look at the
   socket. *)
let within clock limit f =
  if limit = infinity then Ok (f ())
  else
    Eio.Fiber.first
      (fun () ->
        Eio.Fiber.yield ();
        Eio.Time.Mono.sleep clock limit;
        Error `Timeout)
      (fun () -> Ok (f ()))

(* SQLite runs a statement in a thread that nothing interrupts, so a limit
   would only drop the result. *)
let limit server seconds =
  match server with
  | Sqlite -> infinity
  | Postgresql | Other -> seconds

let failed session ~query text =
  Error (Caqti_error.request_failed ~uri:session.uri ~query:(query ()) (Caqti_error.Msg text))

(* Run one call of the driver to its end, also when the fiber is cancelled.
   Caqti marks a PostgreSQL connection as in use during a call, and a cancelled
   call leaves the mark: nothing can use the connection after that, not even to
   close it. For the same reason the connection is lost when the time is up. *)
let exchange session ~query ~within:seconds call =
  if not session.usable then failed session ~query "the connection was given up"
  else begin
    session.answered_at <- None;
    match
      Eio.Cancel.protect (fun () -> within session.clock (limit session.server seconds) call)
    with
    | Ok (Ok _ as ok) ->
      session.answered_at <- Some (Eio.Time.Mono.now session.clock);
      ok
    | Ok (Error _ as error) -> error
    | Error `Timeout ->
      session.usable <- false;
      failed session ~query (Printf.sprintf "no answer within %g seconds" seconds)
    | exception exn ->
      let bt = Printexc.get_raw_backtrace () in
      (match session.server with
       | Sqlite -> ()
       | Postgresql | Other ->
         (* The driver has replaced the connection by a new one, and an open
            transaction is gone. *)
         session.usable <- false);
      Printexc.raise_with_backtrace exn bt
  end

(* Run a command of kirin itself, whatever became of the transaction. *)
let run session sql =
  let (module C) = session.raw in
  exchange session
    ~query:(fun () -> sql)
    ~within:(session.default_timeout +. reply_grace)
    (fun () -> C.exec (command sql) ())

(* PostgreSQL keeps a transaction in which a statement failed, and refuses
   further statements itself. SQLite keeps it too and goes on. But after some
   errors, such as a full disk, SQLite has ended the transaction, and the next
   statement would be stored at once. BEGIN tells: in a transaction it is an
   error. If it succeeds, it leaves an empty transaction for ROLLBACK. *)
let damage_by_error session =
  match session.server with
  | Postgresql -> Statement_failed
  | Sqlite -> if Result.is_ok (run session "BEGIN") then Undone else Statement_failed
  | Other -> Undone

let statement session ~query call =
  Eio.Fiber.check ();
  let send seconds = exchange session ~query ~within:(seconds +. reply_grace) call in
  match session.transaction with
  | None -> send session.statement_timeout
  | Some { damage = Undone; _ } ->
    failed session ~query "the transaction has ended because of an earlier error"
  | Some ({ damage = Undamaged | Statement_failed; _ } as transaction) ->
    let result = send (Option.value transaction.timeout ~default:session.statement_timeout) in
    if Result.is_error result then transaction.damage <- damage_by_error session;
    result

let execute session sql =
  let (module C) = session.raw in
  statement session ~query:(fun () -> sql) (fun () -> C.exec (command sql) ())

let answer session =
  let (module C) = session.raw in
  Result.map (fun (_ : int) -> ()) (C.find select_1 ())

let ping session =
  exchange session
    ~query:(fun () -> "SELECT 1")
    ~within:session.connect_timeout
    (fun () -> answer session)

let still_works session =
  let answered_lately () =
    match session.answered_at with
    | None -> false
    | Some time ->
      Mtime.Span.is_shorter (Mtime.span (Eio.Time.Mono.now session.clock) time) ~than:trusted_for
  in
  match session.server with
  | Sqlite -> true
  | Postgresql | Other -> answered_lately () || Result.is_ok (ping session)

(* {1 Transactions} *)

let begin_transaction session ?isolation owner =
  if transaction_is_open session then
    invalid_arg "Kirin.Db: the connection is in a transaction already";
  let (module C) = session.raw in
  let* () =
    match session.server, isolation with
    | Postgresql, None -> execute session "BEGIN"
    | Postgresql, Some Read_committed -> execute session "BEGIN ISOLATION LEVEL READ COMMITTED"
    | Postgresql, Some Repeatable_read -> execute session "BEGIN ISOLATION LEVEL REPEATABLE READ"
    | Postgresql, Some Serializable -> execute session "BEGIN ISOLATION LEVEL SERIALIZABLE"
    | Sqlite, (None | Some (Read_committed | Repeatable_read | Serializable)) ->
      execute session "BEGIN IMMEDIATE"
    | Other, None -> statement session ~query:(fun () -> "BEGIN") C.start
    | Other, Some (Read_committed | Repeatable_read | Serializable) ->
      failed session
        ~query:(fun () -> "BEGIN")
        "kirin does not know how to set the isolation level of this database"
  in
  let transaction = { owner; timeout = None; damage = Undamaged } in
  session.transaction <- Some transaction;
  Ok transaction

let commit_transaction session transaction =
  let (module C) = session.raw in
  (* PostgreSQL rolls back a transaction in which a statement failed, and
     reports success to COMMIT. Any other statement gets the error. *)
  let* () =
    match transaction.damage with
    | Undamaged -> Ok ()
    | Statement_failed | Undone ->
      statement session ~query:(fun () -> "COMMIT") (fun () -> answer session)
  in
  let result =
    match session.server with
    | Postgresql | Sqlite -> execute session "COMMIT"
    | Other -> statement session ~query:(fun () -> "COMMIT") C.commit
  in
  (match result, session.server with
   | Ok (), (Postgresql | Sqlite | Other) -> session.transaction <- None
   | Error _, Postgresql -> transaction.damage <- Undone  (* A COMMIT that fails ends it too. *)
   | Error _, (Sqlite | Other) -> ());
  result

(* Leave no transaction open. If ROLLBACK fails, closing the connection does the
   same. *)
let roll_back session =
  if transaction_is_open session && session.usable then begin
    match run session "ROLLBACK" with
    | Ok () -> ()
    | Error (#Caqti_error.call_or_retrieve as error) ->
      session.usable <- false;
      Logger.warn "Db: ROLLBACK failed, closing the connection: %s" (Db_error.to_string error)
  end;
  session.transaction <- None

let in_transaction session ?isolation f =
  match
    let* transaction = begin_transaction session ?isolation Kirin in
    let* result = f () in
    let* () = commit_transaction session transaction in
    Ok result
  with
  | Ok _ as ok -> ok
  | Error _ as error ->
    roll_back session;
    error
  | exception exn ->
    let bt = Printexc.get_raw_backtrace () in
    roll_back session;
    Printexc.raise_with_backtrace exn bt

(* {1 The time limit of the server} *)

(* [seconds] in a unit of which [per_second] make a second, as a whole number. *)
let whole seconds ~per_second ~no_limit =
  if seconds = infinity then no_limit
  else max 1 (int_of_float (Float.ceil (seconds *. per_second)))

let limit_statements session seconds =
  let (module C) = session.raw in
  let set scope =
    execute session
      (Printf.sprintf "SET %s statement_timeout = %d" scope
         (whole seconds ~per_second:1000.0 ~no_limit:0))
  in
  let for_session result =
    Result.map (fun () -> session.statement_timeout <- seconds) result
  in
  match session.server, session.transaction with
  | Postgresql, Some transaction ->
    Result.map (fun () -> transaction.timeout <- Some seconds) (set "LOCAL")
  | Postgresql, None ->
    (* Behind a proxy that shares server connections, the setting would stay on
       one of them and reach other clients. *)
    for_session (if session.prepared_statements then set "SESSION" else Ok ())
  | Sqlite, (None | Some _) -> for_session (Ok ())
  | Other, (None | Some _) ->
    for_session
      (statement session
         ~query:(fun () -> "SET statement timeout")
         (fun () -> C.set_statement_timeout (if seconds = infinity then None else Some seconds)))

let settle session =
  Eio.Cancel.protect @@ fun () ->
  roll_back session;
  let fit () =
    (session.statement_timeout = session.default_timeout
     || Result.is_ok (limit_statements session session.default_timeout))
    && (Option.is_some session.answered_at || Result.is_ok (ping session))
  in
  if reusable session && not (fit ()) then session.usable <- false

(* {1 What a caller must not send} *)

(* The text of a query, with [?] where a value goes. *)
let rec text_of : Caqti_query.t -> string = function
  | L text -> text
  | S parts -> String.concat "" (List.map text_of parts)
  | P _ | V _ | Q _ -> ";"
  | other -> Caqti_query.show other

(* Why [query] is not sent, if there is a reason. kirin has to know when a
   transaction is open, or the next caller gets the connection with it. *)
let objection session query =
  let reason dialect =
    match Kirin_sql_script.request dialect (text_of query), session.transaction with
    | One Ordinary, (None | Some _) | One Savepoint, Some _ | One Outside_transaction, None -> None
    | One Transaction_control, (None | Some _) ->
      Some
        "kirin starts and ends transactions: use Kirin.Db.transaction, or start, commit and \
         rollback of the connection"
    | One Savepoint, None -> Some "a savepoint needs a transaction"
    | One Outside_transaction, Some _ -> None
    | Several, (None | Some _) -> Some "a request holds one statement, and this one has several"
  in
  match session.server with
  | Postgresql -> reason Kirin_sql_script.Postgresql
  | Sqlite -> reason Kirin_sql_script.Sqlite
  | Other -> None

(* {1 The connection for the caller} *)

let connection session : (module CONNECTION) =
  let (module C) = session.raw in
  (module struct
    include C

    let send request call =
      let request = if session.prepared_statements then request else once request in
      let query () = Format.asprintf "%a" Caqti_request.pp request in
      match objection session (Caqti_request.query request C.driver_info) with
      | Some reason -> failed session ~query reason
      | None -> statement session ~query (fun () -> call request)

    let call ~f request x = send request (fun request -> C.call ~f request x)
    let exec request x = send request (fun request -> C.exec request x)

    let exec_with_affected_count request x =
      send request (fun request -> C.exec_with_affected_count request x)

    let find request x = send request (fun request -> C.find request x)
    let find_opt request x = send request (fun request -> C.find_opt request x)
    let fold request f x acc = send request (fun request -> C.fold request f x acc)
    let collect_list request x = send request (fun request -> C.collect_list request x)
    let rev_collect_list request x = send request (fun request -> C.rev_collect_list request x)

    let fold_s request f x acc =
      let* rows = collect_list request x in
      List.fold_left
        (fun acc row ->
          let* acc = acc in
          f row acc)
        (Ok acc) rows

    let iter_s request f x = fold_s request (fun row () -> f row) x ()

    let populate ~table ~columns row_type rows =
      match session.server with
      | Postgresql ->
        statement session
          ~query:(fun () -> "COPY " ^ table)
          (fun () -> C.populate ~table ~columns row_type rows)
      | Sqlite | Other ->
        (* Caqti does this too, but fails in a transaction, and leaves its own
           one open when a row is refused. *)
        let request = insert_into ~table ~columns row_type in
        let insert () = Caqti_eio.Stream.iter_s ~f:(fun row -> exec request row) rows in
        if transaction_is_open session then insert () else in_transaction session insert

    let deallocate request =
      if session.prepared_statements then
        statement session
          ~query:(fun () -> Format.asprintf "DEALLOCATE %a" Caqti_request.pp request)
          (fun () -> C.deallocate request)
      else Ok ()

    let set_statement_timeout seconds =
      match limit_statements session (Option.value seconds ~default:infinity) with
      | Ok () -> Ok ()
      | Error (#Caqti_error.call as error) -> Error error
      | Error ((`Decode_rejected _ | `Response_failed _) as error) ->
        (* Errors about rows, of which there are none. Caqti's type leaves them
           out here. *)
        failed session ~query:(fun () -> "SET statement_timeout") (Db_error.to_string error)

    let start () = Result.map ignore (begin_transaction session Caller)

    let to_end () =
      match session.transaction with
      | Some ({ owner = Caller; _ } as transaction) -> transaction
      | Some { owner = Kirin; _ } ->
        invalid_arg "Kirin.Db: kirin ends this transaction when its function returns"
      | None -> invalid_arg "Kirin.Db: no transaction was started"

    let commit () = commit_transaction session (to_end ())

    let rollback () =
      ignore (to_end () : transaction);
      roll_back session;
      Ok ()

    let with_transaction f = in_transaction session f
    let validate () = Result.is_ok (ping session)
    let disconnect () = session.reusable <- false
  end)

(* {1 Opening} *)

(* When a connection breaks, Caqti connects again and repeats the statement,
   unless it believes that a transaction is open. The repeated statement then
   runs without its transaction, and a repeated COMMIT reports success although
   nothing was stored. So make Caqti believe it for good: [start] sets its mark,
   and a COMMIT that does not come from [commit] does not remove it. *)
let forbid_reconnecting session =
  let (module C) = session.raw in
  let run sql = C.exec (command sql) () in
  exchange session
    ~query:(fun () -> "BEGIN")
    ~within:session.connect_timeout
    (fun () ->
      if session.prepared_statements || session.usable then
        let* () = C.start () in
        run "COMMIT"
      else
        (* [start] prepares its BEGIN under a name and then runs it. A proxy that
           shares server connections keeps the same one for both only in a
           transaction. The name has to go afterwards: the next client on that
           server connection would find it taken. A proxy that translates names
           refuses this, and COMMIT ends the failed transaction. The server logs
           a warning about the second BEGIN. *)
        let* () = run "BEGIN" in
        let* () = C.start () in
        ignore
          (C.deallocate Caqti_request.Infix.((Caqti_type.unit ->. Caqti_type.unit) "BEGIN")
           : (unit, Caqti_error.call) result);
        run "COMMIT")

let set_up session =
  match session.server with
  | Sqlite | Other -> Ok ()
  | Postgresql ->
    let* () = forbid_reconnecting session in
    limit_statements session session.default_timeout

(* The limits that a driver takes from the URI. *)
let with_limits server uri ~connect_timeout ~statement_timeout =
  let set name value =
    Uri.add_query_param' (Uri.remove_query_param uri name) (name, string_of_int value)
  in
  match server with
  | Postgresql when Uri.get_query_param uri "connect_timeout" <> None -> uri
  | Postgresql -> set "connect_timeout" (whole connect_timeout ~per_second:1.0 ~no_limit:0)
  | Sqlite ->
    (* SQLite reads a C int. *)
    let no_limit = Int32.to_int Int32.max_int in
    set "busy_timeout" (whole statement_timeout ~per_second:1000.0 ~no_limit)
  | Other -> uri

let connect ~sw ~env ~connect_timeout ~statement_timeout ~prepared_statements uri =
  let server = server_of_uri uri in
  let clock = env#mono_clock in
  let refused text = Error (Caqti_error.connect_failed ~uri (Caqti_error.Msg text)) in
  let log_in () =
    within clock (limit server connect_timeout) (fun () ->
      Caqti_eio_unix.connect ~sw ~stdenv:env
        (with_limits server uri ~connect_timeout ~statement_timeout))
  in
  try
    match log_in () with
    | Error `Timeout -> refused (Printf.sprintf "no answer within %g seconds" connect_timeout)
    | Ok (Error _ as error) -> error
    | Ok (Ok raw) ->
      let session =
        {
          raw; server; uri; clock; connect_timeout; prepared_statements;
          default_timeout = statement_timeout; statement_timeout; usable = true; reusable = true;
          transaction = None; answered_at = None;
        }
      in
      (match set_up session with
       | Ok () -> Ok session
       | Error error -> Error (`Post_connect error))
  with
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | exn ->
    (* The PostgreSQL driver raises when the server closes a connection that it
       has just accepted. *)
    refused ("the driver raised " ^ Printexc.to_string exn)
