module Health = Kirin.Health
module Pool = Kirin.Pool
module type CONNECTION = Caqti_eio.CONNECTION

type connection = (module CONNECTION)

type config = {
  max_size : int;
  idle_timeout : float;
  max_age : float;
  acquire_timeout : float;
  connect_timeout : float;
  statement_timeout : float;
  prepared_statements : bool;
}

let default_config = {
  max_size = 10;
  idle_timeout = 300.0;
  max_age = 1800.0;
  acquire_timeout = 10.0;
  connect_timeout = 5.0;
  statement_timeout = 15.0;
  prepared_statements = true;
}

type error = [ Caqti_error.t | `Pool_timeout | `Pool_closed ]

type isolation = Db_session.isolation = Read_committed | Repeatable_read | Serializable

type server = Db_session.server = Postgresql | Sqlite | Other

type t = {
  pool : (Db_session.t, Caqti_error.load_or_connect) Pool.t;
  server : server;
  clock : Eio.Time.Mono.ty Eio.Resource.t;
  max_size : int;
  connect_timeout : float;
}

let safe_uri = Db_uri.safe

let error_to_string : [< error ] -> string = function
  | `Pool_timeout ->
    "no database connection in time: all of them are in use, or a new one takes longer to open"
  | `Pool_closed -> "the database connections are closed"
  | #Caqti_error.t as error -> Db_error.to_string error

let public_message : [< error ] -> string = function
  | `Pool_timeout -> "The database takes too long. Please try again later."
  | `Pool_closed -> "The server is shutting down."
  | #Caqti_error.load_or_connect -> "The database is not available."
  | #Caqti_error.call_or_retrieve -> "The database could not process the request."

(* {1 Connections} *)

let ( let* ) = Result.bind

type 'a outcome = Returned of 'a | Raised of exn * Printexc.raw_backtrace

(* Lend a session to [f]. The pool closes a connection when it sees an
   exception. Whether that is needed is for [settle] to say, so an exception of
   [f] passes the pool as a value. *)
let with_session (type a) ?acquire_timeout db (f : Db_session.t -> a) =
  let exception Unusable of a outcome in
  match
    Pool.use ?acquire_timeout db.pool (fun session ->
      let outcome =
        match f session with
        | result -> Returned result
        | exception exn -> Raised (exn, Printexc.get_raw_backtrace ())
      in
      Db_session.settle session;
      if Db_session.reusable session then outcome else raise (Unusable outcome))
  with
  | Ok (Returned result) | (exception Unusable (Returned result)) -> Ok result
  | Ok (Raised (exn, bt)) | (exception Unusable (Raised (exn, bt))) ->
    Printexc.raise_with_backtrace exn bt
  | Error Pool.Timeout -> Error `Pool_timeout
  | Error Pool.Closed -> Error `Pool_closed
  | Error (Pool.Connect error) -> Error (error :> error)

let check_config (config : config) =
  if config.max_size < 1 then invalid_arg "Kirin_db.connect: max_size must be at least 1";
  List.iter
    (fun (name, seconds) ->
      if not (seconds > 0.0) then invalid_arg ("Kirin_db.connect: " ^ name ^ " must be positive"))
    [ ("idle_timeout", config.idle_timeout); ("max_age", config.max_age);
      ("acquire_timeout", config.acquire_timeout); ("connect_timeout", config.connect_timeout);
      ("statement_timeout", config.statement_timeout) ]

(* [create] with a switch that ends together with [sw], or before that, when the
   function that comes with the result is called. *)
let on_own_switch ~sw create =
  Eio.Switch.check sw;
  let ended, set_ended = Eio.Promise.create () in
  let created, set_created = Eio.Promise.create () in
  Eio.Fiber.fork_daemon ~sw (fun () ->
    Eio.Switch.run (fun sw ->
      Eio.Promise.resolve set_created (create ~sw);
      Eio.Promise.await ended);
    `Stop_daemon);
  Eio.Promise.await created, Eio.Promise.resolve set_ended

let connect ~sw ~env ?(config = default_config) uri =
  check_config config;
  let* uri = Db_uri.of_string uri in
  let server = Db_session.server_of_uri uri in
  let clock = (env#mono_clock :> Eio.Time.Mono.ty Eio.Resource.t) in
  let caqti_env : Caqti_eio.stdenv =
    let net = (env#net :> [ `Generic ] Eio.Net.ty Eio.Resource.t) in
    let wall_clock = (env#clock :> float Eio.Time.clock_ty Eio.Resource.t) in
    object
      method net = net
      method clock = wall_clock
      method mono_clock = clock
    end
  in
  let open_session ~sw =
    Db_session.connect ~sw ~env:caqti_env ~connect_timeout:config.connect_timeout
      ~statement_timeout:config.statement_timeout
      ~prepared_statements:config.prepared_statements uri
  in
  let max_size, idle_timeout, max_age, domain_mgr =
    match server with
    | Sqlite -> 1, infinity, infinity, None
    | Postgresql | Other ->
      config.max_size, config.idle_timeout, config.max_age, Some env#domain_mgr
  in
  let pool, close =
    on_own_switch ~sw (fun ~sw ->
      Pool.create ~sw ~clock ?domain_mgr ~max_size ~idle_timeout ~max_age
        ~acquire_timeout:config.acquire_timeout ~check:Db_session.still_works
        ~pp_connect_error:(fun ppf error ->
          Format.pp_print_string ppf (Db_error.to_string error))
        open_session)
  in
  let db = { pool; server; clock; max_size; connect_timeout = config.connect_timeout } in
  (* [connect_timeout] limits the first connection. *)
  match with_session ~acquire_timeout:infinity db ignore with
  | Ok () -> Ok db
  | Error error -> close (); Error error
  | exception exn ->
    let bt = Printexc.get_raw_backtrace () in
    close ();
    Printexc.raise_with_backtrace exn bt

let stats db = Pool.stats db.pool
let server db = db.server
let clock db = db.clock
let max_size db = db.max_size

let flatten = function
  | Ok result -> result
  | Error error -> Error (error : error :> [> error ])

let use db f =
  flatten
    (with_session db (fun session ->
       let result = f (Db_session.connection session) in
       if Result.is_ok result && Db_session.transaction_is_open session then
         invalid_arg "Kirin_db.use: the function returned Ok and left a transaction open";
       result))

let transaction db ?isolation f =
  flatten
    (with_session db (fun session ->
       Db_session.in_transaction session ?isolation (fun () -> f (Db_session.connection session))))

(* {1 Requests} *)

module Request = Caqti_request
module Type = Caqti_type
module Infix = Caqti_request.Infix

let exec_req sql = Infix.(Caqti_type.unit ->. Caqti_type.unit) sql
let find_req parameters row sql = Infix.(parameters ->! row) sql
let find_opt_req parameters row sql = Infix.(parameters ->? row) sql
let collect_req parameters row sql = Infix.(parameters ->* row) sql
let ping_req = find_req Caqti_type.unit Caqti_type.int "SELECT 1"

(* {1 Health check} *)

let health_check db () =
  let unhealthy reason =
    Kirin.Logger.warn "Kirin_db.health_check: %s" reason;
    Health.Unhealthy "The database does not answer"
  in
  match flatten (with_session ~acquire_timeout:db.connect_timeout db Db_session.ping) with
  | Ok () -> Health.Healthy
  | Error error -> unhealthy (error_to_string error)
