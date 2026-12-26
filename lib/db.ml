module type CONNECTION = Caqti_eio.CONNECTION

type connection = (module CONNECTION)

type config = {
  max_size : int;
  idle_timeout : float;
  acquire_timeout : float;
  connect_timeout : float;
  statement_timeout : float;
  prepared_statements : bool;
}

let default_config = {
  max_size = 10;
  idle_timeout = 300.0;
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
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  connect_timeout : float;
}

let safe_uri = Db_error.safe_uri

let error_to_string : [< error ] -> string = function
  | `Pool_timeout -> "no database connection came free in time"
  | `Pool_closed -> "the database connections are closed"
  | #Caqti_error.t as error -> Db_error.to_string error

let public_message : [< error ] -> string = function
  | `Pool_timeout -> "The database is busy. Please try again later."
  | `Pool_closed -> "The server is shutting down."
  | #Caqti_error.load_or_connect -> "The database is not available."
  | #Caqti_error.call_or_retrieve -> "The database could not process the request."

(* {1 Connections} *)

type 'a outcome = Returned of 'a | Raised of exn * Printexc.raw_backtrace

(* Lend a session to [f]. The pool closes a connection when it sees an
   exception. Whether that is needed is for [settle] to say, so an exception of
   [f] passes the pool as a value. *)
let with_session (type a) db (f : Db_session.t -> a) =
  let exception Unusable of a outcome in
  match
    Pool.use db.pool (fun session ->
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

let connect ~sw ~env ?(config = default_config) uri =
  if
    not
      (config.max_size >= 1 && config.idle_timeout > 0.0 && config.acquire_timeout >= 0.0
       && config.connect_timeout > 0.0 && config.statement_timeout > 0.0)
  then
    invalid_arg
      "Kirin.Db.connect: max_size must be at least 1, acquire_timeout at least 0, and the other \
       times positive";
  let uri = Uri.of_string uri in
  let server = Db_session.server_of_uri uri in
  let open_session ~sw =
    Db_session.connect ~sw ~env ~connect_timeout:config.connect_timeout
      ~statement_timeout:config.statement_timeout
      ~prepared_statements:config.prepared_statements uri
  in
  let pool =
    let max_size, idle_timeout =
      match server with
      | Sqlite -> 1, infinity
      | Postgresql | Other -> config.max_size, config.idle_timeout
    in
    Pool.create ~sw ~clock:env#clock ~max_size ~idle_timeout
      ~acquire_timeout:config.acquire_timeout ~check:Db_session.still_works open_session
  in
  let db = { pool; server; clock = env#clock; connect_timeout = config.connect_timeout } in
  Result.map (fun () -> db) (with_session db ignore)

let stats db = Pool.stats db.pool
let server db = db.server
let clock db = db.clock

let flatten = function
  | Ok result -> result
  | Error error -> Error (error : error :> [> error ])

let use db f =
  flatten
    (with_session db (fun session ->
       let result = f (Db_session.connection session) in
       if Result.is_ok result && Db_session.transaction_is_open session then
         invalid_arg "Kirin.Db.use: the function returned Ok and left a transaction open";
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
    Logger.warn "Db.health_check: %s" reason;
    Health.Unhealthy "The database does not answer"
  in
  match
    Eio.Time.with_timeout db.clock db.connect_timeout (fun () ->
      Ok (flatten (with_session db Db_session.ping)))
  with
  | Ok (Ok ()) -> Health.Healthy
  | Ok (Error error) -> unhealthy (error_to_string error)
  | Error `Timeout -> unhealthy (error_to_string `Pool_timeout)
