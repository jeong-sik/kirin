(** The stores of [Kirin_auth.Session_store]. Every store has to pass the first group.
    See {!Db_support} for the databases. *)

open Alcotest
open Auth_support
open Db_support
module Store = Kirin_auth.Session_store
module Migrate = Kirin.Migrate

let stored = function
  | Ok value -> value
  | Error why -> failf "the store cannot answer: %s" why

let entry : Store.entry testable =
  testable
    (fun ppf { Store.value; version; expires_at } ->
      Fmt.pf ppf "%S, version %d, until %d" value version expires_at)
    ( = )

let first = { Store.value = {|{"n":1}|}; version = 1; expires_at = 1000 }
let second = { Store.value = {|{"n":"둘"}|}; version = 2; expires_at = 2000 }
let find (store : Store.t) key = stored (store.find key)
let add (store : Store.t) ?(now = 0) key entry = stored (store.add ~now key entry)

(* {1 What every store does} *)

let test_one_entry store =
  let check_entry = check (option entry) in
  check_entry "nobody" None (find store "a");
  add store "a" first;
  add store "b" second;
  check_entry "one" (Some first) (find store "a");
  check_entry "another one" (Some second) (find store "b");
  stored (store.remove "a");
  check_entry "removed" None (find store "a");
  check_entry "the other one stays" (Some second) (find store "b");
  stored (store.remove "a")

let test_replace store =
  add store "a" first;
  let replace key ~version entry = stored (store.Store.replace key ~version entry) in
  check bool "nobody" false (replace "b" ~version:1 second);
  check (option entry) "and nobody is added" None (find store "b");
  check bool "the version that is there" true (replace "a" ~version:1 second);
  check (option entry) "after it" (Some second) (find store "a");
  check bool "the version of before" false (replace "a" ~version:1 first);
  check bool "one that never was" false (replace "a" ~version:3 first);
  check (option entry) "still the same" (Some second) (find store "a");
  stored (store.remove "a");
  check bool "removed" false (replace "a" ~version:2 first);
  check (option entry) "it does not come back" None (find store "a")

let test_expired store =
  add store "over" { first with expires_at = 100 };
  add store "not yet" { first with expires_at = 101 };
  add store ~now:100 "new" second;
  check (option entry) "over" None (find store "over");
  check bool "not yet" true (Option.is_some (find store "not yet"));
  check bool "the new one" true (Option.is_some (find store "new"))

(* The time at which it expires has moved, before the store looks for it. *)
let test_prolonged store =
  add store "a" { first with expires_at = 100 };
  check bool "prolonged" true (stored (store.replace "a" ~version:1 { first with expires_at = 300 }));
  add store ~now:200 "b" second;
  check bool "it is still there" true (Option.is_some (find store "a"));
  add store ~now:300 "c" second;
  check bool "now it is over" false (Option.is_some (find store "a"))

(* Two requests read a number, add one, and store it if nobody was faster. *)
let count_up (store : Store.t) times =
  let rec once () =
    let { Store.value; version; expires_at } = Option.get (find store "n") in
    let next =
      { Store.value = string_of_int (int_of_string value + 1); version = version + 1; expires_at }
    in
    if not (stored (store.replace "n" ~version next)) then once ()
  in
  for _ = 1 to times do once () done

let zero = { Store.value = "0"; version = 0; expires_at = 1000 }

let check_count store expected =
  check (option entry) "every change counts"
    (Some { zero with value = string_of_int expected; version = expected })
    (find store "n")

let test_fibers store =
  add store "n" zero;
  Eio.Fiber.all (List.init 4 (fun _ () -> count_up store 25));
  check_count store 100

module Auth = Kirin_auth.Auth
module Session = Kirin_auth.Session

(* Two kinds of sessions with the same data. A client can send the id of one in the cookie
   of the other. *)
let test_two_kinds store =
  let kind ?(cookie = "__Host-session") purpose =
    Session.create ~clock:(at 1000.) ~store ~idle:600 ~lifetime:3600
      ~cookie:(Kirin.Cookie.make cookie)
      ~to_json:(fun name -> `String name)
      Kirin.Schema.(string ())
      purpose
  in
  let with_id cookie id = Kirin.Request.make `POST "/" ~headers:[ "cookie", cookie ^ "=" ^ id ] in
  let text = Kirin.Response.body_to_string and answer name = Kirin.text (Option.value name ~default:"nobody") in
  let who sessions req = text (Auth.optional (Session.check sessions) (fun name _ -> answer name) req) in
  let resets = kind ~cookie:"__Host-reset" "reset" in
  let id =
    let resp = Session.start resets (Kirin.Request.make `POST "/") "ann" (Kirin.text "") in
    match Cookie_jar.headers (Cookie_jar.receive (Cookie_jar.empty ~https:true) resp) "/" with
    | [ (_, cookie) ] -> List.nth (String.split_on_char '=' cookie) 1
    | headers -> failf "%d Cookie headers" (List.length headers)
  in
  let own = with_id "__Host-reset" id in
  check string "where it belongs" "ann" (who resets own);
  let logins = kind "login" and moved = with_id "__Host-session" id in
  let checked = who logins moved in
  let updated = text (Session.update logins moved (fun name -> name ^ "!", name) answer) in
  ignore (Session.stop logins moved (Kirin.text ""));
  let afterwards = who resets own in
  check (list (pair string string)) "the id of another kind"
    [ "check", "nobody"; "update", "nobody"; "after a stop, where it belongs", "ann" ]
    [ "check", checked; "update", updated; "after a stop, where it belongs", afterwards ];
  (* The two purposes and ids are the same text when they are put together. *)
  let longer = kind ("reset" ^ String.sub id 0 1) in
  check string "a purpose that is longer by a letter" "nobody"
    (who longer (with_id "__Host-session" (String.sub id 1 (String.length id - 1))))

(* {1 In memory} *)

let in_memory f () = f (Store.memory ())

let test_domains () =
  let store = Store.memory () and times = 20_000 in
  add store "n" zero;
  let domains = List.init 2 (fun _ -> Domain.spawn (fun () -> count_up store times)) in
  List.iter Domain.join domains;
  check_count store (2 * times)

let test_full () =
  let store = Store.memory ~max_sessions:3 () in
  let until expires_at = { first with expires_at } in
  add store "30" (until 30);
  add store "10" (until 10);
  add store "20" (until 20);
  let keys () = List.filter (fun key -> Option.is_some (find store key)) [ "10"; "20"; "30"; "40" ] in
  let warning = "memory is full" in
  let log = logged (fun () -> add store ~now:5 "40" (until 40)) in
  check (list string) "without the first one to expire" [ "20"; "30"; "40" ] (keys ());
  check bool "it says so" true (contains log warning);
  let log = logged (fun () -> add store ~now:20 "10" (until 60)) in
  check (list string) "one had expired" [ "10"; "30"; "40" ] (keys ());
  check bool "nobody was pushed out" false (contains log warning)

(* A night has passed. *)
let test_many_expired () =
  let store = Store.memory ~max_sessions:100 () in
  for i = 1 to 100 do add store (string_of_int i) first done;
  for i = 1 to 100 do add store ~now:1000 (Printf.sprintf "new %d" i) second done;
  let is_there key = Option.is_some (find store key) in
  check bool "no old one is left" false (List.exists is_there (List.init 100 (fun i -> string_of_int (i + 1))));
  check bool "every new one is there" true
    (List.for_all is_there (List.init 100 (fun i -> Printf.sprintf "new %d" (i + 1))))

let test_max_sessions () =
  match Store.memory ~max_sessions:0 () with
  | exception Invalid_argument _ -> ()
  | (_ : Store.t) -> fail "a store for nobody"

(* {1 In a database} *)

let with_database f backend () =
  with_uri backend @@ fun uri ->
  in_event_loop @@ fun _ env ->
  Eio.Switch.run @@ fun sw ->
  let connect () = ok (Db.connect ~sw ~env ~config:(config_for backend Db.default_config) uri) in
  f (connect ()) connect

let make_table db =
  match Migrate.up db [ Store.migration ~version:7 ] with
  | Ok versions -> check (list int) "applied" [ 7 ] versions
  | Error failure -> fail (Migrate.failure_to_string failure)

let in_database f =
  with_database (fun db _ ->
    make_table db;
    f (Store.database db))

let test_shared =
  with_database (fun db connect ->
    make_table db;
    add (Store.database db) "a" first;
    check (option entry) "another program" (Some first) (find (Store.database (connect ())) "a"))

let test_removed_in_parts =
  with_database (fun db _ ->
    make_table db;
    let execute sql = ok (Db.use db (fun (module C) -> C.exec (command sql) ())) in
    execute
      "INSERT INTO kirin_sessions (id, value, version, expires_at) \
       WITH RECURSIVE n (x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM n WHERE x < 1500) \
       SELECT 'old' || x, '{}', 1, 10 FROM n";
    let count () =
      ok (Db.use db (fun (module C) -> C.find (one_int "SELECT count(*) FROM kirin_sessions") ()))
    in
    let store = Store.database db in
    add store ~now:10 "a" first;
    check int "a thousand are gone" 501 (count ());
    add store ~now:10 "b" first;
    check int "and then the others" 2 (count ()))

let test_no_table =
  with_database (fun db _ ->
    let store = Store.database db in
    let fails what result = check bool what true (Result.is_error result) in
    fails "find" (store.find "a");
    fails "add" (store.add ~now:0 "a" first);
    fails "replace" (store.replace "a" ~version:1 first);
    fails "remove" (store.remove "a"))

(* Applications hold the checksum of this text in their database, and refuse to start
   when it has changed. *)
let test_migration_text () =
  let migration = Store.migration ~version:1 in
  check string "checksum" "af0a98b5dbd25a14e73241c6c7546dfb" migration.checksum;
  check string "name" "kirin_sessions" migration.name

(* {1 With sessions} *)

(* The program is started again, or another one serves the next request. *)
let test_sessions =
  with_database (fun db connect ->
    make_table db;
    let sessions db =
      Session.create ~clock:(at 1000.) ~store:(Store.database db) ~idle:600 ~lifetime:3600
        ~to_json:(fun name -> `String name)
        Kirin.Schema.(string ())
        "login"
    in
    let here = sessions db and there = sessions (connect ()) in
    let name = "앤 \"O'Neil\"" in
    let resp = Session.start here (Kirin.Request.make `POST "/login") name (Kirin.text "") in
    let jar = Cookie_jar.receive (Cookie_jar.empty ~https:true) resp in
    let req = Kirin.Request.make `GET "/" ~headers:(Cookie_jar.headers jar "/") in
    let check_name what wanted sessions =
      let resp = Auth.require (Session.check sessions) (fun name _ -> Kirin.text name) req in
      check string what wanted (Kirin.Response.body_to_string resp)
    in
    check_name "here" name here;
    check_name "there" name there;
    ignore (Session.update there req (fun name -> name ^ "!", ()) (fun _ -> Kirin.text ""));
    check_name "changed there" (name ^ "!") here;
    ignore (Session.stop here req (Kirin.text ""));
    check_name "ended here" "You have to log in first" there)

let every_store =
  [
    "one entry", test_one_entry;
    "replace", test_replace;
    "expired", test_expired;
    "prolonged", test_prolonged;
    "two kinds of sessions", test_two_kinds;
  ]

let on_databases name test =
  List.map
    (fun (database, backend) -> test_case (name ^ ", " ^ database) `Quick (test backend))
    [
      "SQLite in memory", Sqlite_memory;
      "SQLite", Sqlite_file;
      "PostgreSQL", Postgres;
      "PostgreSQL, not prepared", Postgres_unprepared;
      "PgBouncer", Pgbouncer;
    ]

let () =
  run "Kirin_auth.Session_store"
    [
      ( "in memory",
        List.map (fun (name, test) -> test_case name `Quick (in_memory test)) every_store
        @ [
            test_case "two domains" `Quick test_domains;
            test_case "full" `Quick test_full;
            test_case "many have expired" `Quick test_many_expired;
            test_case "max_sessions" `Quick test_max_sessions;
          ] );
      ( "in a database",
        List.concat_map
          (fun (name, test) -> on_databases name (in_database test))
          (every_store @ [ "at the same time", test_fibers ])
        @ on_databases "removed in parts" test_removed_in_parts
        @ on_databases "no table" test_no_table
        @ [
            test_case "shared, SQLite" `Quick (test_shared Sqlite_file);
            test_case "shared, PostgreSQL" `Quick (test_shared Postgres);
            test_case "sessions, SQLite" `Quick (test_sessions Sqlite_file);
            test_case "sessions, PostgreSQL" `Quick (test_sessions Postgres);
            test_case "the text of the migration" `Quick test_migration_text;
          ] );
    ]
