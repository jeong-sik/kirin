(** PostgreSQL and SQLite.

    The functions for a database are here, and a program gives the module a shorter
    name: [module Db = Kirin_db]. There are two more modules:

    - {!Migrate} changes the schema of a database, step by step;
    - {!Session_store} keeps the sessions of [Kirin_auth.Session] in a table.

    @status stable *)

include module type of struct include Db end

module Migrate = Migrate
module Session_store = Session_store
