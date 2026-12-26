(** What only PostgreSQL has.

    Add [kirin.postgresql] to the [libraries] of your executable. It brings the
    driver, [caqti-driver-postgresql], with it. [kirin] itself links no driver,
    so it cannot look into the errors of one. *)

val sqlstate : [> Kirin.Db.error ] -> string option
(** The code of five characters by which PostgreSQL tells its errors apart, such
    as ["23505"] for a duplicate key. Its documentation has
    {{:https://www.postgresql.org/docs/current/errcodes-appendix.html}the list}.
    [None] if the error is not PostgreSQL's answer to a statement.

    ["40001"] and ["40P01"] mean that the transaction got in the way of another
    one and can succeed when it runs again from its start:
    {[
      let rec serializable ?(attempts = 3) db f =
        match Kirin.Db.transaction db ~isolation:Kirin.Db.Serializable f with
        | Error error
          when attempts > 1
               && List.mem (Kirin_postgresql.sqlstate error) [ Some "40001"; Some "40P01" ] ->
          serializable ~attempts:(attempts - 1) db f
        | result -> result
    ]}
    What [f] does outside of the database, such as sending a mail, then happens
    more than once. *)
