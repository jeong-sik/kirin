let sqlstate = function
  | `Request_failed ({ msg; _ } : Caqti_error.query_error)
  | `Response_failed ({ msg; _ } : Caqti_error.query_error) ->
    (match msg with
     (* libpq has errors of its own, about the connection. They have no code. *)
     | Caqti_driver_postgresql.Result_error_msg { sqlstate; _ } when sqlstate <> "" ->
       Some sqlstate
     | _ -> None)
  | _ -> None
