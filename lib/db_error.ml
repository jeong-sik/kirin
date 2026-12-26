(* Parameters of libpq that hold a password. *)
let secret_parameters = [ "password"; "sslpassword" ]

let safe_uri uri =
  List.fold_left Uri.remove_query_param (Uri.with_userinfo uri None) secret_parameters

let driver_library uri =
  match Uri.scheme uri with
  | Some "postgres" -> "caqti-driver-postgresql"  (* the short name of the same scheme *)
  | Some scheme -> "caqti-driver-" ^ scheme
  | None -> "a Caqti driver"

let to_string (#Caqti_error.t as error) =
  let uri = Caqti_error.uri error in
  let text =
    match error with
    | `Load_rejected { msg; _ } ->
      Format.asprintf "%a (a database URI starts with postgresql: or sqlite3:)" Caqti_error.pp_msg
        msg
    | `Load_failed { msg; _ } ->
      Format.asprintf "no driver: add %s to the libraries of the executable (%a)"
        (driver_library uri) Caqti_error.pp_msg msg
    | `Connect_rejected { msg; _ } | `Connect_failed { msg; _ } ->
      Format.asprintf "cannot connect: %a" Caqti_error.pp_msg msg
    | `Request_failed { query; msg; _ }
    | `Response_failed { query; msg; _ }
    | `Response_rejected { query; msg; _ }
    | `Post_connect
        ( `Request_failed { query; msg; _ }
        | `Response_failed { query; msg; _ }
        | `Response_rejected { query; msg; _ } ) ->
      Format.asprintf "%a Statement: %s" Caqti_error.pp_msg msg query
    | `Encode_rejected { typ; msg; _ }
    | `Encode_failed { typ; msg; _ }
    | `Decode_rejected { typ; msg; _ }
    | `Post_connect
        ( `Encode_rejected { typ; msg; _ }
        | `Encode_failed { typ; msg; _ }
        | `Decode_rejected { typ; msg; _ } ) ->
      Format.asprintf "a value does not fit the type %a: %a" Caqti_type.pp_any typ
        Caqti_error.pp_msg msg
  in
  Printf.sprintf "%s: %s" (Uri.to_string (safe_uri uri)) text
