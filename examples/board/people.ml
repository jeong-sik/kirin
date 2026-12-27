(* Who is asking. The check of either kind finds a name.

   Here people only say who they are. An application that has to know it compares a password,
   see Kirin_auth.Password, or asks another site, see Kirin_oauth. *)

open Kirin_auth
module Schema = Kirin.Schema

let name = Schema.(field "name" (string ~min_length:1 ~max_length:40 ()))
let day = 24 * 60 * 60

(* A browser has a cookie. *)
let sessions db =
  Session.create ~store:(Kirin_db.Session_store.create db) ~idle:day ~lifetime:(7 * day)
    ~to_json:(fun name -> `Assoc [ ("name", `String name) ])
    (Schema.obj name) "board"

(* A program has a token that somebody has made on the page. *)
let by_token store =
  Auth.bearer (fun token ->
    match Store.owner_of_token store token with
    | Ok (Some name) -> Ok name
    | Ok None -> Error Auth.Unknown
    | Error error -> Error (Auth.Answer (Store.unavailable error)))
