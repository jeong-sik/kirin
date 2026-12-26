(* session.mli *)
let _block () =
  let module Block = struct
module P0 = struct
open Kirin_auth

end
open P0
open Kirin_auth

open Kirin_auth

type login = { user_id : int; team : string }

let logins =
  Session.create
    ~store:(Session_store.memory ())
    ~idle:(30 * 60)
    ~lifetime:(12 * 60 * 60)
    ~to_json:(fun { user_id; team } ->
      `Assoc [ ("user_id", `Int user_id); ("team", `String team) ])
    Kirin.Schema.(
      obj
        (let+ user_id = field "user_id" (int ())
         and+ team = field "team" (string ()) in
         { user_id; team }))
    "login"

let log_in { user_id; team } req =
  Session.start logins req { user_id; team } (Kirin.redirect "/account")

let log_out req = Session.stop logins req (Kirin.redirect "/")

let account =
  Auth.require (Session.check logins) (fun { user_id; _ } _req ->
    Kirin.text (Printf.sprintf "You are user %d" user_id))

let change_team team req =
  Session.update logins req
    (fun login -> ({ login with team }, ()))
    (fun _ -> Kirin.redirect "/account")

  end in
  ()
