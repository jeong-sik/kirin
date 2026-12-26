(* README sessions *)
let _block () =
  let module Block = struct
module P0 = struct
open Kirin_auth

end
open P0
open Kirin_auth

open Kirin_auth

type login = { user_id : int }

let logins =
  Session.create
    ~store:(Session_store.memory ())  (* or [Session_store.database db] *)
    ~idle:(30 * 60)
    ~lifetime:(12 * 60 * 60)
    ~to_json:(fun { user_id } -> `Assoc [ ("user_id", `Int user_id) ])
    Kirin.Schema.(
      obj
        (let+ user_id = field "user_id" (int ()) in
         { user_id }))
    "login"

let log_in user_id req = Session.start logins req { user_id } (Kirin.redirect "/account")
let log_out req = Session.stop logins req (Kirin.redirect "/")
let account { user_id } _req = Kirin.text (Printf.sprintf "You are user %d" user_id)

let app =
  Kirin.Cross_origin.protect
    (Kirin.router
       [ Kirin.get "/account" (Auth.require ~login:"/login" (Session.check logins) account);
         Kirin.post "/logout" log_out ])

  end in
  ()
