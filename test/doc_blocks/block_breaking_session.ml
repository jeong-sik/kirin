(* Breaking session *)
let _block () =
  let module Block = struct
module P0 = struct
open Kirin_auth
open Kirin_auth

type user = { id : string; name : string }
let page (_ : string) = Kirin.text ""
let handler (_ : Kirin.Request.t) = Kirin.text ""
let nobody_or_user (_ : _ option) (_ : Kirin.Request.t) = Kirin.text ""
let with_user _ (_ : Kirin.Request.t) = Kirin.text ""

end
open P0
open Kirin_auth


type login = { user_id : string }

let sessions =
  Session.create
    ~store:(Session_store.memory ())
    ~idle:(30 * 60)
    ~lifetime:(12 * 60 * 60)
    ~to_json:(fun { user_id } -> `Assoc [ ("user_id", `String user_id) ])
    Kirin.Schema.(
      obj
        (let+ user_id = field "user_id" (string ()) in
         { user_id }))
    "login"

let log_in user req =
  Session.start sessions req { user_id = user.id } (Kirin.redirect "/account")

let log_out req = Session.stop sessions req (Kirin.redirect "/")
let account { user_id } _req = Kirin.text ("You are " ^ user_id)

let app =
  Kirin.router
    [ Kirin.get "/account" (Auth.require ~login:"/login" (Session.check sessions) account) ]

  end in
  ()
