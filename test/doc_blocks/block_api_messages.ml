(* API messages *)
let _block () =
  let module Block = struct
module P0 = struct
open Kirin_auth

type user = { id : int; name : string }
let page (_ : string) = Kirin.text ""
let handler (_ : Kirin.Request.t) = Kirin.text ""
let nobody_or_user (_ : _ option) (_ : Kirin.Request.t) = Kirin.text ""
let with_user _ (_ : Kirin.Request.t) = Kirin.text ""

let check_password name (_ : string) = if name = "" then None else Some { id = 1; name }
let login_page = page

end
open P0
module P1 = struct
open Kirin_auth
open Kirin_auth

type login = { user_id : int }

let store = Session_store.memory ()
let to_json { user_id } = `Assoc [ ("user_id", `Int user_id) ]

let schema =
  Kirin.Schema.(
    obj
      (let+ user_id = field "user_id" (int ()) in
       { user_id }))

let sessions =
  Session.create ~store ~idle:(30 * 60) ~lifetime:(12 * 60 * 60) ~to_json schema "login"

let log_in (name, password) req =
  match check_password name password with
  | Some user ->
    Kirin.redirect_local ~status:`See_other ~default:"/account" (Kirin.query_opt "next" req)
    |> Session.start sessions req { user_id = user.id }
  | None -> login_page "Wrong name or password."

let log_out req = Session.stop sessions req (Kirin.redirect ~status:`See_other "/")

end
open P1
module P2 = struct
open Kirin_auth
let settings_page texts = Kirin.text (String.concat ", " texts)

end
open P2
open Kirin_auth

let messages =
  Session.create ~store ~idle:(30 * 60) ~lifetime:(12 * 60 * 60)
    ~cookie:(Kirin.Cookie.make "__Host-messages")
    ~to_json:(fun texts -> `List (List.map (fun text -> `String text) texts))
    Kirin.Schema.(list (string ()))
    "messages"

let save_settings _user req =
  Session.update messages req ~initial:[]
    (fun texts -> ("Saved" :: texts, ()))
    (fun _ -> Kirin.redirect ~status:`See_other "/settings")

let settings _user req =
  Session.update messages req
    (fun texts -> ([], texts))
    (fun texts -> settings_page (Option.value texts ~default:[]))
let _ = [ Auth.require (Session.check sessions) settings; Auth.require (Session.check sessions) save_settings ]

  end in
  ()
