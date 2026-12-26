(* API remember me *)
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
open Kirin_auth

let day = 24 * 60 * 60

let remembered =
  Session.create ~store ~idle:(30 * day) ~lifetime:(90 * day)
    ~cookie:(Kirin.Cookie.make ~max_age:(90 * day) "__Host-remembered")
    ~to_json schema "remembered login"

let login = Auth.first [ Session.check sessions; Session.check remembered ]

(* The other one ends, or the browser would have two logins, maybe of two people. *)
let log_in user ~remember req =
  let wanted, other = if remember then (remembered, sessions) else (sessions, remembered) in
  Kirin.redirect ~status:`See_other "/account"
  |> Session.stop other req
  |> Session.start wanted req { user_id = user.id }

let log_out req =
  Kirin.redirect ~status:`See_other "/"
  |> Session.stop sessions req
  |> Session.stop remembered req
let _ = [ log_in { id = 1; name = "ann" } ~remember:true; log_out; Auth.require login with_user ]

  end in
  ()
