(* auth.mli *)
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

open Kirin_auth

type role = Member | Admin
type user = { id : int; name : string; role : role }

let find_user id = if id = 1 then Some { id; name = ""; role = Member } else None
let publish (_ : user) = handler
let home = handler
(* [sessions] is a [Session.t], and [find_user] looks into the database. *)
let user =
  Session.check sessions
  |> Auth.and_then (fun { user_id } ->
       match find_user user_id with
       | Some user -> Ok user
       | None -> Error Auth.Unknown)

let admin = Auth.only (fun user -> user.role = Admin) user

let account user _req = Kirin.text ("Hello " ^ user.name)

let routes =
  [ Kirin.get "/account" (Auth.require ~login:"/login" user account);
    Kirin.post "/articles" (Auth.require admin publish) ]

module Second = struct
let get path rule handler = Kirin.get path (rule handler)

let routes =
  [ get "/" Auth.everyone home;
    get "/account" (Auth.require ~login:"/login" user) account ]

end

  end in
  ()
