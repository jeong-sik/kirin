(* API access 1-3 *)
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

type role = Member | Admin
type user = { id : int; name : string; role : role }

let find_user id = if id = 1 then Some { id; name = "ann"; role = Admin } else None

let home (_ : user option) (_ : Kirin.Request.t) = Kirin.text ""
let add_article (_ : user) (_ : Kirin.Request.t) = Kirin.text ""
let login_form = handler
let dashboard = handler
let users = handler
(* The session has the id, and [find_user] looks into the database. *)
let known user_id = Option.to_result (find_user user_id) ~none:Auth.Unknown
let user = Session.check sessions |> Auth.and_then (fun { user_id } -> known user_id)
let admin = Auth.only (fun user -> user.role = Admin) user

let account user _req = Kirin.text ("Hello " ^ user.name)

let routes =
  [ Kirin.get "/" (Auth.optional user home);
    Kirin.get "/account" (Auth.require ~login:"/login" user account);
    Kirin.post "/articles" (Auth.require admin add_article) ]

module Second = struct
let get path rule handler = Kirin.get path (rule handler)
let post path rule handler = Kirin.post path (rule handler)

let routes =
  [ get "/" (Auth.optional user) home;
    get "/login" Auth.everyone login_form;
    get "/account" (Auth.require ~login:"/login" user) account;
    post "/articles" (Auth.require admin) add_article ]

end
module Third = struct
let admins_only handler = Auth.require admin (fun _admin -> handler)

let admin_routes =
  Kirin.scope "/admin" [ admins_only ]
    [ Kirin.get "/dashboard" dashboard; Kirin.get "/users" users ]

end

  end in
  ()
