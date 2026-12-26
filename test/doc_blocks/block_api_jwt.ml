(* API jwt *)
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
type role = Member | Admin
type user = { id : int; name : string; role : role }

let find_user id = if id = 1 then Some { id; name = "ann"; role = Admin } else None
let known user_id = Option.to_result (find_user user_id) ~none:Auth.Unknown

end
open P2
open Kirin_auth

let key = Jwt.hs256 (Sys.getenv "JWT_KEY")
let issuer = "https://example.com"
let audience = "https://example.com/api"

let token_for user =
  Jwt.sign key ~issuer ~audience ~valid_for:3600 [ ("user_id", `Int user.id) ]

let by_token =
  Auth.bearer (fun token ->
    match
      Jwt.verify [ key ] ~issuer ~audience Kirin.Schema.(obj (field "user_id" (int ()))) token
    with
    | Ok user_id -> known user_id
    | Error error ->
      Kirin.Logger.info "A token was refused: %s" (Jwt.error_message error);
      Error Auth.Unknown)

  end in
  ()
