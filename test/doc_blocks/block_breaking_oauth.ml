(* Breaking oauth *)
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
let find_or_add_user { Kirin_auth.Oauth2.issuer = _; subject = _; email = _; name = _; picture = _; claims = _ } = 1
let client_id = "" and client_secret = ""

end
open P2
open Kirin_auth


let google =
  Oauth2.google
    { id = client_id; secret = client_secret;
      redirect_uri = "https://app.example.com/login/done" }

let log_in _req = Oauth2.start google

let logged_in ~http req =
  Oauth2.finish ~http google req (function
    | Ok { identity; _ } ->
      Session.start sessions req { user_id = find_or_add_user identity }
        (Kirin.redirect "/account")
    | Error (Denied | Not_started) -> Kirin.redirect "/login"
    | Error error ->
      Kirin.Logger.error "Login with Google: %s" (Oauth2.error_message error);
      Kirin.text ~status:`Bad_gateway "Google does not answer. Please try again later")

  end in
  ()
