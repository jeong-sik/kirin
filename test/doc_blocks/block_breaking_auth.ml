(* Breaking auth *)
let _block () =
  let module Block = struct
module P0 = struct
open Kirin_auth
open Kirin_auth
let key = Jwt.hs256 "" and issuer = "" and audience = ""
let add_user _ (_ : Kirin.Request.t) = Kirin.text ""

end
open P0
open Kirin_auth


type role = Member | Admin
type caller = { user_id : string; role : role }

let caller =
  let schema =
    Kirin.Schema.(
      obj
        (let+ user_id = field "sub" (string ~min_length:1 ())
         and+ role = field "role" (enum [ ("member", Member); ("admin", Admin) ]) in
         { user_id; role }))
  in
  Auth.bearer (fun token ->
    Jwt.verify [ key ] ~issuer ~audience schema token
    |> Result.map_error (fun error ->
         Kirin.Logger.info "A token was refused: %s" (Jwt.error_message error);
         Auth.Unknown))

let admin = Auth.only (fun { role; _ } -> role = Admin) caller
let me { user_id; _ } _req = Kirin.text user_id

let routes =
  [ Kirin.get "/api/me" (Auth.require caller me);
    Kirin.post "/api/users" (Auth.require admin add_user) ]

  end in
  ()
