(* Breaking jwt *)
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


let key = Jwt.hs256 (Sys.getenv "JWT_KEY")
let issuer = "https://example.com" and audience = "https://api.example.com"
let token user = Jwt.sign key ~issuer ~audience ~valid_for:3600 [ ("sub", `String user.id) ]

let user_of token =
  Jwt.verify [ key ] ~issuer ~audience Kirin.Schema.(obj (field "sub" (string ()))) token
  |> Result.to_option

  end in
  ()
