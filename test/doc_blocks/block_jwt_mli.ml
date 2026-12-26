(* jwt.mli *)
let _block () =
  let module Block = struct
module P0 = struct
open Kirin_auth

end
open P0
open Kirin_auth

open Kirin_auth

let key = Jwt.hs256 (Sys.getenv "JWT_KEY")
let issuer = "https://example.com" and audience = "https://api.example.com"

let token_for user_id =
  Jwt.sign key ~issuer ~audience ~valid_for:3600 [ ("sub", `String user_id) ]

type caller = { user_id : string; admin : bool }

let caller =
  Kirin.Schema.(
    obj
      (let+ user_id = field "sub" (string ~min_length:1 ())
       and+ admin = field ~default:false "admin" bool in
       { user_id; admin }))

let check =
  Auth.bearer (fun token ->
    Jwt.verify [ key ] ~issuer ~audience caller token
    |> Result.map_error (fun error ->
         Kirin.Logger.info "A token was refused: %s" (Jwt.error_message error);
         Auth.Unknown))

  end in
  ()
