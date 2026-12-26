(* signed.mli *)
let _block () =
  let module Block = struct
module P0 = struct
open Kirin_auth
let ask_for_a_new_password (_ : string) = Kirin.text ""

end
open P0
open Kirin_auth

let key = Kirin.Signed.key (Sys.getenv "SIGNING_KEY")
let password_reset = Kirin.Signed.make ~key ~valid_for:3600 "password reset"

let link user_id =
  "https://example.com/reset?token=" ^ Kirin.Signed.sign password_reset user_id

let reset token =
  match Kirin.Signed.verify password_reset token with
  | Ok user_id -> ask_for_a_new_password user_id
  | Error `Expired -> Kirin.html "This link is too old."
  | Error `Invalid -> Kirin.not_found ()

  end in
  ()
