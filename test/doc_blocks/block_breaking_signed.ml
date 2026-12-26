(* Breaking signed *)
let _block () =
  let module Block = struct
module P0 = struct
open Kirin_auth

end
open P0
open Kirin_auth


let key = Kirin.Signed.key (Sys.getenv "COOKIE_KEY")
let unsubscribe = Kirin.Signed.make ~key ~valid_for:(30 * 24 * 3600) "unsubscribe"
let link user = Kirin.Signed.sign unsubscribe user
let user_of_link text = Result.to_option (Kirin.Signed.verify unsubscribe text)

  end in
  ()
