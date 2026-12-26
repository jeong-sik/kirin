(* API signed *)
let _block () =
  let module Block = struct
module P0 = struct
open Kirin_auth
let ask_whether_to_unsubscribe (_ : string) = Kirin.text ""

end
open P0
open Kirin_auth

let key = Kirin.Signed.key (Sys.getenv "SIGNING_KEY")
let unsubscribe = Kirin.Signed.make ~key ~valid_for:(30 * 24 * 3600) "unsubscribe"

let link user_id =
  "https://example.com/unsubscribe?token=" ^ Kirin.Signed.sign unsubscribe user_id

let unsubscribe_page req =
  match Option.map (Kirin.Signed.verify unsubscribe) (Kirin.query_opt "token" req) with
  | Some (Ok user_id) -> ask_whether_to_unsubscribe user_id
  | Some (Error `Expired) -> Kirin.html "This link is too old."
  | Some (Error `Invalid) | None -> Kirin.not_found ()

  end in
  ()
