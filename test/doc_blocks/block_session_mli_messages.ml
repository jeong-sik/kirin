(* session.mli messages *)
let _block () =
  let module Block = struct
module P0 = struct
open Kirin_auth
let settings_page texts = Kirin.text (String.concat ", " texts)
open Kirin_auth
let messages = Session.create ~store:(Session_store.memory ()) ~idle:1 ~lifetime:1
  ~to_json:(fun texts -> `List (List.map (fun text -> `String text) texts)) Kirin.Schema.(list (string ())) "messages"

end
open P0
open Kirin_auth

let settings req =
  Session.update messages req
    (fun texts -> ([], texts))
    (fun texts -> settings_page (Option.value texts ~default:[]))

  end in
  ()
