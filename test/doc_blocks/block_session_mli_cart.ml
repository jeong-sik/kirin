(* session.mli cart *)
let _block () =
  let module Block = struct
module P0 = struct
open Kirin_auth
open Kirin_auth
let carts = Session.create ~store:(Session_store.memory ()) ~idle:1 ~lifetime:1
  ~to_json:(fun items -> `List (List.map (fun item -> `String item) items)) Kirin.Schema.(list (string ())) "cart"

end
open P0
open Kirin_auth

let add_to_cart item req =
  Session.update carts req ~initial:[]
    (fun items -> (item :: items, ()))
    (fun _ -> Kirin.redirect "/cart")

  end in
  ()
