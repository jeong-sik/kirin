(* API stores *)
let _block () =
  let module Block = struct
module P0 = struct
open Kirin_auth
open Kirin_auth
let to_json n = `Int n
let schema = Kirin.Schema.(int ())
let app sessions = Kirin.router [ Kirin.get "/" (Auth.require (Session.check sessions) (fun (_ : int) _ -> Kirin.text "")) ]

end
open P0
open Kirin_auth

let migrations = [ Session_store.migration ~version:1 ]

(* [db] comes from [Kirin.Db.connect], and [app] makes the routes. *)
let serve ~sw ~env db =
  match Kirin.Migrate.up db migrations with
  | Error failure -> failwith (Kirin.Migrate.failure_to_string failure)
  | Ok _ ->
    let sessions =
      Session.create
        ~store:(Session_store.database db)
        ~idle:(30 * 60) ~lifetime:(12 * 60 * 60) ~to_json schema
    in
    Kirin.run ~sw ~env (app sessions)

  end in
  ()
