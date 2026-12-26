(* Dream sessions *)
let _block () =
  let module Block = struct
module P0 = struct
open Kirin_auth

end
open P0
open Kirin_auth

(* dune 의 libraries 에 kirin.auth 를 더합니다 *)
open Kirin_auth

let logins =
  Session.create
    ~store:(Session_store.memory ())
    ~idle:(30 * 60)
    ~lifetime:(14 * 24 * 60 * 60)
    ~to_json:(fun user -> `String user)
    Kirin.Schema.(string ())
    "login"

let () =
  Kirin.start ~port:8080
  @@ Kirin.router [
    Kirin.post "/login" (fun req ->
      Session.start logins req "alice" (Kirin.redirect "/account"));

    Kirin.get "/account"
      (Auth.require ~login:"/login" (Session.check logins) (fun user _req ->
        Kirin.html (Kirin.html_escape user)));
  ]

  end in
  ()
