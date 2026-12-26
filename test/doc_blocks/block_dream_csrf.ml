(* Dream csrf *)
let _block () =
  let module Block = struct
module P0 = struct
open Kirin_auth
let fields = Kirin.Schema.(field "a" (string ()))
let save (_ : string) = (fun (_ : Kirin.Request.t) -> Kirin.text "")

end
open P0
open Kirin_auth

let () =
  Kirin.start ~port:8080
  @@ Kirin.Cross_origin.protect
  @@ Kirin.router [
    Kirin.get "/form" (fun _req -> Kirin.html "<form method=\"post\"> ...</form>");
    Kirin.post "/form" (Kirin.validated_form fields save);
  ]

  end in
  ()
