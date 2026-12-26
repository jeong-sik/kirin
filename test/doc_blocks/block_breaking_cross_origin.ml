(* Breaking cross-origin *)
let _block () =
  let module Block = struct
module P0 = struct
open Kirin_auth
let routes = []

end
open P0
open Kirin_auth


let app = Kirin.Cross_origin.protect (Kirin.router routes)
let form = "<form method=\"post\">...</form>"

  end in
  ()
