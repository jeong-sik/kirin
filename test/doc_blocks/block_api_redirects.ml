(* API redirects *)
let _block () =
  let module Block = struct
module P0 = struct
open Kirin_auth
let req = Kirin.Request.make `GET "/"

end
open P0
open Kirin_auth

let _ = [
Kirin.redirect "/dashboard";
Kirin.redirect ~status:`See_other "/login";
Kirin.redirect_permanent "/new-url";
Kirin.redirect_local ~default:"/" (Kirin.query_opt "next" req) ]

  end in
  ()
