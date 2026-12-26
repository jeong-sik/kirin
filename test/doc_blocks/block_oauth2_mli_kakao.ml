(* oauth2.mli kakao *)
let _block () =
  let module Block = struct
module P0 = struct
open Kirin_auth

end
open P0
open Kirin_auth

let kakao =
  Oauth2.openid ~name:"kakao" ~issuer:"https://kauth.kakao.com"
    ~authorize_url:"https://kauth.kakao.com/oauth/authorize"
    ~token_url:"https://kauth.kakao.com/oauth/token"
    ~userinfo_url:"https://kapi.kakao.com/v1/oidc/userinfo"
    ~scopes:[ "openid"; "account_email" ] ~secret_in:`Body
    { id = Sys.getenv "KAKAO_ID";
      secret = Sys.getenv "KAKAO_SECRET";
      redirect_uri = "https://app.example.com/login/kakao/done" }

  end in
  ()
