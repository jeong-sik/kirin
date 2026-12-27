let routes db =
  let store = Store.create db in
  let program = People.by_token store in
  (* Another site can make a browser send something, and its cookies go along. A token does not.
     So the pages need this, and the other two doors do not. *)
  let pages =
    Kirin.through
      [ Kirin.security_headers ~csp:Pages.policy; Kirin.Cross_origin.protect;
        Kirin_htmx.only_html ]
      (Web.routes (People.sessions db) store)
  in
  let health = Kirin.Health.create [ ("database", Kirin_db.health_check db) ] in
  pages
  @ Json_api.routes program store
  @ Tools.routes program store
  @ Kirin.Health.routes health
