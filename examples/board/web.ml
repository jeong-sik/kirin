(* The first door: pages, for people. *)

open Kirin_auth
module Sse = Kirin.Sse

let routes sessions store =
  let signed_in handler = Auth.require ~login:"/login" (Session.check sessions) handler in
  let show_after result show =
    match result with Ok found -> show found | Error error -> Store.unavailable error
  in
  (* The page asks for the tasks next. So nothing is sent again when somebody loads it again. *)
  let show_board _ = Kirin.redirect "/" in

  let board name req =
    show_after (Store.all store) (fun tasks ->
      Kirin_htmx.respond ~layout:(Pages.board name) (Pages.tasks tasks) req)
  in
  let add name =
    Kirin.validated_form Task.text (fun text _req ->
      show_after (Store.add store ~by:name text) show_board)
  in
  let finish _name =
    Kirin.validated_form Task.id (fun id _req -> show_after (Store.finish store id) show_board)
  in
  let changed = Sse.event "changed" "tasks" in
  (* Whoever comes, or comes back, may have missed something. *)
  let changes _name =
    Sse.follow (Store.changes store)
      ~snapshot:(fun () -> [ changed ])
      ~event:(fun () -> Some changed)
  in
  let new_token name _req =
    show_after (Store.new_token store name) (fun token -> Kirin.page (Pages.token token))
  in
  let log_in =
    Kirin.validated_form People.name (fun name req ->
      Session.start sessions req name (Kirin.redirect_local ~default:"/" (Kirin.query "next" req)))
  in
  let log_out req = Session.stop sessions req (Kirin.redirect "/login") in
  [
    Kirin.get "/" (signed_in board);
    Kirin.post "/tasks" (signed_in add);
    Kirin.post "/tasks/done" (signed_in finish);
    Kirin.get "/changes" (signed_in changes);
    Kirin.post "/tokens" (signed_in new_token);
    Kirin.get "/login" (fun _req -> Kirin.page Pages.login);
    Kirin.post "/login" log_in;
    Kirin.post "/logout" log_out;
  ]
