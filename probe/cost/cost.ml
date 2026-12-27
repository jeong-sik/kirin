(* What a request costs: cost.exe PORT. The server has a domain of its own, and the owner is
   the first domain, which does nothing else. *)
let () =
  let port = int_of_string Sys.argv.(1) and logs = Array.length Sys.argv > 2 in
  Kirin.Logger.configure ~min_level:(if logs then Info else Warn) ();
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let owner = Kirin.Owner.here ~sw in
  let table = Hashtbl.create 16 in
  Hashtbl.replace table "hello" "hello, world";
  let read () = Hashtbl.find table "hello" in
  let ask () = Kirin.Owner.run owner read in
  let plain _ = Kirin.text "hello, world" in
  let page _ =
    Kirin.page
      Kirin.Html.(html [] [ body [] [ ul [] (List.init 100 (fun i -> li [] [ textf "Number <%d>" i ])) ] ])
  in
  let json _ =
    Kirin.json (`List (List.init 100 (fun i -> `Assoc [ ("id", `Int i); ("name", `String "somebody") ])))
  in
  let routes =
    Kirin.router
      ([
         Kirin.get "/plain" plain;
         Kirin.get "/param/:name" (fun req -> Kirin.text (Kirin.param "name" req));
         Kirin.get "/page" page;
         Kirin.get "/json" json;
         Kirin.get "/run" (fun _ -> Kirin.text (ask ()));
         Kirin.get "/run10" (fun _ ->
           for _ = 1 to 9 do ignore (ask () : string) done;
           Kirin.text (ask ()));
         Kirin.get "/seen" (Kirin.on_response (fun _ response -> response) plain);
         Kirin.get "/background" (fun req -> Kirin.Request.background req ignore; plain req);
       ]
       @ Kirin.scope "/owner" [ Kirin.Owner.handler owner ]
           [
             Kirin.get "/plain" plain;
             Kirin.get "/seen" (Kirin.on_response (fun _ response -> response) plain);
             Kirin.get "/background" (fun req -> Kirin.Request.background req ignore; plain req);
           ])
  in
  Eio.Domain_manager.run (Eio.Stdenv.domain_mgr env) (fun () ->
    Eio.Switch.run (fun sw -> Kirin.run ~sw ~env ~port routes))
