(* A page for htmx.mjs, which looks at what htmx makes of the fields that Kirin writes, and
   what it writes itself. The names and texts have letters that a header field cannot have. *)

open Kirin.Html
module Hx = Kirin_htmx

let letters = "가é🏀\"</script>"

let page part =
  html []
    [ head []
        [ title [] "Page";
          Hx.config ();
          script
            [ a_src "https://cdn.jsdelivr.net/npm/htmx.org@2.0.11/dist/htmx.min.js";
              a_integrity "sha384-2OatzQy1H+Zd/IIrjr1TcuDGqLXeHhbooAyJY1KdQMKnr4LZ22k31GBLdYKHmVjg";
              a_crossorigin "anonymous"; a_defer ] ];
      body [] [ part ] ]

let part =
  section [ a_id "part" ]
    [ button [ a_id "again"; Hx.get "/"; Hx.target "#part"; Hx.swap `Outer_html ] [ text "Again" ];
      button
        [ a_id "물음"; a_name "이름"; Hx.post "/echo"; Hx.prompt "What?"; Hx.target "#답"; Hx.swap `None;
          Hx.vals [ ("value", `String letters) ] ]
        [ text "Ask" ];
      p [ a_id "답" ] [];
      table [] [ tr [ a_id "row" ] [ td [] [ text "before" ] ] ];
      button [ a_id "elsewhere"; Hx.get "/elsewhere" ] [ text "Elsewhere" ];
      button [ a_id "leave"; Hx.get "/members" ] [ text "Leave" ] ]

let home req = Hx.respond ~layout:page part req

(* What the request said, in another place than the element wanted. A row after a text needs the
   template. *)
let echo req =
  let value = Option.bind (Result.to_option (Kirin.form_body req)) (List.assoc_opt "value") in
  let said =
    Hx.Request.[ target req; trigger req; trigger_name req; prompt req ] @ [ value ]
    |> List.map (Option.value ~default:"nothing")
  in
  let row = tr [ a_id "row"; Hx.swap_oob `Outer_html ] [ td [] [ text "after" ] ] in
  Kirin.fragment (concat [ text (String.concat " | " said); template [] [ row ] ])
  |> Hx.Response.retarget "#답"
  |> Hx.Response.reswap `Inner_html
  |> Hx.Response.replace_url (`Address "/가")
  |> Hx.Response.trigger "echo" ~detail:[ ("target", `String "#답"); ("text", `String letters) ]

let elsewhere _ = Hx.Response.location ~target:"#답" (Kirin.Url.path [ "places"; letters ])
let place req = Kirin.fragment (text (Kirin.param "name" req))
let login _ = Kirin.page (page (p [ a_id "login" ] [ text "Log in" ]))

(* {1 What is no HTML}

   A stranger has sent all of it. If somebody reads it as HTML, the page gets another title. *)

let hostile = {|<p id="stranger">in</p><img src="x" onerror="document.title = 'stranger'">|}
let other_site req = Option.value (Kirin.query "to" req) ~default:"/"

let files req =
  let read id address = button [ a_id id; Hx.get address; Hx.target "#answer" ] [ text "Read" ] in
  let link id address = a [ a_id id; a_href address ] [ text "Open" ] in
  Kirin.page
    (page
       (section []
          [ nav [ Hx.boost true ]
              [ link "text" "/files/text"; link "file" "/files/file";
                link "away" (Kirin.Url.path ~query:[ ("to", other_site req) ] [ "away" ]) ];
            read "read-text" "/files/text"; read "read-json" "/files/json";
            read "read-comment" "/comment";
            p [ a_id "mine" ] [ text "mine" ];
            div [ a_id "answer" ] [] ]))

(* The browser keeps it, and asks each time whether it has changed. *)
let text_file req =
  if Option.is_some (Kirin.header "If-None-Match" req) then Kirin.empty `Not_modified
  else
    Kirin.text hostile
    |> Kirin.set_header "ETag" {|"1"|}
    |> Kirin.set_header "Cache-Control" "no-cache"

let download _ = Kirin.attachment "가.html" (Kirin.html hostile)
let json_file _ = Kirin.json_string (Yojson.Safe.to_string (`String hostile))

(* Its writer wants to have it in another place of the page. *)
let comment _ =
  Kirin.fragment
    (div [ attribute "hx-disable" "" ]
       [ raw {|<p id="mine" data-hx-swap-oob="true">a stranger</p>|} ])

let () =
  Kirin.start ?port:(Option.bind (Sys.getenv_opt "PORT") int_of_string_opt)
  @@ Hx.only_html
  @@ Kirin.router
       [ Kirin.get "/" home;
         Kirin.post "/echo" echo;
         Kirin.get "/elsewhere" elsewhere;
         Kirin.get "/places/:name" place;
         Kirin.get "/members" (Hx.redirect "/login");
         Kirin.get "/login" login;
         Kirin.get "/files" files;
         Kirin.get "/files/text" text_file;
         Kirin.get "/files/file" download;
         Kirin.get "/files/json" json_file;
         Kirin.get "/comment" comment;
         Kirin.get "/away" (fun req -> Kirin.redirect (other_site req)) ]
