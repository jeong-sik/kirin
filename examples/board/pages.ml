open Kirin.Html
module Hx = Kirin_htmx

(* {1 Scripts} *)

let htmx = "https://cdn.jsdelivr.net/npm/htmx.org@2.0.11/dist/htmx.min.js"
let htmx_hash = "sha384-2OatzQy1H+Zd/IIrjr1TcuDGqLXeHhbooAyJY1KdQMKnr4LZ22k31GBLdYKHmVjg"

(* The server says that something has changed, and the page asks for the tasks again. *)
let listen =
  {|addEventListener("DOMContentLoaded", () =>
  new EventSource("/changes").addEventListener("changed", () => htmx.trigger("#tasks", "changed")))|}

(* The browser runs these two, and nothing else that gets into the page. *)
let policy =
  Printf.sprintf "default-src 'self'; script-src %s %s" htmx
    (Kirin.Security_headers.script_hash listen)

(* {1 Pages} *)

let page ?(scripts = []) name content =
  html [ a_lang "en" ]
    [ head []
        ([ meta [ a_charset "utf-8" ];
           meta [ a_name "viewport"; a_content "width=device-width" ];
           title [] name ]
        @ scripts);
      body [] [ main [] (h1 [] [ text name ] :: content) ] ]

let send ?(fields = []) ~to_ what =
  form [ a_method `POST; a_action to_ ] (fields @ [ button [] [ text what ] ])

let login =
  page "Who are you?"
    [ (* Without an action: the address of this page says where to go afterwards. *)
      form [ a_method `POST ]
        [ label [] [ text "Name "; input [ a_name "name"; a_required; a_maxlength 40 ] ];
          button [] [ text "Go on" ] ] ]

let task ({ id; text = what; is_done; added_by } : Task.t) =
  if is_done then li [] [ s [] [ text what ] ]
  else
    li []
      [ textf "%s (%s) " what added_by;
        send ~to_:"/tasks/done" "Done"
          ~fields:[ input [ a_type "hidden"; a_name "id"; a_value (string_of_int id) ] ] ]

(* What htmx asks for when it hears of a change. *)
let tasks = function
  | [] -> p [] [ text "Nothing to do." ]
  | all -> ul [] (List.map task all)

let board name tasks =
  let scripts =
    [ Hx.config ~settings:[ ("allowEval", `Bool false); ("includeIndicatorStyles", `Bool false) ] ();
      script [ a_src htmx; a_integrity htmx_hash; a_crossorigin "anonymous"; a_defer ];
      inline_script [] listen ]
  in
  page ~scripts "Board"
    [ send ~to_:"/tasks" "Add"
        ~fields:
          [ label []
              [ text "What has to be done? ";
                input [ a_name "text"; a_required; a_maxlength Task.longest_text ] ] ];
      (* This stays, and only what is in it changes. So it hears of the next change while it
         still asks because of the last one. The form above stays as it is, too, with the
         text that somebody is writing there. *)
      section [ a_id "tasks"; Hx.get "/"; Hx.trigger "changed" ] [ tasks ];
      send ~to_:"/tokens" "Make a token for a program";
      send ~to_:"/logout" (Printf.sprintf "Log out, %s" name) ]

let token secret =
  page "A token"
    [ p [] [ text "A program that sends it works in your name. It is shown only once." ];
      p [] [ code [] [ text secret ] ];
      p [] [ a [ a_href "/" ] [ text "Back to the board" ] ] ]
