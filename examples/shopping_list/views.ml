open Kirin.Html
module Hx = Kirin_htmx

(* What a form shows: the texts, as somebody has typed them, and what is wrong with them. *)
type fields = { name : string; amount : string; errors : Kirin.Schema.Error.t list }

let empty_fields = { name = ""; amount = "1"; errors = [] }

let fields_of ({ name; amount } : Items.item) =
  { name; amount = string_of_int amount; errors = [] }

(* {1 Forms} *)

(* A browser sends the form to [action]. htmx sends it to the same address, and gets only the
   part of the page that changes. *)
let form_to address content = form [ a_method `POST; a_action address; Hx.post address ] content

let field ~title:what ~name ~value errors =
  let wrong = List.filter (fun (error : Kirin.Schema.Error.t) -> error.path = [ name ]) errors in
  let message error = strong [ a_role "alert" ] [ text (Kirin.Schema.Error.message error) ] in
  label []
    ([ text what;
       input [ a_name name; a_value value; a_when (wrong <> []) (a_aria "invalid" "true") ] ]
    @ List.map message wrong)

(* There is no [a_required] and no [a_type "number"], so that the server gets the mistakes. *)
let item_form ~address ~send { name; amount; errors } =
  form_to address
    [ field ~title:"What" ~name:"name" ~value:name errors;
      field ~title:"How many" ~name:"amount" ~value:amount errors;
      button [] [ text send ] ]

(* {1 The list} *)

let address_of id = Kirin.Url.path [ "items"; id ]
let address_to what id = Kirin.Url.path [ "items"; id; what ]

let item (id, ({ name; amount } : Items.item)) =
  [ textf "%d × %s" amount name;
    a [ a_href (address_to "edit" id); Hx.get (address_to "edit" id) ] [ text "Change" ];
    form
      [ a_method `POST; a_action (address_to "delete" id); Hx.post (address_to "delete" id);
        Hx.confirm (Printf.sprintf "Delete %s?" name) ]
      [ button [] [ text "Delete" ] ] ]

(* Every answer to htmx is this part. It takes the place of the one on the page. *)
let list ?edited ~new_item items =
  let row (id, shown) =
    match edited with
    | Some (edited_id, fields) when String.equal edited_id id ->
      li [] [ item_form ~address:(address_of id) ~send:"Save" fields ]
    | Some _ | None -> li [] (item (id, shown))
  in
  section [ a_id "list"; Hx.target "this"; Hx.swap `Outer_html ]
    [ ul [] (List.map row items); item_form ~address:"/items" ~send:"Add" new_item ]

(* {1 The page} *)

let htmx = "https://cdn.jsdelivr.net/npm/htmx.org@2.0.11/dist/htmx.min.js"

(* The browser runs the file only if it has this hash. *)
let htmx_hash = "sha384-2OatzQy1H+Zd/IIrjr1TcuDGqLXeHhbooAyJY1KdQMKnr4LZ22k31GBLdYKHmVjg"

(* No other script runs on the page, and no text becomes a program. *)
let content_security_policy = "default-src 'self'; script-src " ^ htmx

let page part =
  html [ a_lang "en" ]
    [ head []
        [ meta [ a_charset "utf-8" ];
          meta [ a_name "viewport"; a_content "width=device-width" ];
          title [] "Shopping list";
          (* The policy above does not allow the style sheet that htmx puts into the page. *)
          Hx.config ~settings:[ ("allowEval", `Bool false); ("includeIndicatorStyles", `Bool false) ] ();
          script [ a_src htmx; a_integrity htmx_hash; a_crossorigin "anonymous"; a_defer ] ];
      body [] [ main [] [ h1 [] [ text "Shopping list" ]; part ] ] ]
