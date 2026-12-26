(** The examples of the documentation for HTML and htmx, so that they compile, and show what
    they say. *)

open Alcotest
module Markup = Test_markup
module Hx = Kirin_htmx

type seat = { id : string; name : string; free : bool }

let nasty = "<b>\"1\"</b>"
let load_seats () = [ { id = "A/1"; name = nasty; free = true }; { id = "2"; name = "2"; free = false } ]

(* {1 README.md, Kirin.Html} *)

module Pages = struct
  open Kirin.Html

  let hello req =
    let name = Kirin.param "name" req in
    Kirin.page Kirin.Html.(html [] [ body [] [ h1 [] [ textf "Hello, %s!" name ] ] ])

  let row seat =
    li [ a_id ("seat-" ^ seat.id) ]
      [ a [ a_href (Kirin.Url.path [ "seats"; seat.id ]) ] [ text seat.name ];
        (if seat.free then empty else em [] [ text "taken" ]) ]

  let page seats =
    html [ a_lang "en" ]
      [ head [] [ title [] "Seats"; script [ a_src "/app.js"; a_defer ] ];
        body [] [ h1 [] [ text "Seats" ]; ul [] (List.map row seats) ] ]

  let show_seats _req = Kirin.page (page (load_seats ()))

  (* docs/API.md *)
  let field ~name ~value error =
    label []
      [ text name;
        input [ a_name name; a_value value; a_when (error <> None) (a_aria "invalid" "true") ];
        (match error with None -> empty | Some error -> strong [ a_role "alert" ] [ text error ]) ]

  let seat_to_json seat = `Assoc [ ("id", `String seat.id); ("name", `String seat.name) ]

  let data seats = json_script [ a_id "seats" ] (`List (List.map seat_to_json seats))
end

let read response = Markup.read (Kirin.Response.body_to_string response)
let texts element page = List.map Markup.text (Markup.inside element page)

let test_pages () =
  let app = Kirin.router [ Kirin.get "/hello/:name" Pages.hello; Kirin.get "/" Pages.show_seats ] in
  let page = read (app (Kirin.Request.make `GET "/")) in
  check (list string) "names" [ nasty; "2taken" ] (texts "li" page);
  check (list string) "addresses" [ "/seats/A%2F1"; "/seats/2" ]
    (List.map (List.assoc "href") (Markup.elements "a" page));
  let hello = read (app (Kirin.Request.make `GET (Kirin.Url.path [ "hello"; nasty ]))) in
  check (list string) "a name" [ "Hello, " ^ nasty ^ "!" ] (texts "h1" hello)

let test_elements () =
  let read html = Markup.read (Kirin.Html.to_string html) in
  let wrong = read (Pages.field ~name:"age" ~value:nasty (Some "is no number")) in
  check (list string) "a field with a mistake" [ "ageis no number" ] (texts "label" wrong);
  check (list (list (pair string string))) "and its text"
    [ [ ("name", "age"); ("value", nasty); ("aria-invalid", "true") ] ]
    (Markup.elements "input" wrong);
  let seat = Yojson.Safe.to_string (`String nasty) in
  match Kirin.Json.parse (Markup.text (read (Pages.data (load_seats ())))) with
  | Error error -> fail (Kirin.Json.error_message error)
  | Ok (`List (`Assoc fields :: _)) ->
    check (option string) "data for a script" (Some seat)
      (Option.map Yojson.Safe.to_string (List.assoc_opt "name" fields))
  | Ok other -> failf "seats are %s" (Yojson.Safe.to_string other)

(* {1 docs/API.md, a page in the language of its reader} *)

module I18n = Kirin.I18n

let catalogue =
  I18n.create ()
  |> I18n.add_translations "en" [ ("greeting", "Hello, {{name}}!") ]
  |> I18n.add_translations "ko" [ ("greeting", "안녕하세요, {{name}}님!") ]

let translated req =
  let header = Option.value (Kirin.header "accept-language" req) ~default:"" in
  let locale = I18n.detect_locale catalogue header in
  let t = I18n.translator catalogue ~locale in
  let greeting = t "greeting" ~args:[ ("name", "Mina") ] () in
  Kirin.page Kirin.Html.(html [ a_lang locale ] [ body [] [ p [] [ text greeting ] ] ])
  |> Kirin.with_header "vary" "Accept-Language"

let test_translated () =
  let headers = [ ("Accept-Language", "ko-KR") ] in
  let page = read (translated (Kirin.Request.make `GET "/" ~headers)) in
  check (list string) "a text" [ "안녕하세요, Mina님!" ] (texts "p" page);
  check (list (list (pair string string))) "and its language" [ [ ("lang", "ko") ] ]
    (Markup.elements "html" page)

(* {1 README.md, Kirin_htmx} *)

module With_htmx = struct
  open Kirin.Html

  let layout part =
    html [ a_lang "en" ]
      [ head [] [ title [] "Seats"; Hx.config (); script [ a_src "/htmx.min.js"; a_defer ] ];
        body [] [ part ] ]

  let row seat =
    li []
      [ text seat.name;
        button
          [ Hx.delete (Kirin.Url.path [ "seats"; seat.id ]); Hx.target "closest li"; Hx.swap `Delete;
            Hx.confirm (Printf.sprintf "Delete %s?" seat.name) ]
          [ text "Delete" ] ]

  let find_seats name =
    List.filter (fun seat -> name = None || name = Some seat.name) (load_seats ())

  let show_seats req =
    let seats = find_seats (Kirin.query "name" req) in
    Hx.respond ~layout (ul [ a_id "seats" ] (List.map row seats)) req

  let search =
    form [ a_action "/seats"; Hx.get "/seats"; Hx.target "#seats"; Hx.swap `Outer_html ]
      [ input [ a_type "search"; a_name "name" ]; button [] [ text "Find" ] ]

  let log_in =
    form [ a_method `POST; a_action "/login"; Hx.post "/login" ]
      [ input [ a_type "password"; a_name "password" ]; button [] [ text "Log in" ] ]

  let member = Kirin.header "x-member"

  let members_only handler req =
    match member req with
    | Some _ -> handler req
    | None -> Hx.redirect "/login" req

  let change seat ~free =
    Kirin.fragment
      (concat [ row seat; span [ a_id "free"; Hx.swap_oob `Outer_html ] [ textf "%d" free ] ])
    |> Hx.Response.trigger "seats-changed" ~detail:[ ("free", `Int free) ]
    |> Hx.Response.push_url (`Address "/seats")
end

let test_htmx () =
  let app = With_htmx.(members_only show_seats) in
  let ask headers = app (Kirin.Request.make `GET "/seats?name=2" ~headers) in
  let member = ("X-Member", "1") and htmx = ("HX-Request", "true") in
  let part = read (ask [ member; htmx ]) in
  check (list string) "a part" [ "2Delete" ] (texts "li" part);
  check int "without the page" 0 (List.length (Markup.elements "html" part));
  check (list string) "the page" [ "2Delete" ] (texts "li" (read (ask [ member ])));
  check int "somebody else" 303 (Kirin.Response.status_code (ask []));
  check (option string) "with htmx" (Some "/login") (Kirin.Response.header "hx-redirect" (ask [ htmx ]));
  let changed = With_htmx.change (List.hd (load_seats ())) ~free:3 in
  check (list string) "the number goes along" [ "3" ] (texts "span" (read changed));
  check (option string) "and an event" (Some {|{"seats-changed":{"free":3}}|})
    (Kirin.Response.header "hx-trigger" changed);
  let without_htmx form =
    let attributes = List.hd (Markup.elements "form" (Markup.read (Kirin.Html.to_string form))) in
    (List.assoc_opt "method" attributes, List.assoc_opt "action" attributes)
  in
  let sent = pair (option string) (option string) in
  check sent "a search" (None, Some "/seats") (without_htmx With_htmx.search);
  check sent "a password is not in the address" (Some "post", Some "/login")
    (without_htmx With_htmx.log_in)

let () =
  run "Examples for HTML"
    [ ( "documentation",
        [ test_case "pages" `Quick test_pages;
          test_case "elements" `Quick test_elements;
          test_case "translations" `Quick test_translated;
          test_case "htmx" `Quick test_htmx ] ) ]
