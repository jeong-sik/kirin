(** Uses the page like a browser, with htmx and without it. Both see the same list. *)

open Alcotest
module Markup = Test_markup

type sender = Browser | Htmx

(* {1 A browser} *)

let send app sender meth address fields =
  let form = ("Content-Type", "application/x-www-form-urlencoded") in
  let headers = match sender with Browser -> [ form ] | Htmx -> [ form; ("HX-Request", "true") ] in
  app (Kirin.Request.make meth address ~headers ~body:(Kirin.Urlencoded.encode fields))

(* It follows a redirect by itself, and sends the fields of htmx again. *)
let load app sender meth address fields =
  let response = send app sender meth address fields in
  let response =
    match (Kirin.Response.status_code response, Kirin.Response.header "location" response) with
    | 303, Some next -> send app sender `GET next []
    | _, Some _ -> fail "a browser may send the form again to that address"
    | _, None -> response
  in
  let found = Markup.read (Kirin.Response.body_to_string response) in
  (match (sender, found) with
   | Browser, Doctype _ :: _ | Htmx, Start ("section", _) :: _ -> ()
   | Browser, _ -> fail "a part without the page"
   | Htmx, _ -> fail "more than the list");
  (Kirin.Response.status_code response, found)

(* {1 What is on the page} *)

(* An item that is being changed shows a form, and no text. *)
let items (_, found) =
  List.filter_map
    (function Markup.Text text :: _ -> Some text | _ -> None)
    (Markup.inside "li" found)

let attribute name attributes = Option.value (List.assoc_opt name attributes) ~default:"nothing"

let fields (_, found) =
  Markup.elements "input" found
  |> List.map (fun input -> (attribute "name" input, attribute "value" input))

let wrong_fields (_, found) =
  Markup.elements "input" found
  |> List.filter (List.mem_assoc "aria-invalid")
  |> List.map (attribute "name")

let messages (_, found) = List.length (Markup.inside "strong" found)
let status = fst

(* {1 Tests} *)

let typed name amount = [ ("name", name); ("amount", amount) ]
let nasty = "\"><script>alert(1)</script>"

let test_list sender () =
  let load = load (Shopping_list.app ()) sender in
  let shows what expected page =
    check int (what ^ ": status") 200 (status page);
    check (list string) what expected (items page)
  in
  let empty = typed "" "1" in
  let first = load `GET "/" [] in
  shows "at first" [] first;
  check (list (pair string string)) "a form" empty (fields first);
  shows "added" [ "2 × Milk" ] (load `POST "/items" (typed "Milk" "2"));
  shows "another" [ "2 × Milk"; "1 × " ^ nasty ] (load `POST "/items" (typed nasty "1"));
  let changing = load `GET "/items/1/edit" [] in
  shows "one is a form now" [ "1 × " ^ nasty ] changing;
  check (list (pair string string)) "with its texts" (typed "Milk" "2" @ empty) (fields changing);
  shows "changed" [ "3 × Oat milk"; "1 × " ^ nasty ] (load `POST "/items/1" (typed "Oat milk" "3"));
  shows "deleted" [ "1 × " ^ nasty ] (load `POST "/items/1/delete" []);
  shows "and deleted again" [ "1 × " ^ nasty ] (load `POST "/items/1/delete" []);
  shows "another one after that" [ "1 × " ^ nasty; "1 × Bread" ]
    (load `POST "/items" (typed "Bread" "1"));
  shows "has an address of its own" [ "1 × " ^ nasty; "2 × Bread" ]
    (load `POST "/items/3" (typed "Bread" "2"));
  shows "the older one is deleted" [ "2 × Bread" ] (load `POST "/items/2/delete" []);
  shows "and the last one" [] (load `POST "/items/3/delete" [])

let test_mistakes sender () =
  let load = load (Shopping_list.app ()) sender in
  let refused what ~fields:expected ~wrong ~others page =
    check int (what ^ ": status") 422 (status page);
    check (list (pair string string)) (what ^ ": the texts are still there") expected (fields page);
    check (list string) (what ^ ": the wrong ones") wrong (wrong_fields page);
    check int (what ^ ": and why") (List.length wrong) (messages page);
    check (list string) (what ^ ": the others") others (items page)
  in
  refused "adding" ~fields:(typed nasty "a few") ~wrong:[ "amount" ] ~others:[]
    (load `POST "/items" (typed nasty "a few"));
  refused "adding nothing" ~fields:(typed "" "") ~wrong:[ "name"; "amount" ] ~others:[]
    (load `POST "/items" []);
  ignore (load `POST "/items" (typed "Milk" "2"));
  ignore (load `POST "/items" (typed "Bread" "1"));
  refused "changing" ~fields:(typed "" "100" @ typed "" "1") ~wrong:[ "name"; "amount" ]
    ~others:[ "1 × Bread" ]
    (load `POST "/items/1" (typed "" "100"));
  check (list string) "nothing has changed" [ "2 × Milk"; "1 × Bread" ] (items (load `GET "/" []))

(* Whatever htmx would do, the browser can do itself, and at the same address. *)
let test_without_htmx () =
  let app = Shopping_list.app () in
  let page = snd (load app Browser `POST "/items" (typed nasty "1")) in
  let forms = Markup.elements "form" page and links = Markup.elements "a" page in
  check int "forms" 2 (List.length forms);
  check int "links" 1 (List.length links);
  List.iter
    (fun form ->
      check string "method" "post" (attribute "method" form);
      check string "address of a form" (attribute "hx-post" form) (attribute "action" form))
    forms;
  List.iter
    (fun link -> check string "address of a link" (attribute "hx-get" link) (attribute "href" link))
    links;
  check (list string) "a question before deleting" [ "Delete " ^ nasty ^ "?" ]
    (List.filter_map (List.assoc_opt "hx-confirm") forms)

let test_scripts () =
  let app = Shopping_list.app () in
  ignore (load app Browser `POST "/items" (typed nasty "1"));
  let response = send app Browser `GET "/" [] in
  match Markup.elements "script" (Markup.read (Kirin.Response.body_to_string response)) with
  | [ script ] ->
    let policies = Http.Header.get_multi (Kirin.Response.headers response) "content-security-policy" in
    check bool "the browser runs this one only" true
      (List.mem ("default-src 'self'; script-src " ^ attribute "src" script) policies);
    check bool "if it is the right file" true (List.mem_assoc "integrity" script)
  | several -> failf "%d scripts" (List.length several)

let test_missing () =
  let app = Shopping_list.app () in
  check int "no such item" 404
    (Kirin.Response.status_code (send app Browser `GET "/items/1/edit" []))

let () =
  let both name test =
    [ test_case (name ^ ", without htmx") `Quick (test Browser);
      test_case (name ^ ", with htmx") `Quick (test Htmx) ]
  in
  run "Shopping list"
    [ ("list", both "add, change, delete" test_list @ both "mistakes" test_mistakes);
      ( "page",
        [ test_case "works without htmx" `Quick test_without_htmx;
          test_case "scripts" `Quick test_scripts;
          test_case "missing items" `Quick test_missing ] ) ]
