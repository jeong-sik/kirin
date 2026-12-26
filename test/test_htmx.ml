(** [Kirin_htmx]: what a page, a request and a response say to each other. *)

open Alcotest
module Html = Kirin.Html
module Hx = Kirin_htmx
module Markup = Test_markup

let json = testable Yojson.Safe.pp ( = )
let nasty = "\"><script>alert(1)</script>'&amp;"

(* The one attribute that [attribute] is for a browser. *)
let read attribute =
  match Markup.elements "div" (Markup.read (Html.to_string (Html.div [ attribute ] []))) with
  | [ [ (name, value) ] ] -> (name, value)
  | _ -> fail "not one attribute"

let parse what text =
  match Kirin.Json.parse text with
  | Ok value -> value
  | Error error -> failf "%s: %S is no JSON: %s" what text (Kirin.Json.error_message error)

(* {1 Attributes} *)

let test_texts () =
  List.iter
    (fun (name, attribute) ->
      check (pair string string) name (name, nasty) (read (attribute nasty)))
    [ ("hx-get", Hx.get); ("hx-post", Hx.post); ("hx-put", Hx.put); ("hx-patch", Hx.patch);
      ("hx-delete", Hx.delete); ("hx-trigger", Hx.trigger); ("hx-include", Hx.include_);
      ("hx-confirm", Hx.confirm); ("hx-prompt", Hx.prompt); ("hx-indicator", Hx.indicator);
      ("hx-disabled-elt", Hx.disabled_elt); ("hx-sync", Hx.sync); ("hx-target", Hx.target);
      ("hx-select", Hx.select); ("hx-on:htmx:after-request", Hx.on "htmx:after-request") ]

let test_choices () =
  let is what name value attribute = check (pair string string) what (name, value) (read attribute) in
  is "boost" "hx-boost" "true" (Hx.boost true);
  is "no boost" "hx-boost" "false" (Hx.boost false);
  is "preserve" "hx-preserve" "true" Hx.preserve;
  List.iter
    (fun (name, history) ->
      is "the address of the request" name "true" (history `Requested);
      is "no change" name "false" (history `Unchanged);
      is "another address" name "/seats?a=1&b=2" (history (`Address "/seats?a=1&b=2")))
    [ ("hx-push-url", Hx.push_url); ("hx-replace-url", Hx.replace_url) ];
  let swap ?modifiers value style = is value "hx-swap" value (Hx.swap ?modifiers style) in
  swap "innerHTML" `Inner_html;
  swap "outerHTML" `Outer_html;
  swap "textContent" `Text_content;
  swap "beforebegin" `Before_begin;
  swap "afterbegin" `After_begin;
  swap "beforeend" `Before_end;
  swap "afterend" `After_end;
  swap "delete" `Delete;
  swap "none" `None;
  swap "outerHTML swap:0.3s settle:1s transition:true ignoreTitle:true scroll:top show:bottom"
    ~modifiers:
      [ `Swap_after 0.3; `Settle_after 1.; `Transition; `Ignore_title; `Scroll `Top; `Show `Bottom ]
    `Outer_html;
  is "somewhere else" "hx-swap-oob" "outerHTML" (Hx.swap_oob `Outer_html);
  is "at a selector" "hx-swap-oob" "beforeend:#log li" (Hx.swap_oob ~target:"#log li" `Before_end);
  match Hx.on "htmx:afterRequest" "x()" with
  | _ -> fail "a capital letter, which a browser would lose"
  | exception Invalid_argument _ -> ()

(* htmx runs these two as programs when they begin with [js:]. *)
let test_values () =
  let typed = nasty ^ "\\가\n" in
  let fields = [ ("js:", `String typed); ("n", `List [ `Int 2; `Null ]) ] in
  let name, text = read (Hx.vals fields) in
  check string "name" "hx-vals" name;
  check json "fields" (`Assoc fields) (parse "hx-vals" text);
  check char "an object" '{' text.[0];
  let name, text = read (Hx.headers [ ("js:x", typed) ]) in
  check string "name" "hx-headers" name;
  check json "header fields" (`Assoc [ ("js:x", `String typed) ]) (parse "hx-headers" text);
  check char "an object" '{' text.[0]

(* {1 What a page for htmx 2 says first} *)

(* htmx takes the first rule whose [code], a regular expression, matches the status. *)
let shows rules status =
  let field name rule = Yojson.Safe.Util.member name rule in
  let matches rule =
    let code = Str.regexp (Yojson.Safe.Util.to_string (field "code" rule)) in
    Str.string_match code (string_of_int status) 0
  in
  match List.find_opt matches (Yojson.Safe.Util.to_list rules) with
  | Some rule -> field "swap" rule = `Bool true
  | None -> failf "no rule for %d" status

let settings_of config =
  match Markup.elements "meta" (Markup.read (Html.to_string config)) with
  | [ attributes ] ->
    check (option string) "name" (Some "htmx-config") (List.assoc_opt "name" attributes);
    parse "htmx-config" (List.assoc "content" attributes)
  | _ -> fail "not one element"

let test_config () =
  let setting name config = Yojson.Safe.Util.member name (settings_of config) in
  let rules = setting "responseHandling" (Hx.config ()) in
  List.iter
    (fun (status, shown) -> check bool (string_of_int status) shown (shows rules status))
    [ (200, true); (201, true); (204, false); (403, false); (404, false); (422, true); (500, false) ];
  let others = Hx.config ~settings:[ ("allowEval", `Bool false) ] () in
  check json "another setting" (`Bool false) (setting "allowEval" others);
  check json "is added to them" rules (setting "responseHandling" others);
  check json "rules of one's own" (`Assoc [ ("responseHandling", `List []) ])
    (settings_of (Hx.config ~settings:[ ("responseHandling", `List []) ] ()))

(* {1 Requests} *)

let request ?(headers = []) () = Kirin.Request.make ~headers `GET "/seats"

let from_htmx = ("HX-Request", "true")
let boosted = ("HX-Boosted", "true")
let going_back = ("HX-History-Restore-Request", "true")

let test_request () =
  let says what expected headers =
    let req = request ~headers () in
    let found =
      Hx.Request.[ is_htmx req; is_boosted req; is_history_restore req; wants_fragment req ]
    in
    check (list bool) what expected found
  in
  says "a browser" [ false; false; false; false ] [];
  says "htmx" [ true; false; false; true ] [ from_htmx ];
  says "a link that is boosted" [ true; true; false; false ] [ from_htmx; boosted ];
  says "the way back" [ true; false; true; false ] [ from_htmx; going_back ];
  says "the way back, with another setting" [ false; false; true; false ] [ going_back ];
  says "something else" [ false; false; false; false ] [ ("HX-Request", "false") ]

let test_request_texts () =
  let fields =
    [ ("HX-Target", Hx.Request.target); ("HX-Trigger", Hx.Request.trigger);
      ("HX-Trigger-Name", Hx.Request.trigger_name); ("HX-Prompt", Hx.Request.prompt) ]
  in
  List.iter
    (fun (field, read) ->
      let text what expected headers =
        check (option string) (field ^ ": " ^ what) expected (read (request ~headers ()))
      in
      let encoded value = [ (field, value); (field ^ "-URI-AutoEncoded", "true") ] in
      text "missing" None [];
      text "ASCII" (Some "a+b%20c&d") [ (field, "a+b%20c&d") ];
      text "a letter as one byte" (Some "é") [ (field, "\xE9") ];
      text "encoded" (Some "가 a+b=c&d%") (encoded "%EA%B0%80%20a%2Bb%3Dc%26d%25");
      text "nothing, encoded" (Some "") (encoded ""))
    fields;
  let address = "https://site.example/seats?a=%20" in
  check (option string) "address" (Some address)
    (Hx.Request.current_url (request ~headers:[ ("HX-Current-URL", address) ] ()))

(* {1 A page and its parts} *)

let layout part = Html.(html [ a_lang "en" ] [ head [] [ Hx.config () ]; body [] [ part ] ])
let part = Html.(p [] [ text nasty ])
let header = Kirin.Response.header

let one_user_only what response =
  check (option string) (what ^ ": no cache in between") (Some "private, no-cache")
    (header "cache-control" response);
  let fields = String.split_on_char ',' (Option.value (header "vary" response) ~default:"") in
  check (list string) (what ^ ": what it depends on")
    [ "HX-Boosted"; "HX-History-Restore-Request"; "HX-Request" ]
    (List.sort String.compare (List.map String.trim fields))

let test_respond () =
  let answer what headers expected =
    let response =
      Hx.respond ~status:`Unprocessable_entity ~layout part (request ~headers ())
    in
    check int (what ^ ": status") 422 (Kirin.Response.status_code response);
    one_user_only what response;
    check string what (Kirin.Response.body_to_string expected) (Kirin.Response.body_to_string response);
    check (option string) (what ^ ": search engines") (header "x-robots-tag" expected)
      (header "x-robots-tag" response)
  in
  let page = Kirin.page (layout part) in
  answer "a browser" [] page;
  answer "htmx" [ from_htmx ] (Kirin.fragment part);
  answer "a link that is boosted" [ from_htmx; boosted ] page;
  answer "the way back" [ from_htmx; going_back ] page;
  check int "status" 200 (Kirin.Response.status_code (Hx.respond ~layout part (request ())))

let test_redirect () =
  let answer headers address = Hx.redirect address (request ~headers ()) in
  let leaves what expected headers address =
    let response = answer headers address in
    one_user_only what response;
    check
      (triple int (option string) (option string))
      what expected
      (Kirin.Response.status_code response, header "location" response, header "hx-redirect" response)
  in
  leaves "a browser" (303, Some "/login?a=1", None) [] "/login?a=1";
  leaves "htmx" (204, None, Some "/login?a=1") [ from_htmx ] "/login?a=1";
  leaves "a link that is boosted" (204, None, Some "/login") [ from_htmx; boosted ] "/login";
  leaves "a script" (204, None, Some "about:blank#blocked") [ from_htmx ] " javascript:alert(1)";
  (* A browser reads a backslash as a slash, and two of them as the start of a host. *)
  let nasty = "/\\가 x" and written = "/%5C%EA%B0%80%20x" in
  leaves "other letters" (303, Some written, None) [] nasty;
  leaves "other letters, with htmx" (204, None, Some written) [ from_htmx ] nasty;
  List.iter
    (fun headers ->
      match answer headers "/a\nb" with
      | _ -> fail "a line break is in no address"
      | exception Invalid_argument _ -> ())
    [ []; [ from_htmx ] ]

(* {1 Responses} *)

let is_ascii = String.for_all (fun c -> c >= ' ' && c <= '~')

let field name response =
  match header name response with
  | None -> failf "no field %s" name
  | Some value ->
    check bool (name ^ " is ASCII") true (is_ascii value);
    value

let test_events () =
  let text = "가\n\u{1F3C0}" in
  let response =
    Kirin.fragment part
    |> Hx.Response.trigger "saved"
    |> Hx.Response.trigger ~after:`Swap "swapped"
    |> Hx.Response.trigger ~after:`Settle "settled"
    |> Hx.Response.trigger "seats, changed" ~detail:[ ("free", `Int 3); ("name", `String text) ]
    |> Hx.Response.trigger "saved" ~detail:[ ("target", `String "#seats") ]
  in
  let events what expected name = check json what (`Assoc expected) (parse name (field name response)) in
  events "both, and the last one with a name"
    [ ("seats, changed", `Assoc [ ("free", `Int 3); ("name", `String text) ]);
      ("saved", `Assoc [ ("target", `String "#seats") ]) ]
    "HX-Trigger";
  events "after the swap" [ ("swapped", `Assoc []) ] "HX-Trigger-After-Swap";
  events "after settling" [ ("settled", `Assoc []) ] "HX-Trigger-After-Settle";
  check string "the answer is as it was" (Html.to_string part) (Kirin.Response.body_to_string response);
  List.iter
    (fun by_hand ->
      match Hx.Response.trigger "b" (Kirin.Response.set_header "HX-Trigger" by_hand response) with
      | _ -> failf "%S would be lost" by_hand
      | exception Invalid_argument _ -> ())
    [ "a"; "{a"; "[]" ]

let test_response_fields () =
  let sets what name expected change =
    check string what expected (field name (change (Kirin.fragment part)))
  in
  sets "address" "HX-Push-Url" "/seats?a=1" (Hx.Response.push_url (`Address "/seats?a=1"));
  sets "address with other letters" "HX-Push-Url" "/%EA%B0%80"
    (Hx.Response.push_url (`Address "/가"));
  sets "no address" "HX-Push-Url" "false" (Hx.Response.push_url `Unchanged);
  sets "address" "HX-Replace-Url" "/seats" (Hx.Response.replace_url (`Address "/seats"));
  sets "no address" "HX-Replace-Url" "false" (Hx.Response.replace_url `Unchanged);
  sets "target" "HX-Retarget" "closest li > .a" (Hx.Response.retarget "closest li > .a");
  sets "target with other letters" "HX-Retarget" "#\\ac00 1\\1f3c0 "
    (Hx.Response.retarget "#가1\u{1F3C0}");
  sets "part" "HX-Reselect" "#\\e9 " (Hx.Response.reselect "#é");
  sets "swap" "HX-Reswap" "afterbegin scroll:top"
    (Hx.Response.reswap ~modifiers:[ `Scroll `Top ] `After_begin);
  check string "the last one counts" "#b"
    (field "HX-Retarget" (Kirin.fragment part |> Hx.Response.retarget "#a" |> Hx.Response.retarget "#b"));
  let location ?swap () =
    let response = Hx.Response.location ~target:"#가" ?swap "/가?a=1" in
    parse "HX-Location" (field "HX-Location" response)
  in
  let place = [ ("path", `String "/가?a=1"); ("target", `String "#가") ] in
  check json "another part" (`Assoc place) (location ());
  check json "and what it does there" (`Assoc (place @ [ ("swap", `String "outerHTML") ]))
    (location ~swap:`Outer_html ());
  check string "loading again" "true" (field "HX-Refresh" Hx.Response.refresh)

(* {1 A page of three elements}

   What a user has typed is shown again in a field, in a message and in a question. *)

type seat = { id : string; name : string }

let row seat =
  Html.(
    li []
      [ text seat.name;
        button
          [ Hx.delete (Kirin.Url.path [ "seats"; seat.id ]); Hx.target "closest li"; Hx.swap `Delete;
            Hx.confirm (Printf.sprintf "Delete %s?" seat.name) ]
          [ text "Delete" ] ])

let form ~name ~error =
  Html.(
    form [ a_method `POST; a_action "/seats"; Hx.post "/seats" ]
      [ input [ a_type "hidden"; a_name "name"; a_value name ];
        p [ a_id "error"; Hx.swap_oob `Outer_html ] [ text error ] ])

let test_typed_texts () =
  let page = Html.concat [ row { id = nasty; name = nasty }; form ~name:nasty ~error:nasty ] in
  let found = Markup.read (Html.to_string page) in
  let value element name =
    match Markup.elements element found with
    | [ attributes ] -> List.assoc name attributes
    | several -> failf "%d elements %s" (List.length several) element
  in
  check string "a field" nasty (value "input" "value");
  check string "a question" ("Delete " ^ nasty ^ "?") (value "button" "hx-confirm");
  check string "an address" "/seats/%22%3E%3Cscript%3Ealert%281%29%3C%2Fscript%3E%27%26amp%3B"
    (value "button" "hx-delete");
  check string "texts" (nasty ^ "Delete" ^ nasty) (Markup.text found);
  check int "no script" 0 (List.length (Markup.elements "script" found))

let () =
  run "htmx"
    [ ( "attributes",
        [ test_case "texts" `Quick test_texts;
          test_case "choices" `Quick test_choices;
          test_case "values" `Quick test_values;
          test_case "what a user has typed" `Quick test_typed_texts ] );
      ( "requests",
        [ test_case "who asks" `Quick test_request; test_case "texts" `Quick test_request_texts ] );
      ( "responses",
        [ test_case "a page or a part of it" `Quick test_respond;
          test_case "another page" `Quick test_redirect;
          test_case "events" `Quick test_events;
          test_case "other fields" `Quick test_response_fields;
          test_case "settings" `Quick test_config ] ) ]
