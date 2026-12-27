(* What a client can use, by its header Accept: [Request.preferred]. *)

let check name expected accept =
  let headers = List.map (fun value -> ("Accept", value)) accept in
  let req = Kirin.Request.make `GET "/" ~headers in
  Alcotest.(check (option string)) name expected
    (Kirin.Request.preferred [ "text/html"; "application/json"; "text/csv" ] req)

let anything () =
  check "no header" (Some "text/html") [];
  check "one that says nothing" (Some "text/html") [ "" ];
  check "curl" (Some "text/html") [ "*/*" ]

(* What decides, and what decides when that is the same for several. *)
let order () =
  check "the weight" (Some "text/csv")
    [ "text/html;q=0.5, application/json;q=0.89, text/csv;q=0.9, */*;q=0.1" ];
  check "a type comes before a group" (Some "application/json") [ "text/*, application/json" ];
  check "and a group before anything" (Some "application/json") [ "*/*, application/*" ];
  check "the order of the header" (Some "text/csv") [ "text/csv, application/json" ];
  check "the order of the application" (Some "text/html") [ "text/*" ];
  check "the weight counts more than the name" (Some "text/html")
    [ "*/*, application/json;q=0.9, text/csv;q=0.9" ]

let refused () =
  check "none of them" None [ "image/png, image/*" ];
  check "not this one" (Some "application/json") [ "*/*, text/html;q=0" ];
  check "not this group" (Some "application/json") [ "text/*;q=0, */*;q=0.1" ];
  check "nothing at all" None [ "*/*;q=0" ]

let spelling () =
  check "several headers" (Some "application/json") [ "text/html;q=0.1"; "application/json" ];
  check "capitals and parameters" (Some "application/json")
    [ "Application/JSON; charset=utf-8 ; q=1.0, text/html ; q=0.999" ];
  check "a weight that is none" (Some "text/csv") [ "text/html;q=high, text/csv;q=0.1" ]

(* The sample of docs/API.md. *)

let find_user _ = "Ann"
let page_of name = "<h1>" ^ name ^ "</h1>"
let vcard_of name = "FN:" ^ name

let user req =
  let user = find_user req in
  match Kirin.Request.preferred [ "text/html"; "text/vcard" ] req with
  | Some "text/vcard" ->
    Kirin.data ~content_type:"text/vcard; charset=utf-8" (vcard_of user)
    |> Kirin.Response.add_header "vary" "accept"
  | Some _ -> Kirin.html (page_of user) |> Kirin.Response.add_header "vary" "accept"
  | None -> Kirin.problem `Not_acceptable

let two_forms () =
  List.iter
    (fun (accept, expected) ->
      let response = user (Kirin.Request.make `GET "/" ~headers:[ ("Accept", accept) ]) in
      Alcotest.(check (triple int string (option string)))
        accept expected
        ( Kirin.Response.status_code response,
          Kirin.Response.body_to_string response,
          Kirin.Response.header "vary" response ))
    [ ("text/html, */*;q=0.8", (200, "<h1>Ann</h1>", Some "accept"));
      ("text/vcard", (200, "FN:Ann", Some "accept"));
      ("image/png", (406, {|{"title":"Not Acceptable","status":406}|}, None)) ]

let () =
  let case name fn = Alcotest.test_case name `Quick fn in
  Alcotest.run "Request.preferred"
    [ ( "Accept",
        [ case "anything" anything;
          case "order" order;
          case "refused" refused;
          case "spelling" spelling;
          case "two forms" two_forms ] ) ]
