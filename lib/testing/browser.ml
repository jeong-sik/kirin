module Client = Kirin_client

let cookie visitor url =
  match Client.cookies visitor url with
  | [] -> []
  | cookies ->
    let pairs = List.map (fun (name, value) -> name ^ "=" ^ value) cookies in
    [ "Cookie", String.concat "; " pairs ]

let url_of text =
  match Client.Url.of_string text with
  | Ok url -> url
  | Error error ->
    invalid_arg (Printf.sprintf "Kirin_testing: %S: %s" text (Client.Url.error_to_string error))

(* About a form that a page at [origin] has sent. *)
let fields ~origin ~site =
  [
    "Origin", origin;
    "Sec-Fetch-Site", site;
    "Sec-Fetch-Mode", "navigate";
    "Sec-Fetch-Dest", "document";
  ]

let from_another_site visitor text =
  fields ~origin:"https://another-site.example" ~site:"cross-site" @ cookie visitor (url_of text)

let from_the_site_itself text =
  fields ~origin:(Origin.to_string (url_of text)) ~site:"same-origin"
