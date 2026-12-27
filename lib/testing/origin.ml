module Url = Kirin_client.Url

let of_string text =
  match Url.of_string text with
  | Ok ({ path = "/"; query = None; _ } as url) -> url
  | Ok _ | Error _ ->
    let example = "http://localhost or https://shop.example:8000" in
    invalid_arg (Printf.sprintf "Kirin_testing: %S should look like %s" text example)

let to_string (url : Url.t) =
  let scheme = match url.scheme with `Http -> "http" | `Https -> "https" in
  scheme ^ "://" ^ Url.authority url
