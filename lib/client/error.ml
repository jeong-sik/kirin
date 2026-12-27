type t = { reason : reason; sent : bool }

and reason =
  | Bad_url of Url.error
  | Bad_method
  | Bad_header of string
  | Forbidden_address
  | Unknown_host
  | Cannot_connect of exn
  | No_authorities of string
  | Untrusted of X509.Validation.validation_error
  | No_tls of Kirin_tls.Flow.error
  | Timed_out of Limits.time
  | Connection_lost
  | Bad_response of bad_response
  | Too_large of { limit : int }
  | Client_closed

and bad_response =
  | Head of Kirin_http.Response_head.error
  | Framing of Kirin_http.Framing.error
  | Chunk
  | Upgrade

let time_to_string : Limits.time -> string = function
  | Connect -> "no connection in time"
  | Silence -> "the server was silent for too long"
  | Whole -> "the request took too long"

(* A stranger has made the certificate, and can have written anything into it. So this
   says only what is wrong. *)
let refusal_to_string : X509.Validation.validation_error -> string = function
  | `LeafCertificateExpired _ -> "it has expired, or is not valid yet"
  | `LeafInvalidName _ | `LeafInvalidIP _ -> "it is for another host"
  | `LeafInvalidVersion _ | `LeafInvalidExtensions _ -> "it is not one for a server"
  | `InvalidChain -> "no authority that this client trusts vouches for it"
  | `EmptyCertificateChain -> "there is none"
  | `Bad_signature _ | `Bad_encoding _ | `Hash_not_allowed _ | `Unsupported_keytype _
  | `Unsupported_algorithm _ | `InvalidFingerprint _ | `Msg _ ->
    "its signature does not count"

let bad_response_to_string = function
  | Head error -> Format.asprintf "%a" Kirin_http.Response_head.pp_error error
  | Framing error -> Format.asprintf "%a" Kirin_http.Framing.pp_error error
  | Chunk -> "malformed chunked body"
  | Upgrade -> "an upgrade that nobody asked for"

let reason_to_string = function
  | Bad_url error -> Url.error_to_string error
  | Bad_method -> "the method cannot be sent"
  | Bad_header name when Kirin_http.Field.is_token name ->
    Printf.sprintf "the header %s cannot be sent" name
  (* A program may have put the value into it, too. *)
  | Bad_header _ -> "a header cannot be sent, because its name is none"
  | Forbidden_address -> "the address of the host is not allowed"
  | Unknown_host -> "the name of the host has no address"
  | Cannot_connect exn -> "cannot connect: " ^ Printexc.to_string exn
  | No_authorities why -> "no certificate authorities: " ^ why
  | Untrusted why -> "the certificate of the server is refused: " ^ refusal_to_string why
  | No_tls error -> Format.asprintf "%a" Kirin_tls.Flow.pp_error error
  | Timed_out time -> time_to_string time
  | Connection_lost -> "the connection ended before the response did"
  | Bad_response why -> "the response cannot be read: " ^ bad_response_to_string why
  | Too_large { limit } -> Printf.sprintf "the body is longer than %d bytes" limit
  | Client_closed -> "the client is closed"

(* The text of an exception and the advice of a library may have several lines. *)
let on_one_line text =
  let is_control c = c < ' ' || c = '\x7f' in
  String.map (fun c -> if is_control c then '\n' else c) text
  |> String.split_on_char '\n'
  |> List.map String.trim
  |> List.filter (fun line -> line <> "")
  |> String.concat " "

let to_string { reason; sent } =
  on_one_line (reason_to_string reason)
  ^ if sent then " (the server may have got the request)" else ""

exception Failed of t

let () =
  Printexc.register_printer (function
    | Failed error -> Some (Printf.sprintf "Kirin_client.Failed (%s)" (to_string error))
    | _ -> None)
