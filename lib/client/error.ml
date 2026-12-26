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

let bad_response_to_string = function
  | Head error -> Format.asprintf "%a" Kirin_http.Response_head.pp_error error
  | Framing error -> Format.asprintf "%a" Kirin_http.Framing.pp_error error
  | Chunk -> "malformed chunked body"
  | Upgrade -> "an upgrade that nobody asked for"

let reason_to_string = function
  | Bad_url error -> Url.error_to_string error
  | Bad_method -> "the method cannot be sent"
  | Bad_header name -> Printf.sprintf "the header %S cannot be sent" name
  | Forbidden_address -> "the address of the host is not allowed"
  | Unknown_host -> "the name of the host has no address"
  | Cannot_connect exn -> "cannot connect: " ^ Printexc.to_string exn
  | No_authorities why -> "no certificate authorities: " ^ why
  | Untrusted why ->
    Format.asprintf "the certificate of the server is refused: %a"
      X509.Validation.pp_validation_error why
  | No_tls error -> Format.asprintf "%a" Kirin_tls.Flow.pp_error error
  | Timed_out time -> time_to_string time
  | Connection_lost -> "the connection ended before the response did"
  | Bad_response why -> "the response cannot be read: " ^ bad_response_to_string why
  | Too_large { limit } -> Printf.sprintf "the body is longer than %d bytes" limit
  | Client_closed -> "the client is closed"

let to_string { reason; sent } =
  reason_to_string reason ^ if sent then " (the server may have got the request)" else ""

exception Failed of t

let () =
  Printexc.register_printer (function
    | Failed error -> Some (Printf.sprintf "Kirin_client.Failed (%s)" (to_string error))
    | _ -> None)
