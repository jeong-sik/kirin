type t = Length of int | Chunked

type error =
  | Bad_length
  | Length_too_large
  | Bad_coding
  | Unsupported_coding

let pp_error ppf = function
  | Bad_length -> Format.pp_print_string ppf "Content-Length is repeated or is not a number"
  | Length_too_large -> Format.pp_print_string ppf "Content-Length is too large"
  | Bad_coding -> Format.pp_print_string ppf "Transfer-Encoding does not say where the body ends"
  | Unsupported_coding -> Format.pp_print_string ppf "unsupported transfer coding"

let error_status : error -> Http.Status.t = function
  | Bad_length | Bad_coding -> `Bad_request
  | Length_too_large -> `Request_entity_too_large
  | Unsupported_coding -> `Not_implemented

let transfer_encoding = "transfer-encoding"
let content_length = "content-length"
let chunked = "chunked"

let is_number s = s <> "" && String.for_all (function '0' .. '9' -> true | _ -> false) s

let of_lengths = function
  | [ s ] when is_number s -> (
      match int_of_string_opt s with
      | Some n -> Ok (Length n)
      | None -> Error Length_too_large)
  | _ -> Error Bad_length

let of_codings codings =
  match List.rev codings with
  | [ last ] when last = chunked -> Ok Chunked
  | last :: before when last = chunked && not (List.mem chunked before) ->
    Error Unsupported_coding
  | _ -> Error Bad_coding

let announced ~(version : Head_text.version) headers =
  let lengths = Http.Header.get_multi headers content_length in
  match Http.Header.mem headers transfer_encoding, version with
  | false, (`HTTP_1_0 | `HTTP_1_1) ->
    if lengths = [] then Ok None else Result.map Option.some (of_lengths lengths)
  | true, `HTTP_1_1 when lengths = [] ->
    Result.map Option.some (of_codings (Field.members headers transfer_encoding))
  | true, (`HTTP_1_0 | `HTTP_1_1) -> Error Bad_coding

let of_head (head : Head.t) =
  announced ~version:head.version head.headers |> Result.map (Option.value ~default:(Length 0))
