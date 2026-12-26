module Content = Kirin_http.Body

type t = {
  content : Content.t;
  limit : int;
  mutable failure : Error.t option;  (* the last one *)
  mutable is_over : bool;
}

let of_connection content ~limit = { content; limit; failure = None; is_over = false }
let of_string text = of_connection (Content.of_string text) ~limit:Limits.default.body_size
let limit t = t.limit
let end_use t = t.is_over <- true

let check_use t =
  if t.is_over then
    invalid_arg "Kirin_client.Body: the function that has got this body has returned"

let fail t reason =
  (* There is a body, so the server has got the request. *)
  let error = { Error.reason; sent = true } in
  t.failure <- Some error;
  raise (Error.Failed error)

let has_failed_with t error =
  match t.failure with
  | Some own -> own == error
  | None -> false

let reason : Content.error -> Error.reason = function
  | Too_large { limit } -> Too_large { limit }
  | Cut_short -> Connection_lost
  | Bad_chunk -> Bad_response Chunk
  | Timed_out -> Timed_out Silence

let to_string t =
  check_use t;
  Content.set_limit t.content t.limit;
  try Content.to_string t.content with Content.Failed error -> fail t (reason error)

module Source = struct
  type nonrec t = { body : t; source : Eio.Flow.source_ty Eio.Resource.t }

  let read_methods = []

  let single_read { body; source } buffer =
    check_use body;
    try Eio.Flow.single_read source buffer
    with Content.Failed error -> fail body (reason error)
end

let source =
  let ops = Eio.Flow.Pi.source (module Source) in
  fun body -> Eio.Resource.T ({ Source.body; source = Content.source body.content }, ops)
