module Content = Kirin_http.Body

type t = {
  content : Content.t;
  unread : Eio.Flow.source_ty Eio.Resource.t;  (* the rest of [content] *)
  end_reading : unit -> unit;
  limit : int;
  mutable failure : exn option;
  mutable is_over : bool;
}

let of_connection content ~end_reading ~limit =
  {
    content;
    unread = Content.source content;
    end_reading;
    limit;
    failure = None;
    is_over = false;
  }

let of_string text =
  of_connection (Content.of_string text) ~end_reading:ignore ~limit:Limits.default.body_size

let limit t = t.limit

let end_use t =
  t.is_over <- true;
  t.end_reading ()

let check_use t =
  if t.is_over then
    invalid_arg "Kirin_client.Body: the function that has got this body has returned"

(* One exception for all who read. Eio takes the failures of two fibers for one then. *)
let fail t reason =
  let failure =
    match t.failure with
    | Some failure -> failure
    (* There is a body, so the server has got the request. *)
    | None -> Error.Failed { Error.reason; sent = true }
  in
  t.failure <- Some failure;
  raise failure

let has_failed_with t exn =
  match t.failure with
  | Some failure -> failure == exn
  | None -> false

let reason : Content.error -> Error.reason = function
  | Too_large { limit } -> Too_large { limit }
  | Cut_short -> Connection_lost
  | Bad_chunk -> Bad_response Chunk
  | Timed_out -> Timed_out Silence

let read t fn =
  check_use t;
  Option.iter raise t.failure;
  try fn ()
  with Content.Failed error ->
    (* [end_use] may have ended this read. *)
    check_use t;
    fail t (reason error)

let to_string t =
  read t (fun () ->
    Content.set_limit t.content t.limit;
    Content.to_string t.content)

module Source = struct
  type nonrec t = t

  let read_methods = []

  let single_read t buffer = read t (fun () -> Eio.Flow.single_read t.unread buffer)
end

let source =
  let ops = Eio.Flow.Pi.source (module Source) in
  fun t -> Eio.Resource.T (t, ops)
