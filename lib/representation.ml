type content =
  | From_start of Response.body
  | Anywhere of { length : int; part : Request.t -> Byte_range.part -> Response.body }

type t = {
  etag : Etag.t option;
  last_modified : float option;
  headers : Http.Header.t;
  content : content;
}

(* The server sends a whole text without a copy. Of a part there is never more than one
   slice, so a hundred clients who want nearly all of a large text do not fill the memory
   with a hundred copies. *)
let send_part text (part : Byte_range.part) (body : Response.streamed) =
  let rec from first left =
    if left > 0 then begin
      let length = min left Kirin_http.Output.slice_size in
      body.await_turn ();
      body.send (String.sub text first length);
      from (first + length) (left - length)
    end
  in
  from part.first part.length

let content_of_body (body : Response.body) =
  match body with
  | Stream _ | Upgrade _ | Problem _ -> From_start body
  | String text ->
    let length = String.length text in
    let part _ (part : Byte_range.part) =
      if part.length = length then body
      else Response.Stream { length = Some part.length; write = send_part text part }
    in
    Anywhere { length; part }

let without names headers = List.fold_left Http.Header.remove headers names

let content_digest = "content-digest"

let about_content =
  [
    "content-type";
    "content-encoding";
    "content-language";
    "content-length";
    "content-range";
    content_digest;
    "repr-digest";
  ]

let not_modified headers : Response.t =
  let headers = without about_content headers in
  let headers =
    if Http.Header.mem headers "etag" then Http.Header.remove headers "last-modified" else headers
  in
  { status = `Not_modified; headers; body = String "" }

(* A problem is not this version of the content, so nobody should keep it as such
   or save it under its name. *)
let about_version =
  [ "etag"; "last-modified"; "cache-control"; "expires"; "accept-ranges"; "content-disposition" ]

let problem status headers =
  let problem = Response.problem status in
  let headers = without (about_content @ about_version) headers in
  { problem with headers = Http.Header.add_list headers (Http.Header.to_list problem.headers) }

let failed = problem `Precondition_failed

let content_range = "content-range"

let send (req : Request.t) t : Response.t =
  match t.content with
  | From_start body -> { status = `OK; headers = t.headers; body }
  | Anywhere { length; part } -> (
      match Byte_range.choose ?etag:t.etag ~length req.meth req.headers with
      | Whole -> { status = `OK; headers = t.headers; body = part req { first = 0; length } }
      | Part chosen ->
        let last = chosen.first + chosen.length - 1 in
        let range = Printf.sprintf "bytes %d-%d/%d" chosen.first last length in
        (* A Repr-Digest is about all of the content, a Content-Digest about the bytes of
           this one response (RFC 9530). *)
        let headers = Http.Header.remove t.headers content_digest in
        {
          status = `Partial_content;
          headers = Http.Header.replace headers content_range range;
          body = part req chosen;
        }
      | Outside ->
        problem `Requested_range_not_satisfiable t.headers
        |> Response.set_header content_range (Printf.sprintf "bytes */%d" length))

let answer (req : Request.t) t =
  match
    Precondition.check ?etag:t.etag ?last_modified:t.last_modified req.meth req.headers
  with
  | Go_on -> send req t
  | Not_modified -> not_modified t.headers
  | Failed -> failed t.headers
