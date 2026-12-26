type content =
  | From_start of Response.body
  | Anywhere of { length : int; part : Byte_range.part -> Response.body }

type t = {
  etag : Etag.t option;
  last_modified : float option;
  headers : Http.Header.t;
  content : content;
}

let content_of_body (body : Response.body) =
  match body with
  | Stream _ | Upgrade _ -> From_start body
  | String text ->
    let length = String.length text in
    let part (part : Byte_range.part) =
      (* Before OCaml 5.4, [String.sub] copies the text also when it is all of it. *)
      if part.length = length then body
      else Response.String (String.sub text part.first part.length)
    in
    Anywhere { length; part }

let without names headers = List.fold_left Http.Header.remove headers names

let about_content =
  [ "content-type"; "content-encoding"; "content-language"; "content-length"; "content-range" ]

let not_modified headers : Response.t =
  let headers = without about_content headers in
  let headers =
    if Http.Header.mem headers "etag" then Http.Header.remove headers "last-modified" else headers
  in
  { status = `Not_modified; headers; body = String "" }

(* An error is not this version of the content, so nobody should keep it as such
   or save it under its name. *)
let about_version =
  [ "etag"; "last-modified"; "cache-control"; "expires"; "accept-ranges"; "content-disposition" ]

let error status text headers : Response.t =
  let headers = without (about_content @ about_version) headers in
  {
    status;
    headers = Http.Header.add headers "content-type" "text/plain; charset=utf-8";
    body = String text;
  }

let failed = error `Precondition_failed "Precondition Failed"

let content_range = "content-range"

let send (req : Request.t) t : Response.t =
  match t.content with
  | From_start body -> { status = `OK; headers = t.headers; body }
  | Anywhere { length; part } -> (
      match Byte_range.choose ?etag:t.etag ~length req.meth req.headers with
      | Whole -> { status = `OK; headers = t.headers; body = part { first = 0; length } }
      | Part chosen ->
        let last = chosen.first + chosen.length - 1 in
        let range = Printf.sprintf "bytes %d-%d/%d" chosen.first last length in
        {
          status = `Partial_content;
          headers = Http.Header.replace t.headers content_range range;
          body = part chosen;
        }
      | Outside ->
        error `Requested_range_not_satisfiable "Range Not Satisfiable" t.headers
        |> Response.with_header content_range (Printf.sprintf "bytes */%d" length))

let answer (req : Request.t) t =
  match
    Precondition.check ?etag:t.etag ?last_modified:t.last_modified req.meth req.headers
  with
  | Go_on -> send req t
  | Not_modified -> not_modified t.headers
  | Failed -> failed t.headers
