let etag_field = "etag"
let last_modified_field = "last-modified"

(* [fields] in place of the ones with the same names. *)
let override headers fields =
  let others = List.fold_left (fun all (name, _) -> Http.Header.remove all name) headers fields in
  ignore others;
  Http.Header.add_list headers fields

let respond ?etag ?last_modified ?(headers = []) (req : Request.t) build =
  let fields =
    let version =
      Option.to_list (Option.map (fun tag -> etag_field, Etag.to_string tag) etag)
      @ Option.to_list
          (Option.map (fun time -> last_modified_field, Kirin_http.Date.to_string time) last_modified)
    in
    Response.headers (Response.with_headers (headers @ version) (Response.empty `OK))
  in
  match Precondition.check ?etag ?last_modified req.meth req.headers with
  | Not_modified -> Representation.not_modified fields
  | Failed -> Representation.failed (Http.Header.init ())
  | Go_on -> (
      let response : Response.t = build () in
      match req.meth, response.status with
      | _, `OK ->
        Representation.send req
          {
            etag;
            last_modified;
            headers = override response.headers (Http.Header.to_list fields);
            content = Representation.content_of_body response.body;
          }
      | _, _ -> response)

let with_tag (response : Response.t) =
  match response.body with
  | String text when text <> "" && not (Http.Header.mem response.headers etag_field) ->
    Etag.set (Etag.generate text) response
  | String _ | Stream _ | Upgrade _ -> response

let middleware handler (req : Request.t) =
  let response : Response.t = handler req in
  match req.meth, response.status with
  | (`GET | `HEAD), `OK -> (
      let response = with_tag response in
      let version field read = Option.bind (Response.header field response) read in
      match version etag_field Etag.parse, version last_modified_field Http_date.parse with
      | None, None -> response
      | etag, last_modified ->
        Representation.answer req
          {
            etag;
            last_modified;
            headers = response.headers;
            content = Representation.content_of_body response.body;
          })
  | _, _ -> response
